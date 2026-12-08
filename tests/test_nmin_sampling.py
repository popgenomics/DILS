import csv
from itertools import product
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


BIN = Path(__file__).resolve().parents[1] / "bin"
LOCI = ("shared1", "shared2", "other", "exact", "shortA", "shortB", "out_missing", "short_sites")

# Inspect the actual sampled IDs in the preprocessor's returned namespace.
# Record index draws separately from the outgroup consensus's base draws.
INSPECT = """import json, random, runpy, sys
seed = int(sys.argv.pop(1))
sys.argv.pop(0)
random.seed(seed)
sample = random.sample
draws = []
def record_sample(pool, k):
    selected = sample(pool, k)
    if isinstance(pool, range):
        draws.append([len(pool), selected])
    return selected
random.sample = record_sample
scope = runpy.run_path(sys.argv[0], run_name="__main__")
with open("sampling.json", "w") as out:
    json.dump([scope["align"], draws, scope.get("consensus")], out)
"""


def write_fixture(path, nmin):
    eligible = {}
    with path.open("w") as stream:
        for locus, pop in product(LOCI, ("A", "B", "O")):
            if pop == "O":
                count = 0 if locus == "out_missing" else (6 if locus == "shared1" else 1)
            elif (locus, pop) in (("shortA", "A"), ("shortB", "B")):
                count = nmin - 1
            else:
                count = nmin if locus == "exact" else 6
            eligible[locus, pop] = []
            for copy in range(count + 1):
                # The last entry fails eligibility only after gap normalization.
                individual = copy // 2 + (10 if locus == "other" else 0)
                identifier = f"{locus}|{pop}|{individual}|{copy % 2 + 1}"
                if copy < count:
                    eligible[locus, pop].append(identifier)
                seq = "GCT" * 12 + "TAA"
                if pop == "O":
                    seq = "GCA" + seq[3:]
                    if locus == "shared1" and copy == 0:
                        seq = seq[:3] + "GCC" + seq[6:]
                if locus == "short_sites":
                    seq = seq[:3] + "TAA"
                if copy == count:
                    seq = "-" * len(seq)
                stream.write(f">{identifier}\n{seq}\n")
    return eligible


def run_preprocessor(work, fasta, populations, region, outgroup, nmin, seed=23):
    script = BIN / ("fasta2ABC_1pop.py" if populations == 1 else "fasta2ABC_2pops.py")
    nref = [] if populations == 1 else ["10000"]
    return subprocess.run(
        ["pypy", "-c", INSPECT, str(seed), str(script), str(fasta), "run", *"AB"[:populations],
         outgroup, region, "8", "0.1", str(nmin), *nref, "2e-8", "0.5", str(BIN)],
        cwd=work, capture_output=True, text=True, timeout=15,
        env={**os.environ, "PYTHONHASHSEED": "0"},
    )


class NMinSamplingTests(unittest.TestCase):
    def test_sampling_is_per_locus_population_and_chromosome_copy(self):
        for populations, region, outgroup, nmin in product((1, 2), ("coding", "noncoding"),
                                                          ("NA", "O"), (3, 4)):
            with self.subTest(populations=populations, region=region, outgroup=outgroup, nmin=nmin), tempfile.TemporaryDirectory() as temp:
                work = Path(temp)
                fasta = work / "fixture.fas"
                eligible = write_fixture(fasta, nmin)
                result = run_preprocessor(work, fasta, populations, region, outgroup, nmin)
                self.assertEqual(result.returncode, 0, result.stderr)
                sampled, draws, _ = json.loads((work / "sampling.json").read_text())
                ingroups = "AB"[:populations]
                retained = [locus for locus in LOCI
                            if all(len(eligible[locus, p]) >= nmin for p in ingroups)
                            and (outgroup == "NA" or eligible[locus, "O"])]
                self.assertEqual(list(sampled["L"]), retained)
                align = sampled["align"]
                draws = iter(draws)
                for locus in retained:
                    for pop in ingroups:
                        size, positions = next(draws)
                        pool = eligible[locus, pop]
                        self.assertEqual(size, len(pool))
                        self.assertEqual(len(set(positions)), nmin)
                        self.assertEqual(align[pop][locus]["id"], [pool[i] for i in positions])
                        if locus == "exact":
                            self.assertEqual(set(align[pop][locus]["id"]), set(pool))
                    if outgroup == "O":
                        self.assertEqual(align["O"][locus]["id"], eligible[locus, "O"])
                self.assertEqual(list(draws), [])

                def copies(locus, pop):
                    return {tuple(name.split("|")[2:]) for name in align[pop][locus]["id"]}

                self.assertNotEqual(copies("shared1", "A"), copies("shared2", "A"))
                self.assertTrue(copies("other", "A").isdisjoint(copies("shared1", "A")))
                if populations == 2:
                    self.assertNotEqual(copies("shared1", "A"), copies("shared1", "B"))
                # The seeded samples split a diploid pair even with even nMin.
                chosen = copies("shared1", "A")
                self.assertTrue(any((individual, "1" if allele == "2" else "2") not in chosen
                                    for individual, allele in chosen))
                project = work / "run"
                stem = "A" if populations == 1 else "A_B"
                with (project / f"{stem}_infos.txt").open() as stream:
                    selected = [row["locusName"] for row in csv.DictReader(stream, delimiter="\t")]
                self.assertEqual(selected, [locus for locus in retained if locus != "short_sites"])
                self.assertEqual((project / "nLoci.txt").read_text().strip(), str(len(selected)))
                bpfile = (project / "bpfile").read_text().splitlines()
                self.assertEqual(bpfile[2:2 + populations],
                                 ["\t".join([str(nmin)] * len(selected))] * populations)

    def test_fixed_seed_repeats_sample_and_consensus_outputs(self):
        with tempfile.TemporaryDirectory() as temp:
            work = Path(temp)
            fasta = work / "fixture.fas"
            write_fixture(fasta, 3)
            snapshots = []
            for seed in (23, 23, 41):
                result = run_preprocessor(work, fasta, 2, "coding", "O", 3, seed)
                self.assertEqual(result.returncode, 0, result.stderr)
                snapshots.append(((work / "sampling.json").read_bytes(),
                                  (work / "run" / "A_B.ms").read_bytes(),
                                  (work / "run" / "bpfile").read_bytes()))
            self.assertEqual(snapshots[0], snapshots[1])
            self.assertNotEqual(snapshots[0][0], snapshots[2][0])
