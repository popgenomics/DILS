import csv
from itertools import product
from pathlib import Path
import subprocess
import tempfile
import unittest


BIN = Path(__file__).resolve().parents[1] / "bin"
MU = 2e-8
RATIO = 0.5
NREF = 10000


def write_alignment(path, region):
    with path.open("w") as stream:
        loci = ("stop", "sense") if region == "coding" else ("anchor", "tail", "edge")
        for locus, pop in product(loci, ("A", "B", "O")):
            for copy in range(1 if pop == "O" else 6):
                if region == "coding":
                    seq = list("GCT" * 12 + ("TAA" if locus == "stop" else "GCT") + "AA")
                    if pop != "O" and copy == 0:
                        seq[5] = "C"
                        if locus == "sense":
                            seq[38] = "C"  # Synonymous change in the final sense codon.
                elif locus == "tail":
                    seq = list("A" * 14)
                    if pop == "A" and copy == 0:
                        seq[-2] = "N"
                    if (pop == "A" and copy < 2) or (pop == "B" and copy == 0):
                        seq[-1] = "C"
                    if pop == "O":
                        seq[-3] = "C"  # Incompatible outgroup base at an invariant site.
                else:
                    seq = list("A" * 12)
                    if pop != "O" and copy == 0:
                        seq[-2] = "C"
                    if locus == "edge" and pop == "A" and copy == 0:
                        seq[-1] = "N"
                stream.write(f">{locus}|{pop}|{copy // 2}|{copy % 2 + 1}\n{''.join(seq)}\n")


def read_table(path):
    with path.open() as stream:
        return list(csv.DictReader(stream, delimiter="\t"))


class AlignmentLengthTests(unittest.TestCase):
    def test_alignment_length_matches_region_in_all_configurations(self):
        for populations, region, outgroup in product((1, 2), ("coding", "noncoding"), ("NA", "O")):
            with self.subTest(populations=populations, region=region, outgroup=outgroup), tempfile.TemporaryDirectory() as temp:
                work = Path(temp)
                fasta = work / "fixture.fas"
                write_alignment(fasta, region)
                script = "fasta2ABC_1pop.py" if populations == 1 else "fasta2ABC_2pops.py"
                nref = [] if populations == 1 else [str(NREF)]
                result = subprocess.run(
                    ["pypy", str(BIN / script), str(fasta), "run", *"AB"[:populations],
                     outgroup, region, "12", "0.1", "6", *nref, str(MU), str(RATIO), str(BIN)],
                    cwd=work, capture_output=True, text=True, timeout=15,
                )
                self.assertEqual(result.returncode, 0, result.stderr)
                coding = region == "coding"
                polarized = outgroup == "O"
                names = ["stop", "sense"] if coding else ["anchor", "tail"]
                align_lengths = [36, 36] if coding else [12, 14]
                effective_lengths = [12, 12] if coding else [12, 12 if polarized else 13]
                project = work / "run"
                stem = "A" if populations == 1 else "A_B"
                info = read_table(project / f"{stem}_infos.txt")
                self.assertEqual([row["locusName"] for row in info], names)
                self.assertEqual([int(row["L_including_N"]) for row in info], align_lengths)
                site_field = "Lsyno" if coding else "L"
                self.assertEqual([float(row[site_field]) for row in info], effective_lengths)
                snp_field = "nSynSegSite" if coding else "nSegSite"
                self.assertEqual([int(row[snp_field]) for row in info], [1, 1])

                bp = (project / "bpfile").read_text().splitlines()
                self.assertEqual(list(map(int, bp[1].split())), effective_lengths)
                scalars = [1, 1]
                if polarized and not coding:
                    # Rate scaling also sees the below-Lmin edge locus.
                    copies = 6 * populations
                    divergence = [
                        populations / (12 * copies),
                        (7 * populations + 1) / (14 * copies - 1),
                        populations / (12 * copies - 1),
                    ]
                    mean = sum(divergence) / 3
                    scalars = [value / mean for value in divergence[:2]]
                for i, (sites, scalar) in enumerate(zip(effective_lengths, scalars)):
                    if polarized:
                        self.assertAlmostEqual(float(info[i]["mutation_scalar"]), scalar)
                    rate = MU * scalar * (1 if populations == 1 else 4 * NREF * sites)
                    self.assertAlmostEqual(float(bp[-2].split()[i]), rate, delta=rate * 1e-10)
                    self.assertAlmostEqual(float(bp[-1].split()[i]), rate * RATIO, delta=rate * 1e-10)

                header, *records = (project / f"{stem}.ms").read_text().split("//")
                positions = [0.0833, 0.0833] if coding else [0.8333, 0.9286]
                for i, record in enumerate(records):
                    self.assertIn(f"positions: {positions[i]}\n", record)
                    # Calculate one locus at a time to avoid BUG-017 roundoff in
                    # the multilocus calculator.
                    single = work / f"locus{i}"
                    single.mkdir()
                    (single / "bpfile").write_text(bp[0] + "\n" + "\n".join(
                        field.split()[i] for field in bp[1:]) + "\n")
                    result = subprocess.run(
                        ["pypy", str(BIN / f"mscalc_{populations}pop_observedDataset_SFS.py"),
                         single.name, str(int(polarized))],
                        cwd=work, input=header + "//" + record,
                        text=True, capture_output=True, timeout=5,
                    )
                    self.assertEqual(result.returncode, 0, result.stderr)
                    stat, = read_table(single / "ABCstat_loci.txt")
                    self.assertEqual(float(stat["bialsites_avg"]), 1)
                    sites = effective_lengths[i]
                    tail = names[i] == "tail"
                    self.assertAlmostEqual(float(stat["piA_avg"]), (8 if tail else 5) / (15 * sites), delta=5.1e-6)
                    if populations == 2:
                        self.assertAlmostEqual(float(stat["piB_avg"]), 5 / (15 * sites), delta=5.1e-6)
                        self.assertAlmostEqual(float(stat["divAB_avg"]), (14 if tail else 10) / (36 * sites), delta=5.1e-6)
                    sfs, = read_table(single / "ABCjsfs.txt")
                    key = f"fA{2 if tail else 1}" + ("_fB1" if populations == 2 else "")
                    self.assertEqual({k: float(v) for k, v in sfs.items() if float(v)}, {key: 1})
