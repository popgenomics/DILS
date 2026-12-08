import csv
from math import sqrt
from pathlib import Path
import subprocess
import tempfile
import unittest


BIN = Path(__file__).resolve().parents[1] / "bin"


def write_fixture(path):
    with path.open("w") as fasta:
        for population in ("A", "B", "out"):
            for copy in range(1 if population == "out" else 6):
                codons = ["GCT"] * 12
                if (population, copy) in (("A", 0), ("B", 0), ("B", 1), ("out", 0)):
                    codons[1] = "GCC"  # Ala -> Ala
                if population == "B" or (population == "A" and copy in (1, 2)):
                    codons[2] = "GTT"  # Ala -> Val
                if population == "out":
                    codons[3] = "GCA"  # Outgroup-only allele at an invariant ingroup site
                fasta.write(f">locus|{population}|{copy // 2}|{copy % 2 + 1}\n")
                fasta.write("".join(codons) + "TAA\n")


def expected_statistics(populations, coding, sites):
    # Hand-counted unlike pairs from the fixture, using n=6 and a1=137/60.
    a1, a2 = 137 / 60, sum(1 / i**2 for i in range(1, 6))
    e1 = (7 / 15 - 1 / a1) / a1
    e2 = (2 * 45 / 270 - 8 / (6 * a1) + a2 / a1**2) / (a1**2 + a2)
    s_a = 1 if coding else 2
    pi_a = (5 if coding else 13) / 15
    theta_a = s_a / a1
    stats = {
        "bialsites_avg": s_a,
        "piA_avg": pi_a / sites,
        "thetaA_avg": theta_a / sites,
        "DtajA_avg": (pi_a - theta_a) / sqrt(e1 * s_a + e2 * s_a * (s_a - 1)),
    }
    if populations == 2:
        pi_b = 8 / 15
        div = (14 if coding else 38) / 36
        pi_pool = (27 if coding else 59) / 66
        max_div = 1 if coding else 2
        stats.update({
            "piB_avg": pi_b / sites, "thetaB_avg": (1 / a1) / sites,
            "DtajB_avg": (pi_b - 1 / a1) / sqrt(e1),
            "sf_avg": 0, "sxA_avg": (0 if coding else 1) / sites, "sxB_avg": 0,
            "ss_avg": 1 / sites, "successive_ss_avg": 1,
            "divAB_avg": div / sites, "netdivAB_avg": (div - (pi_a + pi_b) / 2) / sites,
            "minDivAB_avg": 0, "maxDivAB_avg": max_div / sites,
            "Gmin_avg": 0, "Gmax_avg": max_div / div,
            "FST_avg": 1 - (pi_a + pi_b) / (2 * pi_pool),
            "ss_sf": 0, "ss_noSf": 1, "noSs_sf": 0, "noSs_noSf": 0,
        })
    return stats


def read_row(path):
    with path.open() as stream:
        row, = csv.DictReader(stream, delimiter="\t")
    return row


class FastaRegionSelectionTests(unittest.TestCase):
    def test_eight_population_region_and_outgroup_combinations(self):
        for populations in (1, 2):
            for region in ("coding", "noncoding"):
                for out in ("NA", "out"):
                    with self.subTest(populations=populations, region=region, out=out), tempfile.TemporaryDirectory() as run:
                        work = Path(run)
                        fasta = work / "fixture.fas"
                        write_fixture(fasta)
                        coding = region == "coding"
                        script = "fasta2ABC_1pop.py" if populations == 1 else "fasta2ABC_2pops.py"
                        nref = [] if populations == 1 else ["10000"]
                        result = subprocess.run(
                            ["pypy", str(BIN / script), str(fasta), "run", *"AB"[:populations],
                             out, region, "6", "0", "6", *nref, "2e-8", "0.5", str(BIN)],
                            cwd=work, text=True, capture_output=True, timeout=20,
                        )
                        self.assertEqual(result.returncode, 0, result.stderr)
                        project = work / "run"
                        sites = (12 if coding else 39) - (out == "out")
                        segsites = 1 if coding else 2
                        info = read_row(project / ("A_infos.txt" if populations == 1 else "A_B_infos.txt"))
                        self.assertEqual(int(info["L_including_N"]), 36 if coding else 39)
                        self.assertEqual(float(info["Lsyno" if coding else "L"]), sites)
                        self.assertEqual(int(info["nSynSegSite" if coding else "nSegSite"]), segsites)
                        bpfile = (project / "bpfile").read_text().splitlines()
                        self.assertEqual(int(bpfile[1]), sites)
                        self.assertEqual(bpfile[2:2 + populations], ["6"] * populations)
                        self.assertEqual((project / "nLoci.txt").read_text().strip(), "1")

                        ms_path = project / ("A.ms" if populations == 1 else "A_B.ms")
                        ms_text = ms_path.read_text()
                        ms = ms_text.splitlines()
                        start = ms.index("positions: " + ("0.0833" if coding else "0.1282 0.1795"))
                        self.assertEqual(ms[start - 1], f"segsites: {segsites}")
                        haplotypes = ms[start + 1:start + 1 + 6 * populations]
                        expected_counts = [(5, 4), (2, 6)] if out == "out" else [(1, 2), (2, 6)]
                        for site, count in enumerate(expected_counts[:segsites]):
                            counts = tuple(sum(row[site] == "1" for row in haplotypes[p * 6:(p + 1) * 6])
                                           for p in range(populations))
                            count = count[:populations]
                            allowed = [count]
                            if out == "NA":
                                allowed.append(tuple(6 - allele for allele in count))
                            self.assertIn(counts, allowed)
                        result = subprocess.run(
                            ["pypy", str(BIN / f"mscalc_{populations}pop_observedDataset_SFS.py"),
                             "run", str(int(out == "out"))],
                            cwd=work, input=ms_text, text=True, capture_output=True, timeout=20,
                        )
                        self.assertEqual(result.returncode, 0, result.stderr)
                        spectrum = read_row(project / "ABCjsfs.txt")
                        self.assertEqual(len(spectrum), 6 if populations == 1 else 49)
                        nonzero = {key: float(value) for key, value in spectrum.items() if float(value)}
                        expected_sfs = {"fA5" if out == "out" else "fA1": 1}
                        if populations == 2:
                            expected_sfs = {"fA5_fB4" if out == "out" else "fA1_fB2": 1}
                        if not coding:
                            extra_bin = "fA2"
                            if populations == 2:
                                extra_bin = "fA2_fB6" if out == "out" else "fA4_fB0"
                            expected_sfs[extra_bin] = 1
                        self.assertEqual(nonzero, expected_sfs)

                        expected = expected_statistics(populations, coding, sites)
                        for filename in ("ABCstat_loci.txt", "ABCstat_global.txt"):
                            row = read_row(project / filename)
                            del row["dataset"]
                            targets = expected.copy()
                            if filename == "ABCstat_global.txt":
                                targets.update({key.replace("_avg", "_std"): 0
                                                for key in expected if key.endswith("_avg")})
                                if populations == 2:
                                    targets.update(dict.fromkeys((
                                        "pearson_r_pi", "pearson_r_theta",
                                        "pearson_r_divAB_netDivAB", "pearson_r_divAB_FST",
                                        "pearson_r_netDivAB_FST",
                                    ), 0))
                            self.assertEqual(set(row), set(targets))
                            for key, target in targets.items():
                                self.assertAlmostEqual(float(row[key]), target, delta=5.1e-6, msg=key)
