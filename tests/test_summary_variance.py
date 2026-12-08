import ast
from pathlib import Path
import subprocess
import sys
import unittest


BIN = Path(__file__).resolve().parents[1] / "bin"
CHECKS = """
from math import isclose, nextafter
from statistics import pstdev
constant = [-0.9330205286959048] * 9
small = [1.0, nextafter(1.0, 2.0), nextafter(1.0, 0.0)] * 3
ordinary = [1.0, 3.0, 7.0, 9.0]
for values in (constant, small, ordinary):
    actual = cr_std(values, cr_mean(values))
    assert isclose(actual, pstdev(values), rel_tol=1e-14), (actual, values)
assert cr_pearsonR(constant, small) == 0
assert isclose(cr_pearsonR(small, small[::-1]), 11 / 14, rel_tol=1e-14)
assert isclose(cr_pearsonR(ordinary, ordinary[::-1]), -1, rel_tol=1e-14)
for invalid in (-1.0, float("inf"), float("nan")):
    try:
        cr_sqrt(invalid)
    except ValueError:
        pass
    else:
        raise AssertionError(invalid)
"""


class SummaryVarianceTests(unittest.TestCase):
    def test_active_calculator_numerics(self):
        for pop in (1, 2):
            for source in ("", "_observedDataset"):
                script = BIN / f"mscalc_{pop}pop{source}_SFS.py"
                with self.subTest(script=script.name):
                    # Load the numerical definitions without executing the CLI parser.
                    ast_tree = ast.parse(script.read_text())
                    definitions = [node for node in ast_tree.body
                                   if (isinstance(node, ast.ImportFrom) and node.module == "math")
                                   or (isinstance(node, ast.FunctionDef) and node.name in
                                       ("cr_sqrt", "cr_center", "cr_mean", "cr_std", "cr_pearsonR"))]
                    code = ast.unparse(ast.Module(body=definitions, type_ignores=[]))
                    result = subprocess.run(
                        [sys.executable, "-c", code + "\n" + CHECKS],
                        capture_output=True, text=True, timeout=5,
                    )
                    self.assertEqual(result.returncode, 0, result.stderr)
