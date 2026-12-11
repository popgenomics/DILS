from dataclasses import replace
import json
from pathlib import Path
import shutil
import sys
import tempfile
import unittest

import pandas as pd
from streamlit.testing.v1 import AppTest

REPO = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO / "streamlit"))

from results.archive import extract_archive
from results.parameter_summary import neural_network_summary, random_forest_summary
from results.parsers import _read_parameter_report, parse_archive


class ParameterSummaryTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        extracted, cls.root = extract_archive(REPO / "example" / "byWQxjtdnp.tar.gz")
        cls.addClassCleanup(shutil.rmtree, extracted)
        cls.data = parse_archive(cls.root)

    def test_historical_forest_estimates_have_demographic_units(self):
        table = random_forest_summary(self.data, list(self.data.prior)).set_index("Parameter")
        self.assertEqual(list(table.index), list(self.data.prior))
        self.assertEqual(table.loc["N1", "Unit"], "Diploid individuals")
        self.assertEqual(table.loc["Tsplit", "Unit"], "Generations")
        self.assertEqual(table.loc["M12", "Unit"], "4 × Nref × m")
        self.assertEqual(table.loc["nBarriersM12", "Unit"], "Loci")
        self.assertAlmostEqual(table.loc["N1", "95% lower"], 191065)
        self.assertAlmostEqual(table.loc["Tsplit", "Mean"], 1355080)
        self.assertAlmostEqual(table.loc["shape_N_a", "95% upper"], 4.93171)
        self.assertAlmostEqual(table.loc["M12", "Mean"], 12.83881)
        self.assertAlmostEqual(table.loc["nBarriersM12", "Mean"], 576.57803)

    def test_one_population_report_uses_original_units(self):
        path = Path(self.enterContext(tempfile.TemporaryDirectory())) / "report.txt"
        for header in ("param HPD2.5% median HPD%97.5", "param quantile_025 median_or_mean quantile_975"):
            with self.subTest(header=header):
                path.write_text(f"{header}\nN 205 275 350\nN 200 300 450\n")
                initial = _read_parameter_report(path, "posterior")
                optimized = initial.assign(stage="optimized posterior", median_or_mean=400)
                data = replace(self.data, general_infos={"nSpecies": "1"}, posterior_rf=pd.DataFrame(),
                               parameter_reports=pd.concat([initial, optimized]))
                table = random_forest_summary(data, ["N"])
                self.assertEqual(table.iloc[0].tolist(), ["N", "Diploid individuals", 200, 300, 450])

    def test_corrected_forest_headings_preserve_historical_values(self):
        corrected = self.data.posterior_rf.rename(columns={
            "HPD2.5%": "quantile_025", "median": "mean", "HPD%97.5": "quantile_975",
        })
        data = replace(self.data, posterior_rf=corrected)
        order = list(self.data.prior)
        pd.testing.assert_frame_equal(random_forest_summary(data, order), random_forest_summary(self.data, order))

    def test_shortest_interval_includes_most_draws_and_preserves_founder_fraction(self):
        samples = pd.DataFrame({
            "Tdem1": [*range(19), 200, float("nan"), float("inf")],
            "founders1": [0.125] * 22,
        })
        table = neural_network_summary(samples, ["founders1", "Tdem1", "absent"], 10).set_index("Parameter")
        self.assertEqual(list(table.index), ["founders1", "Tdem1"])
        self.assertEqual(table.loc["Tdem1"].tolist(), ["Generations", 0, 380, 720])
        self.assertEqual(table.loc["founders1"].tolist(), ["Fraction of Na", 0.125, 0.125, 0.125])

    def test_tables_remain_visible_with_or_without_histogram(self):
        def display(root):
            from results.parsers import parse_archive
            from views.parameters import render

            render(parse_archive(root))

        app = AppTest.from_function(display, args=(self.root,)).run()
        self.assertFalse(app.exception)
        self.assertEqual(len(app.dataframe), 3)
        prior = app.dataframe[1].value
        app.selectbox[0].set_value("Tsplit").run()
        pd.testing.assert_frame_equal(app.dataframe[1].value, prior)
        histogram = json.loads(app.get("plotly_chart")[0].proto.spec)
        self.assertEqual(histogram["layout"]["xaxis"]["title"]["text"], "Tsplit (Generations)")

        extracted, root = extract_archive(REPO / "example" / "byWQxjtdnp.tar.gz")
        self.addCleanup(shutil.rmtree, extracted)
        for stage in ("best_model", "best_model_5"):
            (root / stage / "posterior_bestModel.txt").unlink()
        app = AppTest.from_function(display, args=(root,)).run()
        self.assertFalse(app.exception)
        self.assertEqual(len(app.dataframe), 1)
        self.assertEqual(sum("No estimates" in item.value for item in app.info), 2)

        (root / "best_model" / "posterior_summary_RandomForest_bestModel.txt").unlink()
        app.run()
        self.assertFalse(app.exception)
        self.assertFalse(app.dataframe)
        self.assertEqual(sum("No estimates" in item.value for item in app.info), 3)
