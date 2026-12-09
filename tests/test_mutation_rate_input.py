from pathlib import Path
import sys
import unittest

from streamlit.testing.v1 import AppTest
import yaml

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "streamlit"))


class MutationRateInputTests(unittest.TestCase):
    def test_rate_displays_and_round_trips_as_a_yaml_number(self):
        app = AppTest.from_string(
            "import streamlit as st\n"
            "from config_yaml import load_canonical_defaults, serialize_yaml\n"
            "from views.inputs import mutation_rate_input\n"
            "values = load_canonical_defaults()[2]\n"
            "rate = mutation_rate_input(values['mu'])\n"
            "if rate is not None:\n"
            "    values['mu'] = rate\n"
            "    st.code(serialize_yaml(values, 2))\n"
        ).run()
        self.assertFalse(app.exception)
        self.assertEqual(app.text_input[0].value, "2.763e-8")
        self.assertEqual(yaml.safe_load(app.code[0].value)["mu"], 2.763e-8)

        app.text_input[0].set_value("0.00000002763").run()
        self.assertEqual(yaml.safe_load(app.code[0].value)["mu"], 2.763e-8)

        app.text_input[0].set_value("nan").run()
        self.assertTrue(app.error)
        self.assertFalse(app.code)
