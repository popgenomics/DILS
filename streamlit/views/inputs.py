"""Inputs shared by the DILS analysis forms."""

import math

import streamlit as st


def mutation_rate_input(default: float) -> float | None:
    # Text input keeps the scientific notation and avoids the numeric widget's rounding.
    initial = repr(default).replace("e-0", "e-").replace("e+0", "e+")
    text = st.text_input("mu", value=initial, help="Mutation rate per site per generation, e.g. 2.763e-8.")
    try:
        value = float(text)
        if math.isfinite(value):
            return value
    except ValueError:
        pass
    st.error("Enter a finite mutation rate, for example 2.763e-8.")
    return None
