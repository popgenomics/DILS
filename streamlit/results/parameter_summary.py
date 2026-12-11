"""Summarize archived parameter estimates on the histogram scale."""

from __future__ import annotations

from math import ceil

import numpy as np
import pandas as pd

from results.parsers import ParsedResults
from results.schema import parameter_unit, scale_parameter


def random_forest_summary(data: ParsedResults, order: list[str]) -> pd.DataFrame:
    """Read the saved quantiles and expectation, including one-population reports."""
    archived = data.posterior_rf.rename(columns={
        "HPD2.5%": "quantile_025", "median": "mean",
        "HPD%97.5": "quantile_975", "HPD97.5%": "quantile_975",
    })
    if archived.empty and data.is_one_pop and not data.parameter_reports.empty:
        reports = data.parameter_reports
        initial = reports[reports["stage"] == "posterior"]
        # A report has a neural-network row followed by a random-forest row.
        archived = initial[initial["method"] == "random_forest"].rename(columns={"median_or_mean": "mean"})

    columns = ["param", "quantile_025", "mean", "quantile_975"]
    if not set(columns).issubset(archived.columns):
        return pd.DataFrame()

    estimates = archived[columns].dropna(subset=["param"]).set_index("param")
    estimates = estimates[~estimates.index.duplicated(keep=False)]
    rows = []
    for name in dict.fromkeys([*order, *estimates.index]):
        if name not in estimates.index:
            continue
        values = scale_parameter(name, pd.to_numeric(estimates.loc[name], errors="coerce"), data.nref)
        if np.isfinite(values).all():
            rows.append((name, parameter_unit(name, data.nref), *values))
    return pd.DataFrame(rows, columns=["Parameter", "Unit", "95% lower", "Mean", "95% upper"])


def neural_network_summary(
    samples: pd.DataFrame, order: list[str], nref: float | None
) -> pd.DataFrame:
    """Use the shortest interval containing at least 95% of the finite draws."""
    rows = []
    for name in order:
        if name not in samples:
            continue
        values = scale_parameter(name, pd.to_numeric(samples[name], errors="coerce"), nref)
        ordered = np.sort(values[np.isfinite(values)].to_numpy())
        if ordered.size == 0:
            continue
        offset = ceil(0.95 * len(ordered)) - 1
        widths = ordered[offset:] - ordered[: len(ordered) - offset]
        start = int(widths.argmin())
        rows.append((
            name, parameter_unit(name, nref),
            ordered[start], np.median(ordered), ordered[start + offset],
        ))
    return pd.DataFrame(rows, columns=["Parameter", "Unit", "95% lower", "Median", "95% upper"])
