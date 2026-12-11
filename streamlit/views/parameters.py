"""Estimated parameters tab."""

from __future__ import annotations

import pandas as pd
import plotly.graph_objects as go
import streamlit as st

from plot_style import apply_readable_style
from results.parameter_summary import neural_network_summary, random_forest_summary
from results.parsers import ParsedResults
from results.schema import parameter_unit, scale_parameter

_RANGE_FULL = "Full prior range"
_RANGE_POSTERIOR = "Posterior-focused range"


def _focused_x_range(
    post_vals: pd.Series,
    opt_vals: pd.Series | None,
    q_low: float = 0.01,
    q_high: float = 0.99,
    margin_frac: float = 0.05,
) -> tuple[float, float] | None:
    """1–99% range from posterior (+ optimized), with margin; None if unsafe."""
    parts = [post_vals.dropna()]
    if opt_vals is not None and not opt_vals.empty:
        parts.append(opt_vals.dropna())
    combined = pd.concat(parts, ignore_index=True)
    if len(combined) < 2:
        return None
    lo = float(combined.quantile(q_low))
    hi = float(combined.quantile(q_high))
    if not pd.notna(lo) or not pd.notna(hi) or lo >= hi:
        return None
    span = hi - lo
    margin = span * margin_frac if span > 0 else abs(hi) * margin_frac + 1e-9
    return lo - margin, hi + margin


def _render_histogram(data: ParsedResults) -> None:
    param_cols = [c for c in data.posterior.columns if c in data.prior.columns]
    if not param_cols:
        st.info("The histogram needs both prior and posterior samples for the same parameter.")
        return

    param = st.selectbox("Parameter", param_cols, key="param_select")
    x_range_mode = st.radio(
        "X-axis range",
        [_RANGE_FULL, _RANGE_POSTERIOR],
        index=0,
        horizontal=True,
        key="param_x_range_mode",
    )

    prior_vals = scale_parameter(param, data.prior[param], data.nref)
    post_vals = scale_parameter(param, data.posterior[param], data.nref)
    opt_vals: pd.Series | None = None
    if (
        not data.posterior_optimized.empty
        and param in data.posterior_optimized.columns
    ):
        opt_vals = scale_parameter(
            param, data.posterior_optimized[param], data.nref
        )

    hist_kw = dict(histnorm="probability density", nbinsx=40)

    fig = go.Figure()
    fig.add_trace(
        go.Histogram(
            x=prior_vals,
            name="Prior",
            opacity=0.45,
            marker_color="#b0b0b0",
            **hist_kw,
        )
    )
    fig.add_trace(
        go.Histogram(
            x=post_vals,
            name="Posterior",
            opacity=0.6,
            marker_color="#2166ac",
            **hist_kw,
        )
    )
    if opt_vals is not None:
        fig.add_trace(
            go.Histogram(
                x=opt_vals,
                name="Optimized posterior",
                opacity=0.6,
                marker_color="#e67e22",
                **hist_kw,
            )
        )

    layout_kw: dict = dict(
        barmode="overlay",
        xaxis_title=f"{param} ({parameter_unit(param, data.nref)})",
        yaxis_title="Density",
        height=450,
        legend=dict(orientation="h", yanchor="bottom", y=1.02),
    )

    if x_range_mode == _RANGE_POSTERIOR:
        xlim = _focused_x_range(
            pd.Series(post_vals),
            pd.Series(opt_vals) if opt_vals is not None else None,
        )
        if xlim is not None:
            layout_kw["xaxis_range"] = list(xlim)
            st.caption(
                "Posterior-focused range: x-axis zoomed to the 1st–99th percentile "
                "of the posterior (and optimized posterior, if present). "
                "The prior is still shown but clipped to this window."
            )
        else:
            st.caption(
                "Could not compute a posterior-focused range; showing full prior range."
            )

    apply_readable_style(fig, **layout_kw)
    st.plotly_chart(fig, width="stretch")


def _render_summary(title: str, table: pd.DataFrame, description: str) -> None:
    with st.container(border=True):
        st.subheader(title)
        if table.empty:
            st.info("No estimates for this method or stage in the archive.")
            return
        st.caption(description)
        number = st.column_config.NumberColumn(format="%.7g")
        st.dataframe(
            table, width="stretch", hide_index=True,
            column_config={column: number for column in table.columns[2:]},
        )


def render(data: ParsedResults) -> None:
    st.subheader("Estimated parameters")
    _render_histogram(data)

    order = list(dict.fromkeys([*data.prior, *data.posterior, *data.posterior_optimized]))
    _render_summary(
        "Random forest — posterior estimates",
        random_forest_summary(data, order),
        "The lower and upper bounds are the archived 2.5% and 97.5% posterior quantiles. "
        "The centre is the posterior mean.",
    )
    interval = "The 95% HPD bounds are the shortest interval containing at least 95% of the posterior samples."
    _render_summary(
        "Neural network — posterior",
        neural_network_summary(data.posterior, order, data.nref),
        interval,
    )
    _render_summary(
        "Neural network — optimized posterior",
        neural_network_summary(data.posterior_optimized, order, data.nref),
        interval,
    )
