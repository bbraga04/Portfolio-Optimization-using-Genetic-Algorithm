"""Funções de tratamento e visualização para o dashboard de reclamações de mercado."""

from __future__ import annotations

from dataclasses import dataclass
from typing import Literal

import pandas as pd
import plotly.express as px
import plotly.graph_objects as go
from plotly.graph_objs import Figure

Periodo = Literal["M", "Q", "2Q"]

PERIOD_LABELS: dict[Periodo, str] = {
    "M": "Mensal",
    "Q": "Trimestral",
    "2Q": "Semestral",
}


@dataclass(frozen=True)
class ComplaintColumns:
    """Mapeamento das colunas esperadas no arquivo carregado."""

    product: str
    date: str
    reason: str


REQUIRED_OUTPUT_COLUMNS = ["produto", "data_reclamacao", "motivo"]


def normalize_complaints(df: pd.DataFrame, columns: ComplaintColumns) -> pd.DataFrame:
    """Padroniza a planilha para as colunas usadas nos gráficos."""

    normalized = df[[columns.product, columns.date, columns.reason]].copy()
    normalized.columns = REQUIRED_OUTPUT_COLUMNS
    normalized["produto"] = normalized["produto"].astype("string").str.strip()
    normalized["motivo"] = normalized["motivo"].astype("string").str.strip()
    normalized["data_reclamacao"] = pd.to_datetime(
        normalized["data_reclamacao"], errors="coerce", dayfirst=True
    )
    normalized = normalized.dropna(subset=REQUIRED_OUTPUT_COLUMNS)
    normalized = normalized[
        (normalized["produto"] != "") & (normalized["motivo"] != "")
    ].copy()
    return normalized.sort_values("data_reclamacao").reset_index(drop=True)


def add_period_column(df: pd.DataFrame, period: Periodo) -> pd.DataFrame:
    """Adiciona rótulo de período para agrupar reclamações por mês, trimestre ou semestre."""

    with_period = df.copy()
    dates = with_period["data_reclamacao"]

    if period == "M":
        with_period["periodo"] = dates.dt.to_period("M").dt.to_timestamp()
        with_period["periodo_rotulo"] = with_period["periodo"].dt.strftime("%Y-%m")
    elif period == "Q":
        quarter_period = dates.dt.to_period("Q")
        with_period["periodo"] = quarter_period.dt.to_timestamp()
        with_period["periodo_rotulo"] = quarter_period.astype(str)
    elif period == "2Q":
        semester = ((dates.dt.month - 1) // 6) + 1
        with_period["periodo"] = pd.to_datetime(
            {
                "year": dates.dt.year,
                "month": (semester - 1) * 6 + 1,
                "day": 1,
            }
        )
        with_period["periodo_rotulo"] = dates.dt.year.astype(str) + "-S" + semester.astype(str)
    else:
        raise ValueError(f"Período inválido: {period}")

    return with_period


def aggregate_by_period_and_category(
    df: pd.DataFrame, category: Literal["motivo", "produto"], period: Periodo
) -> pd.DataFrame:
    """Conta reclamações por período e categoria."""

    grouped = (
        add_period_column(df, period)
        .groupby(["periodo", "periodo_rotulo", category], dropna=False)
        .size()
        .reset_index(name="quantidade")
        .sort_values(["periodo", "quantidade"], ascending=[True, False])
    )
    return grouped


def top_categories(df: pd.DataFrame, category: Literal["motivo", "produto"], limit: int) -> list[str]:
    """Retorna as categorias com maior volume total de reclamações."""

    return df[category].value_counts().head(limit).index.astype(str).tolist()


def period_variation_figure(
    df: pd.DataFrame,
    category: Literal["motivo", "produto"],
    period: Periodo,
    title: str,
    top_n: int | None = None,
) -> Figure:
    """Cria gráfico de linha com variação de quantidade de reclamações no período."""

    plot_df = df
    if top_n is not None:
        selected = top_categories(df, category, top_n)
        plot_df = df[df[category].isin(selected)]

    aggregated = aggregate_by_period_and_category(plot_df, category, period)
    fig = px.line(
        aggregated,
        x="periodo_rotulo",
        y="quantidade",
        color=category,
        markers=True,
        title=title,
        labels={
            "periodo_rotulo": "Período",
            "quantidade": "Quantidade de reclamações",
            "motivo": "Motivo da reclamação",
            "produto": "Produto",
        },
    )
    fig.update_layout(hovermode="x unified", legend_title_text="Categoria")
    return fig


def pareto_dataframe(df: pd.DataFrame, category: Literal["motivo", "produto"] = "motivo") -> pd.DataFrame:
    """Monta dados de Pareto por categoria."""

    pareto = df[category].value_counts().rename_axis(category).reset_index(name="quantidade")
    total = pareto["quantidade"].sum()
    pareto["percentual"] = pareto["quantidade"] / total * 100 if total else 0
    pareto["percentual_acumulado"] = pareto["percentual"].cumsum()
    return pareto


def pareto_figure(
    df: pd.DataFrame,
    title: str,
    category: Literal["motivo", "produto"] = "motivo",
) -> Figure:
    """Cria gráfico de Pareto para todos os dados ou um recorte específico."""

    pareto = pareto_dataframe(df, category)
    fig = go.Figure()
    fig.add_bar(
        x=pareto[category],
        y=pareto["quantidade"],
        name="Quantidade",
        marker_color="#2E86AB",
    )
    fig.add_scatter(
        x=pareto[category],
        y=pareto["percentual_acumulado"],
        name="% acumulado",
        mode="lines+markers",
        yaxis="y2",
        marker_color="#F18F01",
    )
    fig.add_hline(y=80, line_dash="dash", line_color="#C73E1D", yref="y2")
    fig.update_layout(
        title=title,
        xaxis_title="Motivo da reclamação" if category == "motivo" else "Produto",
        yaxis_title="Quantidade de reclamações",
        yaxis2={
            "title": "% acumulado",
            "overlaying": "y",
            "side": "right",
            "range": [0, 105],
            "ticksuffix": "%",
        },
        legend={"orientation": "h", "yanchor": "bottom", "y": 1.02, "xanchor": "right", "x": 1},
    )
    return fig


def quarter_slices(df: pd.DataFrame) -> list[tuple[str, pd.DataFrame]]:
    """Separa a base em trimestres disponíveis para gerar um Pareto por trimestre."""

    with_period = add_period_column(df, "Q")
    return [
        (str(label), quarter_df.drop(columns=["periodo", "periodo_rotulo"]))
        for label, quarter_df in with_period.groupby("periodo_rotulo", sort=True)
    ]
