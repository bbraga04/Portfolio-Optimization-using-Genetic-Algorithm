"""Dashboard Streamlit para análise de reclamações de mercado."""

from __future__ import annotations

from io import BytesIO

import pandas as pd
import streamlit as st

from reclamacoes import (
    ComplaintColumns,
    PERIOD_LABELS,
    normalize_complaints,
    pareto_figure,
    period_variation_figure,
    quarter_slices,
)

st.set_page_config(page_title="Dashboard de Reclamações", layout="wide")

st.title("Dashboard de Reclamações de Mercado")
st.write(
    "Carregue uma planilha com produto, data da reclamação e motivo reclamado para "
    "visualizar tendências por período, rankings de produtos e gráficos de Pareto."
)

uploaded_file = st.file_uploader(
    "Arquivo de reclamações (.csv, .xlsx ou .xls)",
    type=["csv", "xlsx", "xls"],
)


@st.cache_data(show_spinner=False)
def load_file(file_name: str, file_bytes: bytes) -> pd.DataFrame:
    """Lê CSV ou Excel a partir do arquivo enviado pelo usuário."""

    buffer = BytesIO(file_bytes)
    if file_name.lower().endswith(".csv"):
        return pd.read_csv(buffer)
    return pd.read_excel(buffer)


if uploaded_file is None:
    st.info(
        "A planilha deve conter ao menos três colunas: nome do produto, data da reclamação "
        "e motivo reclamado."
    )
    st.stop()

raw_df = load_file(uploaded_file.name, uploaded_file.getvalue())

if raw_df.empty:
    st.warning("O arquivo carregado está vazio.")
    st.stop()

st.sidebar.header("Mapeamento de colunas")
columns = raw_df.columns.tolist()
default_product = columns[0]
default_date = columns[1] if len(columns) > 1 else columns[0]
default_reason = columns[2] if len(columns) > 2 else columns[-1]

product_col = st.sidebar.selectbox("Coluna com nome do produto", columns, index=columns.index(default_product))
date_col = st.sidebar.selectbox("Coluna com data da reclamação", columns, index=columns.index(default_date))
reason_col = st.sidebar.selectbox("Coluna com motivo reclamado", columns, index=columns.index(default_reason))
pareto_category = st.sidebar.radio(
    "Categoria do Pareto",
    ["motivo", "produto"],
    format_func=lambda value: "Motivo reclamado" if value == "motivo" else "Produto",
)

complaints = normalize_complaints(
    raw_df,
    ComplaintColumns(product=product_col, date=date_col, reason=reason_col),
)

if complaints.empty:
    st.error(
        "Não foi possível encontrar linhas válidas após converter datas e remover campos vazios. "
        "Confira o mapeamento das colunas."
    )
    st.stop()

metric_cols = st.columns(4)
metric_cols[0].metric("Reclamações válidas", f"{len(complaints):,}".replace(",", "."))
metric_cols[1].metric("Produtos", complaints["produto"].nunique())
metric_cols[2].metric("Motivos", complaints["motivo"].nunique())
metric_cols[3].metric(
    "Período da base",
    f"{complaints['data_reclamacao'].min():%d/%m/%Y} a {complaints['data_reclamacao'].max():%d/%m/%Y}",
)

st.subheader("Prévia dos dados padronizados")
st.dataframe(complaints.head(50), use_container_width=True)

st.header("Variação por tipo de reclamação")
for period, label in PERIOD_LABELS.items():
    st.plotly_chart(
        period_variation_figure(
            complaints,
            category="motivo",
            period=period,
            title=f"Variação {label.lower()} das reclamações por motivo",
        ),
        use_container_width=True,
    )

st.header("Produtos mais reclamados")
for top_n in (10, 5):
    with st.expander(f"Top {top_n} produtos", expanded=top_n == 10):
        for period, label in PERIOD_LABELS.items():
            st.plotly_chart(
                period_variation_figure(
                    complaints,
                    category="produto",
                    period=period,
                    top_n=top_n,
                    title=f"Variação {label.lower()} das reclamações — Top {top_n} produtos",
                ),
                use_container_width=True,
            )

st.header("Pareto geral")
st.plotly_chart(
    pareto_figure(
        complaints,
        title="Pareto geral das reclamações",
        category=pareto_category,
    ),
    use_container_width=True,
)

st.header("Pareto por trimestre")
for quarter_label, quarter_df in quarter_slices(complaints):
    st.plotly_chart(
        pareto_figure(
            quarter_df,
            title=f"Pareto das reclamações — {quarter_label}",
            category=pareto_category,
        ),
        use_container_width=True,
    )
