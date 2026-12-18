"""Which way does Kumo Tabular say each factor pushes PH?

The report asks Cubist and random forest the same question: set one factor to a
low value and then a high value, leave the other factors as they were, and compare
the average predicted PH. Kumo is not fitted, so here the training rows are the
examples (the context), unchanged, and the 512 test rows are the rows it predicts,
with one factor moved. The low and high values are the 5th and 95th percentiles of
the training rows, the same ones the report uses.

Run from a folder that also holds StudentData.xlsx and kumo_rows.csv:
    python kumo_push.py

Needs Python with torch, pandas and the sdm package that Kumo Tabular comes in.
It was run on a GPU.

Writes:
    kumo_push.csv        change in predicted PH from the low to the high value
    kumo_brand_push.csv  average predicted PH if every test run were each brand
"""
from pathlib import Path

import numpy as np
import pandas as pd
import torch

import sdm

HERE = Path(__file__).parent
SEED = 624
ESTIMATORS = 16  # the setting with the lowest cross validation RMSE in kumo_tabular.py

known = pd.read_excel(HERE / "StudentData.xlsx").dropna(subset=["PH"]).reset_index(drop=True)
rows = pd.read_csv(HERE / "kumo_rows.csv")
assert len(rows) == len(known)
train = known[rows["set"] == "train"].reset_index(drop=True)
test = known[rows["set"] == "test"].reset_index(drop=True)

# Every numeric factor, so the report can pick the ones it needs. The Excel file
# has spaces where the report's names have dots.
FACTORS = [c for c in known.columns if c not in ("PH", "Brand Code")]

device = "cuda" if torch.cuda.is_available() else "cpu"
kumo = sdm.models.KumoTabular(task="regression", size="large", device=device)


def predict(query):
    """Predicted PH for the query rows, with the unchanged training rows as examples."""
    df = pd.concat([train, query.assign(PH=np.nan)], ignore_index=True)
    table = sdm.TableTensor.from_pandas(df=df, stypes=sdm.infer_stypes(df), device=device)
    context = torch.arange(len(train), device=device)
    rest = torch.arange(len(train), len(df), device=device)
    with torch.no_grad():
        out = kumo(x_context=table[context].drop_columns("PH"),
                   y_context=table[context, "PH"],
                   x_query=table[rest].drop_columns("PH"),
                   num_estimators=ESTIMATORS,
                   generator=torch.Generator(device=device).manual_seed(SEED))
    return out.to_pandas().to_numpy(dtype=float).mean(axis=1)


# With nothing moved this is the same prediction as kumo_test_predictions.csv.
as_observed = predict(test)
print(f"test RMSE with nothing moved: {np.sqrt(np.mean((as_observed - test['PH']) ** 2)):.4f}")

push = []
for factor in FACTORS:
    low, high = train[factor].quantile(0.05), train[factor].quantile(0.95)
    at_low = predict(test.assign(**{factor: low})).mean()
    at_high = predict(test.assign(**{factor: high})).mean()
    push.append({"Factor": factor.replace(" ", "."), "Low": low, "High": high,
                 "Kumo": at_high - at_low})
    print(push[-1])
pd.DataFrame(push).to_csv(HERE / "kumo_push.csv", index=False)

brands = []
for brand in ["A", "B", "C", "D", None]:  # None is a run with no brand recorded
    brands.append({"Brand": brand or "Unknown",
                   "Kumo": predict(test.assign(**{"Brand Code": brand})).mean()})
    print(brands[-1])
pd.DataFrame(brands).to_csv(HERE / "kumo_brand_push.csv", index=False)
