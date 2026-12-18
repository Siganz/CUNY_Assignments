"""Kumo Tabular without the Mnf Flow column, for the "Without Mnf.Flow" check in the report.

Same rows, split, folds and seed as kumo_tabular.py, and the 16 passes chosen there. The only
difference is that the Mnf Flow column is dropped before the table is built.

Run from a folder that also holds StudentData.xlsx and kumo_rows.csv:
    python kumo_noflow.py

Needs Python with torch, pandas and the sdm package that Kumo Tabular comes in.
It was run on a GPU.

Writes:
    kumo_noflow.csv   one row: cross validation, test and later runs results
"""
from pathlib import Path

import numpy as np
import pandas as pd
import torch

import sdm

HERE = Path(__file__).parent
SEED = 624
ESTIMATORS = 16

known = pd.read_excel(HERE / "StudentData.xlsx").dropna(subset=["PH"]).reset_index(drop=True)
rows = pd.read_csv(HERE / "kumo_rows.csv")
assert len(rows) == len(known), "kumo_rows.csv does not match StudentData.xlsx; run kumo_rows.R again"
y = known["PH"].to_numpy()
df = known.drop(columns=["Mnf Flow"])

device = "cuda" if torch.cuda.is_available() else "cpu"
table = sdm.TableTensor.from_pandas(df=df, stypes=sdm.infer_stypes(df), device=device)
kumo = sdm.models.KumoTabular(task="regression", size="large", device=device)


def predict(context_rows, query_rows):
    """Predict PH for query_rows, with context_rows and their PH as the examples."""
    context = torch.as_tensor(context_rows, device=device)
    query = torch.as_tensor(query_rows, device=device)
    with torch.no_grad():
        out = kumo(x_context=table[context].drop_columns("PH"), y_context=table[context, "PH"],
                   x_query=table[query].drop_columns("PH"), num_estimators=ESTIMATORS,
                   generator=torch.Generator(device=device).manual_seed(SEED))
    return out.to_pandas().to_numpy(dtype=float).mean(axis=1)


def rmse(pred, actual):
    return float(np.sqrt(np.mean((pred - actual) ** 2)))


def r2(pred, actual):
    # caret's Rsquared: the squared correlation of predicted and actual
    return float(np.corrcoef(pred, actual)[0, 1] ** 2)


train_idx = np.flatnonzero(rows["set"] == "train")
test_idx = np.flatnonzero(rows["set"] == "test")

folds = []
for fold in range(1, 11):
    held_out = np.flatnonzero(rows["fold"] == fold)
    pred = predict(np.setdiff1d(train_idx, held_out), held_out)
    folds.append((rmse(pred, y[held_out]), r2(pred, y[held_out])))

test_pred = predict(train_idx, test_idx)

# The later runs check: the first 80% of the file as examples, the last 20% predicted
cut = int(len(known) * 0.8)
order = np.arange(len(known))
late_pred = predict(order[:cut], order[cut:])

result = pd.DataFrame([{
    "CV_RMSE": np.mean([f[0] for f in folds]), "CV_R2": np.mean([f[1] for f in folds]),
    "Test_RMSE": rmse(test_pred, y[test_idx]), "Test_R2": r2(test_pred, y[test_idx]),
    "Test_MAE": float(np.mean(np.abs(test_pred - y[test_idx]))),
    "Later_RMSE": rmse(late_pred, y[cut:]),
}])
result.to_csv(HERE / "kumo_noflow.csv", index=False)
print(result.round(4).to_string(index=False))
