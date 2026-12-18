"""Kumo Tabular predictions of PH for the Project 2 report.

Kumo Tabular is pre-trained, so nothing is fitted here. The rows with known PH
are passed in as examples (the context) and the model predicts the other rows.
It is scored on the report's own split and folds, read from kumo_rows.csv
(written by kumo_rows.R).

Run from a folder that also holds StudentData.xlsx, StudentEvaluation.xlsx and kumo_rows.csv:
    python kumo_tabular.py

Needs Python with torch, pandas and the sdm package that Kumo Tabular comes in.
It was run on a GPU.

Writes:
    kumo_cv.csv                 RMSE, R squared and MAE for each fold and setting
    kumo_test_predictions.csv   the 512 test rows
    kumo_block_predictions.csv  the last 20% of the file, predicted from the first 80%
    kumo_eval_predictions.csv   the 267 evaluation rows
"""
from pathlib import Path

import numpy as np
import pandas as pd
import torch

import sdm

HERE = Path(__file__).parent
SEED = 624
ESTIMATORS = [1, 4, 8, 16]

# Same rows as the report: the 4 rows with no PH are dropped. The evaluation rows
# go underneath so both files are read into one table with the same columns.
known = pd.read_excel(HERE / "StudentData.xlsx").dropna(subset=["PH"]).reset_index(drop=True)
evaluation = pd.read_excel(HERE / "StudentEvaluation.xlsx")
evaluation["PH"] = np.nan
df = pd.concat([known, evaluation], ignore_index=True)

rows = pd.read_csv(HERE / "kumo_rows.csv")
assert len(rows) == len(known)

y = known["PH"].to_numpy()
train_idx = np.flatnonzero(rows["set"] == "train")
test_idx = np.flatnonzero(rows["set"] == "test")
known_idx = np.arange(len(known))
eval_idx = np.arange(len(known), len(df))

# Kumo takes the raw columns. Missing values and Brand Code need no preparation.
device = "cuda" if torch.cuda.is_available() else "cpu"
table = sdm.TableTensor.from_pandas(df=df, stypes=sdm.infer_stypes(df), device=device)
kumo = sdm.models.KumoTabular(task="regression", size="large", device=device)


def predict(context_rows, query_rows, estimators):
    context = torch.as_tensor(context_rows, device=device)
    query = torch.as_tensor(query_rows, device=device)
    with torch.no_grad():
        out = kumo(x_context=table[context].drop_columns("PH"),
                   y_context=table[context, "PH"],
                   x_query=table[query].drop_columns("PH"),
                   num_estimators=estimators,
                   generator=torch.Generator(device=device).manual_seed(SEED))
    # The output is 999 quantiles of PH for each row. Their average is the prediction.
    return out.to_pandas().to_numpy(dtype=float).mean(axis=1)


# Cross validation on the training rows, with the same folds caret used.
# RMSE, R squared and MAE are calculated the way caret's postResample does.
cv = []
for estimators in ESTIMATORS:
    for fold in range(1, 11):
        held = np.flatnonzero(rows["fold"] == fold)
        fit = np.setdiff1d(train_idx, held)
        err = predict(fit, held, estimators) - y[held]
        cv.append({"estimators": estimators, "fold": fold,
                   "RMSE": np.sqrt(np.mean(err ** 2)),
                   "Rsquared": np.corrcoef(err + y[held], y[held])[0, 1] ** 2,
                   "MAE": np.mean(np.abs(err))})
cv = pd.DataFrame(cv)
cv.to_csv(HERE / "kumo_cv.csv", index=False)

summary = cv.groupby("estimators")[["RMSE", "Rsquared", "MAE"]].mean()
best = int(summary["RMSE"].idxmin())
print(summary.round(4))
print(f"lowest cross validation RMSE: {best} estimators")

# Test rows, predicted from the training rows only.
test_pred = predict(train_idx, test_idx, best)
pd.DataFrame({"row": test_idx + 1, "PH": y[test_idx], "Kumo": test_pred}).to_csv(
    HERE / "kumo_test_predictions.csv", index=False)
print(f"test RMSE {np.sqrt(np.mean((test_pred - y[test_idx]) ** 2)):.4f}")

# The file is in production order. Predict its last 20% from its first 80%.
cut = int(len(known) * 0.8)
block_pred = predict(known_idx[:cut], known_idx[cut:], best)
pd.DataFrame({"row": known_idx[cut:] + 1, "PH": y[cut:], "Kumo": block_pred}).to_csv(
    HERE / "kumo_block_predictions.csv", index=False)
print(f"later block RMSE {np.sqrt(np.mean((block_pred - y[cut:]) ** 2)):.4f}")

# Evaluation rows, predicted from the training rows like the report's other models.
eval_pred = predict(train_idx, eval_idx, best)
pd.DataFrame({"row": np.arange(1, len(eval_idx) + 1), "Kumo": eval_pred}).to_csv(
    HERE / "kumo_eval_predictions.csv", index=False)
print(f"evaluation predictions: {eval_pred.min():.3f} to {eval_pred.max():.3f}, mean {eval_pred.mean():.3f}")
