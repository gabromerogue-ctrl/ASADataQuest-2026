"""
DataQuest 2026 | Predict next-year full migration compensation from past data.

Target: for a country with natural decline in year t, predict whether in year
(t+1), natural change is negative, migration net positive and population
change nonnegative. Historical WPP estimates only (through 2023).

Run: python DataQuest_ML_next_year_compensation.py --data /path/to/WPP2024_Demographic_Indicators_Medium_csv.gz
Requires: pandas, numpy, scikit-learn, matplotlib.
"""
from pathlib import Path
import argparse
import json

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from sklearn.pipeline import Pipeline
from sklearn.impute import SimpleImputer
from sklearn.preprocessing import StandardScaler
from sklearn.linear_model import LogisticRegression
from sklearn.ensemble import RandomForestClassifier
from sklearn.metrics import (
    average_precision_score, balanced_accuracy_score, brier_score_loss,
    confusion_matrix, f1_score, precision_score, recall_score, roc_auc_score,
)

COLS = ["ISO3_code", "LocTypeName", "Location", "Time", "NatChange",
        "NetMigrations", "PopChange", "NatChangeRT", "CNMR", "TFR",
        "MedianAgePop", "LEx", "TPopulation1July"]
FEATURES = ["NatChangeRT", "CNMR", "TFR", "MedianAgePop", "LEx",
            "log_population", "year", "natural_trend_3y", "migration_trend_3y",
            "prior_full"]


def main(path: Path, out: Path):
    out.mkdir(exist_ok=True, parents=True)
    df = pd.read_csv(path, compression="infer", usecols=COLS, low_memory=False)
    for c in COLS:
        if c not in ("ISO3_code", "LocTypeName", "Location"):
            df[c] = pd.to_numeric(df[c], errors="coerce")
    df = df.loc[(df.LocTypeName == "Country/Area") & df.ISO3_code.notna()
                & df.Time.between(1988, 2023)].copy()
    df = df.sort_values(["ISO3_code", "Time"]).drop_duplicates(["ISO3_code", "Time"])
    df["year"] = df.Time.astype(int)
    df["log_population"] = np.log1p(df.TPopulation1July.clip(lower=0))
    df["full_now"] = ((df.NatChange < 0) & (df.NetMigrations > 0)
                      & (df.PopChange >= 0)).astype(int)

    by_country = df.groupby("ISO3_code", sort=False)
    # Trailing summaries available at t; no future data in the features.
    df["natural_trend_3y"] = by_country["NatChangeRT"].transform(
        lambda s: s.rolling(3, min_periods=2).mean())
    df["migration_trend_3y"] = by_country["CNMR"].transform(
        lambda s: s.rolling(3, min_periods=2).mean())
    df["prior_full"] = df["full_now"].astype(float)

    # Label from the immediate next calendar year, never from projections.
    df["target_next_full"] = by_country["full_now"].shift(-1)
    df["next_year"] = by_country["year"].shift(-1)
    panel = df[(df.year >= 1990) & (df.year <= 2022)
               & (df.NatChange < 0) & (df.next_year == df.year + 1)
               & df.target_next_full.notna()].copy()
    panel["target_next_full"] = panel.target_next_full.astype(int)
    train = panel[panel.next_year <= 2013].copy()
    val = panel[(panel.next_year >= 2014) & (panel.next_year <= 2018)].copy()
    test = panel[(panel.next_year >= 2019) & (panel.next_year <= 2023)].copy()
    if min(len(train), len(val), len(test)) == 0:
        raise ValueError("No country-years available in at least one time interval")
    if train.target_next_full.nunique() != 2:
        raise ValueError("Training labels have fewer than two classes")

    models = {
        "Logistic regression": Pipeline([
            ("impute", SimpleImputer(strategy="median", add_indicator=True)),
            ("scale", StandardScaler()),
            ("model", LogisticRegression(max_iter=1200, class_weight="balanced",
                                         random_state=42)),
        ]),
        "Random forest": Pipeline([
            ("impute", SimpleImputer(strategy="median", add_indicator=True)),
            ("model", RandomForestClassifier(n_estimators=250, max_depth=6,
                                             min_samples_leaf=4, class_weight="balanced_subsample",
                                             random_state=42, n_jobs=-1)),
        ]),
    }

    def evaluate(name, subset, probs, threshold=0.5):
        y = subset.target_next_full.to_numpy()
        pred = (np.asarray(probs) >= threshold).astype(int)
        return {
            "model": name, "n": len(y), "positives": int(y.sum()),
            "precision": float(precision_score(y, pred, zero_division=0)),
            "recall": float(recall_score(y, pred, zero_division=0)),
            "f1": float(f1_score(y, pred, zero_division=0)),
            "balanced_accuracy": float(balanced_accuracy_score(y, pred)),
            "pr_auc": float(average_precision_score(y, probs)) if y.sum() else None,
            "roc_auc": float(roc_auc_score(y, probs)) if len(np.unique(y)) > 1 else None,
            "brier": float(brier_score_loss(y, probs)),
            "tn_fp_fn_tp": confusion_matrix(y, pred, labels=[0, 1]).ravel().tolist(),
        }

    print("SAMPLE COVERAGE:")
    for name, sub in [("train", train), ("validation", val), ("test", test)]:
        print(name, "rows:", len(sub), "countries:", sub.ISO3_code.nunique(),
              "positive labels:", int(sub.target_next_full.sum()),
              "next-year range:", (int(sub.next_year.min()), int(sub.next_year.max())))
    outputs = []
    # Benchmark: status persists to following year.
    for part, sub in [("validation", val), ("test", test)]:
        r = evaluate("Persistence (benchmark)", sub, sub.prior_full.to_numpy())
        r["split"] = part
        outputs.append(r)
    for name, model in models.items():
        model.fit(train[FEATURES], train.target_next_full)
        # Leave validation untouched by fitting; compare on both periods.
        for part, sub in [("validation", val), ("test", test)]:
            p = model.predict_proba(sub[FEATURES])[:, 1]
            r = evaluate(name, sub, p)
            r["split"] = part
            outputs.append(r)
            if part == "test":
                pred = sub[["ISO3_code", "Location", "year", "next_year",
                            "target_next_full", "prior_full"]].copy()
                pred["predicted_probability"] = p
                pred["predicted_class"] = (p >= 0.5).astype(int)
                pred.to_csv(out / (name.lower().replace(" ", "_") + "_test_predictions.csv"), index=False)
    scores = pd.DataFrame(outputs)
    scores.drop(columns=["tn_fp_fn_tp"]).to_csv(out / "model_metrics.csv", index=False)
    (out / "confusion_matrices.json").write_text(json.dumps([
        {"model": r["model"], "split": r["split"], "tn_fp_fn_tp": r["tn_fp_fn_tp"]}
        for r in outputs], indent=2))
    print("\nMETRICS\n", scores.drop(columns="tn_fp_fn_tp").to_string(index=False))

    fig, ax = plt.subplots(figsize=(9, 4.5))
    test_scores = scores[scores.split == "test"].sort_values("f1")
    ax.barh(test_scores.model, test_scores.f1)
    ax.set_xlim(0, 1)
    ax.set_xlabel("F1 score on held-out historical years (2019–2023)")
    ax.set_title("Predicting next-year full migration compensation")
    fig.tight_layout()
    fig.savefig(out / "ml_test_f1.png", dpi=250)
    fig.savefig(out / "ml_test_f1.pdf")
    plt.close(fig)

    # One-year ahead forecast from last historical observations only.
    last = df[(df.year == 2023) & (df.NatChange < 0)].copy()
    forecast = last[["ISO3_code", "Location", "year", "NatChange", "NetMigrations"]].copy()
    forecast["target_year"] = 2024
    for name, model in models.items():
        forecast[name.lower().replace(" ", "_") + "_probability"] = \
            model.predict_proba(last[FEATURES])[:, 1]
    forecast.to_csv(out / "forecast_2024_ex_ante.csv", index=False)
    print("\nSaved results to", out)
    print("Caution: the 2024 predictions are extrapolations from 2023 historical inputs, not observed outcomes.")

if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--data", type=Path, default=Path("WPP2024_Demographic_Indicators_Medium_csv.gz"))
    parser.add_argument("--output", type=Path, default=Path("dataquest_ml_results"))
    args = parser.parse_args()
    main(args.data, args.output)
