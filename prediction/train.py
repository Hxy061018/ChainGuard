"""Validation-selected city models, followed by one held-out temporal evaluation."""
from __future__ import annotations

import argparse
import itertools
import json
import time
from pathlib import Path

import joblib
import lightgbm as lgb
import numpy as np
import pandas as pd
import xgboost as xgb
from catboost import CatBoostClassifier
from sklearn.compose import ColumnTransformer
from sklearn.ensemble import ExtraTreesClassifier
from sklearn.impute import SimpleImputer
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import (average_precision_score, brier_score_loss, f1_score,
                             log_loss, precision_recall_curve, roc_auc_score)
from sklearn.pipeline import make_pipeline
from sklearn.preprocessing import OneHotEncoder, OrdinalEncoder, StandardScaler

from features import CAT, ROOT, feature_columns

SEED = 20261114
THREADS = 4


def metrics(y, prediction):
    y = np.asarray(y, dtype=int)
    p = np.clip(np.asarray(prediction), 1e-7, 1 - 1e-7)
    result = {"n": len(y), "positive": int(y.sum()), "prevalence": float(y.mean()),
              "ROC_AUC": roc_auc_score(y, p), "average_precision": average_precision_score(y, p),
              "Brier": brier_score_loss(y, p), "log_loss": log_loss(y, p)}
    result["PR_lift"] = result["average_precision"] / y.mean()
    order = np.argsort(-p, kind="stable")
    for fraction in [.05, .1, .2]:
        k = max(1, int(np.ceil(len(y) * fraction)))
        found = int(y[order[:k]].sum())
        label = str(int(fraction * 100))
        result["precision_top_" + label] = found / k
        result["recall_top_" + label] = found / y.sum()
        result["lift_top_" + label] = (found / k) / y.mean()
    return result


def native_frame(frame, levels=None):
    output = frame.copy()
    if levels is None:
        levels = {c: sorted(output[c].unique().tolist()) for c in CAT}
    for column in CAT:
        output[column] = pd.Categorical(output[column], categories=levels[column])
    return output, levels


def model_prediction(bundle, frame):
    x = frame[bundle["columns"]].copy()
    if bundle["kind"] in ["lightgbm", "xgboost"]:
        x, _ = native_frame(x, bundle["levels"])
    return bundle["model"].predict_proba(x)[:, 1]


def fit_candidate(name, train_x, train_y, val_x, val_y, sample_weight):
    levels = None
    if name.startswith("lightgbm") or name.startswith("xgboost"):
        x, levels = native_frame(train_x)
        v, _ = native_frame(val_x, levels)
    else:
        x, v = train_x, val_x
    if name.startswith("catboost"):
        depth = 5 if "shallow" in name else 7
        model = CatBoostClassifier(iterations=1200, depth=depth, learning_rate=.045,
                                   loss_function="Logloss", eval_metric="AUC",
                                   l2_leaf_reg=8, random_seed=SEED,
                                   thread_count=THREADS, has_time=True,
                                   cat_features=CAT, allow_writing_files=False,
                                   verbose=False)
        model.fit(x, train_y, sample_weight=sample_weight, eval_set=(v, val_y),
                  early_stopping_rounds=90, verbose=False)
        kind = "catboost"
    elif name.startswith("lightgbm"):
        leaves = 15 if "shallow" in name else 31
        model = lgb.LGBMClassifier(n_estimators=1800, learning_rate=.035, num_leaves=leaves,
                                   min_child_samples=100, reg_lambda=10, reg_alpha=.5,
                                   colsample_bytree=.9, subsample=.85, subsample_freq=1,
                                   random_state=SEED, n_jobs=THREADS, verbosity=-1)
        model.fit(x, train_y, sample_weight=sample_weight, eval_set=[(v, val_y)],
                  eval_metric="average_precision", callbacks=[lgb.early_stopping(90, verbose=False)])
        kind = "lightgbm"
    elif name.startswith("xgboost"):
        model = xgb.XGBClassifier(n_estimators=1200, max_depth=5, learning_rate=.04,
                                  min_child_weight=15, reg_lambda=15, reg_alpha=.5,
                                  subsample=.85, colsample_bytree=.9,
                                  enable_categorical=True, tree_method="hist",
                                  eval_metric="aucpr", early_stopping_rounds=80,
                                  random_state=SEED, n_jobs=THREADS)
        model.fit(x, train_y, sample_weight=sample_weight, eval_set=[(v, val_y)], verbose=False)
        kind = "xgboost"
    else:
        numeric = [c for c in x if c not in CAT]
        if name == "logistic":
            prep = ColumnTransformer([
                ("numeric", make_pipeline(SimpleImputer(strategy="median", add_indicator=True,
                                                        keep_empty_features=True), StandardScaler()), numeric),
                ("category", OneHotEncoder(handle_unknown="infrequent_if_exist", min_frequency=20), CAT),
            ])
            model = make_pipeline(prep, LogisticRegression(C=.3, max_iter=1500,
                                                            solver="liblinear", random_state=SEED))
            model.fit(x, train_y, logisticregression__sample_weight=sample_weight)
        else:
            prep = ColumnTransformer([
                ("numeric", SimpleImputer(strategy="median", add_indicator=True,
                                           keep_empty_features=True), numeric),
                ("category", OrdinalEncoder(handle_unknown="use_encoded_value", unknown_value=-1), CAT),
            ])
            model = make_pipeline(prep, ExtraTreesClassifier(n_estimators=350, min_samples_leaf=35,
                                                             max_features=.85, n_jobs=THREADS,
                                                             random_state=SEED))
            model.fit(x, train_y, extratreesclassifier__sample_weight=sample_weight)
        kind = "sklearn"
    return {"name": name, "kind": kind, "model": model, "levels": levels,
            "columns": list(train_x.columns)}


def ensemble_weights(predictions, target):
    ranked = sorted(predictions, key=lambda name: average_precision_score(target, predictions[name]), reverse=True)
    names = ranked[:3]
    best_score = -np.inf
    selected = None
    for counts in itertools.product(range(5), repeat=len(names)):
        if sum(counts) != 4:
            continue
        weights = np.array(counts) / 4
        p = sum(weight * predictions[name] for name, weight in zip(names, weights))
        ap = average_precision_score(target, p)
        if ap > best_score:
            best_score = ap
            selected = {name: float(weight) for name, weight in zip(names, weights) if weight > 0}
    return selected


def calibrate_fit(y, raw):
    clipped = np.clip(raw, 1e-6, 1 - 1e-6)
    logits = np.log(clipped / (1 - clipped)).reshape(-1, 1)
    calibrator = LogisticRegression(C=10, max_iter=500).fit(logits, y)
    return calibrator if calibrator.coef_[0, 0] > 0 else None


def calibrate_apply(calibrator, raw):
    if calibrator is None:
        return np.asarray(raw)
    p = np.clip(raw, 1e-6, 1 - 1e-6)
    return calibrator.predict_proba(np.log(p / (1 - p)).reshape(-1, 1))[:, 1]


def train_city(city, force=False):
    folder = ROOT / "models" / city
    folder.mkdir(parents=True, exist_ok=True)
    data = pd.read_parquet(ROOT / "features" / f"{city}_lag7.parquet").sort_values(["date", "store_uid"])
    data = data.reset_index(drop=True)
    columns = feature_columns(data)
    parts = {split: data.loc[data.split.eq(split)].copy() for split in ["train", "validation", "test"]}
    train, validation, test = (parts[s] for s in ["train", "validation", "test"])
    assert train.date.max() < validation.date.min() <= validation.date.max() < test.date.min()
    for p in parts.values():
        assert (p.history_date.isna() | p.history_date.le(p.history_cutoff)).all()
    names = ["logistic", "extra_trees", "lightgbm_shallow", "lightgbm_regular",
             "xgboost_regular", "catboost_shallow", "catboost_regular", "lightgbm_recent", "catboost_recent"]
    predictions = {}
    results = []
    bundles = {}
    for name in names:
        path = folder / f"{name}.joblib"
        start = time.time()
        if path.exists() and not force:
            bundle = joblib.load(path)
        else:
            age = (train.date.max() - train.date).dt.days.to_numpy()
            weight = np.exp(-np.log(2) * age / 365) if "recent" in name else np.ones(len(train))
            bundle = fit_candidate(name, train[columns], train.y, validation[columns], validation.y, weight)
            joblib.dump(bundle, path, compress=3)
        val_prediction = model_prediction(bundle, validation)
        predictions[name] = val_prediction
        bundles[name] = bundle
        row = {"city": city, "model": name, "split": "validation", **metrics(validation.y, val_prediction),
               "elapsed_seconds": time.time() - start}
        results.append(row)
        pd.DataFrame(results).to_csv(folder / "validation_leaderboard.csv", index=False)
        print(city, name, "val AP", round(row["average_precision"], 4),
              "AUC", round(row["ROC_AUC"], 4), "lift10", round(row["lift_top_10"], 2),
              "seconds", round(row["elapsed_seconds"]), flush=True)
    weights = ensemble_weights(predictions, validation.y)
    val_raw = sum(weight * predictions[name] for name, weight in weights.items())
    calibrator = calibrate_fit(validation.y, val_raw)
    val_risk = calibrate_apply(calibrator, val_raw)
    precision, recall, thresholds = precision_recall_curve(validation.y, val_risk)
    f1 = 2 * precision[:-1] * recall[:-1] / np.maximum(precision[:-1] + recall[:-1], 1e-10)
    threshold = float(thresholds[np.argmax(f1)])
    selected = {"weights": weights, "columns": columns, "calibrator": calibrator,
                "threshold": threshold, "city": city, "lag_days": 7,
                "selection_metric": "validation_average_precision"}
    joblib.dump(selected, folder / "selection.joblib", compress=3)
    freeze = {k: v for k, v in selected.items() if k != "calibrator"}
    freeze.update(validation_metrics=metrics(validation.y, val_risk),
                  calibration="validation Platt scaling" if calibrator is not None else "identity",
                  test_labels_used_in_selection=False)
    # Selection is persisted before reading any test outcome for evaluation.
    (folder / "frozen_selection.json").write_text(json.dumps(freeze, indent=2), encoding="utf-8")
    print(city, "FROZEN", weights, flush=True)
    test_predictions = {}
    for name, bundle in bundles.items():
        p = model_prediction(bundle, test)
        test_predictions[name] = p
        results.append({"city": city, "model": name, "split": "test", **metrics(test.y, p)})
    test_raw = sum(weight * test_predictions[name] for name, weight in weights.items())
    test_risk = calibrate_apply(calibrator, test_raw)
    results.append({"city": city, "model": "selected_calibrated", "split": "validation", **metrics(validation.y, val_risk)})
    results.append({"city": city, "model": "selected_calibrated", "split": "test", **metrics(test.y, test_risk),
                    "F1_validation_threshold": f1_score(test.y, test_risk >= threshold)})
    for split, frame in [("validation", validation), ("test", test)]:
        for baseline in ["constant_training_prevalence", "last_severity", "history_rate"]:
            if baseline == "constant_training_prevalence":
                p = np.full(len(frame), train.y.mean())
            elif baseline == "last_severity":
                p = frame.last_severity.fillna(train.y.mean()).to_numpy()
            else:
                p = frame.history_positive_rate.fillna(train.y.mean()).to_numpy()
            results.append({"city": city, "model": baseline, "split": split, **metrics(frame.y, p)})
    output = test[["store_uid", "store_name", "city", "date", "y", "has_history", "district"]].copy()
    output["raw_score"] = test_raw
    output["predicted_risk"] = test_risk
    for name in weights:
        output[name] = test_predictions[name]
    output.to_csv(folder / "test_predictions.csv", index=False, encoding="utf-8-sig")
    validation_output = validation[["store_uid", "date", "y", "has_history"]].copy()
    validation_output["predicted_risk"] = val_risk
    validation_output.to_csv(folder / "validation_predictions.csv", index=False)
    pd.DataFrame(results).to_csv(folder / "all_metrics.csv", index=False)
    print(city, "TEST", json.dumps(metrics(test.y, test_risk)), flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--city", choices=["shenzhen", "new_york", "both"], default="both")
    parser.add_argument("--force", action="store_true")
    args = parser.parse_args()
    for city in (["shenzhen", "new_york"] if args.city == "both" else [args.city]):
        train_city(city, args.force)
