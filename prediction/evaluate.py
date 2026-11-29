"""Post-freeze audits and report figures. Never changes model selection."""
from __future__ import annotations

import hashlib
import importlib.metadata
import json

import joblib
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from sklearn.compose import ColumnTransformer
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import average_precision_score, roc_auc_score, roc_curve, precision_recall_curve
from sklearn.pipeline import make_pipeline
from sklearn.preprocessing import OneHotEncoder

from features import ROOT, SOURCE, META, CAT, construct_features, feature_columns, load_city
from train import SEED, metrics, model_prediction, calibrate_apply

OUT = ROOT / "evaluation"
OUT.mkdir(exist_ok=True)


def predict(slug, frame):
    folder = ROOT / "models" / slug
    selection = joblib.load(folder / "selection.joblib")
    raw = sum(weight * model_prediction(joblib.load(folder / f"{name}.joblib"), frame)
              for name, weight in selection["weights"].items())
    return calibrate_apply(selection["calibrator"], raw)


def safe_metrics(y, p):
    if len(np.unique(y)) < 2:
        return {"n": len(y), "positive": int(np.sum(y)), "prevalence": float(np.mean(y))}
    return metrics(y, p)


def bootstrap(frame, repetitions=400):
    """Resample store identities; repeat all their observed test records together."""
    codes, names = pd.factorize(frame.store_uid)
    y = frame.y.to_numpy()
    p = frame.predicted_risk.to_numpy()
    order = np.argsort(-p, kind="stable")
    rng = np.random.default_rng(SEED)
    rows = []
    for rep in range(repetitions):
        cluster_counts = np.bincount(rng.integers(0, len(names), len(names)), minlength=len(names))
        w = cluster_counts[codes]
        pos = np.sum(w * y)
        n = np.sum(w)
        if pos == 0 or pos == n:
            continue
        row = {"replicate": rep,
               "ROC_AUC": roc_auc_score(y, p, sample_weight=w),
               "average_precision": average_precision_score(y, p, sample_weight=w),
               "Brier": float(np.average((p-y)**2, weights=w))}
        sorted_y = y[order]
        sorted_w = w[order]
        cum_n = np.cumsum(sorted_w)
        cum_pos = np.cumsum(sorted_w * sorted_y)
        for fraction in [.05, .10]:
            k = int(np.ceil(n * fraction))
            j = int(np.searchsorted(cum_n, k, side="left"))
            previous_n = cum_n[j-1] if j else 0
            previous_pos = cum_pos[j-1] if j else 0
            found = previous_pos + (k-previous_n)*sorted_y[j]
            suffix = str(int(100*fraction))
            row["precision_top_"+suffix] = found/k
            row["recall_top_"+suffix] = found/pos
            row["lift_top_"+suffix] = (found/k)/(pos/n)
        rows.append(row)
    draws = pd.DataFrame(rows)
    ci = [{"metric": c, "low_95": draws[c].quantile(.025), "high_95": draws[c].quantile(.975),
           "replicates": len(draws), "cluster_unit": "source_store_uid"}
          for c in draws if c != "replicate"]
    return pd.DataFrame(ci), draws


def evaluate_city(slug):
    city = "Shenzhen" if slug == "shenzhen" else "New York"
    data = pd.read_parquet(ROOT / "features" / f"{slug}_lag7.parquet").sort_values(["date", "store_uid"]).reset_index(drop=True)
    test = data.loc[data.split.eq("test")].copy().reset_index(drop=True)
    train = data.loc[data.split.eq("train")].copy()
    validation = data.loc[data.split.eq("validation")].copy()
    saved = pd.read_csv(ROOT / "models" / slug / "test_predictions.csv")
    assert list(test.store_uid) == list(saved.store_uid)
    assert np.array_equal(test.y, saved.y)
    replay = predict(slug, test)
    np.testing.assert_allclose(replay, saved.predicted_risk, rtol=1e-10, atol=1e-12)
    test["predicted_risk"] = replay
    assert not set(META).intersection(feature_columns(data))
    assert not [c for c in feature_columns(data) if c not in CAT and data[c].dtype.kind not in "biuf"]
    # Benchmarks are diagnostics of the already frozen selection, not new candidates.
    baseline_rows = []
    benchmark_groups = {"district_only": ["district"],
                        "location_and_activity": ["district", "street", "zipcode", "food_category"]}
    for name, columns in benchmark_groups.items():
        model = make_pipeline(OneHotEncoder(handle_unknown="ignore", min_frequency=20),
                              LogisticRegression(C=.3, solver="liblinear", max_iter=1500, random_state=SEED))
        model.fit(train[columns], train.y)
        for split, frame in [("validation", validation), ("test", test)]:
            p = model.predict_proba(frame[columns])[:, 1]
            baseline_rows.append({"city": slug, "model": name, "split": split, **metrics(frame.y, p)})
    baseline_rows.append({"city": slug, "model": "selected_calibrated", "split": "test", **metrics(test.y, replay)})
    pd.DataFrame(baseline_rows).to_csv(OUT / f"{slug}_geographic_benchmarks.csv", index=False)

    subgroup = []
    for group in ["district", "has_history"]:
        for value, part in test.groupby(group):
            subgroup.append({"group": group, "value": value, **safe_metrics(part.y, part.predicted_risk)})
    pd.DataFrame(subgroup).to_csv(OUT / f"{slug}_subgroups.csv", index=False, encoding="utf-8-sig")
    monthly = []
    for month, part in test.groupby(test.date.dt.to_period("M")):
        monthly.append({"month": str(month), **safe_metrics(part.y, part.predicted_risk)})
    pd.DataFrame(monthly).to_csv(OUT / f"{slug}_monthly.csv", index=False)
    district_parts = [part for _, part in test.groupby("district") if part.y.nunique() == 2]
    within_auc = np.average([roc_auc_score(part.y, part.predicted_risk) for part in district_parts],
                            weights=[len(part) for part in district_parts])

    ci, draws = bootstrap(test)
    ci.to_csv(OUT / f"{slug}_cluster_bootstrap_ci.csv", index=False)
    draws.to_csv(OUT / f"{slug}_cluster_bootstrap_draws.csv", index=False)
    sensitivity = []
    for lag in [7, 14, 30]:
        f = pd.read_parquet(ROOT / "features" / f"{slug}_lag{lag}.parquet")
        f = f.loc[f.split.eq("test")].sort_values(["date", "store_uid"]).reset_index(drop=True)
        assert list(f.store_uid) == list(test.store_uid)
        assert np.array_equal(f.date, test.date)
        p = predict(slug, f)
        sensitivity.append({"lag_days": lag, "frozen_model": True, **metrics(f.y, p)})
    pd.DataFrame(sensitivity).to_csv(OUT / f"{slug}_delay_sensitivity.csv", index=False)

    # Past-only check compares the full input archive to physically truncated input.
    observations = load_city(city)
    isolation = []
    for date in (test.date.min(), test.date.iloc[len(test)//2], test.date.max()):
        q = observations.loc[observations.date.eq(date) & observations.initial].head(24).copy()
        a = construct_features(observations, q, 7)
        truncated = observations.loc[observations.date.le(date - pd.Timedelta(days=7))]
        b = construct_features(truncated, q, 7)
        pd.testing.assert_frame_equal(a[feature_columns(a)], b[feature_columns(b)], check_dtype=False)
        changed = q.copy()
        changed["y"] = 1-changed.y
        c = construct_features(observations, changed, 7)
        pd.testing.assert_frame_equal(a[feature_columns(a)], c[feature_columns(c)], check_dtype=False)
        isolation.append({"query_date": str(date.date()), "rows": len(q), "past_only_equal": True, "current_target_independent": True})

    # One permutation of feature blocks on validation data; interpretive, not causal.
    columns = feature_columns(data)
    blocks = {
        "location": [c for c in columns if c in ["district", "street", "zipcode", "latitude", "longitude"] or c.endswith("_location")],
        "activity_name": [c for c in columns if c in ["sector", "food_category"] or c.startswith("name_") or c.endswith("_business")],
        "store_history": [c for c in columns if c.startswith(("last_", "history_", "days_since")) or c == "has_history"],
        "past_group_context": [c for c in columns if c.startswith("context_")],
        "weather": [c for c in columns if "lag7" in c or "lag14" in c or c == "weather_missing"],
        "complaints": [c for c in columns if c.startswith("complaints_")],
        "season": [c for c in columns if c in ["month_sin", "month_cos"]],
    }
    val = validation.copy().reset_index(drop=True)
    original_ap = average_precision_score(val.y, predict(slug, val))
    importance = []
    rng = np.random.default_rng(SEED)
    for name, block_columns in blocks.items():
        if not block_columns:
            continue
        shuffled = val.copy()
        permutation = rng.permutation(len(shuffled))
        shuffled[block_columns] = val.iloc[permutation][block_columns].to_numpy()
        shuffled_ap = average_precision_score(val.y, predict(slug, shuffled))
        importance.append({"block": name, "n_features": len(block_columns), "validation_AP": original_ap,
                           "permuted_AP": shuffled_ap, "AP_drop": original_ap-shuffled_ap, "repeats": 1})
    pd.DataFrame(importance).to_csv(OUT / f"{slug}_validation_block_importance.csv", index=False)
    audit = {"city": city, "model_replay_equal": True, "feature_metadata_excluded": True,
             "future_isolation": isolation, "within_district_weighted_AUC": float(within_auc),
             "test_records": len(test), "test_store_identities": int(test.store_uid.nunique()),
             "test_dates_min": str(test.date.min().date()), "test_dates_max": str(test.date.max().date()),
             "caution": "Source snapshot has unverified historical publication/active-business coverage. Audits do not establish real-time deployability."}
    (OUT / f"{slug}_audit.json").write_text(json.dumps(audit, indent=2), encoding="utf-8")
    print(slug, json.dumps(audit), flush=True)
    return test


def figures(frames):
    output = ROOT / "figures"
    output.mkdir(exist_ok=True)
    style = {"font.family": "DejaVu Sans", "font.size": 10, "axes.spines.top": False,
             "axes.spines.right": False, "axes.titlesize": 11, "figure.facecolor": "white",
             "pdf.fonttype": 42, "svg.fonttype": "none"}
    with plt.rc_context(style):
        fig, axes = plt.subplots(2, 3, figsize=(12, 7.4), layout="constrained")
        curve_data = []
        for row, (slug, frame) in enumerate(frames.items()):
            y, p = frame.y.to_numpy(), frame.predicted_risk.to_numpy()
            city = "Shenzhen | 2026 holdout" if slug == "shenzhen" else "New York | 2025 holdout"
            color = "#17627A" if row == 0 else "#A34F19"
            fpr, tpr, _ = roc_curve(y, p, drop_intermediate=True)
            precision, recall, _ = precision_recall_curve(y, p, drop_intermediate=True)
            axes[row, 0].plot(fpr, tpr, color=color, label=f"AUC = {roc_auc_score(y,p):.3f}")
            axes[row, 0].plot([0, 1], [0, 1], "--", color="#777777", linewidth=1)
            axes[row, 0].set(xlabel="False positive rate", ylabel="True positive rate", title=city+"\nROC")
            axes[row, 1].plot(recall, precision, color=color, label=f"AP = {average_precision_score(y,p):.3f}")
            axes[row, 1].axhline(y.mean(), color="#777777", linestyle="--", linewidth=1, label=f"Prevalence {y.mean():.1%}")
            axes[row, 1].set(xlabel="Recall", ylabel="Precision", title="Precision-recall")
            order = np.argsort(-p, kind="stable")
            fraction = np.arange(1, len(y)+1)/len(y)
            coverage = np.cumsum(y[order])/y.sum()
            axes[row, 2].plot(np.r_[0, fraction], np.r_[0, coverage], color=color, label="Model ranking")
            axes[row, 2].plot([0, 1], [0, 1], "--", color="#777777", linewidth=1, label="Random expectation")
            for frac in [.05, .10]:
                k = int(np.ceil(len(y)*frac))
                axes[row, 2].scatter(k/len(y), coverage[k-1], color=color, marker="o" if frac==.05 else "s", s=25)
                axes[row, 2].annotate(f"Top {int(frac*100)}%: {coverage[k-1]:.1%}",
                                      (k/len(y), coverage[k-1]), xytext=(10, -4 if frac==.05 else 7),
                                      textcoords="offset points", fontsize=9)
            axes[row, 2].set(xlabel="Fraction of inspected records prioritized", ylabel="Fraction of observed positives covered", title="Cumulative gains")
            for a in axes[row]:
                a.set_xlim(0, 1)
                a.set_ylim(0, 1.02)
                a.grid(alpha=.16)
                a.legend(loc="lower right" if a is axes[row, 0] else "best", fontsize=8, frameon=False)
            for curve, x, yy in [("ROC", fpr, tpr), ("PR", recall, precision), ("gains", fraction, coverage)]:
                curve_data.extend({"city": slug, "curve": curve, "x": float(xx), "y": float(yyy)} for xx, yyy in zip(x, yy))
        fig.suptitle("ChainGuard | Frozen temporal evaluation", fontsize=14)
        for ext in ["png", "pdf", "svg"]:
            fig.savefig(output / f"temporal_performance.{ext}", dpi=180, facecolor="white")
        plt.close(fig)
        pd.DataFrame(curve_data).to_csv(output / "temporal_performance_data.csv", index=False)

        fig, axes = plt.subplots(1, 2, figsize=(9, 4), layout="constrained")
        calibration = []
        for ax, (slug, frame) in zip(axes, frames.items()):
            ranked = frame.sort_values("predicted_risk").reset_index(drop=True)
            bins = np.array_split(np.arange(len(ranked)), 10)
            values = []
            for i, indices in enumerate(bins):
                part = ranked.iloc[indices]
                values.append({"city": slug, "risk_decile": i+1, "n": len(part), "positive": int(part.y.sum()),
                               "mean_predicted": part.predicted_risk.mean(), "observed_rate": part.y.mean()})
            calibration.extend(values)
            v = pd.DataFrame(values)
            ax.plot([0, 1], [0, 1], "--", color="#777777", label="Perfect calibration")
            ax.plot(v.mean_predicted, v.observed_rate, "o-", color="#17627A", label="Equal-count deciles")
            ax.set(xlim=(0, 1), ylim=(0, 1), xlabel="Mean predicted probability", ylabel="Observed positive fraction", title="Shenzhen" if slug=="shenzhen" else "New York")
            ax.grid(alpha=.16)
            ax.legend(fontsize=8, frameon=False)
        fig.suptitle("Held-out calibration | Validation-fitted Platt scaling", fontsize=13)
        for ext in ["png", "pdf", "svg"]:
            fig.savefig(output / f"calibration.{ext}", dpi=180, facecolor="white")
        plt.close(fig)
        pd.DataFrame(calibration).to_csv(output / "calibration_data.csv", index=False)
    manifest = {"created": "2026-11-14", "matplotlib": importlib.metadata.version("matplotlib"),
                "panels": {"temporal_performance": [12, 7.4], "calibration": [9, 4]},
                "size_units": "inches", "PNG_dpi": 180, "formats": ["PNG", "PDF", "SVG"],
                "source": "models/{city}/test_predictions.csv", "uncertainty": "Cluster bootstrap intervals supplied separately; curves are point estimates.",
                "description": "Separate held-out cities. ROC, PR and cumulative coverage use original labels and complete 0-1 axes. Calibration uses ten equal-count risk bins, no smoothing."}
    (output / "figure_manifest.json").write_text(json.dumps(manifest, indent=2), encoding="utf-8")


if __name__ == "__main__":
    frames = {slug: evaluate_city(slug) for slug in ["shenzhen", "new_york"]}
    figures(frames)
    print("Evaluation and figures complete.", flush=True)
