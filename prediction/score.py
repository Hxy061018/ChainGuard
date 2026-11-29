"""Export validated model risk scores for known source identities."""
from __future__ import annotations

import argparse
import json

import joblib
import numpy as np
import pandas as pd

from features import ROOT, construct_features, load_city
from train import calibrate_apply, model_prediction


def score_city(slug, as_of=None, active_days=730):
    city = "Shenzhen" if slug == "shenzhen" else "New York"
    observations = load_city(city)
    if as_of is None:
        as_of = observations.date.max() + pd.Timedelta(days=1)
    else:
        as_of = pd.Timestamp(as_of)
    folder = ROOT / "models" / slug
    selection = joblib.load(folder / "selection.joblib")
    cutoff = as_of - pd.Timedelta(days=selection["lag_days"])
    known = observations.loc[observations.date.le(cutoff)].copy()
    candidates = known.sort_values("date").drop_duplicates("store_uid", keep="last")
    candidates = candidates.loc[candidates.date.ge(as_of - pd.Timedelta(days=active_days))].copy()
    if candidates.empty:
        raise ValueError("No known candidates in the requested date window.")
    last_known = candidates.set_index("store_uid").date
    candidates["date"] = as_of
    candidates["y"] = -1  # Prediction placeholders never enter model features.
    features = construct_features(known, candidates, selection["lag_days"])
    raw = np.zeros(len(features))
    for name, weight in selection["weights"].items():
        bundle = joblib.load(folder / f"{name}.joblib")
        raw += weight * model_prediction(bundle, features)
    risk = calibrate_apply(selection["calibrator"], raw)
    result = features[["store_uid", "store_name", "city", "district", "has_history"]].copy()
    result["market"] = "Shenzhen daily" if slug == "shenzhen" else "New York"
    result["as_of"] = as_of.date().isoformat()
    result["predicted_risk"] = risk
    result["risk_points"] = 100 * risk
    result["last_known_inspection"] = result.store_uid.map(last_known).dt.strftime("%Y-%m-%d")
    result["features_through"] = cutoff.date().isoformat()
    result["fitted_training_end"] = "2024-12-31" if slug == "shenzhen" else "2024-06-30"
    result["calibration_end"] = "2025-12-31" if slug == "shenzhen" else "2024-12-31"
    result["model_id"] = "ChainGuard-" + slug + "-temporal-v1"
    result["prediction_task"] = "inspection_day_result_conditional_on_inspection"
    result["target_definition"] = "key_items>0; catering-name candidates" if slug == "shenzhen" else "cycle initial inspection score>13"
    result["availability_assumption"] = "inspection dates plus 7-day proxy delay; first-publication times unverified"
    result["source_last_inspection"] = observations.date.max().date().isoformat()
    result["source_staleness_days"] = (as_of - observations.date.max()).days
    result["validation_reference"] = "models/" + slug + "/frozen_selection.json"
    result = result.sort_values(["predicted_risk", "store_uid"], ascending=[False, True])
    result.insert(0, "risk_rank", np.arange(1, len(result) + 1))
    assert result.store_uid.is_unique
    assert np.isfinite(result.predicted_risk).all() and result.predicted_risk.between(0, 1).all()
    output = ROOT / "predictions"
    output.mkdir(exist_ok=True)
    filename = output / f"{slug}_risk_scores_{as_of.date().isoformat()}.csv"
    result.to_csv(filename, index=False, encoding="utf-8-sig")
    manifest = {"city": city, "as_of": as_of.date().isoformat(), "rows": len(result),
                "active_days": active_days, "source_last_date": observations.date.max().date().isoformat(),
                "min_risk": float(risk.min()), "max_risk": float(risk.max()),
                "mean_risk": float(risk.mean()), "selection": selection["weights"]}
    filename.with_suffix(".json").write_text(json.dumps(manifest, indent=2), encoding="utf-8")
    print(json.dumps(manifest), flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--city", choices=["shenzhen", "new_york", "both"], default="both")
    parser.add_argument("--as-of", default=None)
    parser.add_argument("--active-days", type=int, default=730)
    args = parser.parse_args()
    for city in (["shenzhen", "new_york"] if args.city == "both" else [args.city]):
        score_city(city, args.as_of, args.active_days)
