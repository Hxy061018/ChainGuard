"""Point-in-time feature construction for the frozen ChainGuard sources."""
from __future__ import annotations

import argparse
import json
from pathlib import Path

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parent
SOURCE = ROOT.parent / "data" / "01_fact_input"
MISSING = "__missing__"
CAT = ["district", "sector", "food_category", "street", "zipcode", "last_type"]
META = ["store_uid", "store_name", "city", "date", "y", "split", "history_date", "history_cutoff"]


def read_source(name, columns=None):
    return pd.read_csv(SOURCE / name, usecols=columns, low_memory=False)


def load_city(city):
    if city == "Shenzhen":
        columns = ["store_uid", "store_name", "address", "date", "district", "sector",
                   "result_valid", "key_items", "general_items", "nonconforming_total",
                   "record_fingerprint", "same_day_conflict"]
        data = read_source("shenzhen_daily_events.csv.gz", columns)
        data = data.drop_duplicates("record_fingerprint")
        data = data.loc[data.result_valid.eq(True) & ~data.same_day_conflict.eq(True)].copy()
        data = data.drop_duplicates(["store_uid", "date"])
        data = data.loc[data.sector.eq("Catering-name candidate")].copy()
        data["y"] = data.key_items.gt(0).astype("int8")
        data["severity"] = (2 * data.key_items + data.general_items).clip(upper=40) / 40
        data["raw_score"] = data.nonconforming_total
        data["initial"] = True
        data["inspection_type"] = "Daily inspection"
        data["zipcode"] = MISSING
        text = data.store_name.fillna("")
        patterns = {
            "tea_coffee": "茶|饮|咖啡|奶茶", "hotpot": "火锅|麻辣|串串|冒菜",
            "barbecue": "烧烤|烤肉|烤串", "seafood": "海鲜|烤鱼|鱼庄|虾|蟹",
            "bakery_sweets": "烘焙|蛋糕|面包|甜品|冰淇淋", "canteen": "食堂|团餐|配送|中央厨房",
            "noodles": "面馆|米粉|粉面|螺蛳|拉面|汤粉|肠粉|粥",
            "snacks": "小吃|包子|饺|馄饨|炸鸡|汉堡|披萨", "meal": "饭|餐|菜馆|酒楼",
        }
        conditions = []
        for name, pattern in patterns.items():
            flag = text.str.contains(pattern, regex=True)
            data["name_" + name] = flag.astype("int8")
            conditions.append(flag)
        data["food_category"] = np.select(conditions, list(patterns), default="other")
        data["individual_business"] = text.str.contains("个体工商户").astype("int8")
        data["company_business"] = text.str.contains("有限公司|有限责任").astype("int8")
        data["name_length"] = text.str.len().clip(upper=100)
        address = data.address.fillna("").str.replace(r"^广东省|^深圳市", "", regex=True)
        address = address.str.replace(r"^[\u4e00-\u9fff]{2,6}区", "", regex=True)
        data["street"] = address.str.extract(r"([\u4e00-\u9fff]{2,12}(?:街道|镇))", expand=False)
        data["mall_location"] = address.str.contains("商场|购物|广场|商业|中心城").astype("int8")
        data["village_location"] = address.str.contains("村|工业区|工业园").astype("int8")
    else:
        data = read_source("fact_events.csv")
        data = data.loc[data.market.eq("New York") & data.score.notna()].copy()
        data["y"] = data.score.gt(13).astype("int8")
        data["severity"] = data.score.clip(upper=40) / 40
        data["raw_score"] = data.score
        data["key_items"] = np.nan
        data["general_items"] = np.nan
        data["initial"] = data.inspection_type.eq("Cycle Inspection / Initial Inspection")
        data["food_category"] = data.raw_category
        data["street"] = MISSING
        for column in ["coldchain", "pest", "hygiene"]:
            data[column] = data[column].astype("string").str.upper().map({"TRUE": 1.0, "FALSE": 0.0})
        codes = read_source("nyc_event_zip.csv", ["store_uid", "date", "inspection_type", "zipcode"])
        codes["zipcode"] = codes.zipcode.astype("Int64").astype("string").fillna(MISSING)
        data = data.merge(codes, on=["store_uid", "date", "inspection_type"], how="left", validate="one_to_one")
    data["date"] = pd.to_datetime(data.date)
    data["city"] = city
    for column in ["district", "sector", "food_category", "street", "zipcode"]:
        data[column] = data[column].fillna(MISSING).astype(str)
    data = data.sort_values(["date", "store_uid"]).reset_index(drop=True)
    assert not data.duplicated(["store_uid", "date"]).any()
    return data


def asof_values(queries, history, by, left_time, right_time, columns):
    """Return history values aligned to query order, with only past timestamps."""
    left = queries[[by, left_time]].copy()
    left["__row"] = np.arange(len(left))
    right = history[[by, right_time] + columns].copy()
    joined = pd.merge_asof(left.sort_values(left_time), right.sort_values(right_time),
                           left_on=left_time, right_on=right_time, by=by,
                           direction="backward", allow_exact_matches=True)
    return joined.sort_values("__row").reset_index(drop=True)


def add_history(queries, observations, lag):
    queries = queries.copy().reset_index(drop=True)
    observations = observations.sort_values(["store_uid", "date"]).copy()
    grouped = observations.groupby("store_uid", sort=False)
    observations["past_n"] = grouped.cumcount() + 1
    observations["past_positive"] = grouped.y.cumsum()
    observations["last_change"] = grouped.raw_score.diff()
    fields = ["severity", "raw_score", "key_items", "general_items", "y", "inspection_type",
              "past_n", "past_positive", "last_change"]
    fields += [c for c in ["coldchain", "pest", "hygiene", "n_violations"] if c in observations]
    queries["history_cutoff"] = queries.date - pd.Timedelta(days=lag)
    joined = asof_values(queries, observations, "store_uid", "history_cutoff", "date", fields)
    queries["history_date"] = joined.date
    assert (joined.date.isna() | joined.date.le(queries.history_cutoff)).all()
    queries["has_history"] = joined.date.notna().astype("int8")
    queries["days_since_last"] = (queries.date - joined.date).dt.days
    queries["history_n"] = joined.past_n.fillna(0)
    queries["history_positive_rate"] = (joined.past_positive + 1) / (joined.past_n + 2)
    queries["last_type"] = joined.inspection_type.fillna(MISSING)
    for column in fields:
        if column not in ["inspection_type", "past_n", "past_positive"]:
            queries["last_" + column] = joined[column].to_numpy()
    return queries


def add_context(queries, observations, lag):
    """Past observed initial/day outcomes by known geographic/activity groups."""
    queries = queries.copy()
    context = observations.loc[observations.initial].copy()
    context["district_food"] = context.district + "|" + context.food_category
    queries["district_food"] = queries.district + "|" + queries.food_category
    for group in ["district", "food_category", "district_food", "street", "zipcode"]:
        if context[group].nunique() <= 1:
            continue
        daily = context.groupby([group, "date"], observed=True).y.agg(["sum", "count"]).reset_index()
        daily = daily.sort_values([group, "date"])
        daily[["positive_cum", "n_cum"]] = daily.groupby(group, sort=False)[["sum", "count"]].cumsum()
        recent = asof_values(queries, daily, group, "history_cutoff", "date", ["positive_cum", "n_cum"])
        for window in [90, 365]:
            cutoff = queries[[group, "history_cutoff"]].copy()
            cutoff["older"] = cutoff.history_cutoff - pd.Timedelta(days=window)
            older = asof_values(cutoff, daily, group, "older", "date", ["positive_cum", "n_cum"])
            count = recent.n_cum.fillna(0) - older.n_cum.fillna(0)
            positive = recent.positive_cum.fillna(0) - older.positive_cum.fillna(0)
            prior = .1 if queries.city.iloc[0] == "Shenzhen" else .4
            queries[f"context_{group}_{window}_n"] = np.log1p(count.clip(lower=0))
            queries[f"context_{group}_{window}_risk"] = (positive + 30 * prior) / (count + 30)
    return queries.drop(columns="district_food")


def add_weather_complaints(queries):
    queries = queries.copy()
    weather = read_source("weather_daily.csv")
    weather["date"] = pd.to_datetime(weather.date)
    weather = weather.loc[weather.city.eq(queries.city.iloc[0])].copy()
    columns = [c for c in weather if "lag7" in c or "lag14" in c]
    # At a new scoring date, extend derived lag rows only when all past raw
    # weather days exist. Source files and all historical lag values stay intact.
    extra = []
    for date in queries.loc[queries.date.gt(weather.date.max()), "date"].unique():
        date = pd.Timestamp(date)
        row = {"date": date}
        for window in [7, 14]:
            past = weather.loc[weather.date.ge(date-pd.Timedelta(days=window)) & weather.date.lt(date)]
            for variable in ["temperature", "humidity", "rainfall"]:
                values = past[variable]
                complete = len(values) == window and values.notna().all()
                row[f"{variable}_lag{window}"] = (values.sum() if variable == "rainfall" else values.mean()) if complete else np.nan
        extra.append(row)
    if extra:
        weather = pd.concat([weather, pd.DataFrame(extra)], ignore_index=True)
    # Strict date match. Missing recent weather remains explicitly missing.
    queries = queries.merge(weather[["date"] + columns], on="date", how="left", validate="many_to_one")
    queries["weather_missing"] = queries[columns].isna().all(axis=1).astype("int8")
    if queries.city.iloc[0] == "New York":
        complaints = read_source("nyc_311_zip_monthly.csv")
        complaints["zipcode"] = complaints.zipcode.astype("Int64").astype("string").fillna(MISSING)
        complaints["month"] = pd.to_datetime(complaints.month)
        # Last completed month, plus seven days to allow a reporting delay.
        queries["complaint_month"] = (queries.date - pd.Timedelta(days=7)).dt.to_period("M").dt.start_time - pd.offsets.MonthBegin(1)
        totals = complaints.pivot_table(index=["zipcode", "month"], columns="complaint_type",
                                       values="complaints", aggfunc="sum", fill_value=0).reset_index()
        totals = totals.rename(columns={c: "complaints_" + c.lower().replace(" ", "_")
                                        for c in totals if c not in ["zipcode", "month"]})
        queries = queries.merge(totals, left_on=["zipcode", "complaint_month"],
                                right_on=["zipcode", "month"], how="left", validate="many_to_one")
        for column in [c for c in queries if c.startswith("complaints_")]:
            queries[column] = np.log1p(queries[column])
        queries = queries.drop(columns=["month", "complaint_month"])
    return queries


def construct_features(observations, target, lag=7):
    # Target outcomes stay in metadata only. No current result column enters X.
    known = ["store_uid", "store_name", "city", "date", "district", "sector", "food_category",
             "street", "zipcode", "y"]
    known += [c for c in observations if c.startswith("name_") or c.endswith("_business") or c.endswith("_location")]
    known += [c for c in ["latitude", "longitude"] if c in observations]
    queries = target[known].copy()
    queries["month_sin"] = np.sin(2 * np.pi * queries.date.dt.month / 12)
    queries["month_cos"] = np.cos(2 * np.pi * queries.date.dt.month / 12)
    queries = add_history(queries, observations, lag)
    queries = add_context(queries, observations, lag)
    queries = add_weather_complaints(queries)
    for column in CAT:
        queries[column] = queries[column].fillna(MISSING).astype(str)
    return queries


def feature_columns(data):
    return [c for c in data if c not in META]


def build(lag=7, cities=None):
    (ROOT / "features").mkdir(exist_ok=True)
    for city in (cities or ["Shenzhen", "New York"]):
        print("Loading", city, flush=True)
        observations = load_city(city)
        target = observations.loc[observations.initial].copy()
        features = construct_features(observations, target, lag)
        train_end = "2024-12-31" if city == "Shenzhen" else "2024-06-30"
        val_end = "2025-12-31" if city == "Shenzhen" else "2024-12-31"
        features["split"] = np.select([features.date.le(train_end), features.date.le(val_end)],
                                       ["train", "validation"], default="test")
        slug = "shenzhen" if city == "Shenzhen" else "new_york"
        path = ROOT / "features" / f"{slug}_lag{lag}.parquet"
        features.to_parquet(path, index=False)
        manifest = {"rows": len(features), "features": feature_columns(features),
                    "categorical": CAT, "lag_days": lag,
                    "counts": features.groupby("split").y.agg(["count", "sum", "mean"]).to_dict("index")}
        path.with_suffix(".json").write_text(json.dumps(manifest, indent=2), encoding="utf-8")
        print(city, manifest["counts"], "features", len(manifest["features"]), flush=True)


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("--lag", type=int, default=7)
    parser.add_argument("--city", choices=["shenzhen", "new_york", "both"], default="both")
    args = parser.parse_args()
    cities = None if args.city == "both" else ["Shenzhen" if args.city == "shenzhen" else "New York"]
    build(args.lag, cities)
