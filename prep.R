# ============================================================
#  ChainGuard —— 数据准备：把 CSV 汇总成三个 RData
#
#  1. 事实表   data/01_fact_input/       -> data/app_data.RData
#  2. 分数     data/02_scores_input/     -> data/app_scores.RData
#  3. 优化器   data/03_optimizer_input/  -> data/app_optimizer.RData
#
#  用法  在本文件夹下：Rscript prep.R
#        RStudio：打开 prep.R，点 Source（或 source("prep.R")）
#
#  上游目录放在别处时，用环境变量指过去：
#        set CG_PRED_DIR=D:\somewhere\02_scores_input
#        set CG_OPT_DIR=D:\somewhere\03_optimizer_input
#
#  只运行 app 不需要这个脚本：三个 RData 已经随包提供。
#  全流程约 45 秒（R 4.6.1 本机实测）。
# ============================================================

library(tidyverse)

if (!file.exists("app.R")) {
  stop("请在 ChainGuard 包根目录下运行（能看到 app.R 的那个目录）。", call. = FALSE)
}
t0 <- Sys.time()


# ============================================================
#  1. 事实表  ->  data/app_data.RData
# ============================================================

base <- "data/01_fact_input"

need <- c("store_uid", "store_name", "market", "date", "publication_date",
          "batch", "district", "sector", "status", "score", "grade",
          "inspection_type", "is_anomaly", "coldchain", "pest", "hygiene",
          "result_valid", "result_quality", "key_items", "general_items",
          "nonconforming_total", "same_day_conflict")

fact_grade <- read_csv(file.path(base, "fact_events.csv"), show_col_types = FALSE) %>%
  select(any_of(need))

fact_daily <- read_csv(file.path(base, "shenzhen_daily_events.csv.gz"),
                       show_col_types = FALSE, col_select = any_of(need))

fact <- bind_rows(fact_grade, fact_daily) %>%
  mutate(date = as.Date(date),
         publication_date = as.Date(publication_date))

rm(fact_grade, fact_daily)

chains <- read_csv(file.path(base, "nyc_relapse_chains.csv"), show_col_types = FALSE)

zip <- read_csv(file.path(base, "nyc_311_zip_monthly.csv"), show_col_types = FALSE) %>%
  mutate(month = as.Date(month),
         zipcode = as.character(zipcode))   # 邮编按字符处理，避免被当成数字

weather <- read_csv(file.path(base, "weather_daily.csv"), show_col_types = FALSE) %>%
  mutate(date = as.Date(date))

samples <- read_csv(file.path(base, "shenzhen_sampling.csv"), show_col_types = FALSE,
                    col_select = c(operator_name, product, result_text, is_adverse,
                                   publication_date, matched_uid, matched_sector,
                                   matched_district, link_method)) %>%
  mutate(publication_date = as.Date(publication_date))

disposal <- read_csv(file.path(base, "shenzhen_disposal.csv"), show_col_types = FALSE,
                     col_select = c(case_id, operator_name, operator_role, product,
                                    publication_date, source_url, verbatim_section,
                                    link_method)) %>%
  mutate(publication_date = as.Date(publication_date))

grade_links <- read_csv(file.path(base, "shenzhen_grade_links.csv"), show_col_types = FALSE,
                        col_select = c(grade_uid, matched_uid))

audit <- list(
  grade_identities = n_distinct(grade_links$grade_uid),
  grade_linked     = n_distinct(grade_links$matched_uid, na.rm = TRUE),
  sampling_rows    = nrow(samples),
  sampling_adverse = sum(samples$is_adverse, na.rm = TRUE)
)

save(fact, chains, zip, weather, samples, disposal, grade_links, audit,
     file = "data/app_data.RData")

cat("fact rows:", nrow(fact), "\n")
cat("samples:", nrow(samples), " disposal cases:", nrow(disposal), "\n")
cat("chains:", nrow(chains), " zip:", nrow(zip), " weather:", nrow(weather), "\n")
cat("file size (MB):", round(file.info("data/app_data.RData")$size / 1024^2, 1), "\n")

# ============================================================
#  2. 分数  ->  data/app_scores.RData
# ============================================================

pred_root <- Sys.getenv("CG_PRED_DIR", file.path("data", "02_scores_input"))
if (!dir.exists(pred_root)) {
  stop("第 2 段需要分数输入目录，默认 data/02_scores_input/。\n",
       "只运行 app 不需要它：data/app_scores.RData 已经随包提供。",
       call. = FALSE)
}

source(file.path(pred_root, "read_scores.R"), encoding = "UTF-8")

need_scores <- c("store_uid", "predicted_risk", "risk_rank", "district", "has_history",
          "as_of", "last_known_inspection", "model_id")

files <- list(
  Shenzhen   = file.path(pred_root, "risk_scores_shenzhen_2026-10-31.csv"),
  "New York" = file.path(pred_root, "risk_scores_new_york_2026-01-01.csv"))

scores <- bind_rows(lapply(names(files), function(city) {
  read_risk_scores(files[[city]]) %>%
    select(any_of(need_scores)) %>%
    mutate(city = city,
           as_of = as.Date(as_of),
           last_known_inspection = as.Date(last_known_inspection))
}))

stopifnot(!anyDuplicated(scores$store_uid))

curve_file <- file.path(pred_root, "yield_curve.csv")
if (file.exists(curve_file)) {
  curve <- readr::read_csv(curve_file, show_col_types = FALSE, progress = FALSE) %>%
    transmute(city, capacity,
              hits_per_100 = hits_per_100_visits,
              coverage)
} else {
  # 与上面 CSV 同一份冻结结果的备份；区间列下面会算，这里先留 NA
  curve <- tribble(
    ~city,       ~capacity, ~hits_per_100, ~coverage,
    "Shenzhen",       0.01, 90.102, 0.1370,
    "Shenzhen",       0.02, 84.924, 0.2581,
    "Shenzhen",       0.05, 69.814, 0.5304,
    "Shenzhen",       0.10, 49.053, 0.7454,
    "Shenzhen",       0.20, 28.919, 0.8789,
    "Shenzhen",       0.30, 20.421, 0.9309,
    "Shenzhen",       0.50, 12.719, 0.9663,
    "New York",       0.01, 79.688, 0.0201,
    "New York",       0.02, 75.781, 0.0383,
    "New York",       0.05, 72.613, 0.0916,
    "New York",       0.10, 66.406, 0.1674,
    "New York",       0.20, 59.828, 0.3016,
    "New York",       0.30, 56.199, 0.4249,
    "New York",       0.50, 50.055, 0.6307)
}

caps <- sort(unique(curve$capacity))

month_block_ci <- function(slug, capacities, draws = 400) {
  d <- readr::read_csv(file.path(pred_root, paste0("test_predictions_", slug, ".csv")),
                       show_col_types = FALSE, progress = FALSE) %>%
    transmute(month = format(as.Date(date), "%Y-%m"),
              risk  = predicted_risk,
              y     = as.integer(y))
  blocks <- split(seq_len(nrow(d)), d$month)
  nb     <- length(blocks)
  risk   <- d$risk
  outcome <- d$y
  out <- matrix(NA_real_, nrow = draws, ncol = 2 * length(capacities))

  for (i in seq_len(draws)) {
    rows <- unlist(blocks[sample.int(nb, nb, replace = TRUE)], use.names = FALSE)
    r    <- risk[rows]
    yy   <- outcome[rows]
    o    <- order(r, decreasing = TRUE)
    cum  <- cumsum(yy[o])
    k    <- ceiling(capacities * length(rows))
    out[i, ] <- c(cum[k] / k, cum[k] / sum(yy))
  }
  nc <- length(capacities)
  tibble(capacity     = capacities,
         precision_lo = apply(out[, seq_len(nc), drop = FALSE], 2, quantile, .025),
         precision_hi = apply(out[, seq_len(nc), drop = FALSE], 2, quantile, .975),
         coverage_lo  = apply(out[, nc + seq_len(nc), drop = FALSE], 2, quantile, .025),
         coverage_hi  = apply(out[, nc + seq_len(nc), drop = FALSE], 2, quantile, .975))
}

set.seed(20261116)
ci <- bind_rows(
  month_block_ci("shenzhen", caps) %>% mutate(city = "Shenzhen"),
  month_block_ci("new_york", caps) %>% mutate(city = "New York"))

yield_curve <- curve %>% left_join(ci, by = c("city", "capacity"))

frozen_bs <- list(
  Shenzhen   = file.path(pred_root, "precision_ci_shenzhen.csv"),
  "New York" = file.path(pred_root, "precision_ci_new_york.csv"))
for (city in names(frozen_bs)) {
  fb <- readr::read_csv(frozen_bs[[city]], show_col_types = FALSE, progress = FALSE)
  ref <- fb %>%
    filter(metric %in% c("precision_top_5", "precision_top_10")) %>%
    transmute(capacity = ifelse(metric == "precision_top_5", 0.05, 0.10),
              ref_lo = month_ci_lo * 100, ref_hi = month_ci_hi * 100)
  got <- yield_curve %>%
    filter(.data$city == !!city, capacity %in% c(0.05, 0.10)) %>%
    transmute(capacity, got_lo = 100 * precision_lo, got_hi = 100 * precision_hi)
  cat("\n[check]", city, "月份块区间（本脚本复算 vs 复核报告）\n")
  print(left_join(got, ref, by = "capacity") %>%
          mutate(across(c(got_lo, ref_lo, got_hi, ref_hi), \(x) round(x, 1))))
  if (any(abs(got$got_lo - ref$ref_lo) > 3 | abs(got$got_hi - ref$ref_hi) > 3)) {
    warning("复算区间与冻结复核表的差距超过 3 个百分点，请检查 test_predictions 是否换过。")
  }
}

read_frozen <- function(path) readr::read_csv(path, show_col_types = FALSE, progress = FALSE)

eval_metrics <- function(risk, y) {
  n <- length(y); n1 <- sum(y); n0 <- n - n1
  r <- rank(risk)
  auc <- (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  o <- order(-risk); yy <- y[o]; rr <- risk[o]
  cum <- cumsum(yy)
  ap <- sum((cum / seq_len(n))[yy == 1]) / n1
  c(ROC_AUC               = auc,
    average_precision     = ap,
    precision_top_5       = mean(yy[seq_len(ceiling(.05 * n))]),
    recall_top_10         = cum[ceiling(.10 * n)] / n1,
    Brier                 = mean((rr - yy)^2))
}

month_block_metrics <- function(d, draws = 400, seed = 20261116) {
  set.seed(seed)
  blocks <- split(seq_len(nrow(d)), format(as.Date(d$date), "%Y-%m"))
  nb <- length(blocks)
  out <- matrix(NA_real_, nrow = draws, ncol = 5)
  for (i in seq_len(draws)) {
    rows <- unlist(blocks[sample.int(nb, nb, replace = TRUE)], use.names = FALSE)
    out[i, ] <- eval_metrics(d$predicted_risk[rows], d$y[rows])
  }
  point <- eval_metrics(d$predicted_risk, d$y)
  tibble(metric = names(point), point = unname(point),
         lo = apply(out, 2, quantile, .025),
         hi = apply(out, 2, quantile, .975))
}

evidence_city <- function(slug, city) {
  test <- read_frozen(file.path(pred_root, paste0("test_predictions_", slug, ".csv")))
  val  <- read_frozen(file.path(pred_root, paste0("validation_predictions_", slug, ".csv")))

  ablation <- read_frozen(file.path(pred_root, paste0("eval_benchmarks_", slug, ".csv"))) %>%
    filter(split == "test") %>%
    transmute(model, auc = ROC_AUC, ap = average_precision, cov10 = recall_top_10)

  calibration <- read_frozen(file.path(pred_root, "calibration_data.csv")) %>%
    filter(city == slug) %>%
    transmute(decile = risk_decile, n, predicted = mean_predicted, observed = observed_rate)

  monthly <- read_frozen(file.path(pred_root, paste0("eval_monthly_", slug, ".csv"))) %>%
    mutate(month = as.Date(paste0(month, "-01"))) %>%
    transmute(month, n, prevalence, auc = ROC_AUC, ap = average_precision,
              cov10 = recall_top_10)

  delay <- read_frozen(file.path(pred_root, paste0("eval_delay_sensitivity_", slug, ".csv"))) %>%
    filter(lag_days %in% c(14, 30)) %>%
    transmute(lag = lag_days, auc = ROC_AUC, ap = average_precision, cov10 = recall_top_10)

  subgroups <- read_frozen(file.path(pred_root, paste0("eval_subgroups_", slug, ".csv"))) %>%
    filter(group %in% c("district", "has_history")) %>%
    transmute(group, value, n, prevalence,
              auc = ROC_AUC, ap = average_precision, cov10 = precision_top_10)

  blocks <- read_frozen(file.path(pred_root, paste0("eval_block_importance_", slug, ".csv"))) %>%
    transmute(block, n_features, ap_drop_pp = 100 * AP_drop)

  capture <- local({
    o <- order(-test$predicted_risk)
    yy <- test$y[o]
    n <- length(yy); n1 <- sum(yy)
    grid <- seq(0, 1, by = 0.01)
    k <- ceiling(grid * n)
    tibble(share = grid,
           captured = c(0, cumsum(yy)[k[-1]] / n1))
  })

  stopifnot(nrow(calibration) == 10, nrow(ablation) == 3, nrow(delay) == 2)
  list(city = city,
       test = month_block_metrics(test),
       validation = month_block_metrics(val),
       n_test = nrow(test), n_val = nrow(val),
       prevalence = mean(test$y),
       window = range(monthly$month),
       ablation = ablation, calibration = calibration, monthly = monthly,
       delay = delay, subgroups = subgroups, blocks = blocks, capture = capture)
}

evidence <- list(
  Shenzhen   = evidence_city("shenzhen", "Shenzhen"),
  "New York" = evidence_city("new_york", "New York"))

save(scores, yield_curve, evidence, file = "data/app_scores.RData")

cat("\nscores:", nrow(scores), "identities\n")
print(count(scores, city, as_of))
cat("yield_curve:", nrow(yield_curve), "points, interval columns:",
    paste(setdiff(names(yield_curve), c("city", "capacity", "hits_per_100", "coverage")), collapse = ", "), "\n")
cat("evidence:", paste(names(evidence), collapse = ", "), "\n")
cat("test metrics (Shenzhen):\n")
print(evidence$Shenzhen$test)

# ============================================================
#  3. 优化器  ->  data/app_optimizer.RData
# ============================================================

opt_root <- Sys.getenv("CG_OPT_DIR", file.path("data", "03_optimizer_input"))
if (!dir.exists(opt_root)) {
  stop("第 3 段需要优化输入目录，默认 data/03_optimizer_input/。\n",
       "只运行 app 不需要它：data/app_optimizer.RData 已经随包提供。",
       call. = FALSE)
}

read_opt <- function(path) {
  readr::read_csv(file.path(opt_root, path), show_col_types = FALSE, progress = FALSE)
}

config_raw <- jsonlite::fromJSON(file.path(opt_root, "config.json"))

targets <- c(
  shenzhen = "Key-item violation on a daily inspection",
  new_york = "Cycle initial inspection score > 13")

config <- list(
  model_id               = config_raw$model_id,
  status                 = config_raw$status,
  frozen_on              = config_raw$frozen_on,
  default_total_hours    = config_raw$default_total_hours,
  hours_per_task         = config_raw$hours_per_task,
  default_max_tasks      = config_raw$default_max_tasks,
  geographic_minimum     = config_raw$geographic_minimum_enabled,
  score_dates            = unlist(config_raw$score_dates),
  features_through       = unlist(config_raw$features_through),
  targets                = targets)

excluded <- read_opt("excluded_records.csv") %>%
  transmute(city, store_uid, reason)

snapshot <- read_opt("candidates_snapshot.csv") %>%
  transmute(event_id, store_uid, city,
            as_of = as.Date(as_of), features_through = as.Date(features_through),
            predicted_risk, task_hours, district, store_name,
            last_known_inspection = as.Date(last_known_inspection))

history <- read_opt("candidates_history.csv") %>%
  transmute(event_id, store_uid, city, split,
            as_of = as.Date(as_of), features_through = as.Date(features_through),
            predicted_risk, task_hours, district, store_name,
            last_known_inspection = as.Date(last_known_inspection))

labels <- read_opt("labels_history.csv") %>%
  transmute(event_id, observed_target_y)

stopifnot(!anyDuplicated(history$event_id), !anyDuplicated(labels$event_id),
          all(history$event_id %in% labels$event_id))

tables <- list(
  snapshot_kpis        = read_opt("table_snapshot_kpis.csv"),
  snapshot_frontier    = read_opt("table_snapshot_frontier.csv"),
  snapshot_districts   = read_opt("table_snapshot_districts.csv"),
  historical_summary   = read_opt("table_history_summary.csv"),
  historical_intervals = read_opt("table_history_intervals.csv"),
  historical_monthly   = read_opt("table_history_monthly.csv"),
  historical_frontier  = read_opt("table_history_frontier.csv"),
  probability_distribution = read_opt("table_probability_distribution.csv"))

selected_hist <- read_opt("selected_history_records.csv") %>%
  transmute(city, split, district)

hist_dist <- history %>%
  count(city, split, district, name = "candidate") %>%
  full_join(selected_hist %>% count(city, split, district, name = "selected"),
            by = c("city", "split", "district")) %>%
  replace_na(list(candidate = 0L, selected = 0L)) %>%
  group_by(city, split) %>%
  mutate(candidate_share = candidate / sum(candidate),
         selected_share = selected / sum(selected)) %>%
  ungroup()

for (i in seq_len(nrow(tables$historical_summary))) {
  s <- tables$historical_summary[i, ]
  got <- sum(hist_dist$selected[hist_dist$city == s$city & hist_dist$split == s$split])
  cat("[check] selected", s$city, s$split, ":", got, "vs summary", s$selected_records, "\n")
  stopifnot(got == s$selected_records)
}
tables$historical_districts <- hist_dist

for (slug in c("shenzhen", "new_york")) {
  plan <- read_opt(paste0("plan_snapshot_", slug, ".csv"))
  top <- snapshot %>%
    filter(city == slug) %>%
    arrange(desc(predicted_risk), store_uid) %>%
    slice_head(n = 12)
  cat("[check]", slug, "candidates:", nrow(filter(snapshot, city == slug)),
      " top12 uid equal:", identical(top$store_uid, plan$store_uid),
      " max risk diff:", format(max(abs(top$predicted_risk - plan$predicted_risk)), scientific = FALSE), "\n")
  stopifnot(identical(top$store_uid, plan$store_uid))
}

opt <- list(config = config, excluded = excluded, snapshot = snapshot,
            history = history, labels = labels, tables = tables)

save(opt, file = "data/app_optimizer.RData")   # 与第 1、2 段一致：save() + load()

cat("snapshot rows:", nrow(snapshot), " history rows:", nrow(history),
    " labels:", nrow(labels), " excluded:", nrow(excluded), "\n")
cat("file size (MB):", round(file.info("data/app_optimizer.RData")$size / 1024^2, 1), "\n")

# ============================================================
#  完成
# ============================================================
for (f in file.path("data", c("app_data.RData", "app_scores.RData", "app_optimizer.RData"))) {
  if (file.exists(f)) cat(sprintf("%-24s %8.2f MB\n", basename(f), file.info(f)$size / 1024^2))
}
cat(sprintf("\n全部完成，用时 %.1f 秒。下一步：在 RStudio 打开 app.R 运行应用。\n",
            as.numeric(difftime(Sys.time(), t0, units = "secs"))))
