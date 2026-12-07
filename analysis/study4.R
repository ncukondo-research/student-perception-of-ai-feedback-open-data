# study4.R
# 量的 strand の解析関数。原稿 (src/3_results.qmd) と Quarto 文書 (quantitative_report.qmd) が
# source して使う。原稿の数値はすべてここから出る
#
# 入力: data/locked/ (2026-09-07 にロックした本採点データと text_features.R の出力)
#   scores_by_record.csv  記録ごとの得点 (評価者の平均)
#   ratings_long.csv      採点1行1件
#   text_features.csv     テキスト量
#   student_departments.csv  学生ごとの実習診療科の3区分 (2026-10-22 に Drive の
#                         exploratory_decline/student_level.csv から写した。科名は入れない)
#   entry_days.csv, ai_feedback_times.csv  記載の時期 (entry_timing.R の出力、統合の段階で加えた分析)
# 置き場所は環境変数 STUDY4_DATA_DIR で変えられる
#
# 解析 (Methods の量的 strand に対応)
#   観点別の線形混合モデル  score ~ group * week + (1|student) + (1|log) + (1|rater)、採点1行が単位
#   テキスト量の混合モデル  y ~ group * week + (1|student)、記録1件が単位
#   観点別の順序ロジット    ordinal::clmm、観点別と同じランダム切片 (感度分析)
#   development 重複4名を除いた観点別の再推定
#   評価者間信頼性          score ~ 1 + (1|log) から ICC(1,1) と ICC(1,2)
#   探索的分析のうち、群内の変化の分布と、得点の変化をテキスト量の変化で回帰した R^2
#   (ほかの探索的分析は scripts/exploratory_decline/ の集計値を load_exploratory() で読む)
# 95%CI は Satterthwaite の自由度による t 区間で、p と同じ自由度を使う。差はすべて介入 - 対照

suppressPackageStartupMessages({
  library(dplyr, warn.conflicts = FALSE)
  library(readr)
  library(tidyr)
  library(lmerTest)
  library(ggplot2)
})

PRE  <- "2025-01-13"
POST <- "2025-02-03"
GROUP_LEVELS <- c("control", "intervention")
WEEK_LEVELS  <- c("pre", "post")
WORKING_DAYS <- c(pre = 4, post = 5)  # 2025-01-13 (pre の月曜) は成人の日
DOMAINS <- c(exp = "Experience", learn = "Learning", goal = "Goals")
TEXT_MEASURES <- c(documentation_rate = "Documentation rate",
                   log_chars_per_day = "Characters per documented day (log)")
# development の人間パイロットと重なった4名 (Appendix 2)
DEPARTMENT_LABELS <- c(medical = "Medical", surgical = "Surgical", other = "Other")
DEV_OVERLAP <- c("S008", "S026", "S028", "S062")
INTERACTION <- "groupintervention:weekpost"
# 群の色 (dataviz の既定パレットの1・2番。色だけでなく facet の見出しでも群を示す)
GROUP_COLOURS <- c(control = "#2a78d6", intervention = "#eb6834")
GROUP_LABELS <- c(control = "Control", intervention = "Intervention")
WEEK_LABELS <- c(pre = "Week 1", post = "Week 4")
# 表の最大幅 (インチ)。A4 で左右の余白が1インチのときの本文幅 6.27 より少し狭くする
TEXT_WIDTH <- 6.2

find_root <- function(dir = getwd()) {
  root <- Sys.getenv("STUDY4_ROOT")
  if (nzchar(root)) return(root)
  while (!file.exists(file.path(dir, "build.sh"))) {
    parent <- dirname(dir)
    if (parent == dir) stop("repository root (build.sh) not found", call. = FALSE)
    dir <- parent
  }
  dir
}

data_dir <- function() {
  d <- Sys.getenv("STUDY4_DATA_DIR")
  if (nzchar(d)) d else file.path(find_root(), "data", "locked")
}

# ── Data ────────────────────────────────────────────────────────────────────

load_study4 <- function(dir = data_dir()) {
  scores  <- read_csv(file.path(dir, "scores_by_record.csv"), show_col_types = FALSE)
  ratings <- read_csv(file.path(dir, "ratings_long.csv"), show_col_types = FALSE)
  text    <- read_csv(file.path(dir, "text_features.csv"), show_col_types = FALSE) |>
    select(rating_id, student_id_tf = student_id, group_tf = group,
           n_chars_total, n_days_documented, chars_per_documented_day)

  departments <- read_csv(file.path(dir, "student_departments.csv"), show_col_types = FALSE)
  stopifnot(nrow(departments) == 74, !anyDuplicated(departments$student_id),
            all(departments$department_category %in% names(DEPARTMENT_LABELS)))

  records <- scores |>
    inner_join(text, by = "rating_id") |>
    inner_join(departments, by = "student_id", relationship = "many-to-one") |>
    mutate(week = factor(if_else(as.character(week_monday) == PRE, "pre", "post"), WEEK_LEVELS),
           group = factor(group, GROUP_LEVELS),
           documentation_rate = n_days_documented / WORKING_DAYS[as.character(week)],
           log_chars_per_day = log(chars_per_documented_day))

  long <- ratings |>
    inner_join(select(records, rating_id, student_id, group, week), by = "rating_id",
               relationship = "many-to-one")

  # 148件・74名 (対照38、介入36) がそろい、記録の得点が評価者の平均に一致すること
  rater_means <- summarise(long, across(c(exp, learn, goal), mean), n = n(), .by = rating_id) |>
    inner_join(records, by = "rating_id", suffix = c("_r", ""))
  cells <- count(records, group, week)
  stopifnot(
    nrow(records) == 148, nrow(long) == 408, !anyDuplicated(records$rating_id),
    setequal(as.character(scores$week_monday), c(PRE, POST)),
    all(cells$n == c(control = 38, intervention = 36)[as.character(cells$group)]),
    all(count(records, student_id)$n == 2),
    all(records$student_id == records$student_id_tf),
    all(as.character(records$group) == records$group_tf),
    nrow(rater_means) == 148, all(rater_means$n == rater_means$n_raters),
    max(abs(c(rater_means$exp - rater_means$exp_r, rater_means$learn - rater_means$learn_r,
              rater_means$goal - rater_means$goal_r))) < 1e-3,
    all(records$n_days_documented >= 1), all(records$documentation_rate <= 1),
    all(DEV_OVERLAP %in% records$student_id)
  )
  list(records = select(records, -student_id_tf, -group_tf), ratings = long)
}

# ── Models ──────────────────────────────────────────────────────────────────

fit_domain <- function(ratings, outcome) {
  lmer(reformulate("group * week + (1 | student_id) + (1 | rating_id) + (1 | rater_id)", outcome),
       data = ratings, REML = TRUE)
}

fit_text <- function(records, outcome) {
  lmer(reformulate("group * week + (1 | student_id)", outcome), data = records, REML = TRUE)
}

# 固定効果を推定値・Satterthwaite の t 区間・p の表にする
fixed_table <- function(m) {
  co <- coef(summary(m))
  q <- qt(0.975, co[, "df"])
  tibble(term = rownames(co), estimate = co[, "Estimate"],
         ci_low = co[, "Estimate"] - q * co[, "Std. Error"],
         ci_high = co[, "Estimate"] + q * co[, "Std. Error"],
         p = co[, "Pr(>|t|)"])
}

icc_domain <- function(ratings, outcome) {
  m <- lmer(reformulate("1 + (1 | rating_id)", outcome), data = ratings, REML = TRUE)
  vc <- as.data.frame(VarCorr(m))
  between <- vc$vcov[vc$grp == "rating_id"]
  within  <- vc$vcov[vc$grp == "Residual"]
  tibble(outcome = outcome, icc_1_1 = between / (between + within),
         icc_1_2 = between / (between + within / 2))
}

# 観点ごとの順序ロジット (感度分析、3観点とも。2026-12-04 に goals だけから広げた)
fit_ordinal <- function(outcome, ratings) {
  f <- as.formula(sprintf("factor(%s, ordered = TRUE) ~ group * week + (1 | student_id) +
                            (1 | rating_id) + (1 | rater_id)", outcome))
  m <- ordinal::clmm(f, data = ratings)
  co <- coef(summary(m))[INTERACTION, ]
  ci <- confint(m, parm = INTERACTION)
  tibble(outcome = outcome, odds_ratio = exp(co[["Estimate"]]), ci_low = exp(ci[1]),
         ci_high = exp(ci[2]), p = co[["Pr(>|z|)"]])
}

descriptives <- function(records) {
  records |>
    select(group, week, all_of(c(names(DOMAINS), names(TEXT_MEASURES))), chars_per_documented_day) |>
    pivot_longer(-c(group, week), names_to = "outcome") |>
    summarise(n = n(), mean = mean(value), sd = sd(value), median = median(value),
              .by = c(outcome, group, week))
}

# 割り付けた学生数。locked データは解析に含めた74名だけなので、割り付けの記録
# (Drive data/raw/raw.xlsx の 集計_割当て毎の学生数、Methods の 115 = 58 + 57) から転記する
ALLOCATED <- c(control = 57L, intervention = 58L)

# データの概要: 群ごとの学生数と実習診療科、週ごとの記録数、採点の数。
# 共通セットは全評価者が採点した記録。値は文字列で、列が対照・介入・合計
data_profile <- function(d) {
  common <- d$records$rating_id[d$records$n_raters > 2]
  students <- distinct(d$records, student_id, group, department_category)
  pct <- \(k, n) sprintf("%d (%.0f%%)", k, 100 * k / n)
  column <- function(rec, rat, stu, allocated) {
    n <- nrow(stu)
    c(allocated = as.character(allocated),
      not_included = as.character(allocated - n),
      students = as.character(n),
      setNames(sapply(names(DEPARTMENT_LABELS), \(k) pct(sum(stu$department_category == k), n)),
               paste0("dept_", names(DEPARTMENT_LABELS))),
      logs_pre = as.character(sum(rec$week == "pre")),
      logs_post = as.character(sum(rec$week == "post")),
      logs_two = as.character(sum(rec$n_raters == 2)),
      logs_common = as.character(sum(rec$n_raters > 2)),
      ratings = as.character(nrow(rat)),
      ratings_common = as.character(sum(rat$rating_id %in% common)))
  }
  by_group <- lapply(setNames(GROUP_LEVELS, GROUP_LEVELS), \(g)
    column(filter(d$records, group == g), filter(d$ratings, group == g), filter(students, group == g),
           ALLOCATED[[g]]))
  total <- column(d$records, d$ratings, students, sum(ALLOCATED))
  stopifnot(as.integer(total[["ratings"]]) == nrow(d$ratings),
            as.integer(total[["students"]]) == 74)
  tibble(item = names(total), control = by_group$control,
         intervention = by_group$intervention, total = unname(total))
}

# 学生ごとの変化 (第4週 - 第1週) の散らばりを群別に記述する。検定はしない
change_spread <- function(records) {
  records |>
    select(student_id, group, week, all_of(names(DOMAINS))) |>
    pivot_longer(all_of(names(DOMAINS)), names_to = "outcome") |>
    pivot_wider(names_from = week, values_from = value) |>
    mutate(change = post - pre) |>
    summarise(sd = sd(change), min = min(change), max = max(change),
              rose = sum(change > 1e-9), unchanged = sum(abs(change) <= 1e-9),
              fell = sum(change < -1e-9), .by = c(outcome, group))
}

# 得点の変化がテキスト量の変化とどれだけ重なるか。両群を合わせ、学生ごとの得点の変化を
# 記載率と log 1日あたり文字数の変化で回帰した R^2 (探索的分析。群の項は入れない)
text_overlap <- function(records) {
  w <- records |>
    select(student_id, week, all_of(c(names(DOMAINS), names(TEXT_MEASURES)))) |>
    pivot_wider(names_from = week, values_from = -c(student_id, week))
  delta <- function(v) w[[paste0(v, "_post")]] - w[[paste0(v, "_pre")]]
  text <- data.frame(d_doc = delta("documentation_rate"), d_chars = delta("log_chars_per_day"))
  tibble(outcome = names(DOMAINS),
         r2 = sapply(names(DOMAINS), \(o)
           summary(lm(delta(o) ~ d_doc + d_chars, data = text))$r.squared))
}

# 原稿に要る推定をすべて求める
analyse_study4 <- function(d = load_study4()) {
  domain_models <- lapply(setNames(names(DOMAINS), names(DOMAINS)), fit_domain, ratings = d$ratings)
  text_models <- lapply(setNames(names(TEXT_MEASURES), names(TEXT_MEASURES)), fit_text,
                        records = d$records)
  without_dev <- filter(d$ratings, !student_id %in% DEV_OVERLAP)
  dev_models <- lapply(setNames(names(DOMAINS), names(DOMAINS)), fit_domain, ratings = without_dev)
  stopifnot(!any(sapply(c(domain_models, text_models, dev_models), isSingular)))

  collect <- function(models, analysis) {
    bind_rows(lapply(names(models), \(o) mutate(fixed_table(models[[o]]), outcome = o))) |>
      mutate(analysis = analysis, .before = 1)
  }
  list(
    data = d,
    domain_models = domain_models,
    fixed = bind_rows(collect(domain_models, "domain"), collect(text_models, "text"),
                      collect(dev_models, "domain_without_dev_overlap")),
    variance = bind_rows(lapply(names(domain_models), \(o)
      mutate(as.data.frame(VarCorr(domain_models[[o]]))[, c("grp", "vcov")], outcome = o))),
    icc = bind_rows(lapply(names(DOMAINS), icc_domain, ratings = d$ratings)),
    ordinal = bind_rows(lapply(names(DOMAINS), fit_ordinal, ratings = d$ratings)),
    descriptives = descriptives(d$records),
    change_spread = change_spread(d$records),
    text_overlap = text_overlap(d$records),
    profile = data_profile(d),
    n = list(students = n_distinct(d$records$student_id),
             intervention = n_distinct(d$records$student_id[d$records$group == "intervention"]),
             control = n_distinct(d$records$student_id[d$records$group == "control"]),
             logs = nrow(d$records), ratings = nrow(d$ratings),
             raters = n_distinct(d$ratings$rater_id),
             goal_all_one = sum(summarise(d$ratings, all(goal == 1), .by = rating_id)[[2]]))
  )
}

# ── Formatting ──────────────────────────────────────────────────────────────

fmt <- function(x, digits = 2) formatC(x, format = "f", digits = digits)
fmt_p <- function(p) ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3))
fmt_ci <- function(est, lo, hi, digits = 2, label = "95% CI ") {
  sprintf("%s (%s%s to %s)", fmt(est, digits), label, fmt(lo, digits), fmt(hi, digits))
}

# 推定値を1つ取り出す。term は "interaction" か固定効果の名前
estimate <- function(res, outcome, analysis = "domain", term = "interaction") {
  if (term == "interaction") term <- INTERACTION
  r <- filter(res$fixed, .data$analysis == !!analysis, .data$outcome == !!outcome,
              .data$term == !!term)
  stopifnot(nrow(r) == 1)
  r
}

# 本文用: "-0.31 (95% CI -0.70 to 0.09)"
# 表では label = "" で "-0.31 (-0.70 to 0.09)"
report <- function(res, outcome, analysis = "domain", term = "interaction", digits = 2,
                   label = "95% CI ") {
  r <- estimate(res, outcome, analysis, term)
  fmt_ci(r$estimate, r$ci_low, r$ci_high, digits, label)
}

# 括弧の中に置く形: "-0.08, 95% CI -0.20 to 0.04"
report_inline <- function(res, outcome, analysis = "domain", term = "interaction", digits = 2) {
  r <- estimate(res, outcome, analysis, term)
  sprintf("%s, 95%% CI %s to %s", fmt(r$estimate, digits), fmt(r$ci_low, digits),
          fmt(r$ci_high, digits))
}

# 群の実習診療科の人数 (割合)。Table 1 の文字列に "students" を足す (20 students (53%))
dept_count <- function(res, group, category) {
  sub(" ", " students ", filter(res$profile, item == paste0("dept_", category))[[group]])
}

# 順序ロジットの交互作用のオッズ比: "0.52 (95% CI 0.04 to 7.13)"
report_ordinal <- function(res, outcome, digits = 2) {
  r <- filter(res$ordinal, .data$outcome == !!outcome)
  stopifnot(nrow(r) == 1)
  fmt_ci(r$odds_ratio, r$ci_low, r$ci_high, digits)
}

icc_value <- function(res, outcome, which = "icc_1_1") {
  fmt(res$icc[[which]][res$icc$outcome == outcome])
}

group_mean <- function(res, outcome, group, week, digits = 2) {
  r <- filter(res$descriptives, .data$outcome == !!outcome, .data$group == !!group,
              .data$week == !!week)
  fmt(r$mean, digits)
}

# 群内の変化の分布。上がった・変わらない・下がった人数を "9, 5, and 22" の形に、
# または変化の SD を返す
spread_counts <- function(res, outcome, group) {
  r <- filter(res$change_spread, .data$outcome == !!outcome, .data$group == !!group)
  sprintf("%d, %d, and %d", r$rose, r$unchanged, r$fell)
}

spread_sd <- function(res, outcome, group, digits = 2) {
  r <- filter(res$change_spread, .data$outcome == !!outcome, .data$group == !!group)
  fmt(r$sd, digits)
}

text_r2 <- function(res, outcome, digits = 2) {
  fmt(res$text_overlap$r2[res$text_overlap$outcome == outcome], digits)
}

# ── Exploratory analysis of the decline ─────────────────────────────────────

# 得点低下の探索的分析 (10/15 の会議の決定3) は scripts/exploratory_decline/exploratory_decline.R が
# 行う。診療科と人のフィードバックは Drive にしかないので、ここではその集計値を読む。
# 交互作用 (M0) が analyse_study4() と一致することで、同じデータから出た値であることを確かめる
load_exploratory <- function(res, path = file.path(find_root(),
                               "scripts/exploratory_decline/results/exploratory_results.csv")) {
  ex <- read_csv(path, show_col_types = FALSE)
  for (o in names(DOMAINS)) {
    m0 <- filter(ex, outcome == o, term == "group_x_week_M0")$estimate
    stopifnot(length(m0) == 1, abs(m0 - estimate(res, o)$estimate) < 1e-3)
  }
  ex
}

# 探索的分析の値を1つ書式にする。ci = FALSE なら推定値だけ、inline = TRUE なら
# 括弧の中に置く形 ("-0.21, 95% CI -0.67 to 0.25")
explore <- function(ex, outcome, term, digits = 2, ci = TRUE, inline = FALSE) {
  r <- filter(ex, .data$outcome == !!outcome, .data$term == !!term)
  stopifnot(nrow(r) == 1)
  if (!ci) return(fmt(r$estimate, digits))
  if (inline) return(sprintf("%s, 95%% CI %s to %s", fmt(r$estimate, digits),
                             fmt(r$ci_low, digits), fmt(r$ci_high, digits)))
  fmt_ci(r$estimate, r$ci_low, r$ci_high, digits)
}

# 探索的分析の尤度比検定を1つ書式にする (例: "χ²(1) = 9.71, p = .002")
explore_lrt <- function(ex, outcome, term, df) {
  r <- filter(ex, .data$outcome == !!outcome, .data$term == !!term)
  stopifnot(nrow(r) == 1)
  p <- if (r$p < .001) "p < .001" else paste0("p = ", sub("^0", "", fmt(r$p, if (r$p < .01) 3 else 2)))
  sprintf("χ²(%d) = %s, %s", df, fmt(r$estimate), p)
}

# ── Timing of entries (integration) ─────────────────────────────────────────

# Theme 3 (構造が記録を促した) と記載率の discordance を受けて、統合の段階で加えた分析
# (2026-10-26)。入力は entry_timing.R が data/locked/ に書き出した entry_days.csv
# (学生 x 平日の記載の有無と最初の作成日時) と ai_feedback_times.csv
TIMING_MONDAYS <- as.Date(c("2025-01-13", "2025-01-20", "2025-01-27", "2025-02-03"))

entry_timing <- function(dir = data_dir()) {
  as_time <- function(x) as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S", tz = "Asia/Tokyo")
  local_date <- function(t) as.Date(format(t, "%Y-%m-%d"))
  students <- read_csv(file.path(dir, "scores_by_record.csv"), show_col_types = FALSE) |>
    distinct(student_id, group)
  days <- read_csv(file.path(dir, "entry_days.csv"), show_col_types = FALSE,
                   col_types = cols(first_created = col_character())) |>
    inner_join(students, by = "student_id") |>
    mutate(week = findInterval(record_date, TIMING_MONDAYS), created = as_time(first_created))

  # 週ごとの記載率 (記載のある平日 / 平日)。群 x 週の混合モデルで、第1週からの変化の群差を週ごとに
  weekly <- days |>
    summarise(rate = mean(documented), .by = c(student_id, group, week)) |>
    mutate(group = factor(group, GROUP_LEVELS), week = factor(week))
  stopifnot(nrow(weekly) == 74 * 4)
  m <- lmer(rate ~ group * week + (1 | student_id), data = weekly, REML = TRUE)
  stopifnot(!isSingular(m))

  # 届いた後に前の日の分を書いた記載: 記録日が届いた日より前で、最初の作成が届いてから翌日の
  # 終わりまでのもの。介入群は各自の配信時刻、その週に届かなかった学生と対照群は
  # その週の最初の配信時刻を基準にする
  ai <- read_csv(file.path(dir, "ai_feedback_times.csv"), show_col_types = FALSE,
                 col_types = cols(delivered_at = col_character())) |>
    mutate(delivered = as_time(delivered_at), week = findInterval(local_date(delivered), TIMING_MONDAYS))
  stopifnot(!anyNA(ai$delivered), all(ai$week %in% 1:4))
  catchup <- days |>
    filter(documented) |>
    left_join(summarise(ai, first = min(delivered), .by = week), by = "week") |>
    left_join(summarise(ai, own = min(delivered), .by = c(student_id, week)),
              by = c("student_id", "week")) |>
    mutate(arrival = coalesce(own, first),
           catchup = record_date < local_date(arrival) & created >= arrival &
             local_date(created) <= local_date(arrival) + 1)
  stopifnot(!anyNA(catchup$catchup))

  list(
    rates = summarise(weekly, rate = mean(rate), .by = c(group, week)),
    fixed = fixed_table(m),
    catchup = catchup |>
      summarise(entries = sum(catchup), students = n_distinct(student_id[catchup]),
                .by = c(group, week)),
    n_deliveries = nrow(ai)
  )
}

timing_rate <- function(tm, group, week, digits = 2) {
  fmt(tm$rates$rate[tm$rates$group == group & tm$rates$week == week], digits)
}

# 第 week 週の、第1週からの記載率の変化の群差 (介入 - 対照)
timing_diff <- function(tm, week, inline = FALSE, digits = 2) {
  r <- filter(tm$fixed, term == paste0("groupintervention:week", week))
  stopifnot(nrow(r) == 1)
  if (inline) return(sprintf("%s, 95%% CI %s to %s", fmt(r$estimate, digits),
                             fmt(r$ci_low, digits), fmt(r$ci_high, digits)))
  fmt_ci(r$estimate, r$ci_low, r$ci_high, digits)
}

timing_catchup <- function(tm, group, week, what = "entries") {
  tm$catchup[[what]][tm$catchup$group == group & tm$catchup$week == week]
}

# ── Tables ──────────────────────────────────────────────────────────────────

# 原稿の表の書式。投稿先に合わせるときはここだけを変える
# 列幅は見出しと本文から決め (脚注の長い1行で表が広がらないように)、本文幅を超えたら
# 比を保って縮める。文章の多い表は autofit = FALSE にして、列幅の比を表の側で決める
manuscript_table <- function(ft, autofit = TRUE) {
  ft <- ft |>
    flextable::theme_booktabs() |>
    flextable::font(fontname = "Aptos", part = "all") |>
    flextable::fontsize(size = 10, part = "all") |>
    flextable::bold(part = "header") |>
    flextable::padding(padding.top = 2, padding.bottom = 2, part = "all") |>
    flextable::line_spacing(space = 1, part = "all") |>
    flextable::valign(valign = "top", part = "body")
  if (autofit) ft <- flextable::autofit(ft, part = c("header", "body"))
  widths <- flextable::flextable_dim(ft)$widths
  if (widths > TEXT_WIDTH) {
    ft <- flextable::width(ft, width = ft$body$colwidths * TEXT_WIDTH / widths)
  }
  ft
}

# ── Figures ─────────────────────────────────────────────────────────────────

theme_manuscript <- function() {
  theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          strip.text = element_text(face = "bold"), legend.position = "none",
          panel.spacing = unit(0.8, "lines"))
}

# 度数の軸は整数だけに目盛りを打つ
count_axis <- function() scale_y_continuous(breaks = \(lim) unique(floor(pretty(lim))))

# 群と週を合わせた列 (Control, week 1 ... Intervention, week 4)
cell_label <- function(group, week) {
  factor(paste0(GROUP_LABELS[as.character(group)], ", ", tolower(WEEK_LABELS[as.character(week)])),
         levels = as.vector(t(outer(GROUP_LABELS, tolower(WEEK_LABELS), paste, sep = ", "))))
}

# 記録の得点 (評価者の平均) の分布。行が観点、列が群と週
plot_score_distribution <- function(res) {
  res$data$records |>
    select(group, week, all_of(names(DOMAINS))) |>
    pivot_longer(all_of(names(DOMAINS)), names_to = "domain") |>
    mutate(domain = factor(DOMAINS[domain], DOMAINS), cell = cell_label(group, week)) |>
    ggplot(aes(x = value, fill = group)) +
    geom_histogram(binwidth = 0.5, boundary = 0.75, colour = "white", linewidth = 0.3) +
    facet_grid(domain ~ cell) +
    scale_fill_manual(values = GROUP_COLOURS) +
    scale_x_continuous(limits = c(0.75, 5.25), breaks = 1:5) +
    count_axis() +
    labs(x = "Score of the weekly log (mean of its ratings)", y = "Weekly logs") +
    theme_manuscript()
}

# テキスト量の分布。記載率は値が4分の1刻み (第1週) と5分の1刻み (第4週) なので棒で示す
plot_text_distribution <- function(res) {
  rec <- mutate(res$data$records, cell = cell_label(group, week))
  rate <- count(rec, group, cell, documentation_rate) |>
    ggplot(aes(x = documentation_rate, y = n, fill = group)) +
    geom_col(width = 0.07) +
    facet_grid(~ cell) +
    scale_fill_manual(values = GROUP_COLOURS) +
    scale_x_continuous(limits = c(0, 1.07), breaks = c(0, 0.5, 1),
                       labels = scales::label_percent()) +
    count_axis() +
    labs(x = "Documentation rate (working days with an entry)", y = "Weekly logs") +
    theme_manuscript()
  chars <- ggplot(rec, aes(x = chars_per_documented_day, fill = group)) +
    geom_histogram(binwidth = 0.25, boundary = 0, colour = "white", linewidth = 0.3) +
    facet_grid(~ cell) +
    scale_fill_manual(values = GROUP_COLOURS) +
    scale_x_log10(labels = scales::label_comma()) +
    count_axis() +
    labs(x = "Characters per documented day (logarithmic scale)", y = "Weekly logs") +
    theme_manuscript()
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 1)))
  print(rate, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(chars, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
  invisible(NULL)
}

# 学生ごとの第1週から第4週への変化。細い線が学生1名、太い線が群の平均
plot_change <- function(res) {
  long <- res$data$records |>
    select(student_id, group, week, all_of(names(DOMAINS))) |>
    pivot_longer(all_of(names(DOMAINS)), names_to = "domain") |>
    mutate(domain = factor(DOMAINS[domain], DOMAINS),
           group_label = factor(GROUP_LABELS[as.character(group)], GROUP_LABELS),
           week = factor(WEEK_LABELS[as.character(week)], WEEK_LABELS))
  means <- summarise(long, value = mean(value), .by = c(group, group_label, domain, week))
  ggplot(long, aes(x = week, y = value, colour = group)) +
    geom_line(aes(group = student_id), alpha = 0.3, linewidth = 0.4) +
    geom_line(data = means, aes(group = group), linewidth = 1.4) +
    geom_point(data = means, size = 2.2) +
    facet_grid(domain ~ group_label) +
    scale_colour_manual(values = GROUP_COLOURS) +
    scale_x_discrete(expand = expansion(add = 0.25)) +
    scale_y_continuous(limits = c(0.8, 5.2), breaks = 1:5) +
    labs(x = NULL, y = "Score of the weekly log") +
    theme_manuscript()
}

# Markdown のパイプ表 (1行目が見出し、2行目が区切り) を原稿の書式の flextable にする。
# 付録の表を原稿の中で読める形のまま書くためのもの。widths は列幅の比
md_table <- function(text, widths = NULL) {
  rows <- strsplit(trimws(text), "\n")[[1]]
  cells <- lapply(rows[-2], \(r) trimws(strsplit(sub("^\\|", "", sub("\\|\\s*$", "", r)),
                                                 "\\|", fixed = FALSE)[[1]]))
  n <- length(cells[[1]])
  cells <- lapply(cells, \(x) c(x, rep("", n - length(x)))[seq_len(n)])
  df <- as.data.frame(do.call(rbind, cells[-1]), stringsAsFactors = FALSE)
  names(df) <- paste0("c", seq_len(n))
  ft <- flextable::flextable(df) |>
    flextable::set_header_labels(values = setNames(as.list(cells[[1]]), names(df)))
  if (!is.null(widths)) ft <- flextable::width(ft, width = widths / sum(widths) * TEXT_WIDTH)
  manuscript_table(ft, autofit = is.null(widths))
}
