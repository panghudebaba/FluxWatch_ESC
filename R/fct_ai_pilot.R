# =====================================================================
# fct_ai_pilot.R — AI 自动决策 + 执行引擎（支持 DeepSeek）
# =====================================================================

#' 生成数据摘要
ai_build_data_summary <- function(clean_list) {
  if (is.null(clean_list)) return("无数据")

  parts <- list()

  qf_names <- grep("^(QF|Flow|flow)", names(clean_list), value = TRUE)
  for (nm in qf_names) {
    df <- clean_list[[nm]]
    if (!is.data.frame(df)) next
    n <- nrow(df)
    cols <- names(df)
    tm_col <- intersect(c("TM", "Date", "date", "datetime"), cols)
    if (length(tm_col) > 0) {
      dates <- as.Date(df[[tm_col[1]]])
      dates <- dates[!is.na(dates)]
      rng <- if (length(dates) > 0) paste(range(dates), collapse = " ~ ") else "NA"
    } else rng <- "无时间列"
    parts[[nm]] <- sprintf("流量表[%s]: %d行, 列=%s, 时间=%s",
                           nm, n, paste(cols, collapse = ","), rng)
  }

  wq_names <- grep("^(WQ|WaterQuality|wq)", names(clean_list), value = TRUE)
  for (nm in wq_names) {
    df <- clean_list[[nm]]
    if (!is.data.frame(df)) next
    num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
    skip <- c("TM", "Date", "date", "Q", "Flow")
    indicators <- setdiff(num_cols, skip)
    parts[[nm]] <- sprintf("水质表[%s]: %d行, 指标=%s",
                           nm, nrow(df), paste(indicators, collapse = ","))
  }

  pp_names <- grep("^(PP|Rain|Precip)", names(clean_list), value = TRUE)
  for (nm in pp_names) {
    df <- clean_list[[nm]]
    if (is.data.frame(df)) {
      parts[[nm]] <- sprintf("降雨表[%s]: %d行", nm, nrow(df))
    }
  }

  paste(parts, collapse = "\n")
}


#' ★ AI 生成计算方案 — 透传 api_key / model / base_url
ai_generate_plan <- function(data_summary, user_goal = NULL,
                             api_key  = Sys.getenv("DEEPSEEK_API_KEY"),
                             model    = "deepseek-chat",
                             base_url = "https://api.deepseek.com/v1") {

  system_prompt <- '
你是一个水文通量计算专家AI。根据用户提供的数据摘要，生成一个JSON格式的计算方案。

你需要判断：
1. 哪些通量计算方法可用（weighted/interp/ratio/regression/composite）
2. 每个方法的最佳参数配置
3. 推荐使用的QF表、WQ表、水质指标

返回严格JSON格式如下：
{
  "data_assessment": "对数据的简要评估",
  "recommended_methods": ["method1", "method2"],
  "plans": [
    {
      "method": "weighted",
      "qf_sheet": "QF表名",
      "wq_sheet": "WQ表名",
      "constituent": "TN",
      "params": {},
      "reason": "推荐原因"
    }
  ],
  "warnings": ["可能的风险提示"]
}

只返回JSON，不要其他文字。
'

  user_msg <- paste0(
    "## 数据摘要\n", data_summary,
    if (!is.null(user_goal) && nchar(user_goal) > 0)
      paste0("\n\n## 用户目标\n", user_goal) else ""
  )

  raw <- ai_call_llm(system_prompt, user_msg,
                     api_key = api_key, model = model, base_url = base_url)
  ai_extract_json(raw)
}


#' 执行单个计算方案
ai_execute_single_plan <- function(plan, rv) {
  `%||%` <- function(a, b) if (!is.null(a)) a else b
  method <- plan$method
  s1     <- flux_get_step1_qf_wq(rv)
  if (is.null(s1)) return(list(error = TRUE, method = method, message = "无法获取数据"))

  tryCatch({
    switch(method,
           "weighted" = flux_weighted_run(
             step1_data = s1, qf_sheet = plan$qf_sheet, wq_sheet = plan$wq_sheet,
             constituent = plan$constituent, date_range = NULL,
             sub_method = plan$params$sub_method %||% "flow_weighted"
           ),
           "interp" = flux_interp_run(
             step1_data = s1, qf_sheet = plan$qf_sheet, wq_sheet = plan$wq_sheet,
             constituent = plan$constituent, date_range = NULL,
             interp_method = plan$params$interp_method %||% "linear"
           ),
           "ratio" = flux_ratio_run(
             step1_data = s1, qf_sheet = plan$qf_sheet, wq_sheet = plan$wq_sheet,
             constituent = plan$constituent, date_range = NULL
           ),
           "regression" = flux_regression_run(
             step1_data = s1, qf_sheet = plan$qf_sheet, wq_sheet = plan$wq_sheet,
             constituent = plan$constituent, date_range = NULL,
             model_choice = plan$params$reg_model %||% "loadLm_season"
           ),
           "composite" = flux_composite_run(
             step1_data = s1, qf_sheet = plan$qf_sheet, wq_sheet = plan$wq_sheet,
             constituent = plan$constituent, date_range = NULL
           ),
           { NULL }
    )
  }, error = function(e) {
    list(error = TRUE, method = method, message = e$message)
  })
}


#' 批量执行
ai_execute_all_plans <- function(plans, rv, progress_fn = NULL) {
  results <- list()
  n <- length(plans)
  for (i in seq_along(plans)) {
    p <- plans[[i]]
    if (!is.null(progress_fn))
      progress_fn(value = i / n,
                  message = sprintf("正在计算: %s (%d/%d)", p$method, i, n))
    results[[p$method]] <- ai_execute_single_plan(p, rv)
  }
  results
}


#' ★ AI 生成结果解读 — 透传 api_key / model / base_url
ai_interpret_results <- function(results, data_summary,
                                 api_key  = Sys.getenv("DEEPSEEK_API_KEY"),
                                 model    = "deepseek-chat",
                                 base_url = "https://api.deepseek.com/v1") {

  `%||%` <- function(a, b) if (!is.null(a)) a else b

  res_parts <- vapply(names(results), function(m) {
    r <- results[[m]]
    if (is.null(r) || isTRUE(r$error))
      return(sprintf("%s: 计算失败 (%s)", m, r$message %||% "未知错误"))
    total  <- round(sum(r$daily$flux, na.rm = TRUE), 2)
    mean_d <- round(mean(r$daily$flux, na.rm = TRUE), 4)
    sprintf("%s: 总通量=%.2f kg, 日均=%.4f kg/d, 有效天数=%d",
            m, total, mean_d, sum(is.finite(r$daily$flux)))
  }, character(1))

  system_prompt <- '
你是水文通量分析专家。根据多种方法的计算结果，给出专业的中文解读报告。
包括：
1. 各方法结果对比
2. 推荐使用的方法及理由
3. 需要注意的问题
4. 数据质量评估

语言简洁专业，适合写入技术报告。
'

  user_msg <- paste0(
    "## 数据摘要\n", data_summary,
    "\n\n## 计算结果\n", paste(res_parts, collapse = "\n")
  )

  ai_call_llm(system_prompt, user_msg,
              api_key = api_key, model = model, base_url = base_url,
              max_tokens = 3000L)
}


#' 规则引擎方案（不调用 AI）
ai_rule_based_plan <- function(clean_list) {
  qf_names <- grep("^(QF|Flow)", names(clean_list), value = TRUE)
  wq_names <- grep("^(WQ|Water)", names(clean_list), value = TRUE)

  qf <- if (length(qf_names) > 0) qf_names[1] else NA
  wq <- if (length(wq_names) > 0) wq_names[1] else NA

  constituents <- character(0)
  if (!is.na(wq) && is.data.frame(clean_list[[wq]])) {
    num_cols <- names(clean_list[[wq]])[vapply(clean_list[[wq]], is.numeric, logical(1))]
    constituents <- setdiff(num_cols, c("TM","Date","date","Q","Flow","site","station"))
  }
  con <- if (length(constituents) > 0) constituents[1] else "TN"

  wq_rows <- if (!is.na(wq)) nrow(clean_list[[wq]]) else 0
  qf_rows <- if (!is.na(qf)) nrow(clean_list[[qf]]) else 0

  methods <- c("weighted", "interp", "ratio")
  if (wq_rows >= 12) methods <- c(methods, "regression")
  if (wq_rows >= 20 && qf_rows >= 365) methods <- c(methods, "composite")

  plans <- lapply(methods, function(m) {
    p <- list(method = m, qf_sheet = qf, wq_sheet = wq,
              constituent = con, params = list(),
              reason = switch(m,
                              "weighted"   = "默认基础方法",
                              "interp"     = "线性插值法",
                              "ratio"      = "比率法",
                              "regression" = paste0("回归法, 样本量=", wq_rows),
                              "composite"  = "复合法"
              ))
    if (m == "regression")
      p$params$reg_model <- if (wq_rows >= 50) "loadLm_season" else "loadLm_simple"
    p
  })

  list(
    data_assessment     = sprintf("QF:%d行, WQ:%d行, 指标:%s",
                                  qf_rows, wq_rows, paste(constituents, collapse = ",")),
    recommended_methods = methods,
    plans               = plans,
    warnings            = if (wq_rows < 10) list("水质样本少于10条") else list()
  )
}


#' 兜底文本报告
ai_fallback_report <- function(results) {
  `%||%` <- function(a, b) if (!is.null(a)) a else b
  lines <- "# 通量计算结果汇总\n"
  for (m in names(results)) {
    r <- results[[m]]
    if (is.null(r) || isTRUE(r$error)) {
      lines <- c(lines, sprintf("## %s: 计算失败 (%s)\n", toupper(m), r$message %||% "未知"))
    } else {
      lines <- c(lines, sprintf(
        "## %s\n- 总通量: %.2f kg\n- 日均: %.4f kg/d\n- 有效天数: %d\n",
        toupper(m), round(sum(r$daily$flux, na.rm=TRUE),2),
        round(mean(r$daily$flux, na.rm=TRUE),4), sum(is.finite(r$daily$flux))))
    }
  }
  paste(lines, collapse = "\n")
}
