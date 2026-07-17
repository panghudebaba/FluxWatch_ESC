# =====================================================================
# utils_ai_pilot.R — DeepSeek API 调用封装
# =====================================================================

#' 调用 DeepSeek LLM API
#' @param system_prompt 系统提示词
#' @param user_prompt 用户提示词
#' @param api_key DeepSeek API Key
#' @param model 模型名称
#' @param max_tokens 最大输出token数
ai_call_llm <- function(system_prompt, user_prompt,
                        api_key    = Sys.getenv("DEEPSEEK_API_KEY"),
                        model      = Sys.getenv("AI_MODEL", "deepseek-chat"),
                        base_url   = Sys.getenv("AI_BASE_URL", "https://api.deepseek.com/v1"),
                        max_tokens = 4096L) {

  if (is.null(api_key) || nchar(api_key) == 0) {
    stop("未设置 DeepSeek API Key。请在环境变量 DEEPSEEK_API_KEY 中设置，或在界面输入。")
  }

  body <- list(
    model    = model,
    messages = list(
      list(role = "system",  content = system_prompt),
      list(role = "user",    content = user_prompt)
    ),
    max_tokens  = max_tokens,
    temperature = 0.1,
    stream      = FALSE
  )

  resp <- httr::POST(
    url = paste0(base_url, "/chat/completions"),
    httr::add_headers(
      Authorization  = paste("Bearer", api_key),
      `Content-Type` = "application/json"
    ),
    body   = jsonlite::toJSON(body, auto_unbox = TRUE),
    encode = "raw",
    httr::timeout(120)
  )

  status <- httr::status_code(resp)
  content_text <- httr::content(resp, "text", encoding = "UTF-8")

  if (status != 200L) {
    # 解析错误详情
    err_detail <- tryCatch({
      err_json <- jsonlite::fromJSON(content_text)
      err_json$error$message %||% content_text
    }, error = function(e) content_text)

    stop(sprintf("DeepSeek API 错误 (HTTP %d): %s", status, err_detail))
  }

  parsed <- jsonlite::fromJSON(content_text)

  # 提取回复内容
  if (!is.null(parsed$choices) && nrow(parsed$choices) > 0) {
    return(parsed$choices$message$content[[1]])
  }

  stop("DeepSeek API 返回格式异常，无法提取回复内容。")
}


#' 从 LLM 返回文本中提取 JSON
ai_extract_json <- function(text) {
  # 优先匹配 ```json ... ```
  m1 <- regmatches(text, regexpr("```json\\s*\\n([\\s\\S]*?)\\n```", text, perl = TRUE))
  if (length(m1) > 0) {
    inner <- sub("^```json\\s*\\n", "", m1[[1]])
    inner <- sub("\\n```$", "", inner)
    return(jsonlite::fromJSON(inner, simplifyVector = FALSE))
  }

  # 其次匹配裸 JSON
  m2 <- regmatches(text, regexpr("\\{[\\s\\S]*\\}", text, perl = TRUE))
  if (length(m2) > 0) {
    return(jsonlite::fromJSON(m2[[1]], simplifyVector = FALSE))
  }

  stop("AI 未返回有效 JSON。原始回复:\n", substr(text, 1, 500))
}


#' 检查 DeepSeek API 连通性
ai_check_connection <- function(api_key = Sys.getenv("DEEPSEEK_API_KEY")) {
  tryCatch({
    result <- ai_call_llm(
      system_prompt = "你是助手。",
      user_prompt   = "回复OK",
      api_key       = api_key,
      max_tokens    = 10L
    )
    list(ok = TRUE, message = paste0("连接成功: ", substr(result, 1, 50)))
  }, error = function(e) {
    list(ok = FALSE, message = e$message)
  })
}
