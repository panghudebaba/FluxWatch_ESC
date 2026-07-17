# =====================================================================
# mod_ai_pilot.R — AI 自动驾驶模块（支持 DeepSeek）
# =====================================================================

mod_ai_pilot_ui <- function(id) {
  ns <- shiny::NS(id)

  shinydashboard::tabItem(
    tabName = "ai_pilot",
    shiny::fluidRow(

      # ── 左侧控制面板 ──
      shinydashboard::box(
        width = 4, status = "success", solidHeader = TRUE,
        title = shiny::tagList(shiny::icon("robot"), " AI 自动驾驶"),

        shiny::tags$div(
          style = "background:#e8f5e9; border-radius:8px; padding:12px; margin-bottom:12px;",
          shiny::tags$h5(shiny::icon("magic"), " 一键智能计算",
                         style = "color:#2e7d32; margin-top:0;"),
          shiny::tags$p("AI 将自动分析您的数据，选择合适的方法和参数，",
                        "执行所有可用的通量计算方法，并生成专业解读报告。",
                        style = "font-size:13px; color:#555;")
        ),

        shiny::textAreaInput(
          ns("user_goal"), "计算目标（可选）",
          placeholder = "例如：计算2020年TN和TP的年通量，重点关注汛期",
          rows = 3, width = "100%"
        ),

        shiny::selectInput(
          ns("ai_provider"), "AI 服务",
          choices = c(
            "DeepSeek-V3 (推荐)"     = "deepseek",
            "DeepSeek-R1 (深度推理)" = "deepseek_r1",
            "OpenAI (GPT-4o-mini)"   = "openai",
            "本地 Ollama"            = "ollama",
            "不使用AI (规则引擎)"    = "rule_based"
          ),
          selected = "deepseek"
        ),

        # API Key 输入（根据选择动态显示提示）
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] != 'rule_based'", ns("ai_provider")),
          shiny::uiOutput(ns("api_key_ui"))
        ),

        # 测试连接按钮
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] != 'rule_based'", ns("ai_provider")),
          shiny::tags$div(
            style = "margin-top:8px;",
            shiny::actionButton(ns("btn_test"), "测试连接",
                                icon = shiny::icon("plug"),
                                class = "btn-default btn-sm"),
            shiny::tags$span(
              shiny::textOutput(ns("test_result"), inline = TRUE),
              style = "margin-left:8px; font-size:13px;"
            )
          )
        ),

        shiny::tags$hr(),

        shiny::actionButton(
          ns("btn_start"), "开始自动计算",
          class = "btn-success btn-block btn-lg",
          style = "font-size:16px; font-weight:bold;"
        ),

        shiny::tags$br(),
        shiny::verbatimTextOutput(ns("status_log"))
      ),

      # ── 右侧结果展示 ──
      shinydashboard::box(
        width = 8, status = "info", solidHeader = TRUE,
        title = shiny::tagList(shiny::icon("chart-line"), " AI 分析结果"),

        shiny::tabsetPanel(
          type = "tabs",

          shiny::tabPanel(
            shiny::tagList(shiny::icon("brain"), " AI 方案"),
            shiny::tags$div(style = "margin:12px;",
                            shiny::uiOutput(ns("plan_display"))
            )
          ),

          shiny::tabPanel(
            shiny::tagList(shiny::icon("table"), " 计算结果汇总"),
            DT::DTOutput(ns("results_table")),
            shiny::tags$br(),
            plotly::plotlyOutput(ns("results_plot"), height = "350px")
          ),

          shiny::tabPanel(
            shiny::tagList(shiny::icon("file-alt"), " AI 解读报告"),
            shiny::tags$div(
              style = "padding:16px; font-size:14px; line-height:1.8;",
              shiny::uiOutput(ns("ai_report"))
            )
          ),

          shiny::tabPanel(
            shiny::tagList(shiny::icon("download"), " 导出"),
            shiny::tags$div(style = "margin:12px;",
                            shiny::downloadButton(ns("download_all"), "下载全部结果(CSV)",
                                                  class = "btn-primary"),
                            shiny::tags$br(), shiny::tags$br(),
                            shiny::downloadButton(ns("download_report"), "下载AI报告(TXT)",
                                                  class = "btn-info")
            )
          )
        )
      )
    )
  )
}


mod_ai_pilot_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {

    `%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && nchar(a[1]) > 0) a else b

    # ── 响应式状态 ──
    ai_state <- shiny::reactiveValues(
      plan    = NULL,
      results = NULL,
      report  = NULL,
      log     = character(0)
    )

    add_log <- function(msg) {
      ai_state$log <- c(ai_state$log,
                        paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", msg))
    }

    output$status_log <- shiny::renderText({
      paste(ai_state$log, collapse = "\n")
    })

    # ────────────────────────────────────────────────────
    # 根据 provider 动态渲染 API Key 输入框
    # ────────────────────────────────────────────────────
    output$api_key_ui <- shiny::renderUI({
      ns <- session$ns
      prov <- input$ai_provider

      info <- switch(prov,
                     "deepseek"    = list(label = "DeepSeek API Key",
                                          url   = "https://platform.deepseek.com/api_keys",
                                          text  = "获取 DeepSeek Key →"),
                     "deepseek_r1" = list(label = "DeepSeek API Key",
                                          url   = "https://platform.deepseek.com/api_keys",
                                          text  = "获取 DeepSeek Key →"),
                     "openai"      = list(label = "OpenAI API Key",
                                          url   = "https://platform.openai.com/api-keys",
                                          text  = "获取 OpenAI Key →"),
                     "ollama"      = list(label = "Ollama 地址",
                                          url   = NULL,
                                          text  = NULL),
                     list(label = "API Key", url = NULL, text = NULL)
      )

      shiny::tagList(
        shiny::passwordInput(ns("api_key"), info$label,
                             value = "", width = "100%",
                             placeholder = "sk-..."),
        if (!is.null(info$url))
          shiny::tags$a(info$text, href = info$url, target = "_blank",
                        style = "font-size:12px; color:#1976d2;")
      )
    })

    # ────────────────────────────────────────────────────
    # 根据 provider 获取 base_url / model / api_key
    # ────────────────────────────────────────────────────
    get_ai_config <- function() {
      prov <- input$ai_provider
      key  <- input$api_key

      switch(prov,
             "deepseek" = list(
               base_url = "https://api.deepseek.com/v1",
               model    = "deepseek-chat",
               api_key  = if (nchar(key %||% "") > 0) key else Sys.getenv("DEEPSEEK_API_KEY")
             ),
             "deepseek_r1" = list(
               base_url = "https://api.deepseek.com/v1",
               model    = "deepseek-reasoner",
               api_key  = if (nchar(key %||% "") > 0) key else Sys.getenv("DEEPSEEK_API_KEY")
             ),
             "openai" = list(
               base_url = "https://api.openai.com/v1",
               model    = "gpt-4o-mini",
               api_key  = if (nchar(key %||% "") > 0) key else Sys.getenv("OPENAI_API_KEY")
             ),
             "ollama" = list(
               base_url = if (nchar(key %||% "") > 0) key else "http://localhost:11434/v1",
               model    = "qwen2.5:7b",
               api_key  = "ollama"
             ),
             list(base_url = "", model = "", api_key = "")
      )
    }

    # ────────────────────────────────────────────────────
    # 测试连接
    # ────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_test, {
      cfg <- get_ai_config()

      output$test_result <- shiny::renderText({
        tryCatch({
          result <- ai_call_llm(
            system_prompt = "你是助手。",
            user_prompt   = "回复OK",
            api_key       = cfg$api_key,
            model         = cfg$model,
            base_url      = cfg$base_url,
            max_tokens    = 10L
          )
          paste0("连接成功: ", substr(result, 1, 30))
        }, error = function(e) {
          paste0("连接失败: ", e$message)
        })
      })
    })

    # ────────────────────────────────────────────────────
    # 主流程：一键自动计算
    # ────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_start, {

      ai_state$log     <- character(0)
      ai_state$plan    <- NULL
      ai_state$results <- NULL
      ai_state$report  <- NULL

      # ── 1) 检查数据 ──
      add_log("检查数据...")
      cl <- rv$clean_list
      if (is.null(cl)) {
        add_log("未找到数据！请先在第一步导入数据。")
        shiny::showNotification("请先导入数据", type = "error")
        return()
      }
      add_log(paste0("✓ 找到 ", length(cl), " 个数据表"))

      # ── 2) 构建数据摘要 ──
      add_log("构建数据摘要...")
      data_summary <- ai_build_data_summary(cl)
      add_log("✓ 数据摘要已生成")

      # ── 3) 获取 AI 配置 ──
      provider <- input$ai_provider
      cfg      <- get_ai_config()

      # ── 4) 生成计算方案 ──
      if (provider == "rule_based") {
        add_log("使用规则引擎生成方案...")
        plan <- ai_rule_based_plan(cl)
      } else {
        provider_label <- switch(provider,
                                 "deepseek"    = paste0("DeepSeek-V3 (", cfg$model, ")"),
                                 "deepseek_r1" = paste0("DeepSeek-R1 (", cfg$model, ")"),
                                 "openai"      = paste0("OpenAI (", cfg$model, ")"),
                                 "ollama"      = paste0("Ollama (", cfg$model, ")"),
                                 provider
        )
        add_log(paste0("调用 ", provider_label, " 生成方案..."))

        plan <- tryCatch({
          ai_generate_plan(
            data_summary = data_summary,
            user_goal    = input$user_goal,
            api_key      = cfg$api_key,
            model        = cfg$model,
            base_url     = cfg$base_url
          )
        }, error = function(e) {
          add_log(paste0("⚠ AI 调用失败: ", e$message))
          add_log("回退到规则引擎...")
          ai_rule_based_plan(cl)
        })
      }

      ai_state$plan <- plan
      n_methods     <- length(plan$plans)
      add_log(paste0("✓ 方案生成完成，共 ", n_methods, " 个计算任务"))

      # ── 5) 执行计算 ──
      add_log("开始执行计算...")
      shiny::withProgress(message = "AI 自动计算中...", value = 0, {
        results <- ai_execute_all_plans(
          plan$plans, rv,
          progress_fn = function(value, message) {
            shiny::setProgress(value = value, message = message)
            add_log(message)
          }
        )
      })

      # 存入 rv
      for (method in names(results)) {
        r <- results[[method]]
        if (!is.null(r) && !isTRUE(r$error)) {
          rv$flux_current[[method]] <- r
        }
      }
      rv$flux_results  <- rv$flux_current
      ai_state$results <- results

      ok   <- sum(vapply(results, function(r) !is.null(r) && !isTRUE(r$error), logical(1)))
      fail <- n_methods - ok
      add_log(paste0("✓ 计算完成: ", ok, " 成功, ", fail, " 失败"))

      # ── 6) AI 解读报告 ──
      if (provider != "rule_based" && ok > 0) {
        add_log(paste0("调用 ", provider, " 生成解读报告..."))
        report <- tryCatch({
          ai_interpret_results(
            results      = results,
            data_summary = data_summary,
            api_key      = cfg$api_key,
            model        = cfg$model,
            base_url     = cfg$base_url
          )
        }, error = function(e) {
          add_log(paste0("⚠ AI 解读失败: ", e$message))
          ai_fallback_report(results)
        })
        ai_state$report <- report
        add_log("✓ 报告生成完成")
      } else if (ok > 0) {
        ai_state$report <- ai_fallback_report(results)
        add_log("✓ 规则引擎报告已生成")
      }

      add_log("全部流程完成！")
      shiny::showNotification("AI 自动计算完成！", type = "message", duration = 5)
    })

    # ────────────────────────────────────────────────────
    # 方案展示
    # ────────────────────────────────────────────────────
    output$plan_display <- shiny::renderUI({
      plan <- ai_state$plan
      if (is.null(plan)) {
        return(shiny::tags$p("尚未生成方案", style = "color:#999;"))
      }

      shiny::tagList(
        shiny::tags$div(
          style = "background:#fff3e0; padding:12px; border-radius:6px; margin-bottom:12px;",
          shiny::tags$h5("数据评估"),
          shiny::tags$p(plan$data_assessment %||% "")
        ),
        lapply(plan$plans, function(p) {
          shiny::tags$div(
            style = "border:1px solid #ddd; border-radius:6px; padding:10px; margin:6px 0;",
            shiny::tags$h5(shiny::icon("cog"), " ", toupper(p$method),
                           style = "color:#1976d2;"),
            shiny::tags$p(shiny::tags$b("指标: "), p$constituent,
                          " | QF: ", p$qf_sheet, " | WQ: ", p$wq_sheet),
            shiny::tags$p(shiny::tags$em(p$reason), style = "color:#666; font-size:12px;")
          )
        }),
        if (length(plan$warnings %||% list()) > 0)
          shiny::tags$div(
            style = "background:#fce4ec; padding:8px; border-radius:4px; margin-top:8px;",
            shiny::tags$b("⚠ 注意: "),
            shiny::tags$ul(lapply(plan$warnings, shiny::tags$li))
          )
      )
    })

    # ────────────────────────────────────────────────────
    # 结果汇总表
    # ────────────────────────────────────────────────────
    output$results_table <- DT::renderDataTable({
      res <- ai_state$results
      if (is.null(res) || length(res) == 0) {
        return(DT::datatable(data.frame(note = "暂无结果")))
      }

      rows <- lapply(names(res), function(m) {
        r <- res[[m]]
        if (is.null(r) || isTRUE(r$error)) {
          data.frame(method = m, total_flux = NA, mean_flux = NA,
                     days = 0, status = "失败", stringsAsFactors = FALSE)
        } else {
          data.frame(
            method     = m,
            total_flux = round(sum(r$daily$flux, na.rm = TRUE), 2),
            mean_flux  = round(mean(r$daily$flux, na.rm = TRUE), 4),
            days       = sum(is.finite(r$daily$flux)),
            status     = "成功",
            stringsAsFactors = FALSE
          )
        }
      })
      tbl <- do.call(rbind, rows)
      names(tbl) <- c("方法", "总通量(kg)", "日均通量(kg/d)", "有效天数", "状态")
      DT::datatable(tbl, rownames = FALSE, options = list(dom = "t"))
    })

    # ────────────────────────────────────────────────────
    # 结果对比图
    # ────────────────────────────────────────────────────
    output$results_plot <- plotly::renderPlotly({
      res <- ai_state$results
      if (is.null(res)) return(plotly::plot_ly())

      dfs <- lapply(names(res), function(m) {
        r <- res[[m]]
        if (is.null(r) || isTRUE(r$error) || is.null(r$daily)) return(NULL)
        data.frame(date = as.Date(r$daily$date),
                   flux = r$daily$flux, method = m,
                   stringsAsFactors = FALSE)
      })
      dd <- do.call(rbind, Filter(Negate(is.null), dfs))
      if (is.null(dd) || nrow(dd) == 0) return(plotly::plot_ly())

      plotly::plot_ly(dd, x = ~date, y = ~flux, color = ~method,
                      type = "scatter", mode = "lines") |>
        plotly::layout(title = "AI 自动计算 — 多方法通量对比",
                       xaxis = list(title = "日期"),
                       yaxis = list(title = "通量 (kg/d)"))
    })

    # ────────────────────────────────────────────────────
    # AI 报告
    # ────────────────────────────────────────────────────
    output$ai_report <- shiny::renderUI({
      report <- ai_state$report
      if (is.null(report)) {
        return(shiny::tags$p("AI 报告尚未生成", style = "color:#999;"))
      }
      shiny::HTML(gsub("\n", "<br/>", report))
    })

    # ────────────────────────────────────────────────────
    # 下载
    # ────────────────────────────────────────────────────
    output$download_all <- shiny::downloadHandler(
      filename = function() paste0("AI_flux_results_", Sys.Date(), ".csv"),
      content = function(file) {
        res <- ai_state$results
        dfs <- lapply(names(res), function(m) {
          r <- res[[m]]
          if (is.null(r) || isTRUE(r$error) || is.null(r$daily)) return(NULL)
          d <- r$daily; d$method <- m; d
        })
        dd <- do.call(rbind, Filter(Negate(is.null), dfs))
        utils::write.csv(if (is.null(dd)) data.frame() else dd, file, row.names = FALSE)
      }
    )

    output$download_report <- shiny::downloadHandler(
      filename = function() paste0("AI_report_", Sys.Date(), ".txt"),
      content = function(file) {
        writeLines(ai_state$report %||% "无报告", file)
      }
    )
  })
}
