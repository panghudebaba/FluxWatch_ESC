`%||%` <- function(a, b) if (!is.null(a) && nzchar(a)) a else b

# =====================================================================
# fct_report.R
# =====================================================================


# 根据文件扩展名自动选择读取方式
# 返回 list(df, sheets)，sheets 仅 xlsx/xls 有值
.read_uploaded_table <- function(path, filename, sheet = NULL) {
  ext <- tolower(tools::file_ext(filename))
  tryCatch({
    switch(ext,
           csv = {
             df <- utils::read.csv(path, stringsAsFactors = FALSE,
                                   fileEncoding = "UTF-8-BOM", check.names = FALSE)
             list(df = df, sheets = NULL)
           },
           tsv = {
             df <- utils::read.delim(path, stringsAsFactors = FALSE,
                                     fileEncoding = "UTF-8-BOM", check.names = FALSE)
             list(df = df, sheets = NULL)
           },
           xls = ,
           xlsx = {
             if (!requireNamespace("readxl", quietly = TRUE))
               stop("请先安装 readxl 包：install.packages('readxl')")
             sheets <- readxl::excel_sheets(path)
             target <- if (!is.null(sheet) && sheet %in% sheets) sheet else sheets[[1]]
             df <- as.data.frame(
               readxl::read_excel(path, sheet = target, .name_repair = "unique")
             )
             list(df = df, sheets = sheets)
           },
           stop(sprintf("不支持的文件格式：.%s", ext))
    )
  }, error = function(e) {
    message("读取上传表格失败：", conditionMessage(e))
    NULL
  })
}




#' Render the FluxWatch Rmd report
#'
#' @param file   Target file path from downloadHandler
#' @param format One of "html", "docx", "pdf"
#' @param params Named list built by report_build_params()
report_render <- function(file, format, params) {

  # 已安装时用 system.file，开发期用 here 回退
  rmd_path <- system.file("rmd", "fluxwatch_report.Rmd",
                          package = "FluxWatch")
  if (!nzchar(rmd_path)) {
    rmd_path <- here::here("inst", "rmd", "fluxwatch_report.Rmd")
  }

  if (!file.exists(rmd_path)) {
    stop(
      "找不到报告模板：inst/rmd/fluxwatch_report.Rmd\n",
      "请确认文件存在，重新运行 devtools 的 load_all()。"
    )
  }

  tmp_dir <- tempfile(pattern = "fw_render_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  fmt <- switch(format,
                html = rmarkdown::html_document(
                  toc = TRUE, toc_float = TRUE, theme = "flatly"),
                pdf  = rmarkdown::pdf_document(
                  latex_engine = "xelatex", toc = TRUE),
                rmarkdown::word_document(
                  toc = TRUE, toc_depth = 3, fig_caption = TRUE)
  )

  rmarkdown::render(
    input             = rmd_path,
    output_format     = fmt,
    output_file       = file,
    output_dir        = dirname(file),
    intermediates_dir = tmp_dir,
    knit_root_dir     = tmp_dir,
    params            = params,
    envir             = new.env(parent = globalenv()),
    quiet             = TRUE
  )
}


#' Return path to Word reference.docx, or NULL
report_word_reference <- function() {
  ref <- system.file("rmd", "reference.docx", package = "FluxWatch")
  if (!nzchar(ref)) ref <- file.path("inst", "rmd", "reference.docx")
  if (file.exists(ref)) ref else NULL
}


#' Build the full params list from Shiny inputs + reactive values
#'
#' @param input Shiny input object (inside moduleServer, already namespaced)
#' @param rv    reactiveValues with clean_df, flux_df, design_df
report_build_params <- function(input, rv) {
  list(
    report_period         = input$report_period,
    report_author         = input$report_author,   # 原来是 author = ...
    project_name          = input$project_name,
    waterbody_name        = input$waterbody_name,
    basin_name            = input$basin_name,
    administrative_region = input$administrative_region,
    monitoring_sections   = input$monitoring_sections,
    indicators            = input$indicators,
    calculation_methods   = input$calculation_methods,
    sec_1_1_1 = input$sec_1_1_1,
    sec_1_1_2 = input$sec_1_1_2,
    sec_1_1_3 = input$sec_1_1_3,
    sec_1_2_1 = input$sec_1_2_1,
    sec_1_2_2 = input$sec_1_2_2,
    sec_1_2_3 = input$sec_1_2_3,
    sec_1_2_4 = input$sec_1_2_4,
    sec_1_2_5 = input$sec_1_2_5,
    sec_1_3_1 = input$sec_1_3_1,
    sec_1_3_2 = input$sec_1_3_2,
    sec_1_3_3 = input$sec_1_3_3,
    sec_1_3_4 = input$sec_1_3_4,
    sec_1_4_1 = input$sec_1_4_1,
    sec_1_4_2 = input$sec_1_4_2,
    sec_1_4_3 = input$sec_1_4_3,
    sec_1_4_4 = input$sec_1_4_4,
    sec_2_1_1 = input$sec_2_1_1,
    sec_2_1_2 = input$sec_2_1_2,
    sec_2_1_3 = input$sec_2_1_3,
    sec_2_2_1 = input$sec_2_2_1,
    sec_2_2_2 = input$sec_2_2_2,
    sec_2_3_1 = input$sec_2_3_1,
    sec_2_3_2 = input$sec_2_3_2,
    sec_2_3_3 = input$sec_2_3_3,
    sec_3_1_1 = input$sec_3_1_1,
    sec_3_1_2 = input$sec_3_1_2,
    sec_3_1_3 = input$sec_3_1_3,
    sec_3_2   = input$sec_3_2,
    sec_3_3   = input$sec_3_3,
    sec_4_1_1 = input$sec_4_1_1,
    sec_4_1_2 = input$sec_4_1_2,
    sec_4_1_3 = input$sec_4_1_3,
    sec_4_1_4 = input$sec_4_1_4,
    sec_4_2_1 = input$sec_4_2_1,
    sec_4_2_2 = input$sec_4_2_2,
    sec_4_2_3 = input$sec_4_2_3,
    sec_4_3_1 = input$sec_4_3_1,
    sec_4_3_2 = input$sec_4_3_2,
    sec_4_3_3 = input$sec_4_3_3,
    sec_4_4_1 = input$sec_4_4_1,
    sec_4_4_2 = input$sec_4_4_2,
    sec_4_4_3 = input$sec_4_4_3,
    sec_4_5_1 = input$sec_4_5_1,
    sec_4_5_2 = input$sec_4_5_2,
    sec_4_5_3 = input$sec_4_5_3,
    sec_5_1   = input$sec_5_1,
    sec_5_2   = input$sec_5_2,
    sec_5_3   = input$sec_5_3,
    sec_6_1   = input$sec_6_1,
    sec_6_2_1 = input$sec_6_2_1,
    sec_6_2_2 = input$sec_6_2_2,
    sec_6_3   = input$sec_6_3,
    sec_6_4   = input$sec_6_4,
    clean_df  = rv$clean_df,
    flux_df   = rv$flux_df,
    design_df = rv$design_df
    # section_inserts 由 server 单独追加，不在这里
  )
}




# ── 图表插入 helpers ──────────────────────────────────────────────────

#' 生成预置图对象（供 modal 预览和 Rmd 渲染）
#'
#' @param plot_type  字符，图表类型标识
#' @param flux_df    通量数据框，需含 date / flux / month 等列
#' @param clean_df   水质数据框
#' @return ggplot 对象，失败时返回 NULL
report_build_plot <- function(plot_type, flux_df = NULL, clean_df = NULL) {
  library(ggplot2)

  switch(plot_type,

         "daily_flux_bar" = {
           req_cols <- c("date", "flux")
           if (is.null(flux_df) || !all(req_cols %in% names(flux_df))) return(NULL)
           ggplot(flux_df, aes(x = date, y = flux)) +
             geom_col(fill = "#e67e22", alpha = 0.85) +
             labs(x = NULL, y = "通量 / (t·d⁻¹)", title = "日通量过程") +
             theme_minimal(base_size = 11)
         },

         "cumulative_flux_line" = {
           req_cols <- c("date", "flux")
           if (is.null(flux_df) || !all(req_cols %in% names(flux_df))) return(NULL)
           df <- flux_df
           df$cumulative <- cumsum(ifelse(is.na(df$flux), 0, df$flux))
           ggplot(df, aes(x = date, y = cumulative)) +
             geom_line(color = "#27ae60", linewidth = 1.2) +
             geom_area(fill = "#27ae60", alpha = 0.15) +
             labs(x = NULL, y = "累积通量 / t", title = "累积通量过程") +
             theme_minimal(base_size = 11)
         },

         "monthly_flux_bar" = {
           req_cols <- c("month", "flux")
           if (is.null(flux_df) || !all(req_cols %in% names(flux_df))) return(NULL)
           mdf <- aggregate(flux ~ month, data = flux_df, FUN = sum, na.rm = TRUE)
           ggplot(mdf, aes(x = factor(month), y = flux)) +
             geom_col(fill = "#3498db", alpha = 0.85) +
             labs(x = "月份", y = "月通量 / t", title = "月通量分配") +
             theme_minimal(base_size = 11)
         },

         "conc_timeseries" = {
           req_cols <- c("date", "conc")
           if (is.null(clean_df) || !all(req_cols %in% names(clean_df))) return(NULL)
           ggplot(clean_df, aes(x = date, y = conc)) +
             geom_line(color = "#8e44ad", linewidth = 0.9) +
             geom_point(color = "#8e44ad", size = 1.5) +
             labs(x = NULL, y = "浓度 / (mg·L⁻¹)", title = "浓度时间序列") +
             theme_minimal(base_size = 11)
         },

         NULL  # 未知类型返回 NULL
  )
}


#' 在 Rmd chunk 中渲染某节的所有插入项
#'
#' 调用方式：在每个章节末尾的 chunk 中
#'   render_section_inserts(params$section_inserts, "rpt_ch1")
#'
#' @param inserts  params$section_inserts，命名列表
#' @param sec_id   章节锚点 id 字符串
render_section_inserts <- function(inserts, sec_id) {
  if (is.null(inserts) || length(inserts) == 0) return(invisible(NULL))
  items <- inserts[[sec_id]]
  if (is.null(items) || length(items) == 0) return(invisible(NULL))

  for (item in items) {
    if (item$type == "table") {
      # 题注通过 kable caption 参数传入，Word 输出识别为表题注
      print(knitr::kable(item$data, caption = item$caption,
                         booktabs = TRUE, longtable = FALSE))
      cat("\n\n")

    } else if (item$type == "figure" && !is.null(item$plot)) {
      # 动态设置当前 chunk 的 fig.cap，使 Word/HTML 输出带题注
      knitr::opts_current$set(fig.cap = item$caption,
                              fig.width = 7, fig.height = 3.5)
      print(item$plot)
      cat("\n\n")
    }
  }
}
