# =====================================================================
# mod_report_ui.R
# =====================================================================

`%||%` <- function(a, b) if (!is.null(a) && nzchar(a)) a else b

.ta <- function(id, label, placeholder = "", rows = 3) {
  shiny::textAreaInput(id, label, rows = rows, placeholder = placeholder,
                       width = "100%")
}

.sec_h4 <- function(anchor, icon_name, text) {
  shiny::tags$h4(
    id    = anchor,
    style = "color:#3c8dbc; border-bottom:2px solid #3c8dbc;
             padding-bottom:6px; scroll-margin-top:8px;",
    shiny::icon(icon_name), paste0(" ", text)
  )
}

.sec_h4_green <- function(anchor, icon_name, text) {
  shiny::tags$h4(
    id    = anchor,
    style = "color:#00a65a; border-bottom:2px solid #00a65a;
             padding-bottom:6px; margin-top:4px; scroll-margin-top:8px;",
    shiny::icon(icon_name), paste0(" ", text)
  )
}

.nav_item <- function(anchor, label, is_sub = FALSE) {
  shiny::tags$li(
    style = if (is_sub) "padding-left:12px;" else "",
    shiny::tags$a(
      href    = "javascript:void(0);",
      onclick = sprintf(
        "(function(){
           var c=document.getElementById('rpt_scroll_container');
           var t=document.getElementById('%s');
           if(c&&t) c.scrollTop=t.offsetTop-c.offsetTop-8;
         })();",
        anchor
      ),
      style = paste0(
        "display:block; padding:5px 16px; font-size:",
        if (is_sub) "12px" else "13px", ";",
        "color:#333; text-decoration:none; cursor:pointer;",
        if (!is_sub) "font-weight:600;" else ""
      ),
      label
    )
  )
}

# ── 章节插入按钮 + 内联预览占位符 ────────────────────────────────────
.sec_ins_block <- function(ns, sec_id) {
  shiny::tagList(
    shiny::tags$div(
      style = "text-align:right; margin: -4px 0 4px;",
      shiny::tags$button(
        class   = "btn btn-warning btn-xs",
        style   = "color:#fff; opacity:0.85;",
        onclick = sprintf(
          "Shiny.setInputValue('%s','%s',{priority:'event'});",
          ns("trigger_insert"), sec_id
        ),
        shiny::icon("plus-circle"), " 插入图/表"
      )
    ),
    shiny::uiOutput(ns(paste0("sec_preview_", sec_id)))
  )
}

# ── 插入图表 Modal ────────────────────────────────────────────────────
insert_modal <- function(ns, sec_label = "") {
  shiny::modalDialog(
    title     = shiny::tagList(
      shiny::icon("plus-circle"),
      sprintf(" 插入图 / 表　→　%s", sec_label)
    ),
    size      = "m",
    easyClose = TRUE,
    footer = shiny::tagList(
      shiny::modalButton("取消"),
      shiny::actionButton(ns("insert_confirm"), "确认插入",
                          class = "btn-success",
                          icon  = shiny::icon("check"))
    ),
    shiny::fluidRow(
      shiny::column(6,
                    shiny::radioButtons(
                      ns("insert_type"), "类型",
                      choices  = c("图 Figure" = "figure", "表 Table" = "table"),
                      inline   = TRUE, selected = "figure"
                    ),
                    shiny::textInput(
                      ns("insert_caption"),
                      "题注（编号自动生成，只需填写说明文字）",
                      placeholder = "如：各断面月通量分配柱状图",
                      width = "100%"
                    )
      ),
      shiny::column(6,

                    # ── 图片区块 ──────────────────────────────────────────────
                    shiny::conditionalPanel(
                      condition = sprintf("input['%s'] === 'figure'", ns("insert_type")),
                      shiny::radioButtons(
                        ns("insert_fig_source"), "图片来源",
                        choices  = c("应用计算图表" = "computed", "上传图片文件" = "upload"),
                        inline   = TRUE, selected = "computed"
                      ),
                      shiny::conditionalPanel(
                        condition = sprintf("input['%s'] === 'computed'", ns("insert_fig_source")),
                        shiny::selectInput(
                          ns("insert_plot_type"), "图表类型",
                          choices = c(
                            "日通量柱状图"   = "daily_flux_bar",
                            "累积通量折线图" = "cumulative_flux_line",
                            "月通量分配图"   = "monthly_flux_bar",
                            "浓度时间序列图" = "conc_timeseries"
                          ), width = "100%"
                        ),
                        shiny::tags$p(class = "text-muted", style = "font-size:12px;",
                                      shiny::icon("info-circle"), " 数据来自当前已计算结果。")
                      ),
                      shiny::conditionalPanel(
                        condition = sprintf("input['%s'] === 'upload'", ns("insert_fig_source")),
                        shiny::fileInput(
                          ns("insert_image_upload"), "选择图片文件",
                          accept      = c("image/png","image/jpeg","image/gif",
                                          "image/bmp","image/tiff","application/pdf"),
                          buttonLabel = shiny::tagList(shiny::icon("upload"), " 浏览"),
                          placeholder = "PNG / JPG / GIF / BMP / TIFF / PDF",
                          width       = "100%"
                        ),
                        shiny::uiOutput(ns("upload_preview"))
                      )
                    ),

                    # ── 表格区块 ──────────────────────────────────────────────
                    shiny::conditionalPanel(
                      condition = sprintf("input['%s'] === 'table'", ns("insert_type")),
                      shiny::radioButtons(
                        ns("insert_tbl_source"), "数据来源",
                        choices  = c("应用计算数据" = "computed", "上传文件" = "upload"),
                        inline   = TRUE, selected = "computed"
                      ),
                      shiny::conditionalPanel(
                        condition = sprintf("input['%s'] === 'computed'", ns("insert_tbl_source")),
                        shiny::selectInput(
                          ns("insert_table_src"), "选择数据集",
                          choices = c(
                            "水质清洗数据" = "clean_df",
                            "通量计算结果" = "flux_df",
                            "方案计算结果" = "design_df"
                          ), width = "100%"
                        ),
                        shiny::uiOutput(ns("insert_col_selector"))
                      ),
                      shiny::conditionalPanel(
                        condition = sprintf("input['%s'] === 'upload'", ns("insert_tbl_source")),
                        shiny::fileInput(
                          ns("insert_table_upload"), "选择表格文件",
                          accept      = c(
                            "text/csv", "text/plain",
                            "application/vnd.ms-excel",
                            "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
                            ".csv", ".tsv", ".xls", ".xlsx"
                          ),
                          buttonLabel = shiny::tagList(shiny::icon("upload"), " 浏览"),
                          placeholder = "CSV / TSV / XLS / XLSX",
                          width       = "100%"
                        ),
                        shiny::uiOutput(ns("upload_tbl_col_selector"))
                      )
                    )
      )
    )
  )
}


# ── UI 主函数 ──────────────────────────────────────────────────────────
mod_report_ui <- function(id) {
  ns <- shiny::NS(id)

  shinydashboard::tabItem(
    tabName = "report",
    shiny::fluidRow(

      # ── 报告填写区（全宽）──────────────────────────────────────
      shiny::column(
        width = 12,
        shinydashboard::box(
          width = NULL, status = "success", solidHeader = TRUE,
          title = shiny::tagList(
            shiny::icon("file-alt"), " 研究报告填写",
            shiny::tags$div(
              class = "dropdown",
              style = "float:right; margin-top:-2px;",
              shiny::tags$button(
                class           = "btn btn-default btn-xs dropdown-toggle",
                `data-toggle`   = "dropdown",
                `aria-expanded` = "false",
                style = "background:rgba(255,255,255,0.2); color:#fff;
                         border-color:rgba(255,255,255,0.4);",
                shiny::icon("list-ul"), " 章节导航 ",
                shiny::tags$span(class = "caret")
              ),
              shiny::tags$ul(
                class = "dropdown-menu dropdown-menu-right",
                style = "min-width:160px; padding:4px 0;",
                .nav_item("rpt_cover",    "📋 封面信息"),
                shiny::tags$li(class = "divider"),
                .nav_item("rpt_ch1",      "一、概况"),
                .nav_item("rpt_ch2",      "二、水量"),
                .nav_item("rpt_ch3",      "三、水质"),
                .nav_item("rpt_ch4",      "四、通量"),
                .nav_item("rpt_ch5",      "五、年际变化"),
                .nav_item("rpt_ch6",      "六、主要结论"),
                shiny::tags$li(class = "divider"),
                .nav_item("rpt_generate", "🚀 生成报告")
              )
            )
          ),

          shiny::tags$div(
            id    = "rpt_scroll_container",
            style = "max-height:82vh; overflow-y:auto; padding-right:8px;",

            # ══ 封面信息 ═══════════════════════════
            .sec_h4_green("rpt_cover", "id-card", "封面信息"),
            shiny::fluidRow(
              shiny::column(6,
                            shiny::textInput(ns("report_period"), "报告期",
                                             placeholder = "YYYY年MM月—YYYY年MM月"),
                            shiny::textInput(ns("report_author"),  "编制单位/编制人"),
                            shiny::textInput(ns("project_name"),   "项目名称"),
                            shiny::textInput(ns("waterbody_name"), "水体名称")
              ),
              shiny::column(6,
                            shiny::textInput(ns("basin_name"),            "所属流域/河流水系"),
                            shiny::textInput(ns("administrative_region"), "行政区划"),
                            shiny::textInput(ns("monitoring_sections"),
                                             "监测断面名称", placeholder = "多个断面用逗号分隔"),
                            shiny::textInput(ns("indicators"),
                                             "监测项目", placeholder = "如：TN、TP、COD"),
                            shiny::textInput(ns("calculation_methods"),
                                             "通量计算方法", placeholder = "如：平均浓度法、内插法")
              )
            ),
            shiny::tags$hr(),

            # ══ 一、概况 ════════════════════════════
            .sec_h4("rpt_ch1", "info-circle", "一、概况"),
            shiny::tags$h5("1.1 基本情况"),
            .ta(ns("sec_1_1_1"), "1.1.1 监测目的与任务来源",
                "说明目的、任务来源、工作依据、服务对象及报告期范围。"),
            .sec_ins_block(ns, "rpt_sec_1_1_1"),

            .ta(ns("sec_1_1_2"), "1.1.2 水体基本特征",
                "说明水体名称、所属河流水系、流域面积、地理位置等。"),
            .sec_ins_block(ns, "rpt_sec_1_1_2"),

            .ta(ns("sec_1_1_3"), "1.1.3 水体功能及主要管理目标",
                "说明功能定位、水功能区划、水质目标、污染物控制目标等。"),
            .sec_ins_block(ns, "rpt_sec_1_1_3"),

            shiny::tags$h5("1.2 监测方案"),
            .ta(ns("sec_1_2_1"), "1.2.1 监测断面布设情况",
                "说明断面数量、名称、布设位置、控制范围及布设依据。"),
            .sec_ins_block(ns, "rpt_sec_1_2_1"),

            .ta(ns("sec_1_2_2"), "1.2.2 监测项目",
                "说明纳入通量计算的水质指标、水量指标及辅助指标。"),
            .sec_ins_block(ns, "rpt_sec_1_2_2"),

            .ta(ns("sec_1_2_3"), "1.2.3 监测方式",
                "说明人工采样、自动监测、走航监测等方式及样品处理方法。"),
            .sec_ins_block(ns, "rpt_sec_1_2_3"),

            .ta(ns("sec_1_2_4"), "1.2.4 监测频率",
                "说明各断面各项目的监测频率，包括常规及加密监测频率。"),
            .sec_ins_block(ns, "rpt_sec_1_2_4"),

            .ta(ns("sec_1_2_5"), "1.2.5 本报告期内监测情况",
                "说明实际监测次数、时间分布、覆盖情况及与计划的差异。"),
            .sec_ins_block(ns, "rpt_sec_1_2_5"),

            shiny::tags$h5("1.3 数据资料说明"),
            .ta(ns("sec_1_3_1"), "1.3.1 流量数据来源与说明",
                "说明流量数据来源、数据类型、时间尺度、单位及质量状况。"),
            .sec_ins_block(ns, "rpt_sec_1_3_1"),

            .ta(ns("sec_1_3_2"), "1.3.2 水质数据来源与说明",
                "说明水质数据来源、监测指标、分析方法及使用范围。"),
            .sec_ins_block(ns, "rpt_sec_1_3_2"),

            .ta(ns("sec_1_3_3"), "1.3.3 数据缺失情况及插补说明",
                "说明缺失情况、缺失时段、插补方法及插补结果适用性。"),
            .sec_ins_block(ns, "rpt_sec_1_3_3"),

            .ta(ns("sec_1_3_4"), "1.3.4 数据质量控制情况",
                "说明数据审核、异常值识别、质控措施及最终入库规则。"),
            .sec_ins_block(ns, "rpt_sec_1_3_4"),

            shiny::tags$h5("1.4 计算方案说明"),
            .ta(ns("sec_1_4_1"), "1.4.1 通量计算方法选择依据",
                "说明方法选择原则、适用条件、数据要求及方法假设。"),
            .sec_ins_block(ns, "rpt_sec_1_4_1"),

            .ta(ns("sec_1_4_2"), "1.4.2 空间配准方案",
                "说明水质断面与流量断面的空间对应关系及关键参数。"),
            .sec_ins_block(ns, "rpt_sec_1_4_2"),

            .ta(ns("sec_1_4_3"), "1.4.3 时间插值方案",
                "说明数据时间匹配方法、插值步长及 RMSE 等误差评价。"),
            .sec_ins_block(ns, "rpt_sec_1_4_3"),

            .ta(ns("sec_1_4_4"), "1.4.4 特殊情景处理方案",
                "说明潮汐、往复流、断流、突发事件等特殊情景的处理方案。"),
            .sec_ins_block(ns, "rpt_sec_1_4_4"),

            shiny::tags$hr(),

            # ══ 二、水量 ════════════════════════════
            .sec_h4("rpt_ch2", "water", "二、水量状况分析"),
            shiny::tags$h5("2.1 水雨情"),
            .ta(ns("sec_2_1_1"), "2.1.1 降水量",
                "说明报告期降水总量、时空分布及与多年均值的比较。"),
            .sec_ins_block(ns, "rpt_sec_2_1_1"),

            .ta(ns("sec_2_1_2"), "2.1.2 气温、蒸发",
                "说明气温、蒸发量变化特征及其对水量过程的影响。"),
            .sec_ins_block(ns, "rpt_sec_2_1_2"),

            .ta(ns("sec_2_1_3"), "2.1.3 主要洪水、干旱、突发事件记录",
                "说明主要事件发生时间、影响范围及水文响应。"),
            .sec_ins_block(ns, "rpt_sec_2_1_3"),

            shiny::tags$h5("2.2 水量总体特征"),
            .ta(ns("sec_2_2_1"), "2.2.1 报告期总径流量/出入湖（库）总水量",
                "说明总径流量、入/出湖水量及与多年均值的比较。"),
            .sec_ins_block(ns, "rpt_sec_2_2_1"),

            .ta(ns("sec_2_2_2"), "2.2.2 水量年内分配特征",
                "说明汛期与非汛期、各月份水量分配特征及主要影响因素。"),
            .sec_ins_block(ns, "rpt_sec_2_2_2"),

            shiny::tags$h5("2.3 分断面/分区域水量分配"),
            .ta(ns("sec_2_3_1"), "2.3.1 各监测断面水量分配",
                "说明各断面水量、占总水量比例及主要变化特征。"),
            .sec_ins_block(ns, "rpt_sec_2_3_1"),

            .ta(ns("sec_2_3_2"), "2.3.2 分行政区/分水资源分区水量分配",
                "说明不同区域水量分配情况、贡献比例及空间差异。"),
            .sec_ins_block(ns, "rpt_sec_2_3_2"),

            .ta(ns("sec_2_3_3"), "2.3.3 净入（出）湖水量分析（湖库适用）",
                "说明净入/出湖水量计算结果及对蓄泄过程的影响。"),
            .sec_ins_block(ns, "rpt_sec_2_3_3"),

            shiny::tags$hr(),

            # ══ 三、水质 ════════════════════════════
            .sec_h4("rpt_ch3", "flask", "三、水质状况分析"),
            shiny::tags$h5("3.1 总体水质现状"),
            .ta(ns("sec_3_1_1"), "3.1.1 各监测断面主要项目浓度均值及水质类别评价",
                "说明各断面主要指标浓度均值、最大/最小值及水质类别。"),
            .sec_ins_block(ns, "rpt_sec_3_1_1"),

            .ta(ns("sec_3_1_2"), "3.1.2 与水质目标/评价标准的比较",
                "说明各断面各指标与水质目标的比较结果及达标率。"),
            .sec_ins_block(ns, "rpt_sec_3_1_2"),

            .ta(ns("sec_3_1_3"), "3.1.3 主要超标项目及超标倍数",
                "说明主要超标项目、超标断面、超标时段及可能原因。"),
            .sec_ins_block(ns, "rpt_sec_3_1_3"),

            .ta(ns("sec_3_2"), "3.2 水质时间变化特征", rows = 4,
                "说明月际变化、季节变化、汛期与非汛期差异及长期变化特征。"),
            .sec_ins_block(ns, "rpt_sec_3_2"),

            .ta(ns("sec_3_3"), "3.3 水质空间分布特征", rows = 4,
                "说明各断面、各河段水质水平的空间差异及重点污染区域。"),
            .sec_ins_block(ns, "rpt_sec_3_3"),

            shiny::tags$hr(),

            # ══ 四、物质通量 ════════════════════════
            .sec_h4("rpt_ch4", "chart-bar", "四、物质通量结果分析"),
            shiny::tags$h5("4.1 通量计算过程说明"),
            .ta(ns("sec_4_1_1"), "4.1.1 各断面实际采用计算方法说明",
                "说明各断面各指标实际采用的通量计算方法及方法差异。"),
            .sec_ins_block(ns, "rpt_sec_4_1_1"),

            .ta(ns("sec_4_1_2"), "4.1.2 空间配准情况",
                "说明实际配准情景类别、配准公式及关键参数取值。"),
            .sec_ins_block(ns, "rpt_sec_4_1_2"),

            .ta(ns("sec_4_1_3"), "4.1.3 时间插值情况",
                "说明插值方法、RMSE 等误差评价指标及插值可靠性。"),
            .sec_ins_block(ns, "rpt_sec_4_1_3"),

            .ta(ns("sec_4_1_4"), "4.1.4 特殊情景处理情况",
                "说明潮汐、往复流、断流、突发污染等的实际处理方式。"),
            .sec_ins_block(ns, "rpt_sec_4_1_4"),

            shiny::tags$h5("4.2 物质通量"),
            .ta(ns("sec_4_2_1"), "4.2.1 各断面日/月/水期/年通量汇总",
                "说明各断面污染物通量结果、统计口径和单位。"),
            .sec_ins_block(ns, "rpt_sec_4_2_1"),

            .ta(ns("sec_4_2_2"), "4.2.2 入/出湖（库）总通量、净通量（湖库适用）",
                "说明入/出湖总通量、净通量及时段变化特征。"),
            .sec_ins_block(ns, "rpt_sec_4_2_2"),

            .ta(ns("sec_4_2_3"), "4.2.3 各污染物指标通量汇总",
                "按指标汇总日、月、汛期、年通量结果及各时间尺度贡献。"),
            .sec_ins_block(ns, "rpt_sec_4_2_3"),

            shiny::tags$h5("4.3 通量年内分配特征"),
            .ta(ns("sec_4_3_1"), "4.3.1 通量月际变化过程",
                "说明各指标月通量变化、峰值月份及月际差异。"),
            .sec_ins_block(ns, "rpt_sec_4_3_1"),

            .ta(ns("sec_4_3_2"), "4.3.2 汛期与非汛期通量对比",
                "说明汛期/非汛期通量占全年比例及水量、浓度对分配的影响。"),
            .sec_ins_block(ns, "rpt_sec_4_3_2"),

            .ta(ns("sec_4_3_3"), "4.3.3 典型事件期通量（如有）",
                "说明暴雨径流、洪水、突发事件期间通量变化及占比。"),
            .sec_ins_block(ns, "rpt_sec_4_3_3"),

            shiny::tags$h5("4.4 通量空间分配"),
            .ta(ns("sec_4_4_1"), "4.4.1 各断面通量贡献",
                "说明各断面通量贡献、占总通量比例及重点断面排序。"),
            .sec_ins_block(ns, "rpt_sec_4_4_1"),

            .ta(ns("sec_4_4_2"), "4.4.2 分行政区通量分配",
                "说明不同行政区污染物通量贡献及地区间差异。"),
            .sec_ins_block(ns, "rpt_sec_4_4_2"),

            .ta(ns("sec_4_4_3"), "4.4.3 分水资源分区通量分配（如适用）",
                "说明不同水资源分区通量分配及重点控制分区。"),
            .sec_ins_block(ns, "rpt_sec_4_4_3"),

            shiny::tags$h5("4.5 净通量分析（湖库适用）"),
            .ta(ns("sec_4_5_1"), "4.5.1 净入（出）湖（库）通量计算结果",
                "说明净通量结果、计算口径及年内变化。"),
            .sec_ins_block(ns, "rpt_sec_4_5_1"),

            .ta(ns("sec_4_5_2"), "4.5.2 湖库水体蓄积量变化分析",
                "说明污染物蓄积量变化、输入输出差异及转化过程。"),
            .sec_ins_block(ns, "rpt_sec_4_5_2"),

            .ta(ns("sec_4_5_3"), "4.5.3 封闭/半封闭湖库外源通量估算结果",
                "说明外源通量估算方法、结果及不确定性。"),
            .sec_ins_block(ns, "rpt_sec_4_5_3"),

            shiny::tags$hr(),

            # ══ 五、年际变化 ════════════════════════
            .sec_h4("rpt_ch5", "chart-line", "五、年际变化分析"),
            .ta(ns("sec_5_1"), "5.1 历年水量变化", rows = 4,
                "说明历年水量变化过程、趋势、波动幅度及主要驱动因素。"),
            .sec_ins_block(ns, "rpt_sec_5_1"),

            .ta(ns("sec_5_2"), "5.2 历年水质变化", rows = 4,
                "说明历年主要水质指标变化趋势及水质改善/恶化特征。"),
            .sec_ins_block(ns, "rpt_sec_5_2"),

            .ta(ns("sec_5_3"), "5.3 历年通量变化", rows = 4,
                "说明历年物质通量变化趋势及与治理措施/水文条件的关系。"),
            .sec_ins_block(ns, "rpt_sec_5_3"),

            shiny::tags$hr(),

            # ══ 六、主要结论 ════════════════════════
            .sec_h4("rpt_ch6", "check-circle", "六、主要结论"),
            .ta(ns("sec_6_1"),   "6.1 通量时空分布特征总结", rows = 4,
                "补充通量总量、主要贡献时段、重点贡献区域及综合判断。"),
            .sec_ins_block(ns, "rpt_sec_6_1"),

            .ta(ns("sec_6_2_1"), "6.2.1 通量贡献突出的断面/区域",
                "说明通量贡献突出的断面/区域、超标指标及重点管控建议。"),
            .sec_ins_block(ns, "rpt_sec_6_2_1"),

            .ta(ns("sec_6_2_2"), "6.2.2 与目标通量偏差较大的断面/指标",
                "说明偏差较大的断面、指标、偏差程度及原因分析。"),
            .sec_ins_block(ns, "rpt_sec_6_2_2"),

            .ta(ns("sec_6_3"),   "6.3 年际变化趋势判断", rows = 4,
                "趋势判断（改善/恶化/持平）、依据及与治理目标对照结果。"),
            .sec_ins_block(ns, "rpt_sec_6_3"),

            .ta(ns("sec_6_4"),   "6.4 监测方案执行评估与优化建议", rows = 4,
                "说明方案执行情况、合理性评估及下一步优化建议。"),
            .sec_ins_block(ns, "rpt_sec_6_4"),

            shiny::tags$hr(),

            # ══ 生成报告 ════════════════════════════
            .sec_h4_green("rpt_generate", "file-export", "生成报告"),
            shiny::fluidRow(
              shiny::column(4,
                            shiny::selectInput(
                              ns("report_format"), "输出格式",
                              choices  = c("Word (.docx)" = "docx",
                                           "HTML"         = "html",
                                           "PDF"          = "pdf"),
                              selected = "docx"
                            )
              ),
              shiny::column(8,
                            shiny::tags$p(
                              class = "text-muted", style = "font-size:12px; margin-top:26px;",
                              shiny::icon("info-circle"),
                              " PDF 需要 LaTeX（推荐使用 tinytex 包安装 TinyTeX）。"

                            )
              )
            ),
            shiny::downloadButton(
              ns("download_report"),
              shiny::tagList(shiny::icon("download"), " 生成并下载报告"),
              class = "btn-success btn-lg btn-block"
            ),
            shiny::tags$br()
          )
        )
      )
    )
  )
}


# ── Server ─────────────────────────────────────────────────────────────
mod_report_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {

    insert_store <- shiny::reactiveVal(list())
    current_sec  <- shiny::reactiveVal(NULL)

    all_sec_ids <- c(
      "rpt_sec_1_1_1","rpt_sec_1_1_2","rpt_sec_1_1_3",
      "rpt_sec_1_2_1","rpt_sec_1_2_2","rpt_sec_1_2_3",
      "rpt_sec_1_2_4","rpt_sec_1_2_5",
      "rpt_sec_1_3_1","rpt_sec_1_3_2","rpt_sec_1_3_3","rpt_sec_1_3_4",
      "rpt_sec_1_4_1","rpt_sec_1_4_2","rpt_sec_1_4_3","rpt_sec_1_4_4",
      "rpt_sec_2_1_1","rpt_sec_2_1_2","rpt_sec_2_1_3",
      "rpt_sec_2_2_1","rpt_sec_2_2_2",
      "rpt_sec_2_3_1","rpt_sec_2_3_2","rpt_sec_2_3_3",
      "rpt_sec_3_1_1","rpt_sec_3_1_2","rpt_sec_3_1_3",
      "rpt_sec_3_2","rpt_sec_3_3",
      "rpt_sec_4_1_1","rpt_sec_4_1_2","rpt_sec_4_1_3","rpt_sec_4_1_4",
      "rpt_sec_4_2_1","rpt_sec_4_2_2","rpt_sec_4_2_3",
      "rpt_sec_4_3_1","rpt_sec_4_3_2","rpt_sec_4_3_3",
      "rpt_sec_4_4_1","rpt_sec_4_4_2","rpt_sec_4_4_3",
      "rpt_sec_4_5_1","rpt_sec_4_5_2","rpt_sec_4_5_3",
      "rpt_sec_5_1","rpt_sec_5_2","rpt_sec_5_3",
      "rpt_sec_6_1","rpt_sec_6_2_1","rpt_sec_6_2_2",
      "rpt_sec_6_3","rpt_sec_6_4"
    )

    sec_labels <- c(
      rpt_sec_1_1_1 = "\u00a71.1.1 \u76d1\u6d4b\u76ee\u7684\u4e0e\u4efb\u52a1\u6765\u6e90",
      rpt_sec_1_1_2 = "\u00a71.1.2 \u6c34\u4f53\u57fa\u672c\u7279\u5f81",
      rpt_sec_1_1_3 = "\u00a71.1.3 \u6c34\u4f53\u529f\u80fd\u53ca\u4e3b\u8981\u7ba1\u7406\u76ee\u6807",
      rpt_sec_1_2_1 = "\u00a71.2.1 \u76d1\u6d4b\u65ad\u9762\u5e03\u8bbe\u60c5\u51b5",
      rpt_sec_1_2_2 = "\u00a71.2.2 \u76d1\u6d4b\u9879\u76ee",
      rpt_sec_1_2_3 = "\u00a71.2.3 \u76d1\u6d4b\u65b9\u5f0f",
      rpt_sec_1_2_4 = "\u00a71.2.4 \u76d1\u6d4b\u9891\u7387",
      rpt_sec_1_2_5 = "\u00a71.2.5 \u672c\u62a5\u544a\u671f\u5185\u76d1\u6d4b\u60c5\u51b5",
      rpt_sec_1_3_1 = "\u00a71.3.1 \u6d41\u91cf\u6570\u636e\u6765\u6e90\u4e0e\u8bf4\u660e",
      rpt_sec_1_3_2 = "\u00a71.3.2 \u6c34\u8d28\u6570\u636e\u6765\u6e90\u4e0e\u8bf4\u660e",
      rpt_sec_1_3_3 = "\u00a71.3.3 \u6570\u636e\u7f3a\u5931\u60c5\u51b5\u53ca\u63d2\u8865\u8bf4\u660e",
      rpt_sec_1_3_4 = "\u00a71.3.4 \u6570\u636e\u8d28\u91cf\u63a7\u5236\u60c5\u51b5",
      rpt_sec_1_4_1 = "\u00a71.4.1 \u901a\u91cf\u8ba1\u7b97\u65b9\u6cd5\u9009\u62e9\u4f9d\u636e",
      rpt_sec_1_4_2 = "\u00a71.4.2 \u7a7a\u95f4\u914d\u51c6\u65b9\u6848",
      rpt_sec_1_4_3 = "\u00a71.4.3 \u65f6\u95f4\u63d2\u5024\u65b9\u6848",
      rpt_sec_1_4_4 = "\u00a71.4.4 \u7279\u6b8a\u60c5\u666f\u5904\u7406\u65b9\u6848",
      rpt_sec_2_1_1 = "\u00a72.1.1 \u964d\u6c34\u91cf",
      rpt_sec_2_1_2 = "\u00a72.1.2 \u6c14\u6e29\u3001\u8549\u53d1",
      rpt_sec_2_1_3 = "\u00a72.1.3 \u6d2a\u6c34\u3001\u5e72\u65f1\u3001\u7a81\u53d1\u4e8b\u4ef6\u8bb0\u5f55",
      rpt_sec_2_2_1 = "\u00a72.2.1 \u603b\u5f84\u6d41\u91cf/\u51fa\u5165\u6e56\u603b\u6c34\u91cf",
      rpt_sec_2_2_2 = "\u00a72.2.2 \u6c34\u91cf\u5e74\u5185\u5206\u914d\u7279\u5f81",
      rpt_sec_2_3_1 = "\u00a72.3.1 \u5404\u76d1\u6d4b\u65ad\u9762\u6c34\u91cf\u5206\u914d",
      rpt_sec_2_3_2 = "\u00a72.3.2 \u5206\u884c\u653f\u533a/\u5206\u6c34\u8d44\u6e90\u5206\u533a\u6c34\u91cf",
      rpt_sec_2_3_3 = "\u00a72.3.3 \u51c0\u5165\uff08\u51fa\uff09\u6e56\u6c34\u91cf\u5206\u6790",
      rpt_sec_3_1_1 = "\u00a73.1.1 \u6d53\u5ea6\u5747\u503c\u53ca\u6c34\u8d28\u7c7b\u522b\u8bc4\u4ef7",
      rpt_sec_3_1_2 = "\u00a73.1.2 \u4e0e\u6c34\u8d28\u76ee\u6807/\u8bc4\u4ef7\u6807\u51c6\u6bd4\u8f83",
      rpt_sec_3_1_3 = "\u00a73.1.3 \u4e3b\u8981\u8d85\u6807\u9879\u76ee\u53ca\u8d85\u6807\u500d\u6570",
      rpt_sec_3_2   = "\u00a73.2 \u6c34\u8d28\u65f6\u95f4\u53d8\u5316\u7279\u5f81",
      rpt_sec_3_3   = "\u00a73.3 \u6c34\u8d28\u7a7a\u95f4\u5206\u5e03\u7279\u5f81",
      rpt_sec_4_1_1 = "\u00a74.1.1 \u5404\u65ad\u9762\u5b9e\u9645\u91c7\u7528\u8ba1\u7b97\u65b9\u6cd5",
      rpt_sec_4_1_2 = "\u00a74.1.2 \u7a7a\u95f4\u914d\u51c6\u60c5\u51b5",
      rpt_sec_4_1_3 = "\u00a74.1.3 \u65f6\u95f4\u63d2\u5024\u60c5\u51b5",
      rpt_sec_4_1_4 = "\u00a74.1.4 \u7279\u6b8a\u60c5\u666f\u5904\u7406\u60c5\u51b5",
      rpt_sec_4_2_1 = "\u00a74.2.1 \u5404\u65ad\u9762\u65e5/\u6708/\u6c34\u671f/\u5e74\u901a\u91cf",
      rpt_sec_4_2_2 = "\u00a74.2.2 \u5165/\u51fa\u6e56\u603b\u901a\u91cf\u3001\u51c0\u901a\u91cf",
      rpt_sec_4_2_3 = "\u00a74.2.3 \u5404\u6c61\u67d3\u7269\u6307\u6807\u901a\u91cf\u6c47\u603b",
      rpt_sec_4_3_1 = "\u00a74.3.1 \u901a\u91cf\u6708\u9645\u53d8\u5316\u8fc7\u7a0b",
      rpt_sec_4_3_2 = "\u00a74.3.2 \u6c5b\u671f\u4e0e\u975e\u6c5b\u671f\u901a\u91cf\u5bf9\u6bd4",
      rpt_sec_4_3_3 = "\u00a74.3.3 \u5178\u578b\u4e8b\u4ef6\u671f\u901a\u91cf",
      rpt_sec_4_4_1 = "\u00a74.4.1 \u5404\u65ad\u9762\u901a\u91cf\u8d21\u732e",
      rpt_sec_4_4_2 = "\u00a74.4.2 \u5206\u884c\u653f\u533a\u901a\u91cf\u5206\u914d",
      rpt_sec_4_4_3 = "\u00a74.4.3 \u5206\u6c34\u8d44\u6e90\u5206\u533a\u901a\u91cf\u5206\u914d",
      rpt_sec_4_5_1 = "\u00a74.5.1 \u51c0\u5165\uff08\u51fa\uff09\u6e56\uff08\u5e93\uff09\u901a\u91cf",
      rpt_sec_4_5_2 = "\u00a74.5.2 \u6e56\u5e93\u6c34\u4f53\u84c4\u79ef\u91cf\u53d8\u5316",
      rpt_sec_4_5_3 = "\u00a74.5.3 \u5c01\u95ed/\u534a\u5c01\u95ed\u6e56\u5e93\u5916\u6e90\u901a\u91cf",
      rpt_sec_5_1   = "\u00a75.1 \u5386\u5e74\u6c34\u91cf\u53d8\u5316",
      rpt_sec_5_2   = "\u00a75.2 \u5386\u5e74\u6c34\u8d28\u53d8\u5316",
      rpt_sec_5_3   = "\u00a75.3 \u5386\u5e74\u901a\u91cf\u53d8\u5316",
      rpt_sec_6_1   = "\u00a76.1 \u901a\u91cf\u65f6\u7a7a\u5206\u5e03\u7279\u5f81\u603b\u7ed3",
      rpt_sec_6_2_1 = "\u00a76.2.1 \u901a\u91cf\u8d21\u732e\u7a81\u51fa\u7684\u65ad\u9762/\u533a\u57df",
      rpt_sec_6_2_2 = "\u00a76.2.2 \u4e0e\u76ee\u6807\u901a\u91cf\u504f\u5dee\u8f83\u5927\u7684\u65ad\u9762",
      rpt_sec_6_3   = "\u00a76.3 \u5e74\u9645\u53d8\u5316\u8d8b\u52bf\u5224\u65ad",
      rpt_sec_6_4   = "\u00a76.4 \u76d1\u6d4b\u65b9\u6848\u6267\u884c\u8bc4\u4f30\u4e0e\u4f18\u5316\u5efa\u8bae"
    )

    # ── 每节内联预览（循环批量注册，local 锁定变量）─────────────
    for (.sid in all_sec_ids) {
      local({
        sec_id    <- .sid
        output_id <- paste0("sec_preview_", sec_id)

        output[[output_id]] <- shiny::renderUI({
          store <- insert_store()
          items <- store[[sec_id]]
          if (is.null(items) || length(items) == 0) return(NULL)

          badges <- lapply(seq_along(items), function(i) {
            item <- items[[i]]

            icon_name <- if (item$type == "table") "table"
            else if (isTRUE(item$source == "upload")) "file-image"
            else "chart-bar"

            disp <- if (item$type == "figure" && isTRUE(item$source == "upload"))
              paste0("\U1F5BC ", item$name)
            else if (item$type == "table" && isTRUE(item$source == "upload"))
              paste0("\U1F4C4 ", item$label)
            else
              item$caption

            shiny::tags$span(
              class = "label label-default",
              style = "margin:2px 3px; display:inline-block;
                       padding:4px 7px; cursor:default; font-size:12px;",
              shiny::icon(icon_name), " ",
              shiny::tags$span(
                style = "max-width:200px; overflow:hidden; white-space:nowrap;
                         display:inline-block; vertical-align:bottom;",
                disp
              ),
              " ",
              shiny::tags$a(
                href    = "javascript:void(0);",
                title   = "\u5220\u9664\u6b64\u9879",
                onclick = sprintf(
                  "Shiny.setInputValue('%s',{sec:'%s',idx:%d,ts:Date.now()},
                   {priority:'event'});",
                  session$ns("delete_insert"), sec_id, i
                ),
                style = "color:#fff; margin-left:3px;",
                shiny::icon("times")
              )
            )
          })

          n <- length(items)
          shiny::tags$div(
            style = "background:#fef9e7; border:1px solid #f0c36d;
                     border-radius:4px; padding:6px 10px; margin-bottom:14px;",
            shiny::tags$span(
              style = "font-size:12px; font-weight:600; color:#856404; margin-right:8px;",
              shiny::icon("images"),
              sprintf(" \u672c\u8282\u5df2\u63d2\u5165 %d \u9879\uff08\u70b9\u51fb \u00d7 \u5220\u9664\uff09", n)
            ),
            shiny::tags$div(style = "margin-top:4px;", badges)
          )
        })
      })
    }

    # ── 章节按钮触发 → 记录章节 + 打开 modal ───────────────────
    shiny::observeEvent(input$trigger_insert, {
      sec   <- input$trigger_insert
      current_sec(sec)
      label <- sec_labels[[sec]] %||% sec
      shiny::showModal(insert_modal(session$ns, sec_label = label))
    })

    # ── 上传图片缩略图预览 ──────────────────────────────────────
    output$upload_preview <- shiny::renderUI({
      f <- input$insert_image_upload
      if (is.null(f)) return(NULL)
      ext <- tolower(tools::file_ext(f$name))
      if (ext %in% c("png","jpg","jpeg","gif","bmp","tiff")) {
        b64  <- base64enc::base64encode(f$datapath)
        mime <- switch(ext,
                       jpg  = "image/jpeg", jpeg = "image/jpeg",
                       png  = "image/png",  gif  = "image/gif",
                       bmp  = "image/bmp",  tiff = "image/tiff",
                       "image/png")
        shiny::tags$img(
          src   = paste0("data:", mime, ";base64,", b64),
          alt   = f$name,
          style = "max-width:100%; max-height:180px; border:1px solid #ddd;
                   border-radius:3px; margin-top:6px; display:block;"
        )
      } else if (ext == "pdf") {
        shiny::tags$p(class = "text-muted", style = "font-size:12px; margin-top:6px;",
                      shiny::icon("file-pdf"),
                      sprintf(" PDF \u5df2\u9009\u62e9\uff1a%s", f$name))
      } else {
        shiny::tags$p(class = "text-warning", style = "font-size:12px; margin-top:6px;",
                      shiny::icon("exclamation-triangle"),
                      " \u4e0d\u652f\u6301\u7684\u6587\u4ef6\u683c\u5f0f\u3002")
      }
    })

    # ── 计算数据列选择器 ─────────────────────────────────────────
    output$insert_col_selector <- shiny::renderUI({
      df <- switch(input$insert_table_src,
                   clean_df  = rv$clean_df,
                   flux_df   = rv$flux_df,
                   design_df = rv$design_df,
                   NULL)
      if (is.null(df)) {
        return(shiny::tags$p(class = "text-warning", style = "font-size:12px;",
                             shiny::icon("exclamation-triangle"),
                             " \u8be5\u6570\u636e\u5c1a\u672a\u52a0\u8f7d\u3002"))
      }
      shiny::checkboxGroupInput(
        session$ns("insert_table_cols"), "\u9009\u62e9\u5217",
        choices  = names(df),
        selected = names(df)[seq_len(min(6L, ncol(df)))],
        inline   = FALSE
      )
    })

    # ── 上传表格：sheet 选择 + 列选择（外层）────────────────────
    output$upload_tbl_col_selector <- shiny::renderUI({
      f <- input$insert_table_upload
      if (is.null(f)) return(NULL)

      result <- .read_uploaded_table(f$datapath, f$name, sheet = NULL)
      if (is.null(result)) {
        return(shiny::tags$p(class = "text-danger", style = "font-size:12px;",
                             shiny::icon("times-circle"),
                             " \u6587\u4ef6\u8bfb\u53d6\u5931\u8d25\uff0c\u8bf7\u68c0\u67e5\u683c\u5f0f\u3002"))
      }

      sheet_ui <- if (!is.null(result$sheets) && length(result$sheets) > 1) {
        shiny::selectInput(
          session$ns("insert_tbl_sheet"), "\u9009\u62e9\u5de5\u4f5c\u8868\uff08Sheet\uff09",
          choices  = result$sheets,
          selected = result$sheets[[1]],
          width    = "100%"
        )
      } else {
        NULL
      }

      shiny::tagList(
        sheet_ui,
        shiny::uiOutput(session$ns("upload_tbl_col_selector_inner"))
      )
    })

    # ── 上传表格：列选择（内层，响应 sheet 切换）────────────────
    output$upload_tbl_col_selector_inner <- shiny::renderUI({
      f <- input$insert_table_upload
      if (is.null(f)) return(NULL)

      sheet  <- input$insert_tbl_sheet
      result <- .read_uploaded_table(f$datapath, f$name, sheet = sheet)
      if (is.null(result)) return(NULL)

      df <- result$df
      shiny::tagList(
        shiny::tags$p(
          class = "text-muted", style = "font-size:12px; margin-bottom:4px;",
          shiny::icon("table"),
          sprintf(" \u5df2\u8bfb\u53d6 %d \u884c \u00d7 %d \u5217", nrow(df), ncol(df))
        ),
        shiny::checkboxGroupInput(
          session$ns("upload_tbl_cols"), "\u9009\u62e9\u8981\u4fdd\u7559\u7684\u5217",
          choices  = names(df),
          selected = names(df)[seq_len(min(6L, ncol(df)))],
          inline   = FALSE
        )
      )
    })

    # ── 确认插入 ────────────────────────────────────────────────
    shiny::observeEvent(input$insert_confirm, {
      sec     <- current_sec()
      caption <- trimws(input$insert_caption)

      if (is.null(sec)) {
        shiny::showNotification(
          "\u7ae0\u8282\u4fe1\u606f\u4e22\u5931\uff0c\u8bf7\u91cd\u65b0\u70b9\u51fb\u63d2\u5165\u6309\u9215\u3002",
          type = "error")
        return()
      }
      if (nchar(caption) == 0) {
        shiny::showNotification(
          "\u8bf7\u586b\u5199\u9898\u6ce8\u8bf4\u660e\u6587\u5b57\u3002",
          type = "warning")
        return()
      }

      type <- input$insert_type

      item <- if (type == "figure") {

        # ── 图：上传 ──────────────────────────────────────────────
        if (isTRUE(input$insert_fig_source == "upload")) {
          f <- input$insert_image_upload
          if (is.null(f) || is.null(f$datapath)) {
            shiny::showNotification(
              "\u8bf7\u5148\u9009\u62e9\u8981\u4e0a\u4f20\u7684\u56fe\u7247\u6587\u4ef6\u3002",
              type = "warning")
            return()
          }
          ext <- tolower(tools::file_ext(f$name))
          if (!ext %in% c("png","jpg","jpeg","gif","bmp","tiff","pdf")) {
            shiny::showNotification(
              "\u4e0d\u652f\u6301\u7684\u6587\u4ef6\u683c\u5f0f\u3002",
              type = "error")
            return()
          }
          dst <- tempfile(pattern = "fw_img_", fileext = paste0(".", ext))
          file.copy(f$datapath, dst, overwrite = TRUE)
          list(type = "figure", source = "upload",
               path = dst, name = f$name, caption = caption)

          # ── 图：计算 ──────────────────────────────────────────────
        } else {
          plot_obj <- report_build_plot(
            plot_type = input$insert_plot_type,
            flux_df   = rv$flux_df,
            clean_df  = rv$clean_df
          )
          if (is.null(plot_obj)) {
            shiny::showNotification(
              "\u6240\u9009\u56fe\u8868\u7c7b\u578b\u7f3a\u5c11\u5fc5\u8981\u6570\u636e\uff0c\u8bf7\u5148\u5b8c\u6210\u8ba1\u7b97\u3002",
              type = "error")
            return()
          }
          list(type = "figure", source = "computed",
               plot = plot_obj, label = input$insert_plot_type, caption = caption)
        }

      } else {

        # ── 表：上传 ──────────────────────────────────────────────
        if (isTRUE(input$insert_tbl_source == "upload")) {
          f <- input$insert_table_upload
          if (is.null(f) || is.null(f$datapath)) {
            shiny::showNotification(
              "\u8bf7\u5148\u9009\u62e9\u8981\u4e0a\u4f20\u7684\u8868\u683c\u6587\u4ef6\u3002",
              type = "warning")
            return()
          }

          sheet  <- input$insert_tbl_sheet
          result <- .read_uploaded_table(f$datapath, f$name, sheet = sheet)
          if (is.null(result)) {
            shiny::showNotification(
              "\u6587\u4ef6\u8bfb\u53d6\u5931\u8d25\uff0c\u8bf7\u68c0\u67e5\u683c\u5f0f\uff08\u652f\u6301 CSV/TSV/XLS/XLSX\uff09\u3002",
              type = "error")
            return()
          }

          df_src     <- result$df
          cols       <- input$upload_tbl_cols
          valid_cols <- if (!is.null(cols) && length(cols) > 0)
            intersect(cols, names(df_src))
          else
            names(df_src)
          if (length(valid_cols) == 0) valid_cols <- names(df_src)

          df_out      <- df_src[, valid_cols, drop = FALSE]
          sheet_label <- if (!is.null(sheet) && nzchar(sheet))
            sprintf("%s [%s]", f$name, sheet)
          else
            f$name

          list(type = "table", source = "upload",
               data = df_out, label = sheet_label, caption = caption)

          # ── 表：计算数据 ──────────────────────────────────────────
        } else {
          df_src <- switch(input$insert_table_src,
                           clean_df  = rv$clean_df,
                           flux_df   = rv$flux_df,
                           design_df = rv$design_df,
                           NULL)
          if (is.null(df_src)) {
            shiny::showNotification(
              "\u6240\u9009\u6570\u636e\u5c1a\u672a\u52a0\u8f7d\u3002",
              type = "error")
            return()
          }
          cols       <- input$insert_table_cols
          valid_cols <- if (!is.null(cols) && length(cols) > 0)
            intersect(cols, names(df_src))
          else
            names(df_src)
          if (length(valid_cols) == 0) valid_cols <- names(df_src)

          df_out <- df_src[, valid_cols, drop = FALSE]
          list(type = "table", source = "data",
               data = df_out, label = input$insert_table_src, caption = caption)
        }
      }

      store        <- insert_store()
      store[[sec]] <- c(store[[sec]], list(item))
      insert_store(store)
      shiny::removeModal()

      type_label <- if (type == "figure") {
        if (isTRUE(input$insert_fig_source == "upload"))
          "\u4e0a\u4f20\u56fe\u7247" else "\u8ba1\u7b97\u56fe\u8868"
      } else {
        if (isTRUE(input$insert_tbl_source == "upload"))
          "\u4e0a\u4f20\u8868\u683c" else "\u8ba1\u7b97\u6570\u636e\u8868"
      }
      shiny::showNotification(
        sprintf("\u300c%s\u300d\u5df2\u63d2\u5165\u81f3 %s",
                type_label, sec_labels[[sec]] %||% sec),
        type = "message", duration = 3
      )
    })

    # ── 删除单项 ────────────────────────────────────────────────
    shiny::observeEvent(input$delete_insert, {
      val   <- input$delete_insert
      sec   <- val$sec
      idx   <- as.integer(val$idx)
      store <- insert_store()
      if (!is.null(store[[sec]]) && idx <= length(store[[sec]])) {
        item <- store[[sec]][[idx]]
        if (isTRUE(item$type == "figure") &&
            isTRUE(item$source == "upload") &&
            !is.null(item$path) &&
            file.exists(item$path)) {
          file.remove(item$path)
        }
        store[[sec]][[idx]] <- NULL
        if (length(store[[sec]]) == 0) store[[sec]] <- NULL
        insert_store(store)
      }
    })

    # ── 渲染并下载报告 ──────────────────────────────────────────
    output$download_report <- shiny::downloadHandler(
      filename = function() {
        ext <- switch(input$report_format,
                      html = ".html", docx = ".docx", pdf = ".pdf", ".docx")
        paste0("FluxWatch_report_", Sys.Date(), ext)
      },
      content = function(file) {
        nid <- shiny::showNotification(
          "\u6b63\u5728\u6e32\u67d3\u62a5\u544a\uff0c\u8bf7\u7a0d\u5019\u2026",
          duration = NULL, type = "message")
        on.exit(shiny::removeNotification(nid), add = TRUE)
        params                 <- report_build_params(input, rv)
        params$section_inserts <- insert_store()
        report_render(file = file, format = input$report_format, params = params)
      }
    )
  })
}
