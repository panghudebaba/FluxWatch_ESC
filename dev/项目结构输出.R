# ================================================================
#
#   FluxWatch 函数关系图 — 顶层函数提取 + 全格式导出工具集
#
# ================================================================

library(DiagrammeR)
library(stringr)
library(purrr)
library(fs)

# ============================================================
# 全局路径设置
# ============================================================

PROJECT_DIR <- "E:/shinyapp/FluxWatch1"
R_DIR       <- file.path(PROJECT_DIR, "R")
OUTPUT_DIR  <- PROJECT_DIR

RECURSE_R_FILES <- FALSE

fs::dir_create(OUTPUT_DIR)


# ============================================================
# 通用辅助函数
# ============================================================

xml_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&",  "&amp;",  x)
  x <- gsub("<",  "&lt;",   x)
  x <- gsub(">",  "&gt;",   x)
  x <- gsub("\"", "&quot;", x)
  x <- gsub("'",  "&apos;", x)
  x
}

dot_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("\\\\", "\\\\\\\\", x)
  x <- gsub("\"", "\\\\\"", x)
  x
}

csv_quote <- function(x) {
  x <- as.character(x)
  x <- gsub("\"", "\"\"", x, fixed = TRUE)
  paste0('"', x, '"')
}


# ============================================================
# Step 1: 读取指定目录下所有 R 文件
# ============================================================

r_files <- fs::dir_ls(
  R_DIR,
  regexp = "\\.[Rr]$",
  recurse = RECURSE_R_FILES,
  type = "file"
)

if (length(r_files) == 0) {
  stop("没有在 R_DIR 中找到 R 文件，请检查路径：", R_DIR, call. = FALSE)
}

cat("📂 发现以下 R 文件:\n")
cat(paste(" -", basename(r_files), collapse = "\n"), "\n\n")


# ============================================================
# Step 2: 只提取"顶层函数定义"
# ============================================================

empty_defs_df <- function() {
  data.frame(
    func_name = character(0),
    file = character(0),
    stringsAsFactors = FALSE
  )
}

is_top_level_function_assignment <- function(expr) {
  if (!is.call(expr) || length(expr) != 3L) return(FALSE)
  op  <- as.character(expr[[1L]])
  lhs <- expr[[2L]]
  rhs <- expr[[3L]]
  op %in% c("<-", "=") &&
    is.symbol(lhs) &&
    is.call(rhs) &&
    identical(as.character(rhs[[1L]]), "function")
}

extract_top_level_functions <- function(file_path) {
  exprs <- tryCatch(
    parse(file_path, keep.source = FALSE),
    error = function(e) {
      stop(sprintf("无法解析 R 文件：%s\n原因：%s", file_path, conditionMessage(e)), call. = FALSE)
    }
  )
  defs <- list()
  bodies <- list()
  n <- 0L
  for (expr in as.list(exprs)) {
    if (!is_top_level_function_assignment(expr)) next
    fn  <- as.character(expr[[2L]])
    rhs <- expr[[3L]]
    n <- n + 1L
    defs[[n]] <- data.frame(func_name = fn, file = basename(file_path), stringsAsFactors = FALSE)
    bodies[[n]] <- list(func_name = fn, file = basename(file_path), expr = rhs)
  }
  defs_df <- if (length(defs) > 0) do.call(rbind, defs) else empty_defs_df()
  list(defs = defs_df, bodies = bodies)
}

extract_results <- lapply(r_files, extract_top_level_functions)
all_defs <- map_dfr(extract_results, "defs")
all_defs <- unique(all_defs)
all_bodies <- unlist(lapply(extract_results, function(x) x$bodies), recursive = FALSE)

if (nrow(all_defs) == 0) {
  stop("没有识别到任何顶层函数。", call. = FALSE)
}

cat("🔧 共发现", nrow(all_defs), "个顶层函数定义:\n")
print(all_defs)
cat("\n")


# ============================================================
# Step 3: 从顶层函数体中提取调用关系
# ============================================================

get_called_top_level_functions <- function(function_expr, defined_funcs) {
  fn_object <- tryCatch(
    eval(function_expr, envir = new.env(parent = baseenv())),
    error = function(e) NULL
  )
  if (!is.function(fn_object)) return(character(0))
  globals <- tryCatch(
    codetools::findGlobals(fn_object, merge = FALSE),
    error = function(e) list(functions = character(0))
  )
  called_names <- globals$functions
  if (is.null(called_names)) return(character(0))
  intersect(unique(called_names), defined_funcs)
}

defined_funcs <- unique(all_defs$func_name)
edge_list <- list()
edge_i <- 0L

for (body_rec in all_bodies) {
  func_name <- body_rec$func_name
  expr      <- body_rec$expr
  called_names <- get_called_top_level_functions(function_expr = expr, defined_funcs = defined_funcs)
  called_names <- setdiff(called_names, func_name)
  if (length(called_names) == 0) next
  for (target_func in called_names) {
    edge_i <- edge_i + 1L
    edge_list[[edge_i]] <- data.frame(from = func_name, to = target_func, stringsAsFactors = FALSE)
  }
}

edges <- if (length(edge_list) > 0) unique(do.call(rbind, edge_list)) else data.frame(from = character(0), to = character(0), stringsAsFactors = FALSE)

cat("📊 函数调用关系:\n")
print(edges)
cat("\n")


# ============================================================
# Step 4: 按文件分组，为节点着色
# ============================================================

color_palette <- c(
  "#4FC3F7", "#81C784", "#FFB74D", "#F06292", "#BA68C8",
  "#4DD0E1", "#AED581", "#FFD54F", "#FF8A65", "#A1887F",
  "#90CAF9", "#C5E1A5", "#FFCC80", "#F48FB1", "#CE93D8",
  "#80DEEA", "#BCAAA4", "#FFF59D", "#FFAB91", "#B0BEC5"
)

unique_files <- unique(all_defs$file)
file_colors <- setNames(rep(color_palette, length.out = length(unique_files)), unique_files)
all_defs$color <- file_colors[all_defs$file]


# ============================================================
# Step 5: 生成 DiagrammeR Graphviz DOT 代码
# ============================================================

generate_dot <- function(node_df, edge_df) {
  local_files <- unique(node_df$file)
  local_file_colors <- setNames(node_df$color[match(local_files, node_df$file)], local_files)

  node_lines <- mapply(function(name, color, file) {
    label <- paste0(dot_escape(name), "\\n(", dot_escape(file), ")")
    sprintf('  "%s" [label="%s", style=filled, fillcolor="%s", shape=box, fontname="Microsoft YaHei", fontsize=10];', dot_escape(name), label, color)
  }, node_df$func_name, node_df$color, node_df$file)

  edge_lines <- character(0)
  if (nrow(edge_df) > 0) {
    edge_lines <- sprintf('  "%s" -> "%s" [color="#555555", penwidth=1.5];', dot_escape(edge_df$from), dot_escape(edge_df$to))
  }

  subgraph_lines <- character(0)
  for (i in seq_along(local_files)) {
    f <- local_files[i]
    funcs_in_file <- node_df$func_name[node_df$file == f]
    if (length(funcs_in_file) > 0) {
      func_refs <- paste(sprintf('    "%s";', dot_escape(funcs_in_file)), collapse = "\n")
      sg <- sprintf(
        '  subgraph cluster_%d {\n    label="%s";\n    style=dashed;\n    color="%s";\n    fontname="Microsoft YaHei";\n%s\n  }',
        i, dot_escape(f), local_file_colors[f], func_refs
      )
      subgraph_lines <- c(subgraph_lines, sg)
    }
  }

  paste0(
    'digraph FluxWatch {\n',
    '  rankdir=TB;\n',
    '  graph [fontname="Microsoft YaHei", fontsize=12, label="FluxWatch 函数调用流程图", labelloc=t, bgcolor="#FAFAFA"];\n',
    '  node [fontname="Microsoft YaHei", fontsize=10, margin="0.2,0.1"];\n',
    '  edge [fontname="Microsoft YaHei"];\n\n',
    paste(subgraph_lines, collapse = "\n\n"), "\n\n",
    paste(node_lines, collapse = "\n"), "\n\n",
    paste(edge_lines, collapse = "\n"), "\n",
    '}\n'
  )
}

dot_code <- generate_dot(all_defs, edges)
dot_path <- file.path(OUTPUT_DIR, "flowchart.dot")
writeLines(dot_code, dot_path)
cat("📝 DOT 文件已保存到:", dot_path, "\n\n")


# ============================================================
# Step 6: 渲染 DiagrammeR 图
# ============================================================

graph <- grViz(dot_code)
print(graph)


# ============================================================
# Step 7: 可选导出 PNG / PDF
# ============================================================

if (requireNamespace("DiagrammeRsvg", quietly = TRUE) && requireNamespace("rsvg", quietly = TRUE)) {
  svg_text <- DiagrammeRsvg::export_svg(graph)
  png_path <- file.path(OUTPUT_DIR, "flowchart.png")
  pdf_path <- file.path(OUTPUT_DIR, "flowchart.pdf")
  rsvg::rsvg_png(charToRaw(svg_text), file = png_path, width = 2000)
  rsvg::rsvg_pdf(charToRaw(svg_text), file = pdf_path)
  cat("✅ 流程图 PNG 已保存到:", png_path, "\n")
  cat("✅ 流程图 PDF 已保存到:", pdf_path, "\n\n")
} else {
  cat("⚠️ 未安装 DiagrammeRsvg 或 rsvg，跳过 PNG/PDF 导出。\n\n")
}


# ================================================================
#   全格式导出
# ================================================================

# ╔══════════════════════════════════════════════════════════════╗
# ║  第0部分：前置分类                                           ║
# ╚══════════════════════════════════════════════════════════════╝

classify_file <- function(filename) {
  if (grepl("^app_server\\.R$",  filename)) return("App Core")
  if (grepl("^app_ui\\.R$",      filename)) return("App Core")
  if (grepl("^run_app\\.R$",     filename)) return("App Core")
  if (grepl("^mod_welcome",      filename)) return("Welcome")
  if (grepl("^mod_about",        filename)) return("About")
  if (grepl("^mod_disclaimer",   filename)) return("Disclaimer")
  if (grepl("ingest",            filename)) return("Data Ingest")
  if (grepl("viz",               filename)) return("Visualization")
  if (grepl("flux_composite",    filename)) return("Flux / Composite")
  if (grepl("flux_interp",       filename)) return("Flux / Interpolation")
  if (grepl("flux_ratio",        filename)) return("Flux / Ratio")
  if (grepl("flux_regression",   filename)) return("Flux / Regression")
  if (grepl("flux_weighted",     filename)) return("Flux / Weighted")
  if (grepl("flux_compare",      filename)) return("Flux / Compare")
  if (grepl("flux",              filename)) return("Flux / Core")
  if (grepl("design",            filename)) return("Sampling Design")
  if (grepl("ai_pilot",          filename)) return("AI Pilot")
  if (grepl("report",            filename)) return("Report")
  if (grepl("^utils_helpers",    filename)) return("Helpers")
  return("Other")
}

classify_layer <- function(filename) {
  if (grepl("^app_server|^app_ui|^run_app", filename)) return("App Entry")
  if (grepl("^mod_",       filename)) return("Module (UI+Server)")
  if (grepl("^fct_",       filename)) return("Business Logic")
  if (grepl("^utils_",     filename)) return("Utilities")
  return("Other")
}

all_defs$module <- sapply(all_defs$file, classify_file)
all_defs$layer  <- sapply(all_defs$file, classify_layer)

MODULE_ORDER <- c(
  "App Core",
  "Welcome",
  "Data Ingest",
  "Visualization",
  "Flux / Core",
  "Flux / Weighted",
  "Flux / Interpolation",
  "Flux / Ratio",
  "Flux / Regression",
  "Flux / Composite",
  "Flux / Compare",
  "Sampling Design",
  "AI Pilot",
  "Report",
  "Disclaimer",
  "About",
  "Helpers",
  "Other"
)

LAYER_ORDER <- c(
  "App Entry",
  "Module (UI+Server)",
  "Business Logic",
  "Utilities",
  "Other"
)

sort_with_order <- function(values, order_vec) {
  ordered <- intersect(order_vec, values)
  c(ordered, setdiff(values, ordered))
}

get_callees <- function(func_name, edges_df) {
  if (nrow(edges_df) == 0) return(character(0))
  edges_df$to[edges_df$from == func_name]
}

get_callers <- function(func_name, edges_df) {
  if (nrow(edges_df) == 0) return(character(0))
  edges_df$from[edges_df$to == func_name]
}


# ╔══════════════════════════════════════════════════════════════╗
# ║  第1部分：XMind — Markdown 缩进列表格式                      ║
# ╚══════════════════════════════════════════════════════════════╝

generate_xmind_markdown <- function(node_df, edge_df) {
  lines <- c("# FluxWatch")
  modules <- sort_with_order(unique(node_df$module), MODULE_ORDER)
  for (mod in modules) {
    lines <- c(lines, paste0("## ", mod))
    mod_df <- node_df[node_df$module == mod, ]
    layers <- sort_with_order(unique(mod_df$layer), LAYER_ORDER)
    for (ly in layers) {
      ly_df <- mod_df[mod_df$layer == ly, ]
      lines <- c(lines, paste0("### ", ly))
      for (f in unique(ly_df$file)) {
        lines <- c(lines, paste0("#### ", f))
        funcs <- ly_df$func_name[ly_df$file == f]
        for (fn in funcs) {
          lines <- c(lines, paste0("- ", fn))
          callees <- get_callees(fn, edge_df)
          for (callee in callees) {
            lines <- c(lines, paste0("    - ", callee))
          }
        }
      }
    }
  }
  lines
}

md_lines <- generate_xmind_markdown(all_defs, edges)
md_path  <- file.path(OUTPUT_DIR, "xmind_import.md")
writeLines(md_lines, md_path)
cat("✅ [1/9] XMind Markdown:", md_path, "\n")


# ╔══════════════════════════════════════════════════════════════╗
# ║  第2部分：XMind — OPML 格式                                  ║
# ╚══════════════════════════════════════════════════════════════╝

generate_opml <- function(node_df, edge_df) {
  o <- c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<opml version="2.0">',
    '<head>',
    '  <title>FluxWatch Function Map</title>',
    '</head>',
    '<body>',
    '  <outline text="FluxWatch">'
  )
  modules <- sort_with_order(unique(node_df$module), MODULE_ORDER)
  for (mod in modules) {
    o <- c(o, sprintf('    <outline text="%s">', xml_escape(mod)))
    mod_df <- node_df[node_df$module == mod, ]
    layers <- sort_with_order(unique(mod_df$layer), LAYER_ORDER)
    for (ly in layers) {
      o <- c(o, sprintf('      <outline text="%s">', xml_escape(ly)))
      ly_df <- mod_df[mod_df$layer == ly, ]
      for (f in unique(ly_df$file)) {
        o <- c(o, sprintf('        <outline text="%s">', xml_escape(f)))
        funcs <- ly_df$func_name[ly_df$file == f]
        for (fn in funcs) {
          callees <- get_callees(fn, edge_df)
          if (length(callees) == 0) {
            o <- c(o, sprintf('          <outline text="%s" />', xml_escape(fn)))
          } else {
            o <- c(o, sprintf('          <outline text="%s">', xml_escape(fn)))
            for (callee in callees) {
              o <- c(o, sprintf('            <outline text="%s" />', xml_escape(callee)))
            }
            o <- c(o, '          </outline>')
          }
        }
        o <- c(o, '        </outline>')
      }
      o <- c(o, '      </outline>')
    }
    o <- c(o, '    </outline>')
  }
  o <- c(o, '  </outline>', '</body>', '</opml>')
  o
}

opml_lines <- generate_opml(all_defs, edges)
opml_path  <- file.path(OUTPUT_DIR, "xmind_import.opml")
writeLines(opml_lines, opml_path)
cat("✅ [2/9] XMind OPML:", opml_path, "\n")


# ╔══════════════════════════════════════════════════════════════╗
# ║  第3部分：调用链 Markdown                                    ║
# ╚══════════════════════════════════════════════════════════════╝

generate_call_chain_md <- function(node_df, edge_df) {
  lines <- c("# FluxWatch 函数调用链", "")
  if (nrow(edge_df) == 0) {
    lines <- c(lines, "> 未检测到调用关系")
    return(lines)
  }
  all_callers <- unique(edge_df$from)
  all_callees <- unique(edge_df$to)
  root_funcs  <- setdiff(all_callers, all_callees)
  if (length(root_funcs) == 0) {
    freq <- table(edge_df$from)
    root_funcs <- names(sort(freq, decreasing = TRUE))[1:min(5, length(freq))]
  }
  build_tree <- function(fn, depth, visited) {
    prefix <- paste(rep("    ", depth), collapse = "")
    result <- sprintf("%s- %s", prefix, fn)
    callees <- edge_df$to[edge_df$from == fn]
    callees <- setdiff(callees, visited)
    for (callee in callees) {
      result <- c(result, build_tree(callee, depth + 1, c(visited, fn)))
    }
    result
  }
  lines <- c(lines, "## 入口函数调用树", "")
  for (rf in root_funcs) {
    lines <- c(lines, build_tree(rf, 0, character(0)), "")
  }
  lines
}

chain_lines <- generate_call_chain_md(all_defs, edges)
chain_path  <- file.path(OUTPUT_DIR, "xmind_call_chain.md")
writeLines(chain_lines, chain_path)
cat("✅ [3/9] 调用链 Markdown:", chain_path, "\n")


# ╔══════════════════════════════════════════════════════════════╗
# ║  第4部分：yEd — TGF 格式                                     ║
# ╚══════════════════════════════════════════════════════════════╝

generate_tgf <- function(node_df, edge_df) {
  tgf <- character(0)
  for (i in seq_len(nrow(node_df))) {
    tgf <- c(tgf, paste(i, node_df$func_name[i]))
  }
  tgf <- c(tgf, "#")
  if (nrow(edge_df) > 0) {
    for (i in seq_len(nrow(edge_df))) {
      from_id <- which(node_df$func_name == edge_df$from[i])[1]
      to_id   <- which(node_df$func_name == edge_df$to[i])[1]
      if (!is.na(from_id) && !is.na(to_id)) {
        tgf <- c(tgf, paste(from_id, to_id))
      }
    }
  }
  tgf
}

tgf_lines <- generate_tgf(all_defs, edges)
tgf_path  <- file.path(OUTPUT_DIR, "flowchart.tgf")
writeLines(tgf_lines, tgf_path)
cat("✅ [4/9] yEd TGF:", tgf_path, "\n")


# ╔══════════════════════════════════════════════════════════════╗
# ║  第5部分：yEd — GraphML 格式                                 ║
# ╚══════════════════════════════════════════════════════════════╝

generate_graphml <- function(node_df, edge_df) {
  lines <- c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<graphml xmlns="http://graphml.graphstruct.org/graphml"',
    '         xmlns:y="http://www.yworks.com/xml/graphml">',
    '  <key id="d0" for="node" yfiles.type="nodegraphics"/>',
    '  <key id="d1" for="edge" yfiles.type="edgegraphics"/>',
    '  <graph id="G" edgedefault="directed">'
  )
  for (i in seq_len(nrow(node_df))) {
    fn    <- node_df$func_name[i]
    f     <- node_df$file[i]
    color <- node_df$color[i]
    label <- paste0(fn, "\n(", f, ")")
    w     <- max(nchar(fn) * 7, 80)
    lines <- c(lines,
               sprintf('    <node id="n%d">', i),
               '      <data key="d0">',
               '        <y:ShapeNode>',
               sprintf('          <y:Geometry height="40" width="%d"/>', w),
               sprintf('          <y:Fill color="%s" transparent="false"/>', color),
               '          <y:BorderStyle color="#333333" type="line" width="1.0"/>',
               sprintf('          <y:NodeLabel>%s</y:NodeLabel>', xml_escape(label)),
               '          <y:Shape type="roundrectangle"/>',
               '        </y:ShapeNode>',
               '      </data>',
               '    </node>'
    )
  }
  if (nrow(edge_df) > 0) {
    for (i in seq_len(nrow(edge_df))) {
      from_id <- which(node_df$func_name == edge_df$from[i])[1]
      to_id   <- which(node_df$func_name == edge_df$to[i])[1]
      if (!is.na(from_id) && !is.na(to_id)) {
        lines <- c(lines,
                   sprintf('    <edge id="e%d" source="n%d" target="n%d">', i, from_id, to_id),
                   '      <data key="d1">',
                   '        <y:PolyLineEdge>',
                   '          <y:LineStyle color="#555555" type="line" width="1.0"/>',
                   '          <y:Arrows source="none" target="standard"/>',
                   '        </y:PolyLineEdge>',
                   '      </data>',
                   '    </edge>'
        )
      }
    }
  }
  lines <- c(lines, '  </graph>', '</graphml>')
  lines
}

graphml_lines <- generate_graphml(all_defs, edges)
graphml_path  <- file.path(OUTPUT_DIR, "flowchart.graphml")
writeLines(graphml_lines, graphml_path)
cat("✅ [5/9] yEd GraphML:", graphml_path, "\n")


