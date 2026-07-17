# dev/00_check_integrity.R
# FluxWatch 项目完整性检查脚本

cat("\n==============================\n")
cat("FluxWatch 项目完整性检查\n")
cat("==============================\n\n")

root <- normalizePath(".", winslash = "/", mustWork = TRUE)
cat("当前项目目录：", root, "\n\n")

# 1. 检查关键文件 ---------------------------------------------------------

required_files <- c(
  "DESCRIPTION",
  "NAMESPACE",
  "R/app_ui.R",
  "R/app_server.R",
  "R/run_app.R"
)

optional_but_recommended_files <- c(
  "README.md",
  "renv.lock",
  ".Rbuildignore",
  ".gitignore"
)

required_dirs <- c(
  "R",
  "inst",
  "inst/app",
  "inst/app/www",
  "inst/report_templates"
)

cat("一、关键文件检查\n")
cat("------------------------------\n")

for (f in required_files) {
  if (file.exists(f)) {
    cat("[OK]      ", f, "\n")
  } else {
    cat("[MISSING] ", f, "\n")
  }
}

cat("\n二、推荐文件检查\n")
cat("------------------------------\n")

for (f in optional_but_recommended_files) {
  if (file.exists(f)) {
    cat("[OK]      ", f, "\n")
  } else {
    cat("[RECOMMEND] ", f, "\n")
  }
}

cat("\n三、目录检查\n")
cat("------------------------------\n")

for (d in required_dirs) {
  if (dir.exists(d)) {
    cat("[OK]      ", d, "\n")
  } else {
    cat("[MISSING] ", d, "\n")
  }
}

# 2. 检查 DESCRIPTION -----------------------------------------------------

cat("\n四、DESCRIPTION 检查\n")
cat("------------------------------\n")

if (file.exists("DESCRIPTION")) {
  desc <- read.dcf("DESCRIPTION")
  desc_names <- colnames(desc)

  required_desc_fields <- c(
    "Package",
    "Title",
    "Version",
    "Authors@R",
    "Description",
    "License",
    "Encoding",
    "LazyData",
    "Imports"
  )

  for (field in required_desc_fields) {
    if (field %in% desc_names && nzchar(desc[1, field])) {
      cat("[OK]      ", field, ": ", desc[1, field], "\n", sep = "")
    } else {
      cat("[MISSING] ", field, "\n", sep = "")
    }
  }

  pkg_name <- desc[1, "Package"]
  cat("\n包名识别为：", pkg_name, "\n")
} else {
  pkg_name <- NA_character_
  cat("[ERROR] 没有 DESCRIPTION，无法识别包名。\n")
}

# 3. 检查关键函数是否存在 -------------------------------------------------

cat("\n五、关键函数静态检查\n")
cat("------------------------------\n")

r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE, recursive = TRUE)

all_code <- unlist(lapply(r_files, readLines, warn = FALSE), use.names = FALSE)
all_code_text <- paste(all_code, collapse = "\n")

required_functions <- c(
  "app_ui",
  "app_server",
  "run_app",
  "mod_welcome_ui",
  "mod_welcome_server",
  "mod_ingest_ui",
  "mod_ingest_server",
  "mod_viz_ui",
  "mod_viz_server",
  "mod_flux_ui",
  "mod_flux_server",
  "mod_design_ui",
  "mod_design_server",
  "mod_ai_pilot_ui",
  "mod_ai_pilot_server",
  "mod_report_ui",
  "mod_report_server"
)

for (fn in required_functions) {
  pattern1 <- paste0(fn, "\\s*<-\\s*function")
  pattern2 <- paste0(fn, "\\s*=\\s*function")

  if (grepl(pattern1, all_code_text) || grepl(pattern2, all_code_text)) {
    cat("[OK]      ", fn, "()\n", sep = "")
  } else {
    cat("[CHECK]   ", fn, "() 没找到，可能未定义、命名不同，或不是必需函数。\n", sep = "")
  }
}

# 4. 尝试加载包 ------------------------------------------------------------

cat("\n六、pkgload::load_all() 检查\n")
cat("------------------------------\n")

needed_tools <- c("pkgload", "devtools", "roxygen2", "renv", "usethis")

missing_tools <- needed_tools[!needed_tools %in% rownames(installed.packages())]

if (length(missing_tools) > 0) {
  cat("需要先安装开发工具包：\n")
  cat(paste0("install.packages(c(", paste(shQuote(missing_tools), collapse = ", "), "))\n"))
} else {
  load_result <- tryCatch(
    {
      pkgload::load_all(".", quiet = TRUE)
      TRUE
    },
    error = function(e) {
      cat("[ERROR] load_all 失败：\n")
      cat(conditionMessage(e), "\n")
      FALSE
    }
  )

  if (isTRUE(load_result)) {
    cat("[OK] pkgload::load_all() 成功。\n")
  }
}

# 5. 检查 run_app 能否找到 ------------------------------------------------

cat("\n七、run_app() 可用性检查\n")
cat("------------------------------\n")

if (!is.na(pkg_name) && pkg_name %in% loadedNamespaces()) {
  ns <- asNamespace(pkg_name)

  if (exists("run_app", envir = ns, mode = "function", inherits = FALSE)) {
    cat("[OK] 包命名空间中存在 run_app()。\n")
  } else {
    cat("[ERROR] 包命名空间中没有 run_app()。\n")
  }

  exports <- getNamespaceExports(pkg_name)

  if ("run_app" %in% exports) {
    cat("[OK] run_app() 已导出，可以用 ", pkg_name, "::run_app() 启动。\n", sep = "")
  } else {
    cat("[WARNING] run_app() 未导出。Docker 部署时 FluxWatch::run_app() 可能失败。\n")
    cat("建议在 R/run_app.R 的 run_app 函数上方添加 roxygen 注释：#' @export\n")
  }
} else {
  cat("[SKIP] 包未成功加载，暂时无法检查 run_app 是否导出。\n")
}

# 6. 检查 renv -------------------------------------------------------------

cat("\n八、renv 检查\n")
cat("------------------------------\n")

if (file.exists("renv.lock")) {
  cat("[OK] renv.lock 存在。\n")
} else {
  cat("[RECOMMEND] renv.lock 不存在。建议运行：renv::init(); renv::snapshot()\n")
}

if ("renv" %in% rownames(installed.packages())) {
  renv_status <- tryCatch(
    {
      renv::status()
      TRUE
    },
    error = function(e) {
      cat("[WARNING] renv::status() 检查失败：\n")
      cat(conditionMessage(e), "\n")
      FALSE
    }
  )
}

# 7. 检查报告模板 ----------------------------------------------------------

cat("\n九、报告模板检查\n")
cat("------------------------------\n")

report_template <- "inst/report_templates/flux_report.Rmd"

if (file.exists(report_template)) {
  cat("[OK] ", report_template, "\n", sep = "")
} else {
  cat("[MISSING] ", report_template, "\n", sep = "")
}

# 8. 检查 Docker 部署文件 -------------------------------------------------

cat("\n十、部署文件检查\n")
cat("------------------------------\n")

deploy_files <- c(
  "Dockerfile",
  ".dockerignore"
)

for (f in deploy_files) {
  if (file.exists(f)) {
    cat("[OK]      ", f, "\n")
  } else {
    cat("[RECOMMEND] ", f, "\n")
  }
}

cat("\n==============================\n")
cat("完整性检查结束\n")
cat("==============================\n")
