# =====================================================================
# utils_helpers.R
# 全局工具函数 —— 跨模块共享的基础帮助函数
# =====================================================================

#' Null-coalescing operator
#'
#' Returns `x` if non-NULL and non-empty, otherwise returns `y`.
#'
#' @param x Primary value.
#' @param y Fallback value.
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x
