options(
  shiny.host = "0.0.0.0",
  shiny.port = as.integer(Sys.getenv("PORT", "3838"))
)

if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all("/app")
} else {
  pkgload::load_all("/app")
}

FluxWatch::run_app()
