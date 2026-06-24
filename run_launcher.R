args <- commandArgs(trailingOnly = TRUE)
root <- if (length(args) >= 1) args[1] else getwd()

log_file <- file.path(root, "kitflag_log.txt")
con <- file(log_file, open = "wt")
sink(con, type = "output")
sink(con, type = "message")

tryCatch({
  cat("kitFlag launcher starting...\n")
  cat("Root:", root, "\n")
  cat("R version:", R.version$version.string, "\n\n")

  pkgs <- c("shiny", "bslib", "dplyr", "readr", "haven", "DT", "tibble", "tools")
  missing_pkgs <- pkgs[!sapply(pkgs, requireNamespace, quietly = TRUE)]

  if (length(missing_pkgs) > 0) {
    cat("Installing missing packages:", paste(missing_pkgs, collapse = ", "), "\n")
    install.packages(missing_pkgs, repos = "https://cran.r-project.org/", quiet = TRUE)
  }

  cat("All packages available.\n\n")

  options(shiny.maxRequestSize = 500 * 1024^2)
  options(shiny.autoload.r = FALSE)

  app_dir <- file.path(root, "inst", "shiny-app")

  open_browser <- function(url) {
    if (.Platform$OS.type == "windows") {
      tryCatch(
        utils::shell.exec(url),
        error = function(e) shell(paste0("start \"\" ", shQuote(url, type = "cmd")), wait = FALSE)
      )
    } else {
      utils::browseURL(url)
    }
    invisible(NULL)
  }

  shiny::runApp(app_dir, launch.browser = open_browser)

}, error = function(e) {
  cat("\n[ERROR]", conditionMessage(e), "\n")
  sink(type = "message")
  sink(type = "output")
  close(con)
  quit(status = 1)
})

sink(type = "message")
sink(type = "output")
close(con)
