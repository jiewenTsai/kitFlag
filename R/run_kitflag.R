#' 啟動 KIT 不合理值標記 Shiny App
#'
#' @param launch.browser 是否在瀏覽器開啟
#' @param ... 傳遞給 [shiny::runApp()]
#' @return 不可見 NULL，side effect 啟動 app
#' @export
run_kitflag <- function(
    launch.browser = if (interactive()) {
      getOption("shiny.launch.browser", TRUE)
    } else {
      function(url) {
        if (.Platform$OS.type == "windows") {
          tryCatch(utils::shell.exec(url), error = function(e) {
            shell(paste0("start \"\" ", shQuote(url, type = "cmd")), wait = FALSE)
          })
        } else {
          utils::browseURL(url)
        }
        invisible(NULL)
      }
    },
    ...) {
  options(shiny.maxRequestSize = 500 * 1024^2)
  options(shiny.autoload.r = FALSE)
  app_dir <- system.file("shiny-app", package = "kitFlag")
  if (!nzchar(app_dir) || !dir.exists(app_dir)) {
    stop("找不到 Shiny app。請嘗試：\n  shiny::runApp(\"app.R\")", call. = FALSE)
  }
  shiny::runApp(app_dir, launch.browser = launch.browser, ...)
  invisible(NULL)
}

#' 將後端函式與常數載入 Shiny app 環境
#'
#' @param envir 目標環境，預設為 global environment
#' @keywords internal
load_kitflag_backend <- function(envir = .GlobalEnv) {
  KITFLAG_BACKEND_FUNCS <- c(
    "read_data_file", "export_flag_table", "export_tf_matrix", "export_clean_data",
    "init_flag_matrix", "flag_table_to_matrix", "matrix_to_flag_table",
    "validate_flag_row", "parse_import", "parse_import_checklist", "parse_import_tf",
    "apply_tf_mask", "empty_flag_table", "run_checks", "merge_flag_tables",
    "kit_theme", "kit_colors", "kit_css", "kit_header",
    "kit_tab_guide", "make_status_ui", "format_dims"
  )

  ready <- function() {
    all(vapply(KITFLAG_BACKEND_FUNCS, exists, logical(1), mode = "function", envir = envir))
  }
  if (ready()) return(invisible(NULL))

  # 開發：優先 source 專案 R/
  r_dir <- NULL
  for (cand in c(
    normalizePath(file.path(getwd(), "R"), mustWork = FALSE),
    normalizePath(file.path(getwd(), "inst", "shiny-app", "..", "..", "R"), mustWork = FALSE)
  )) {
    if (dir.exists(cand) && file.exists(file.path(cand, "kit_theme.R"))) {
      r_dir <- cand
      break
    }
  }
  if (!is.null(r_dir)) {
    for (f in c("kit_theme.R", "io_data.R", "flag_pipeline.R", "ui_helpers.R")) {
      source(file.path(r_dir, f), local = envir)
    }
  }
  if (ready()) return(invisible(NULL))

  ns <- tryCatch(asNamespace("kitFlag"), error = function(e) NULL)
  if (!is.null(ns)) {
    for (nm in KITFLAG_BACKEND_FUNCS) {
      tryCatch(
        assign(nm, get(nm, envir = ns, inherits = FALSE), envir = envir),
        error = function(e) NULL
      )
    }
  }
  invisible(NULL)
}
