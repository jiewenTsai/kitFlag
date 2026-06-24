# 載入後端模組（開發：source R/；已安裝套件：從 kitFlag namespace 匯入）

KITFLAG_BACKEND_FUNCS <- c(
  "read_data_file", "export_flag_table", "export_tf_matrix", "export_clean_data",
  "init_flag_matrix", "flag_table_to_matrix", "matrix_to_flag_table",
  "validate_flag_row", "parse_import", "parse_import_checklist", "parse_import_tf",
  "apply_tf_mask", "empty_flag_table", "run_checks", "merge_flag_tables",
  "kit_theme", "kit_colors", "kit_css", "kit_header",
  "kit_tab_guide", "make_status_ui", "format_dims",
  "help_tab_content"
)

backend_ready <- function() {
  all(vapply(KITFLAG_BACKEND_FUNCS, exists, logical(1), mode = "function"))
}

source_r_backend <- function() {
  r_dir <- find_r_dir()
  for (f in c("kit_theme.R", "io_data.R", "flag_pipeline.R", "ui_helpers.R", "help_content.R")) {
    source(file.path(r_dir, f), local = FALSE)
  }
  invisible(NULL)
}

load_from_namespace <- function() {
  if (!"kitFlag" %in% loadedNamespaces()) return(invisible(NULL))
  pkg_ns <- asNamespace("kitFlag")
  for (nm in ls(pkg_ns, all.names = TRUE)) {
    obj <- get(nm, envir = pkg_ns)
    if (is.function(obj)) assign(nm, obj, envir = .GlobalEnv)
  }
  invisible(NULL)
}

load_kitflag_backend <- function() {
  # 開發模式優先 source 專案 R/：
  # 即使目前 backend_ready() 也重新 source，避免同一 R session 下沿用舊函式定義。
  r_sourced <- FALSE
  r_dir <- tryCatch(find_r_dir(), error = function(e) NULL)
  if (!is.null(r_dir)) {
    source_r_backend()
    r_sourced <- TRUE
  }
  if (!backend_ready()) load_from_namespace()

  if (!backend_ready()) {
    missing <- KITFLAG_BACKEND_FUNCS[
      !vapply(KITFLAG_BACKEND_FUNCS, exists, logical(1), mode = "function")
    ]
    stop(
      "後端函式載入不完整，缺少：", paste(missing, collapse = ", "),
      if (r_sourced) "\n請確認 R/flag_pipeline.R 已儲存最新版本。" else "",
      call. = FALSE
    )
  }
  invisible(NULL)
}

find_r_dir <- function() {
  candidates <- c(
    normalizePath(file.path(getwd(), "R"),                 mustWork = FALSE),
    normalizePath(file.path(getwd(), "..", "..", "R"),     mustWork = FALSE),
    normalizePath(file.path(getwd(), "..", "R"),           mustWork = FALSE)
  )
  hits <- candidates[
    dir.exists(candidates) &
    file.exists(file.path(candidates, "kit_theme.R"))
  ]
  if (length(hits) == 0) {
    stop(
      "找不到 R/ 後端模組目錄。請從 kitFlag 根目錄執行 shiny::runApp(\"app.R\")",
      "，或透過 kitFlag::run_kitflag() 啟動。",
      call. = FALSE
    )
  }
  hits[1]
}
