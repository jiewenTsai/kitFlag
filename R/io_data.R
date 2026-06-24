#' 讀取 CSV 或 SAV 並修正 UTF-8
#' @return data.frame，已修正 UTF-8；SAV 標籤欄保留原型態
read_data_file <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext == "csv") {
    read_csv_auto(path)
  } else if (ext %in% c("sav", "zsav")) {
    fix_utf8_df(haven::read_sav(path))
  } else {
    stop("不支援的檔案格式：", name)
  }
}

#' 匯出不合理值檢查表（ID | 欄位 | 處置 | 說明）
export_flag_table <- function(flag_table, file) {
  readr::write_csv(flag_table, file)
}

#' 匯出 T/F 矩陣 CSV
#'
#' 首欄為 ID，其餘欄為各變項，值為 TRUE/FALSE。
#' @param flag_table data.frame：ID | 欄位 | 處置 | 說明
#' @param df 原始資料 data.frame
#' @param id_col 字串，ID 欄位名稱
export_tf_matrix <- function(flag_table, df, id_col, file) {
  tf <- flag_table_to_matrix(flag_table, df, id_col)
  readr::write_csv(tf, file)
}

#' 匯出清理後資料
#'
#' @param clean_df 清理後 data.frame（NA 已替換）
#' @param file 輸出路徑
#' @param format "csv" 或 "sav"
export_clean_data <- function(clean_df, file, format = "csv") {
  df <- fix_utf8_df(clean_df)
  if (format == "sav") {
    haven::write_sav(df, file)
  } else {
    readr::write_csv(df, file)
  }
}

# ── 內部工具 ──────────────────────────────────────────────────
read_csv_auto <- function(path) {
  enc <- tryCatch({
    ge <- readr::guess_encoding(path, n_max = 20000)
    if (nrow(ge) > 0 && !is.na(ge$encoding[1])) ge$encoding[1] else "UTF-8"
  }, error = function(e) "UTF-8")

  read_with_enc <- function(encoding) {
    readr::read_csv(
      path,
      show_col_types = FALSE,
      progress       = FALSE,
      locale         = readr::locale(encoding = encoding)
    )
  }

  df <- tryCatch(read_with_enc(enc), error = function(e) NULL)
  if (is.null(df) && enc != "UTF-8") {
    df <- tryCatch(read_with_enc("UTF-8"), error = function(e) NULL)
  }
  if (is.null(df)) df <- tryCatch(read_with_enc("BIG5"), error = function(e) NULL)
  if (is.null(df)) df <- read_with_enc("Latin1")
  fix_utf8_df(df)
}

fix_utf8_chr <- function(x) {
  if (!is.character(x)) return(x)
  iconv(as.character(x), from = "", to = "UTF-8", sub = "")
}

fix_utf8_df <- function(df) {
  for (nm in names(df)) {
    x <- df[[nm]]
    if (inherits(x, "labelled") && is.numeric(x)) next
    if (inherits(x, "labelled") || is.character(x) || is.factor(x)) {
      df[[nm]] <- fix_utf8_chr(as.character(x))
    }
  }
  df
}
