# ── 空白標記表 ────────────────────────────────────────────────

#' 回傳空的標記表 data.frame
empty_flag_table <- function() {
  data.frame(ID = character(), 欄位 = character(),
             處置 = character(), 說明 = character(),
             stringsAsFactors = FALSE)
}

# ── T/F 矩陣操作 ──────────────────────────────────────────────

#' 初始化全 FALSE 的 T/F 矩陣
#'
#' @param df 原始資料 data.frame
#' @param id_col 字串，ID 欄位名稱
#' @return data.frame：首欄為 ID，其餘欄為 FALSE
init_flag_matrix <- function(df, id_col) {
  var_cols <- setdiff(names(df), id_col)
  tf <- as.data.frame(matrix(FALSE, nrow = nrow(df), ncol = length(var_cols)))
  names(tf) <- var_cols
  result <- cbind(df[[id_col]], tf)
  names(result)[1] <- id_col
  result
}

#' 將標記表轉換為 T/F 矩陣 data.frame
#'
#' @param flag_table data.frame：ID | 欄位 | 處置 | 說明
#' @param df 原始資料 data.frame
#' @param id_col 字串，ID 欄位名稱
#' @return data.frame：首欄為 ID，其餘欄為 TRUE/FALSE
flag_table_to_matrix <- function(flag_table, df, id_col) {
  tf <- init_flag_matrix(df, id_col)
  if (is.null(flag_table) || nrow(flag_table) == 0) return(tf)

  tf_ids    <- as.character(tf[[id_col]])
  var_cols  <- setdiff(names(tf), id_col)

  ft <- as.data.frame(flag_table, stringsAsFactors = FALSE)
  ft$ID   <- as.character(ft$ID)
  ft$欄位 <- as.character(ft$欄位)
  ft$處置 <- as.character(ft$處置)

  row_idx <- match(ft$ID, tf_ids)
  col_idx <- match(ft$欄位, var_cols)
  is_true <- ft$處置 %in% c("TRUE", "排除")
  ok      <- !is.na(row_idx) & !is.na(col_idx)
  if (!any(ok)) return(tf)

  # Use matrix indexing for fast bulk assignment on large flag tables.
  tf_mat <- as.matrix(tf[, var_cols, drop = FALSE])
  tf_mat[cbind(row_idx[ok], col_idx[ok])] <- is_true[ok]
  tf[, var_cols] <- as.data.frame(tf_mat, stringsAsFactors = FALSE)
  tf
}

#' 將 T/F 矩陣轉換為標記表（長格式），僅保留 TRUE 格子
#'
#' @param tf_df data.frame：首欄為 ID，其餘欄為 TRUE/FALSE
#' @param id_col 字串，ID 欄位名稱
#' @return data.frame：ID | 欄位 | 處置 | 說明
matrix_to_flag_table <- function(tf_df, id_col) {
  var_cols <- setdiff(names(tf_df), id_col)
  rows <- list()
  for (col_nm in var_cols) {
    true_ids <- as.character(tf_df[[id_col]])[tf_df[[col_nm]] == TRUE]
    if (length(true_ids) > 0) {
      rows[[col_nm]] <- data.frame(
        ID   = true_ids,
        欄位 = col_nm,
        處置 = "排除",
        說明 = "不合理值",
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0) return(empty_flag_table())
  do.call(rbind, rows)
}

# ── 規則引擎 ─────────────────────────────────────────────────

#' 執行規則檢查引擎
#'
#' 規則表格式：rule_id | group | condition | filter | description
#' condition 為 R 語法字串，eval(parse(text=condition), envir=df)
#' filter（選填）為預先縮小資料的 R 條件字串
#'
#' @param df 原始資料 data.frame
#' @param rules 規則表 data.frame（5 欄）
#' @param id_col 字串，ID 欄位名稱
#' @return data.frame：ID | rule_id | group | condition | description
run_checks <- function(df, rules, id_col = "release_id") {
  results <- list()
  for (i in seq_len(nrow(rules))) {
    rule       <- rules[i, ]
    filter_str <- if (!is.na(rule$filter) && nchar(trimws(rule$filter)) > 0) rule$filter else NULL
    sub_df     <- if (!is.null(filter_str)) {
      tryCatch(df[eval(parse(text = filter_str), envir = df), ], error = function(e) df)
    } else df

    tryCatch({
      flag     <- eval(parse(text = rule$condition), envir = sub_df)
      flag_ids <- as.character(sub_df[[id_col]])[which(flag)]
      if (length(flag_ids) > 0) {
        results[[as.character(rule$rule_id)]] <- data.frame(
          ID          = flag_ids,
          rule_id     = as.character(rule$rule_id),
          group       = as.character(rule$group),
          condition   = as.character(rule$condition),
          description = as.character(rule$description),
          stringsAsFactors = FALSE
        )
      }
    }, error = function(e) NULL)
  }
  if (length(results) == 0) {
    return(data.frame(
      ID = character(), rule_id = character(), group = character(),
      condition = character(), description = character(),
      stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, results)
}

# ── 標記表操作 ────────────────────────────────────────────────

#' 驗證新增一列標記是否合法
#'
#' @param id_val 使用者輸入的 ID 值
#' @param col_val 使用者輸入的欄位名稱
#' @param df 原始資料 data.frame
#' @param id_col 字串，ID 欄位名稱
#' @param existing_table 目前的標記表
#' @return list(ok = logical, msg = character)
validate_flag_row <- function(id_val, col_val, df, id_col, existing_table) {
  if (is.null(id_val) || !nzchar(trimws(id_val)))
    return(list(ok = FALSE, msg = "ID 值不得為空。"))
  if (is.null(col_val) || !nzchar(trimws(col_val)))
    return(list(ok = FALSE, msg = "欄位名稱不得為空。"))

  valid_ids  <- as.character(df[[id_col]])
  valid_cols <- setdiff(names(df), id_col)

  if (!id_val %in% valid_ids)
    return(list(ok = FALSE, msg = paste0("ID「", id_val, "」在資料中不存在。")))
  if (!col_val %in% valid_cols)
    return(list(ok = FALSE, msg = paste0("欄位「", col_val, "」在資料中不存在。")))
  if (!is.null(existing_table) && nrow(existing_table) > 0) {
    if (any(existing_table$ID == id_val & existing_table$欄位 == col_val))
      return(list(ok = FALSE,
                  msg = paste0("ID「", id_val, "」+ 欄位「", col_val, "」組合已存在，請勿重複。")))
  }
  list(ok = TRUE, msg = "")
}

#' 去重追加標記表（ID + 欄位 為 key，保留現有，僅追加全新列）
#'
#' @param existing 現有標記表
#' @param new_rows 要追加的標記表
#' @return 合併後的標記表
merge_flag_tables <- function(existing, new_rows) {
  if (is.null(new_rows)  || nrow(new_rows) == 0)  return(existing)
  if (is.null(existing) || nrow(existing) == 0)   return(new_rows)

  existing_keys <- paste(existing$ID, existing$欄位, sep = "\u2603")
  new_keys      <- paste(new_rows$ID, new_rows$欄位, sep = "\u2603")
  to_add        <- new_rows[!new_keys %in% existing_keys, , drop = FALSE]

  if (nrow(to_add) == 0) return(existing)
  rbind(existing, to_add)
}

# ── 匯入解析 ─────────────────────────────────────────────────

#' 匯入標記檢查表 CSV（ID | 欄位 | 處置 | 說明）
#'
#' @param path CSV 檔案路徑
#' @return list(ok, flag_table, msg)
parse_import_checklist <- function(path) {
  imported <- tryCatch(readr::read_csv(path, show_col_types = FALSE), error = function(e) NULL)
  if (is.null(imported))
    return(list(ok = FALSE, flag_table = NULL, msg = "CSV 讀取失敗，請確認檔案格式。"))

  flag_cols <- c("ID", "欄位", "處置", "說明")
  if (!all(flag_cols %in% names(imported)))
    return(list(ok = FALSE, flag_table = NULL,
                msg = "格式不符：欄位需包含「ID | 欄位 | 處置 | 說明」。"))

  ft <- as.data.frame(imported[, flag_cols])
  ft[] <- lapply(ft, as.character)
  list(ok = TRUE, flag_table = ft,
       msg = sprintf("成功匯入標記檢查表，共 %d 列。", nrow(ft)))
}

#' 匯入 T/F 矩陣 CSV（首欄為 ID，其餘欄為 TRUE/FALSE）並轉為標記表
#'
#' @param path CSV 檔案路徑
#' @param id_col 字串，ID 欄位名稱
#' @return list(ok, flag_table, msg)
parse_import_tf <- function(path, id_col) {
  imported <- tryCatch(readr::read_csv(path, show_col_types = FALSE), error = function(e) NULL)
  if (is.null(imported))
    return(list(ok = FALSE, flag_table = NULL, msg = "CSV 讀取失敗，請確認檔案格式。"))

  if (!id_col %in% names(imported))
    return(list(ok = FALSE, flag_table = NULL,
                msg = sprintf("T/F CSV 中未找到 ID 欄「%s」。", id_col)))

  ft <- matrix_to_flag_table(as.data.frame(imported), id_col)
  list(ok = TRUE, flag_table = ft,
       msg = sprintf("成功匯入 T/F 矩陣，轉換為 %d 列標記。", nrow(ft)))
}

#' 自動判斷格式並解析匯入檔（向後相容）
parse_import <- function(file_path, df, id_col) {
  r1 <- parse_import_checklist(file_path)
  if (r1$ok) return(r1)
  r2 <- parse_import_tf(file_path, id_col)
  if (r2$ok) return(r2)
  list(ok = FALSE, flag_table = NULL,
       msg = "無法辨識檔案格式。請確認欄位包含「ID | 欄位 | 處置 | 說明」或為 T/F 矩陣（首欄為 ID）。")
}

# ── CLEAN 遮罩 ────────────────────────────────────────────────

#' 套用 T/F 遮罩，將 TRUE 格子替換為 NA
#'
#' @param df 原始資料 data.frame
#' @param tf_df T/F 矩陣 data.frame（首欄為 ID，其餘欄為布林）
#' @param id_col 字串，ID 欄位名稱
#' @return list(clean_df, n_cells, n_rows, n_cols, affected_rows)
apply_tf_mask <- function(df, tf_df, id_col) {
  clean_df      <- df
  df_ids        <- as.character(df[[id_col]])
  tf_ids        <- as.character(tf_df[[id_col]])
  var_cols      <- intersect(setdiff(names(tf_df), id_col), names(df))
  n_cells       <- 0L
  n_cols        <- 0L
  affected_rows <- logical(nrow(df))

  id_map <- match(df_ids, tf_ids)
  mapped <- !is.na(id_map)

  for (col_nm in var_cols) {
    tf_col <- tf_df[[col_nm]]
    mark   <- logical(nrow(df))
    mark[mapped] <- as.logical(tf_col[id_map[mapped]])
    mark[is.na(mark)] <- FALSE
    hit <- which(mark)
    if (length(hit) == 0) next

    clean_df[hit, col_nm] <- NA
    n_cells <- n_cells + length(hit)
    n_cols  <- n_cols + 1L
    affected_rows[hit] <- TRUE
  }

  list(
    clean_df      = clean_df,
    n_cells       = n_cells,
    n_rows        = sum(affected_rows),
    n_cols        = n_cols,
    affected_rows = which(affected_rows)
  )
}
