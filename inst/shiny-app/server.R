server <- function(input, output, session) {

  # ── Global helpers（需在所有 reactiveVal 之前定義）────────────
  `%||%` <- function(a, b) if (is.null(a)) b else a

  empty_rules_table_df <- function() {
    data.frame(rule_id = character(), group = character(),
               condition = character(), filter = character(),
               target_cols = character(), description = character(),
               stringsAsFactors = FALSE)
  }

  # ── 全域 reactiveVal ─────────────────────────────────────────
  raw_data      <- shiny::reactiveVal(NULL)
  flag_table    <- shiny::reactiveVal(empty_flag_table())
  rules_table   <- shiny::reactiveVal(empty_rules_table_df())
  staged_rules  <- shiny::reactiveVal(NULL)
  check_results <- shiny::reactiveVal(NULL)
  clean_result  <- shiny::reactiveVal(NULL)
  custom_tf_df  <- shiny::reactiveVal(NULL)

  # Rule builder state
  cond_rows    <- shiny::reactiveVal(list())
  filter_rows  <- shiny::reactiveVal(list())
  cond_next_id <- shiny::reactiveVal(1L)
  filt_next_id <- shiny::reactiveVal(1L)

  # ══════════════════════════════════════════════════════════════
  # Condition row helpers
  # ══════════════════════════════════════════════════════════════

  # Create a new condition row spec (only structural fields)
  make_cond_row <- function(id, row_type = "compare") {
    list(id = id, row_type = row_type, connector = "AND")
  }

  # Input ID helper for a given row prefix + name
  # prefix: "c" for condition builder, "f" for filter builder
  rb_iid <- function(prefix, nm, rid) paste0(prefix, "_rb_", nm, "_", rid)

  # Build R expression string from current rows + live input values
  build_expr_from_rows <- function(rows, input, prefix) {
    if (length(rows) == 0) return("")

    iid <- function(nm, rid) rb_iid(prefix, nm, rid)

    parts <- vapply(rows, function(r) {
      rid   <- r$id
      type  <- input[[iid("type",   rid)]] %||% r$row_type
      field <- trimws(input[[iid("field",  rid)]] %||% "")
      op    <- input[[iid("op",     rid)]] %||% ">"
      vnum  <- input[[iid("valnum", rid)]]
      vmin  <- input[[iid("vmin",   rid)]]
      vmax  <- input[[iid("vmax",   rid)]]
      fb    <- trimws(input[[iid("fieldb", rid)]] %||% "")
      frefy <- trimws(input[[iid("fieldyref", rid)]] %||% "")
      frefm <- trimws(input[[iid("fieldmref", rid)]] %||% "")
      vtxt  <- trimws(input[[iid("valtxt", rid)]] %||% "")
      vcols <- input[[iid("valcols", rid)]] %||% character(0)

      if (type == "custom")  return(vtxt)
      if (type == "rowsums" && length(vcols) == 0) return("")
      if (type != "rowsums" && !nzchar(field)) return("")

      switch(type,
        compare = {
          if (is.null(vnum) || (is.numeric(vnum) && is.na(vnum))) ""
          else sprintf("%s %s %s", field, op, vnum)
        },
        missing = sprintf("%s(%s)", op, field),
        range = {
          p2 <- character(0)
          if (!is.null(vmin) && !is.na(vmin)) p2 <- c(p2, sprintf("%s < %s", field, vmin))
          if (!is.null(vmax) && !is.na(vmax)) p2 <- c(p2, sprintf("%s > %s", field, vmax))
          if (length(p2) == 0) "" else paste(p2, collapse = " | ")
        },
        inset = {
          vals_raw <- Filter(nzchar, trimws(strsplit(vtxt, ",")[[1]]))
          if (length(vals_raw) == 0) ""
          else {
            nums_ok  <- suppressWarnings(all(!is.na(as.numeric(vals_raw))))
            vals_fmt <- if (nums_ok) paste(vals_raw, collapse = ", ")
                        else paste(paste0('"', vals_raw, '"'), collapse = ", ")
            c_str <- sprintf("c(%s)", vals_fmt)
            if (op == "!%in%") sprintf("!%s %%in%% %s", field, c_str)
            else               sprintf("%s %%in%% %s",  field, c_str)
          }
        },
        age_months = {
          if (!nzchar(fb) || !nzchar(vtxt)) ""
          else sprintf("%s * 12 + %s %s %s", field, fb, op, vtxt)
        },
        visit_gap = {
          if (!nzchar(fb) || !nzchar(frefy) || !nzchar(frefm) || is.null(vnum) || is.na(vnum)) ""
          else sprintf("abs(%s - %s) * 12 + abs(%s - %s) %s %s",
                       field, frefy, fb, frefm, op, vnum)
        },
        rowsums = {
          if (is.null(vnum) || (is.numeric(vnum) && is.na(vnum))) ""
          else sprintf("rowSums(cbind(%s), na.rm = TRUE) %s %s",
                       paste(vcols, collapse = ", "), op, vnum)
        },
        cross = if (!nzchar(fb)) "" else sprintf("%s %s %s", field, op, fb),
        ""
      )
    }, character(1))

    non_empty <- which(nzchar(trimws(parts)))
    if (length(non_empty) == 0) return("")

    # Left-associative grouping: each new row wraps the accumulated result in parens.
    # Ensures unambiguous evaluation order regardless of AND/OR mixing.
    # e.g. A OR B AND C  →  ((A | B) & C)
    result <- parts[non_empty[1]]
    for (k in seq_along(non_empty)[-1]) {
      prev_row <- rows[[non_empty[k - 1]]]
      conn_val <- input[[paste0(prefix, "_rb_conn_", prev_row$id)]] %||% "AND"
      r_conn   <- if (conn_val == "AND") "&" else "|"
      result   <- sprintf("(%s %s %s)", result, r_conn, parts[non_empty[k]])
    }
    result
  }

  # Render the skeleton UI for one condition row (uiOutput placeholders for op/val)
  render_cond_row_skeleton <- function(row, var_choices, is_last, prefix) {
    rid <- row$id
    iid <- function(nm) rb_iid(prefix, nm, rid)

    # Preserve current field selection across re-renders (no reactive dependency via isolate)
    current_field <- isolate(input[[iid("field")]]) %||% ""
    current_type  <- isolate(input[[iid("type")]]) %||% row$row_type
    default_field <- if (nzchar(current_field) && current_field %in% var_choices) {
      current_field
    } else if (current_type == "age_months" && "pfb03a" %in% var_choices) {
      "pfb03a"
    } else if (current_type == "visit_gap" && "heighy" %in% var_choices) {
      "heighy"
    } else {
      NULL
    }

    shiny::tagList(
      shiny::div(
        class = "cond-row border rounded px-2 pt-2 pb-1 mb-1",
        style = "background:#fafafa;",
        shiny::div(
          class = "d-flex align-items-start gap-2 flex-wrap",
          # Type selectInput
          shiny::div(style = "min-width:145px; flex:0 0 145px;",
            shiny::selectInput(iid("type"), NULL,
              choices  = c("數值比較"="compare", "缺失值"="missing",
                           "範圍外"="range", "集合判斷"="inset",
                           "月齡邏輯"="age_months", "訪問年月差"="visit_gap",
                           "多欄加總"="rowsums",
                           "跨欄比較"="cross", "自訂表達式"="custom"),
              selected = row$row_type, width = "100%")
          ),
          # Field A (hidden for rowsums — valcols in val_ui handles column selection)
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] !== 'rowsums' && input['%s'] !== 'custom'",
                                iid("type"), iid("type")),
            shiny::div(style = "min-width:140px; flex:1 1 140px;",
              shiny::selectizeInput(iid("field"), NULL,
                choices  = var_choices,
                selected = default_field,
                options  = list(placeholder = "欄位 A 年欄位", create = FALSE),
                width    = "100%")
            )
          ),
          # Operator (dynamic renderUI; only for types that use standalone operator)
          shiny::conditionalPanel(
            condition = sprintf(
              "['compare','cross','inset','missing'].includes(input['%s'])",
              iid("type")
            ),
            shiny::div(style = "min-width:110px; flex:0 0 110px;",
              shiny::uiOutput(paste0(prefix, "_rb_op_ui_", rid))
            )
          ),
          # Value area (dynamic renderUI)
          shiny::div(style = "min-width:150px; flex:1 1 150px;",
            shiny::uiOutput(paste0(prefix, "_rb_val_ui_", rid))
          ),
          # Delete button
          shiny::div(style = "flex:0 0 auto; padding-top:4px;",
            shiny::actionButton(iid("del"), NULL,
              icon    = shiny::icon("times"),
              class   = "btn-outline-danger btn-sm",
              onclick = sprintf(
                "Shiny.setInputValue('%s_del_row',%d,{priority:'event'})",
                prefix, rid))
          )
        )
      ),
      shiny::div(
        class = "text-muted small mt-1",
        shiny::uiOutput(paste0(prefix, "_rb_example_ui_", rid))
      ),
      # Connector between rows (not shown after last)
      if (!is_last) {
        shiny::div(class = "d-flex mb-1", style = "margin-left:8px;",
          shiny::selectInput(iid("conn"), NULL,
            choices  = c("且" = "AND", "或" = "OR"),
            selected = row$connector %||% "AND",
            width    = "80px")
        )
      }
    )
  }

  # Register dynamic renderUI outputs + type/connector sync observers for one row
  register_cond_row_outputs <- function(rid, prefix, rows_rv) {
    local({
      .rid     <- rid
      .prefix  <- prefix
      .rows_rv <- rows_rv
      iid <- function(nm) rb_iid(.prefix, nm, .rid)

      # Sync type change → update stored row_type (prevents type reset on next re-render)
      shiny::observeEvent(input[[iid("type")]], {
        rows <- .rows_rv()
        idx  <- which(vapply(rows, function(r) r$id == .rid, logical(1)))
        if (length(idx) == 1) {
          new_type <- input[[iid("type")]]
          if (!is.null(new_type) && rows[[idx]]$row_type != new_type) {
            rows[[idx]]$row_type <- new_type
            .rows_rv(rows)
          }
        }
      }, ignoreInit = TRUE, ignoreNULL = TRUE)

      # Sync connector change → update stored connector
      shiny::observeEvent(input[[iid("conn")]], {
        rows <- .rows_rv()
        idx  <- which(vapply(rows, function(r) r$id == .rid, logical(1)))
        if (length(idx) == 1) {
          conn_val <- input[[iid("conn")]] %||% "AND"
          if (rows[[idx]]$connector != conn_val) {
            rows[[idx]]$connector <- conn_val
            .rows_rv(rows)
          }
        }
      }, ignoreInit = TRUE, ignoreNULL = TRUE)

      # Smart defaults for common naming pairs (a/b, y/m) in month-related templates.
      shiny::observeEvent(list(input[[iid("type")]], input[[iid("field")]]), {
        type <- input[[iid("type")]] %||% "compare"
        f1   <- trimws(input[[iid("field")]] %||% "")
        if (!nzchar(f1)) {
          if (.prefix == "c" && type == "visit_gap") {
            shiny::updateSelectizeInput(session, iid("field"), selected = "heighy")
            if (!nzchar(trimws(input[[iid("fieldyref")]] %||% "")))
              shiny::updateSelectizeInput(session, iid("fieldyref"), selected = "int_y")
            if (!nzchar(trimws(input[[iid("fieldmref")]] %||% "")))
              shiny::updateSelectizeInput(session, iid("fieldmref"), selected = "int_m")
          }
          if (.prefix == "c" && type == "age_months") {
            shiny::updateSelectizeInput(session, iid("field"), selected = "pfb03a")
            if (is.null(input[[iid("valtxt")]]) || !nzchar(trimws(input[[iid("valtxt")]] %||% ""))) {
              shiny::updateTextInput(session, iid("valtxt"), value = "int_months")
            }
          }
          return()
        }

        if (type == "age_months") {
          f2 <- input[[iid("fieldb")]] %||% ""
          if (!nzchar(trimws(f2))) {
            cand <- if (grepl("a$", f1)) sub("a$", "b", f1) else ""
            if (nzchar(cand)) shiny::updateSelectizeInput(session, iid("fieldb"), selected = cand)
            if (is.null(input[[iid("valtxt")]]) || !nzchar(trimws(input[[iid("valtxt")]] %||% ""))) {
              shiny::updateTextInput(session, iid("valtxt"), value = "int_months")
            }
          }
        }

        if (type == "visit_gap") {
          f2 <- input[[iid("fieldb")]] %||% ""
          if (!nzchar(trimws(f2))) {
            cand_m <- if (grepl("y$", f1)) sub("y$", "m", f1) else ""
            if (nzchar(cand_m)) shiny::updateSelectizeInput(session, iid("fieldb"), selected = cand_m)
          }
          if (!nzchar(trimws(input[[iid("fieldyref")]] %||% ""))) {
            shiny::updateSelectizeInput(session, iid("fieldyref"), selected = "int_y")
          }
          if (!nzchar(trimws(input[[iid("fieldmref")]] %||% ""))) {
            shiny::updateSelectizeInput(session, iid("fieldmref"), selected = "int_m")
          }
        }
      }, ignoreInit = TRUE)

      # Operator UI (depends reactively on type)
      output[[paste0(.prefix, "_rb_op_ui_", .rid)]] <- shiny::renderUI({
        type <- input[[iid("type")]] %||% "compare"
        switch(type,
          compare = , cross = shiny::selectInput(
            iid("op"), NULL,
            choices  = c(
              "大於" = ">",
              "小於" = "<",
              "大於等於" = ">=",
              "小於等於" = "<=",
              "等於" = "==",
              "不等於" = "!="
            ),
            selected = ">", width = "100%"
          ),
          inset = shiny::selectInput(
            iid("op"), NULL,
            choices  = c("屬於"="%in%", "不屬於"="!%in%"),
            selected = "%in%", width = "100%"
          ),
          missing = shiny::selectInput(
            iid("op"), NULL,
            choices  = c("未填答區"="is.na", "已填答區"="!is.na"),
            selected = "is.na", width = "100%"
          ),
          NULL  # range, age_months, visit_gap, rowsums, custom have in-row/no operator
        )
      })

      # Value UI (depends reactively on type)
      output[[paste0(.prefix, "_rb_val_ui_", .rid)]] <- shiny::renderUI({
        type        <- input[[iid("type")]] %||% "compare"
        dat         <- raw_data()
        id_col_val  <- isolate(input$id_col)
        var_choices <- if (!is.null(dat) && !is.null(id_col_val))
          setdiff(names(dat), id_col_val) else character(0)

        switch(type,
          compare = shiny::numericInput(iid("valnum"), NULL, value = NA, width = "100%"),
          missing = shiny::div(class = "text-muted small pt-1 mb-0", "無需輸入值"),
          range   = shiny::div(
            class = "d-flex gap-1",
            shiny::numericInput(iid("vmin"), "下限 min", value = NA, width = "50%"),
            shiny::numericInput(iid("vmax"), "上限 max", value = NA, width = "50%")
          ),
          inset = shiny::textInput(
            iid("valtxt"), NULL,
            placeholder = "值以逗號分隔，例：1, 2, 3 或 \"a\", \"b\"",
            width = "100%"
          ),
          age_months = shiny::div(
            class = "d-flex align-items-start gap-2 flex-wrap",
            shiny::div(style = "min-width:140px; flex:1 1 140px;",
              shiny::selectizeInput(iid("fieldb"), "月欄位", choices = var_choices,
                selected = if ("pfb03b" %in% var_choices) "pfb03b" else NULL,
                options = list(placeholder = "月欄位 如 pfb03b", create = FALSE),
                width = "100%")
            ),
            shiny::div(style = "min-width:90px; flex:0 0 90px;",
              shiny::selectInput(iid("op"), "比較", choices = c(
                "大於" = ">",
                "小於" = "<",
                "大於等於" = ">=",
                "小於等於" = "<=",
                "等於" = "==",
                "不等於" = "!="
              ),
                                 selected = ">", width = "100%")
            ),
            shiny::div(style = "min-width:180px; flex:1 1 180px;",
              shiny::textInput(iid("valtxt"), "閾值或比較欄位",
                value = "int_months",
                placeholder = "例：int_months 或 36",
                width = "100%")
            )
          ),
          visit_gap = shiny::div(
            class = "d-flex align-items-start gap-2 flex-wrap",
            shiny::div(style = "min-width:130px; flex:1 1 130px;",
              shiny::selectizeInput(iid("fieldb"), "測量月欄位", choices = var_choices,
                selected = if ("heighm" %in% var_choices) "heighm" else NULL,
                options = list(placeholder = "如 heighm / weightm", create = FALSE),
                width = "100%")
            ),
            shiny::div(style = "min-width:130px; flex:1 1 130px;",
              shiny::selectizeInput(iid("fieldyref"), "訪問年欄位", choices = var_choices,
                selected = if ("int_y" %in% var_choices) "int_y" else NULL,
                options = list(placeholder = "通常 int_y", create = FALSE),
                width = "100%")
            ),
            shiny::div(style = "min-width:130px; flex:1 1 130px;",
              shiny::selectizeInput(iid("fieldmref"), "訪問月欄位", choices = var_choices,
                selected = if ("int_m" %in% var_choices) "int_m" else NULL,
                options = list(placeholder = "通常 int_m", create = FALSE),
                width = "100%")
            ),
            shiny::div(style = "min-width:90px; flex:0 0 90px;",
              shiny::selectInput(iid("op"), "比較", choices = c(
                "大於" = ">",
                "小於" = "<",
                "大於等於" = ">=",
                "小於等於" = "<=",
                "等於" = "==",
                "不等於" = "!="
              ),
                                 selected = ">", width = "100%")
            ),
            shiny::div(style = "min-width:120px; flex:0 0 120px;",
              shiny::numericInput(iid("valnum"), "月差閾值", value = 6, min = 0, width = "100%")
            )
          ),
          rowsums = shiny::div(
            class = "d-flex align-items-start gap-2 flex-wrap",
            shiny::div(style = "min-width:260px; flex:2 1 260px;",
              shiny::selectizeInput(iid("valcols"), "加總欄位 可多選",
                choices  = var_choices,
                multiple = TRUE,
                options  = list(placeholder = "選擇所有要加總的欄位"),
                width    = "100%")
            ),
            shiny::div(style = "min-width:90px; flex:0 0 90px;",
              shiny::selectInput(iid("op"), "比較", choices = c(
                "大於" = ">",
                "小於" = "<",
                "大於等於" = ">=",
                "小於等於" = "<=",
                "等於" = "==",
                "不等於" = "!="
              ),
                                 selected = ">", width = "100%")
            ),
            shiny::div(style = "min-width:120px; flex:0 0 120px;",
              shiny::numericInput(iid("valnum"), "比較閾值", value = 0, width = "100%")
            )
          ),
          cross = shiny::selectizeInput(
            iid("fieldb"), NULL,
            choices = var_choices,
            options = list(placeholder = "欄位 B", create = FALSE),
            width   = "100%"
          ),
          custom = shiny::textAreaInput(
            iid("valtxt"), NULL, rows = 3, resize = "vertical",
            placeholder = paste(
              "直接輸入任意 R 表達式，例如：",
              "postn02 > 36 & postn0502 == 1",
              "is.na(pfb0501a)",
              "rowSums(cbind(a, b, c), na.rm = TRUE) > 0",
              "grepl(\"^\\\\.\", as.character(open_text))",
              sep = "\n"),
            width = "100%"
          )
        )
      })

      # Per-type quick example shown under each condition row
      output[[paste0(.prefix, "_rb_example_ui_", .rid)]] <- shiny::renderUI({
        type <- input[[iid("type")]] %||% "compare"
        ex <- switch(type,
          compare   = "例：postn02 > 1000",
          missing   = "例：is.na(pfb0501a)",
          range     = "例：heigh < 20 | heigh > 130",
          inset     = "例：relationship %in% c(3, 28)",
          age_months= "例：pfb03a * 12 + pfb03b > int_months",
          visit_gap = "例：abs(heighy - int_y) * 12 + abs(heighm - int_m) > 6",
          rowsums   = "例：rowSums(cbind(pfa030404, pfa030402, pfa030401), na.rm = TRUE) > 0",
          cross     = "例：pfa07 == 1 & pfa0702 == 1",
          custom    = "例：postn02 > 36 & postn0502 == 1",
          "例："
        )
        shiny::span(ex)
      })
    })
  }

  # ══════════════════════════════════════════════════════════════
  # Tab 1：INPUT ─ 上傳資料
  # ══════════════════════════════════════════════════════════════

  shiny::observeEvent(input$file_upload, {
    f <- input$file_upload
    if (is.null(f)) return()
    notify_id <- shiny::showNotification("讀取資料中，請稍候…", duration = NULL, type = "message")
    on.exit(shiny::removeNotification(notify_id), add = TRUE)

    dat <- tryCatch(
      read_data_file(f$datapath, f$name),
      error = function(e) {
        shiny::showNotification(paste("讀檔失敗：", e$message), type = "error", duration = 10)
        NULL
      }
    )
    if (is.null(dat)) return()
    raw_data(dat)
    flag_table(empty_flag_table())
    rules_table(empty_rules_table_df())
    staged_rules(NULL)
    check_results(NULL)
    clean_result(NULL)
    custom_tf_df(NULL)
    cond_rows(list()); cond_next_id(1L)
    filter_rows(list()); filt_next_id(1L)
    shiny::updateSelectInput(session, "id_col",
                             choices = names(dat), selected = names(dat)[1])
  })

  output$upload_info_ui <- shiny::renderUI({
    dat <- raw_data(); shiny::req(dat)
    shiny::div(class = "alert alert-info",
               sprintf("已載入：%s", format_dims(nrow(dat), ncol(dat))))
  })

  output$id_col_info_ui <- shiny::renderUI({
    dat <- raw_data(); shiny::req(dat); shiny::req(input$id_col)
    n_unique <- length(unique(dat[[input$id_col]]))
    shiny::tags$p(class = "text-muted",
                  sprintf("唯一值數：%d（共 %d 列）", n_unique, nrow(dat)))
  })

  output$preview_table <- shiny::renderTable({
    dat <- raw_data(); shiny::req(dat)
    head(dat, 10)
  }, striped = TRUE, spacing = "s")

  # ══════════════════════════════════════════════════════════════
  # Tab 2：RULE ─ 規則建立器（多行條件列表）
  # ══════════════════════════════════════════════════════════════

  # ── Builder renderUI ─────────────────────────────────────────

  get_var_choices <- function() {
    dat <- raw_data()
    id_col_val <- input$id_col
    if (!is.null(dat) && !is.null(id_col_val)) setdiff(names(dat), id_col_val)
    else character(0)
  }

  output$cond_builder_ui <- shiny::renderUI({
    rows <- cond_rows()
    vc   <- get_var_choices()
    if (length(rows) == 0) {
      return(shiny::p(class = "text-muted small mb-0",
                      "點擊「+ 新增條件列」開始建立檢查條件。"))
    }
    do.call(shiny::tagList, lapply(seq_along(rows), function(i) {
      render_cond_row_skeleton(rows[[i]], vc, i == length(rows), "c")
    }))
  })

  output$filter_builder_ui <- shiny::renderUI({
    rows <- filter_rows()
    vc   <- get_var_choices()
    if (length(rows) == 0) {
      return(shiny::p(class = "text-muted small mb-0",
                      "選填 點擊「+ 新增 filter 列」縮小套用範圍。"))
    }
    do.call(shiny::tagList, lapply(seq_along(rows), function(i) {
      render_cond_row_skeleton(rows[[i]], vc, i == length(rows), "f")
    }))
  })

  # ── Add / Delete rows ────────────────────────────────────────

  shiny::observeEvent(input$c_add_row, {
    new_id <- cond_next_id()
    cond_next_id(new_id + 1L)
    cond_rows(c(cond_rows(), list(make_cond_row(new_id))))
    register_cond_row_outputs(new_id, "c", cond_rows)
  })

  shiny::observeEvent(input$f_add_row, {
    new_id <- filt_next_id()
    filt_next_id(new_id + 1L)
    filter_rows(c(filter_rows(), list(make_cond_row(new_id))))
    register_cond_row_outputs(new_id, "f", filter_rows)
  })

  shiny::observeEvent(input$c_del_row, {
    rid  <- as.integer(input$c_del_row)
    rows <- cond_rows()
    cond_rows(rows[!vapply(rows, function(r) r$id == rid, logical(1))])
  })

  shiny::observeEvent(input$f_del_row, {
    rid  <- as.integer(input$f_del_row)
    rows <- filter_rows()
    filter_rows(rows[!vapply(rows, function(r) r$id == rid, logical(1))])
  })

  # ── Expression preview reactives ─────────────────────────────

  condition_preview_str <- shiny::reactive({
    build_expr_from_rows(cond_rows(), input, "c")
  })

  filter_preview_str <- shiny::reactive({
    build_expr_from_rows(filter_rows(), input, "f")
  })

  output$rule_condition_preview <- shiny::renderText({
    s <- condition_preview_str()
    if (!nzchar(s)) "尚未建立任何條件" else s
  })

  output$rule_filter_preview <- shiny::renderText({
    s <- filter_preview_str()
    if (!nzchar(s)) "（空白，不進行預先篩選）" else s
  })

  # ── target_cols ──────────────────────────────────────────────

  # Update selectize choices when data loads
  shiny::observe({
    dat <- raw_data(); shiny::req(dat); shiny::req(input$id_col)
    shiny::updateSelectizeInput(session, "rule_target_cols_manual",
                                choices = setdiff(names(dat), input$id_col), server = TRUE)
  })

  # Auto-preselect from compare/missing/range rows — hint only, user can adjust
  # NOTE: updateSelectizeInput 是非同步的；add_rule 不依賴這個結果，
  #       而是在按鈕觸發時從 cond_rows + live input 直接算，避免 race condition。
  shiny::observe({
    rows <- cond_rows()
    dat  <- raw_data()
    if (is.null(dat) || length(rows) == 0) return()
    vc <- setdiff(names(dat), input$id_col %||% "")
    auto_fields <- compute_auto_tc(rows, input, vc)
    shiny::updateSelectizeInput(session, "rule_target_cols_manual", selected = auto_fields)
  })

  # 從 cond_rows + live input 直接計算 auto target_cols（不依賴 selectize 狀態）
  compute_auto_tc <- function(rows, input, vc) {
    unique(unlist(lapply(rows, function(r) {
      type  <- input[[rb_iid("c", "type",   r$id)]] %||% r$row_type
      field <- trimws(input[[rb_iid("c", "field",  r$id)]] %||% "")
      fb    <- trimws(input[[rb_iid("c", "fieldb", r$id)]] %||% "")
      frefy <- trimws(input[[rb_iid("c", "fieldyref", r$id)]] %||% "")
      frefm <- trimws(input[[rb_iid("c", "fieldmref", r$id)]] %||% "")
      vcols <- input[[rb_iid("c", "valcols", r$id)]] %||% character(0)
      switch(type,
        compare = , missing = , range = , inset =
          if (nzchar(field) && field %in% vc) field else character(0),
        age_months = , cross = unique(c(
          if (nzchar(field) && field %in% vc) field else character(0),
          if (nzchar(fb)    && fb    %in% vc) fb    else character(0)
        )),
        visit_gap = unique(c(
          if (nzchar(field) && field %in% vc) field else character(0),
          if (nzchar(fb)    && fb    %in% vc) fb    else character(0),
          if (nzchar(frefy) && frefy %in% vc) frefy else character(0),
          if (nzchar(frefm) && frefm %in% vc) frefm else character(0)
        )),
        rowsums = Filter(function(x) x %in% vc, vcols),
        character(0)  # custom: no auto-detection
      )
    })))
  }

  # ── 新增規則 ─────────────────────────────────────────────────
  next_rule_id <- function(existing_ids) {
    k <- max(length(existing_ids), 0L) + 1L
    rid <- sprintf("R%03d", k)
    while (rid %in% existing_ids) {
      k <- k + 1L
      rid <- sprintf("R%03d", k)
    }
    rid
  }

  shiny::observeEvent(input$add_rule, {
    cond <- condition_preview_str()
    if (!nzchar(trimws(cond))) {
      shiny::showNotification("請先建立至少一個條件列（condition）。", type = "warning")
      return()
    }
    rule_id_val <- next_rule_id(rules_table()$rule_id)

    # 在按鈕觸發當下，從 cond_rows + live input 直接算 auto_tc（不走 selectize 非同步路徑）
    dat <- raw_data()
    vc  <- if (!is.null(dat) && !is.null(input$id_col)) setdiff(names(dat), input$id_col) else character(0)
    auto_tc   <- compute_auto_tc(cond_rows(), input, vc)
    manual_tc <- input$rule_target_cols_manual %||% character(0)
    final_tc  <- paste(unique(c(auto_tc, manual_tc)), collapse = ",")

    new_rule <- data.frame(
      rule_id     = rule_id_val,
      group       = trimws(input$rule_group),
      condition   = cond,
      filter      = filter_preview_str(),
      target_cols = final_tc,
      description = trimws(input$rule_desc),
      stringsAsFactors = FALSE
    )
    rules_table(rbind(rules_table(), new_rule))
    # Clear builder
    cond_rows(list()); cond_next_id(1L)
    filter_rows(list()); filt_next_id(1L)
    shiny::updateTextInput(session, "rule_group",    value = "")
    shiny::updateTextInput(session, "rule_desc",     value = "")
    shiny::showNotification(
      sprintf("已新增規則「%s」（作用欄位：%s）。",
              rule_id_val, if (nzchar(final_tc)) final_tc else "（未設定）"),
      type = "message")
  })

  # ── 規則清單 DT ──────────────────────────────────────────────
  # 欄位：rule_id(0)|group(1)|condition(2)|filter(3)|target_cols(4)|description(5)|刪除(6)

  output$rules_count_ui <- shiny::renderUI({
    rt <- rules_table()
    if (nrow(rt) == 0) {
      shiny::div(class = "alert alert-secondary", "目前無規則，請使用上方建立器新增或匯入。")
    } else {
      n_no_target <- sum(!nzchar(trimws(rt$target_cols)))
      msg <- sprintf("共 %d 條規則。", nrow(rt))
      if (n_no_target > 0) {
        msg <- paste0(msg, sprintf("（%d 條未設定作用欄位，套用至 FLAG 時將略過）", n_no_target))
      }
      shiny::div(class = if (n_no_target > 0) "alert alert-warning" else "alert alert-info", msg)
    }
  })

  output$rules_dt <- DT::renderDataTable({
    rt <- rules_table()
    rt_display <- rt
    rt_display$刪除 <- vapply(seq_len(nrow(rt)), function(i) {
      as.character(shiny::actionButton(
        inputId = paste0("del_rule_", i),
        label   = "刪除",
        class   = "btn btn-danger btn-sm",
        onclick = sprintf("Shiny.setInputValue('delete_rule_row',%d,{priority:'event'})", i)
      ))
    }, character(1))

    DT::datatable(
      rt_display, escape = FALSE, rownames = FALSE, selection = "none",
      editable = list(target = "cell", disable = list(columns = c(6L))),
      options  = list(
        pageLength = 10, dom = "tip",
        ordering = FALSE,
        columnDefs = list(
          list(orderable = FALSE, targets = 6),
          list(width = "80px",  targets = 6),
          list(width = "200px", targets = 2),
          list(width = "130px", targets = 3),
          list(width = "130px", targets = 4)
        )
      )
    )
  }, server = TRUE)

  rules_dt_proxy <- DT::dataTableProxy("rules_dt")

  shiny::observeEvent(input$delete_rule_row, {
    idx <- as.integer(input$delete_rule_row)
    rt  <- rules_table()
    if (idx >= 1L && idx <= nrow(rt)) rules_table(rt[-idx, , drop = FALSE])
  })

  shiny::observeEvent(input$rules_dt_cell_edit, {
    info     <- input$rules_dt_cell_edit
    rt       <- rules_table()
    col_name <- names(rt)[info$col + 1L]
    if (!col_name %in% c("rule_id","group","condition","filter","target_cols","description")) return()
    rt[info$row, col_name] <- info$value
    rules_table(rt)
  })

  # ── 匯出規則表 ───────────────────────────────────────────────
  output$dl_rules_csv <- shiny::downloadHandler(
    filename = function() paste0("rules_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content  = function(file) readr::write_csv(rules_table(), file)
  )
  shiny::outputOptions(output, "dl_rules_csv", suspendWhenHidden = FALSE)

  # ── 匯入規則表（兩步驟）─────────────────────────────────────

  shiny::observeEvent(input$import_rules_file, {
    f <- input$import_rules_file
    if (is.null(f)) { staged_rules(NULL); return() }
    imported <- tryCatch(
      readr::read_csv(f$datapath, show_col_types = FALSE, progress = FALSE),
      error = function(e) NULL
    )
    if (is.null(imported)) {
      staged_rules(NULL)
      shiny::showNotification("規則表讀取失敗。", type = "error"); return()
    }
    req_cols <- c("rule_id", "group", "condition", "filter", "description")
    if (!all(req_cols %in% names(imported))) {
      staged_rules(NULL)
      shiny::showNotification(
        paste0("欄位不足，需包含：", paste(req_cols, collapse = " | ")), type = "error"); return()
    }
    if (!"target_cols" %in% names(imported)) imported$target_cols <- ""
    all_cols <- c("rule_id","group","condition","filter","target_cols","description")
    staged <- as.data.frame(imported[, all_cols])
    staged[] <- lapply(staged, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
    staged$target_cols <- gsub(";", ",", staged$target_cols)
    staged_rules(staged)
  })

  output$staged_rules_preview_ui <- shiny::renderUI({
    sr <- staged_rules()
    if (is.null(sr)) return(NULL)
    existing_ids <- rules_table()$rule_id
    n_new <- sum(!sr$rule_id %in% existing_ids)
    n_dup <- nrow(sr) - n_new
    shiny::div(
      class = "mt-2",
      shiny::div(
        class = if (n_new > 0) "alert alert-info" else "alert alert-secondary",
        sprintf("已讀取 %d 條規則：%d 條可追加，%d 條 rule_id 重複（將略過）。",
                nrow(sr), n_new, n_dup)
      ),
      if (nrow(sr) > 0) shiny::div(class = "kit-table-scroll",
        shiny::tableOutput("staged_rules_table"))
    )
  })

  output$staged_rules_table <- shiny::renderTable({
    sr <- staged_rules(); shiny::req(sr)
    head(sr, 5)[, c("rule_id","group","condition","target_cols","description")]
  }, striped = TRUE, spacing = "xs")

  shiny::observeEvent(input$do_import_rules, {
    sr <- staged_rules()
    if (is.null(sr) || nrow(sr) == 0) {
      shiny::showNotification("請先選擇規則表 CSV 檔。", type = "warning"); return()
    }
    existing <- rules_table()
    to_add   <- sr[!sr$rule_id %in% existing$rule_id, , drop = FALSE]
    if (nrow(to_add) == 0) {
      shiny::showNotification("所有 rule_id 均已存在，無新增。", type = "warning")
      staged_rules(NULL); return()
    }
    rules_table(rbind(existing, to_add))
    staged_rules(NULL)
    shiny::showNotification(
      sprintf("成功匯入 %d 條規則（略過 %d 條重複）。", nrow(to_add), nrow(sr) - nrow(to_add)),
      type = "message")
  })

  # ── 執行規則 ─────────────────────────────────────────────────
  shiny::observeEvent(input$run_checks_btn, {
    dat <- raw_data()
    if (is.null(dat)) {
      shiny::showNotification("請先在「匯入資料」分頁上傳資料。", type = "warning"); return()
    }
    rt <- rules_table()
    if (nrow(rt) == 0) {
      shiny::showNotification("規則清單為空，請先新增規則。", type = "warning"); return()
    }
    result <- tryCatch({
      shiny::withProgress(message = "執行規則中", value = 0, {
        shiny::incProgress(0.1, detail = "檢查規則與資料")
        out <- run_checks(dat, rt, input$id_col)
        shiny::incProgress(0.9, detail = "完成")
        out
      })
    }, error = function(e) {
      shiny::showNotification(paste("執行失敗：", e$message), type = "error"); NULL
    })
    check_results(result)
  })

  output$run_checks_status_ui <- shiny::renderUI({
    cr <- check_results()
    if (is.null(cr)) return(NULL)
    if (nrow(cr) == 0) {
      shiny::div(class = "alert alert-success", "規則執行完畢，無違規觀測。")
    } else {
      shiny::div(class = "alert alert-warning",
                 sprintf("共發現 %d 筆違規觀測（涉及 %d 條規則，%d 個唯一 ID）。",
                         nrow(cr), length(unique(cr$rule_id)), length(unique(cr$ID))))
    }
  })

  output$check_results_dt <- DT::renderDataTable({
    cr <- check_results()
    if (is.null(cr) || nrow(cr) == 0) {
      return(DT::datatable(data.frame(訊息 = "尚未執行規則或無違規結果"),
                           rownames = FALSE, options = list(dom = "t")))
    }
    DT::datatable(cr[, c("ID","rule_id","group","description"), drop = FALSE],
                  rownames = FALSE, selection = "none",
                  options  = list(pageLength = 10, dom = "tip", scrollX = TRUE))
  }, server = TRUE)

  output$dl_check_results <- shiny::downloadHandler(
    filename = function() paste0("check_results_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content  = function(file) { cr <- shiny::isolate(check_results()); if (!is.null(cr)) readr::write_csv(cr, file) }
  )
  shiny::outputOptions(output, "dl_check_results", suspendWhenHidden = FALSE)

  # ── 套用至建立標記 (個別) ───────────────────────────────────
  shiny::observeEvent(input$push_to_flag, {
    cr <- check_results()
    rt <- rules_table()
    if (is.null(cr) || nrow(cr) == 0) {
      shiny::showNotification("無違規結果，請先執行規則檢查。", type = "warning"); return()
    }
    summary_df <- do.call(rbind, lapply(unique(cr$rule_id), function(rid) {
      sub    <- cr[cr$rule_id == rid, ]
      rt_row <- rt[rt$rule_id == rid, ]
      tc     <- if (nrow(rt_row) > 0) trimws(rt_row$target_cols[1]) else ""
      data.frame(rule_id=rid, group=if (nrow(rt_row)>0) sub$group[1] else "（找不到）",
                 target_cols=if (nzchar(tc)) tc else "⚠ 未設定（將略過）",
                 違規筆數=nrow(sub), 說明=if (nrow(rt_row)>0) sub$description[1] else "—",
                 has_target=nzchar(tc), stringsAsFactors=FALSE)
    }))
    n_will_push <- sum(summary_df$has_target)
    n_will_skip <- sum(!summary_df$has_target)
    shiny::showModal(shiny::modalDialog(
      title = "套用規則結果至建立標記 (個別)", size = "l",
      shiny::h5("套用摘要"),
      if (n_will_skip > 0) shiny::div(
        class = "alert alert-warning",
        sprintf("%d 條規則未設定作用欄位（⚠ 未設定），將略過；%d 條規則將套用。",
                n_will_skip, n_will_push),
        shiny::tags$br(),
        shiny::tags$small(
          "作用欄位（target_cols）說明：規則建立器會自動偵測；",
          "若顯示「⚠ 未設定」，請回「建立規則 (批次)」分頁找到該規則並在 target_cols 欄位補填欄位名稱。"
        )
      ),
      shiny::p(class="text-muted small",
               "每條規則的違規 ID 將與其作用欄位各自建立標記列；重複的 ID × 欄位 略過。"),
      shiny::tableOutput("push_modal_summary"),
      shiny::hr(),
      shiny::selectInput("push_action", "處置（套用至所有新增列）",
                         choices = c("排除"="排除","不排除"="不排除"), selected = "排除"),
      shiny::selectInput(
        "push_target_scope", "作用欄位套用範圍",
        choices = c(
          "完整（依規則 target_cols 全部套用）" = "full",
          "保守（每條規則只取第一個 target 欄位）" = "first_only",
          "保守（排除參考欄位 int_months/int_y/int_m）" = "exclude_ref"
        ),
        selected = "full"
      ),
      footer = shiny::tagList(
        shiny::actionButton("confirm_push_to_flag", "確認套用",
                            class = if (n_will_push > 0) "btn-primary" else "btn-secondary"),
        shiny::modalButton("取消")
      ),
      easyClose = FALSE
    ))
  })

  output$push_modal_summary <- shiny::renderTable({
    cr <- check_results(); rt <- rules_table()
    if (is.null(cr) || nrow(cr) == 0) return(data.frame(說明="無違規結果"))
    do.call(rbind, lapply(unique(cr$rule_id), function(rid) {
      sub <- cr[cr$rule_id == rid, ]; rt_row <- rt[rt$rule_id == rid, ]
      tc  <- if (nrow(rt_row) > 0) trimws(rt_row$target_cols[1]) else ""
      data.frame(rule_id=rid, target_cols=if(nzchar(tc)) tc else "⚠ 未設定",
                 違規筆數=nrow(sub), 說明=sub$description[1], stringsAsFactors=FALSE)
    }))
  }, striped = TRUE, spacing = "s")

  shiny::observeEvent(input$confirm_push_to_flag, {
    tryCatch({
      cr     <- check_results()
      rt     <- rules_table()
      action <- input$push_action %||% "排除"
      scope_mode <- input$push_target_scope %||% "full"

      if (is.null(cr) || nrow(cr) == 0) { shiny::removeModal(); return() }

      # Build rows per rule, collecting per-rule diagnostics
      rule_diag <- list()
      all_rows  <- list()
      rule_ids  <- unique(cr$rule_id)

      shiny::withProgress(message = "套用至建立標記 (個別)", value = 0, {
        total <- max(length(rule_ids), 1L)
        for (i in seq_along(rule_ids)) {
          rid <- rule_ids[i]
          shiny::incProgress(1 / total, detail = sprintf("處理規則 %d/%d：%s", i, total, rid))

          sub    <- cr[cr$rule_id == rid, ]
          rt_row <- rt[rt$rule_id == rid, ]
          if (nrow(rt_row) == 0) {
            rule_diag[[rid]] <- sprintf("rule_id '%s' 在規則表中找不到", rid); next
          }
          tc   <- trimws(rt_row$target_cols[1])
          cols <- Filter(nzchar, trimws(strsplit(tc, "[,;]")[[1]]))
          if (scope_mode == "first_only" && length(cols) > 1) {
            cols <- cols[1]
          } else if (scope_mode == "exclude_ref" && length(cols) > 0) {
            cols <- setdiff(cols, c("int_months", "int_y", "int_m"))
          }
          if (length(cols) == 0) {
            rule_diag[[rid]] <- sprintf("rule_id '%s' target_cols 為空（值='%s'）", rid, tc); next
          }
          note <- if (nzchar(trimws(rt_row$description[1]))) rt_row$description[1] else "不合理值"
          for (col_nm in cols) {
            all_rows[[length(all_rows) + 1]] <-
              data.frame(ID=unique(sub$ID), 欄位=col_nm, 處置=action, 說明=note,
                         stringsAsFactors=FALSE)
          }
          rule_diag[[rid]] <- sprintf("rule_id '%s' OK: %d ID × %d 欄位",
                                      rid, length(unique(sub$ID)), length(cols))
        }
      })

      # Report per-rule diagnostics as a single notification
      shiny::showNotification(
        paste(unlist(rule_diag), collapse = "\n"),
        type = if (length(all_rows) == 0) "warning" else "message", duration = 10)

      if (length(all_rows) == 0) { shiny::removeModal(); return() }

      rows    <- do.call(rbind, all_rows)
      old_n   <- nrow(flag_table())
      merged  <- merge_flag_tables(flag_table(), rows)
      new_n   <- nrow(merged)
      n_added <- new_n - old_n
      flag_table(merged)
      shiny::removeModal()

      if (n_added == 0) {
        shiny::showNotification(
          sprintf(
            paste0(
              "已套用至建立標記（新增 0 列，略過 %d 列重複）。",
              "套用前 FLAG=%d 列、套用後 FLAG=%d 列。"
            ),
            nrow(rows), old_n, new_n
          ),
          type = "warning", duration = 8
        )
      } else {
        shiny::showNotification(
          sprintf(
            paste0(
              "已套用至建立標記（新增 %d 列，略過 %d 列重複）。",
              "套用前 FLAG=%d 列、套用後 FLAG=%d 列。"
            ),
            n_added, nrow(rows) - n_added, old_n, new_n
          ),
          type = "message", duration = 8
        )
      }
    }, error = function(e) {
      shiny::removeModal()
      shiny::showNotification(paste("套用失敗（錯誤）：", conditionMessage(e)),
                              type = "error", duration = 15)
    })
  })

  # ══════════════════════════════════════════════════════════════
  # Tab 3：FLAG ─ 標記管理
  # ══════════════════════════════════════════════════════════════

  shiny::observe({
    dat <- raw_data(); shiny::req(dat); shiny::req(input$id_col)
    id_choices  <- as.character(unique(dat[[input$id_col]]))
    var_choices <- setdiff(names(dat), input$id_col)
    shiny::updateSelectizeInput(session, "new_id",  choices = id_choices,  server = TRUE)
    shiny::updateSelectizeInput(session, "new_col", choices = var_choices, server = TRUE)
  })

  import_checklist_status <- shiny::reactiveVal(list(state = "idle", message = ""))
  shiny::observeEvent(input$do_import_checklist, {
    dat <- raw_data()
    if (is.null(dat)) {
      import_checklist_status(list(state="error", message="請先在「匯入資料」分頁上傳資料。")); return()
    }
    f <- input$import_checklist
    if (is.null(f)) {
      import_checklist_status(list(state="error", message="請先選擇 CSV 檔。")); return()
    }
    result <- parse_import_checklist(f$datapath)
    if (result$ok) {
      merged <- merge_flag_tables(flag_table(), result$flag_table)
      n_added <- nrow(merged) - nrow(flag_table())
      flag_table(merged)
      import_checklist_status(list(state="success",
        message=sprintf("%s（新增 %d 列）", result$msg, n_added)))
    } else {
      import_checklist_status(list(state="error", message=result$msg))
    }
  })
  output$import_checklist_status_ui <- shiny::renderUI({ make_status_ui(import_checklist_status()) })

  import_tf_status <- shiny::reactiveVal(list(state = "idle", message = ""))
  shiny::observeEvent(input$do_import_tf, {
    dat <- raw_data()
    if (is.null(dat)) {
      import_tf_status(list(state="error", message="請先在「匯入資料」分頁上傳資料。")); return()
    }
    f <- input$import_tf
    if (is.null(f)) {
      import_tf_status(list(state="error", message="請先選擇 CSV 檔。")); return()
    }
    result <- parse_import_tf(f$datapath, input$id_col)
    if (result$ok) {
      merged <- merge_flag_tables(flag_table(), result$flag_table)
      n_added <- nrow(merged) - nrow(flag_table())
      flag_table(merged)
      import_tf_status(list(state="success",
        message=sprintf("%s（新增 %d 列）", result$msg, n_added)))
    } else {
      import_tf_status(list(state="error", message=result$msg))
    }
  })
  output$import_tf_status_ui <- shiny::renderUI({ make_status_ui(import_tf_status()) })

  add_flag_msg <- shiny::reactiveVal(list(state = "idle", message = ""))
  shiny::observeEvent(input$add_flag, {
    dat <- raw_data()
    if (is.null(dat)) {
      add_flag_msg(list(state="error", message="請先在「匯入資料」分頁上傳資料。")); return()
    }
    id_val  <- trimws(input$new_id)
    col_val <- trimws(input$new_col)
    action  <- input$new_action
    note    <- if (nzchar(trimws(input$new_note))) trimws(input$new_note) else "不合理值"
    vr      <- validate_flag_row(id_val, col_val, dat, input$id_col, flag_table())
    if (!vr$ok) { add_flag_msg(list(state="error", message=vr$msg)); return() }
    flag_table(rbind(flag_table(),
                     data.frame(ID=id_val, 欄位=col_val, 處置=action, 說明=note,
                                stringsAsFactors=FALSE)))
    add_flag_msg(list(state="success",
      message=sprintf("已新增：ID=%s，欄位=%s，處置=%s", id_val, col_val, action)))
    shiny::updateTextInput(session, "new_note", value="不合理值")
  })
  output$add_flag_msg_ui <- shiny::renderUI({ make_status_ui(add_flag_msg()) })

  output$flag_count_ui <- shiny::renderUI({
    ft <- flag_table()
    if (nrow(ft) == 0) {
      shiny::div(class="alert alert-secondary","目前無標記，請使用上方表單新增或匯入。")
    } else {
      n_excl <- sum(ft$處置 == "排除")
      shiny::div(
        class="alert alert-info",
        sprintf("共 %d 列標記（排除：%d，不排除：%d）", nrow(ft), n_excl, nrow(ft)-n_excl)
      )
    }
  })

  dup_indices <- shiny::reactive({
    ft <- flag_table()
    if (nrow(ft) == 0) return(integer(0))
    key <- paste(ft$ID, ft$欄位, sep="\u2603")
    which(duplicated(key) | duplicated(key, fromLast=TRUE))
  })

  output$flag_dt <- DT::renderDataTable({
    ft <- flag_table(); dups <- dup_indices()
    ft_display <- ft

    dt <- DT::datatable(
      ft_display, escape = FALSE, rownames = FALSE,
      selection = list(mode = "multiple", target = "row"),
      editable  = list(target = "cell", disable = list(columns = c(0L, 1L))),
      options   = list(
        pageLength = 15, dom = "tip",
        columnDefs = list(
          list(width = "180px", targets = 3)
        )
      )
    )
    if (length(dups) > 0 && nrow(ft_display) <= 5000)
      dt <- DT::formatStyle(dt, columns = 0, target = "row",
                            backgroundColor = DT::styleRow(dups, "mistyrose"))
    dt
  }, server = TRUE)

  # ── 批次刪除選取列 ────────────────────────────────────────────
  shiny::observeEvent(input$batch_delete_flags, {
    sel <- input$flag_dt_rows_selected
    if (length(sel) == 0) {
      shiny::showNotification("請先點選要刪除的列（可多選）。", type = "warning"); return()
    }
    shiny::showModal(shiny::modalDialog(
      title = "確認批次刪除",
      sprintf("確定要刪除選取的 %d 列標記？此動作無法復原。", length(sel)),
      footer = shiny::tagList(
        shiny::actionButton("confirm_batch_delete", "確認刪除", class = "btn-danger"),
        shiny::modalButton("取消")
      )
    ))
  })

  shiny::observeEvent(input$confirm_batch_delete, {
    sel <- input$flag_dt_rows_selected
    ft  <- flag_table()
    if (length(sel) > 0 && max(sel) <= nrow(ft)) {
      flag_table(ft[-sel, , drop = FALSE])
      shiny::showNotification(
        sprintf("已刪除 %d 列標記。", length(sel)), type = "message")
    }
    shiny::removeModal()
  })

  dt_proxy <- DT::dataTableProxy("flag_dt")

  shiny::observeEvent(input$flag_dt_cell_edit, {
    info <- input$flag_dt_cell_edit; ft <- flag_table()
    col_name <- names(ft)[info$col + 1L]
    if (!col_name %in% c("處置","說明")) return()
    if (col_name == "處置" && !info$value %in% c("排除","不排除")) {
      shiny::showNotification("處置僅可填「排除」或「不排除」。", type="warning")
      DT::replaceData(dt_proxy, flag_table(), resetPaging=FALSE, rownames=FALSE); return()
    }
    ft[info$row, col_name] <- info$value; flag_table(ft)
  })

  output$dl_flag_table <- shiny::downloadHandler(
    filename = function() paste0("flag_table_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content  = function(file) tryCatch(
      export_flag_table(shiny::isolate(flag_table()), file),
      error = function(e) readr::write_csv(data.frame(error=e$message), file))
  )
  shiny::outputOptions(output, "dl_flag_table", suspendWhenHidden=FALSE)

  output$dl_tf_matrix <- shiny::downloadHandler(
    filename = function() paste0("tf_matrix_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content  = function(file) tryCatch({
      dat <- shiny::isolate(raw_data()); shiny::req(dat)
      export_tf_matrix(shiny::isolate(flag_table()), dat, shiny::isolate(input$id_col), file)
    }, error = function(e) readr::write_csv(data.frame(error=e$message), file)),
    contentType = "text/csv"
  )
  shiny::outputOptions(output, "dl_tf_matrix", suspendWhenHidden=FALSE)

  # ══════════════════════════════════════════════════════════════
  # Tab 4：CLEAN ─ 乾淨資料表
  # ══════════════════════════════════════════════════════════════

  custom_tf_status <- shiny::reactiveVal(list(state="idle", message=""))

  shiny::observeEvent(input$custom_tf_file, {
    f <- input$custom_tf_file; if (is.null(f)) return()
    tf <- tryCatch(readr::read_csv(f$datapath, show_col_types=FALSE, progress=FALSE),
                   error=function(e) NULL)
    if (is.null(tf)) {
      custom_tf_status(list(state="error", message="T/F CSV 讀取失敗，請確認格式。")); return()
    }
    custom_tf_df(as.data.frame(tf))
    custom_tf_status(list(state="success",
      message=sprintf("已自動載入 T/F CSV：%s", format_dims(nrow(tf), ncol(tf)))))
  })
  output$custom_tf_status_ui <- shiny::renderUI({ make_status_ui(custom_tf_status()) })

  clean_status <- shiny::reactiveVal(list(state="idle", message=""))

  shiny::observeEvent(input$run_clean, {
    dat <- raw_data()
    if (is.null(dat)) {
      clean_status(list(state="error", message="請先在「匯入資料」分頁上傳資料。")); return()
    }
    clean_status(list(state="running", message="正在產生乾淨資料表，請稍候…"))

    result <- tryCatch({
      shiny::withProgress(message = "產生乾淨資料表中", value = 0, {
        shiny::incProgress(0.15, detail = "檢查資料與參數")

        tf_df <- if (input$clean_tf_source == "flag") {
          shiny::incProgress(0.35, detail = "從 FLAG 建立 T/F 矩陣")
          flag_table_to_matrix(shiny::isolate(flag_table()), dat, input$id_col)
        } else {
          shiny::incProgress(0.25, detail = "載入自訂 T/F 矩陣")
          ctf <- shiny::isolate(custom_tf_df())
          if (is.null(ctf)) stop("請先選擇自訂 T/F CSV 檔。")
          ctf
        }

        shiny::incProgress(0.35, detail = "套用遮罩（TRUE -> NA）")
        out <- apply_tf_mask(dat, tf_df, input$id_col)

        shiny::incProgress(0.15, detail = "完成")
        out
      })
    }, error = function(e) {
      clean_status(list(state="error", message=paste("套用遮罩失敗：", e$message)))
      NULL
    })

    if (!is.null(result)) {
      clean_result(result)
      clean_status(list(state="success",
        message=sprintf("已產生清理後資料表（%d 列 × %d 欄）。",
                        nrow(result$clean_df), ncol(result$clean_df))))
    }
  })
  output$clean_status_ui <- shiny::renderUI({ make_status_ui(clean_status()) })

  output$clean_stats_ui <- shiny::renderUI({
    res <- clean_result(); shiny::req(res)
    shiny::tags$table(class="table table-sm", shiny::tags$tbody(
      shiny::tags$tr(shiny::tags$th("替換為 NA 的格子數"), shiny::tags$td(as.character(res$n_cells))),
      shiny::tags$tr(shiny::tags$th("受影響列數"), shiny::tags$td(sprintf("%d 列", res$n_rows))),
      shiny::tags$tr(shiny::tags$th("受影響欄數"), shiny::tags$td(sprintf("%d 欄", res$n_cols)))
    ))
  })

  output$clean_preview_dt <- DT::renderDataTable({
    res <- clean_result(); shiny::req(res)
    affected_idx <- res$affected_rows
    if (length(affected_idx) == 0) {
      return(DT::datatable(data.frame(訊息="無受影響的列（所有標記均為「不排除」）"),
                           rownames=FALSE, options=list(dom="t")))
    }
    preview_df <- res$clean_df[head(affected_idx, 10), , drop=FALSE]
    dt <- DT::datatable(preview_df, rownames=TRUE, selection="none",
                        options=list(pageLength=10, dom="t", scrollX=TRUE))
    na_cols <- names(preview_df)[vapply(names(preview_df),
                                        function(cn) any(is.na(preview_df[[cn]])), logical(1))]
    for (cn in na_cols)
      dt <- DT::formatStyle(dt, cn,
                            backgroundColor=DT::styleEqual(NA,"#e0e0e0"),
                            color=DT::styleEqual(NA,"#888888"))
    dt
  }, server=FALSE)

  output$dl_clean_csv <- shiny::downloadHandler(
    filename = function() paste0("clean_data_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content  = function(file) tryCatch({
      res <- shiny::isolate(clean_result()); shiny::req(res)
      export_clean_data(res$clean_df, file, format="csv")
    }, error=function(e) readr::write_csv(data.frame(error=e$message), file)),
    contentType = "text/csv"
  )
  shiny::outputOptions(output, "dl_clean_csv", suspendWhenHidden=FALSE)

  output$dl_clean_sav <- shiny::downloadHandler(
    filename = function() paste0("clean_data_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".sav"),
    content  = function(file) tryCatch({
      res <- shiny::isolate(clean_result()); shiny::req(res)
      export_clean_data(res$clean_df, file, format="sav")
    }, error=function(e) shiny::showNotification(paste("匯出失敗：", e$message), type="error"))
  )
  shiny::outputOptions(output, "dl_clean_sav", suspendWhenHidden=FALSE)
}
