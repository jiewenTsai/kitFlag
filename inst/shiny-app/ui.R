ui <- bslib::page_fluid(
  theme = kit_theme(),
  shiny::tags$head(shiny::tags$style(kit_css())),

  kit_header("kitFlag — 不合理值標記工具"),

  bslib::navset_tab(
    id = "main_tabs",

    # ── Tab 1: 匯入資料 ────────────────────────────────────────
    bslib::nav_panel(
      title = "匯入資料",
      bslib::card(
        bslib::card_header("上傳資料"),
        bslib::card_body(
          kit_tab_guide(
            goal   = "上傳資料並選擇 ID 欄位",
            steps  = "支援 CSV / SAV 格式，自動偵測 UTF-8 / BIG5 編碼；上傳後請選擇 ID 欄位。",
            output = "資料預覽（前 10 列）"
          ),
          shiny::fluidRow(
            shiny::column(6,
              shiny::fileInput("file_upload", "選擇資料檔（CSV / SAV）",
                               accept = c(".csv", ".sav"), width = "100%")
            ),
            shiny::column(6, shiny::uiOutput("upload_info_ui"))
          ),
          shiny::conditionalPanel("output.upload_info_ui !== null",
            shiny::fluidRow(
              shiny::column(4,
                shiny::selectInput("id_col", "選擇 ID 欄位",
                                   choices = NULL, width = "100%")
              ),
              shiny::column(8, shiny::uiOutput("id_col_info_ui"))
            )
          )
        )
      ),
      bslib::card(
        bslib::card_header("資料預覽（前 10 列）"),
        bslib::card_body(
          shiny::div(class = "kit-table-scroll",
            shiny::tableOutput("preview_table")
          )
        )
      )
    ),

    # ── Tab 2: 建立規則 (批次) ─────────────────────────────────
    bslib::nav_panel(
      title = "建立規則 (批次)",

      # ── 規則建立器卡片（多行條件列表 builder）─────────────────
      bslib::card(
        bslib::card_header("規則建立器 新手友善"),
        bslib::card_body(
          kit_tab_guide(
            goal   = "用多行條件列表建立檢查規則",
            steps  = paste0(
              "每列設定一個原子條件（欄位、運算子、值），列間以 AND / OR 連接；",
              "Filter 選填先縮小套用範圍；填妥後按「新增規則」。"),
            output = "違規結果（ID | rule_id | group | description）"
          ),

          # Rule 識別資訊
          shiny::fluidRow(
            shiny::column(6,
              shiny::textInput("rule_group", "群組標籤",
                               placeholder = "例：生長發育", width = "100%")
            ),
            shiny::column(6,
              shiny::textInput("rule_desc", "說明",
                               placeholder = "例如：6月齡身高過大", width = "100%")
            )
          ),

          shiny::hr(style = "margin: 10px 0;"),

          # ── Condition builder ─────────────────────────────────
          shiny::div(class = "mb-3",
            shiny::div(class = "d-flex justify-content-between align-items-center mb-1",
              shiny::div(
              shiny::strong("條件 Condition"),
                shiny::span(class = "text-muted small ms-2",
                            "每列一個原子條件，列間以 AND / OR 連接")
              ),
              shiny::actionButton("c_add_row", "+ 新增條件 1 列",
                class = "btn-success btn-sm",
                icon  = shiny::icon("plus"))
            ),
            shiny::div(
              class = "alert alert-info py-1 px-2 mb-2",
              style = "font-size:0.82rem;",
              shiny::tags$strong("\u2139 結合順序：由上而下，左結合。"),
              "條件列從第 1 列開始，依序兩兩結合：",
              shiny::tags$code("((第1 OP 第2) OP 第3) OP ..."),
              "— 請確認預覽符合您的邏輯意圖，再按「新增規則」。",
              shiny::tags$a(href = "#", onclick = "null",
                class = "ms-1 text-muted small",
                "詳見 說明 tab")
            ),
            shiny::uiOutput("cond_builder_ui"),
            shiny::div(class = "well well-sm mt-2 p-2",
              shiny::div(class = "d-flex align-items-start gap-2",
                shiny::strong("condition 預覽：", style = "flex:0 0 auto; white-space:nowrap; margin-top:2px;"),
                shiny::verbatimTextOutput("rule_condition_preview", placeholder = TRUE)
              )
            )
          ),

          shiny::hr(style = "margin: 10px 0;"),

          # ── Filter builder (default collapsed) ────────────────
          shiny::tags$details(
            class = "mb-3",
            shiny::tags$summary(
              class = "mb-2",
              shiny::strong("篩選範圍 Filter 選填"),
              shiny::span(class = "text-muted small ms-2",
                          "預設收合；需要限定子群（如 tsorting == 1）時再展開")
            ),
            shiny::div(class = "d-flex justify-content-between align-items-center mb-1 mt-2",
              shiny::div(
                shiny::strong("Filter 條件"),
                shiny::span(class = "text-muted small ms-2",
                            "先縮小套用範圍，例如：只對特定子群執行條件")
              ),
              shiny::actionButton("f_add_row", "+ 新增篩選條件 1 列",
                class = "btn-outline-secondary btn-sm",
                icon  = shiny::icon("plus"))
            ),
            shiny::uiOutput("filter_builder_ui"),
            shiny::div(class = "well well-sm mt-2 p-2",
              shiny::div(class = "d-flex align-items-start gap-2",
                shiny::strong("filter 預覽：", style = "flex:0 0 auto; white-space:nowrap; margin-top:2px;"),
                shiny::verbatimTextOutput("rule_filter_preview", placeholder = TRUE)
              )
            )
          ),

          shiny::hr(style = "margin: 10px 0;"),

          # ── target_cols ───────────────────────────────────────
          shiny::div(class = "mb-3",
            shiny::selectizeInput(
              "rule_target_cols_manual",
              shiny::tagList(
                "作用欄位 套用至 FLAG 時標記的欄位 可多選",
                shiny::tags$small(
                  class = "text-muted ms-1",
                  "── 系統自動從數值比較 / 缺失值 / 範圍外條件中預選，可手動調整"
                )
              ),
              choices  = NULL,
              multiple = TRUE,
              width    = "100%",
              options  = list(
                placeholder = "系統自動從條件欄位預選，亦可手動搜尋新增",
                plugins     = list("remove_button")
              )
            )
          ),

          shiny::actionButton("add_rule", "新增規則",
                              class = "btn-primary", icon = shiny::icon("plus"))
        )
      ),

      # ── 規則清單卡片 ──────────────────────────────────────────
      bslib::card(
        bslib::card_header(
          shiny::div(class = "d-flex justify-content-between align-items-center",
            shiny::span("規則清單"),
            shiny::downloadButton("dl_rules_csv", "匯出規則表 CSV",
                                  class = "btn-sm btn-outline-secondary")
          )
        ),
        bslib::card_body(
          # 匯入規則表（兩步驟）
          shiny::div(class = "border rounded p-3 mb-3",
            shiny::h6("匯入規則表 CSV"),
            shiny::p(class = "text-muted small",
                     "欄位需包含：rule_id | group | condition | filter | description（target_cols 可缺，向下相容）"),
            shiny::fluidRow(
              shiny::column(7,
                shiny::fileInput("import_rules_file", NULL, accept = ".csv",
                                 buttonLabel = "選擇規則表 CSV", placeholder = "未選取檔案",
                                 width = "100%")
              ),
              shiny::column(2,
                shiny::div(style = "margin-top:25px;",
                  shiny::actionButton("do_import_rules", "匯入",
                                      class = "btn-outline-primary btn-sm",
                                      icon  = shiny::icon("upload"))
                )
              )
            ),
            shiny::uiOutput("staged_rules_preview_ui")
          ),
          shiny::uiOutput("rules_count_ui"),
          shiny::div(class = "kit-table-scroll",
            DT::dataTableOutput("rules_dt")
          )
        )
      ),

      # ── 執行規則卡片 ──────────────────────────────────────────
      bslib::card(
        bslib::card_header("執行規則"),
        bslib::card_body(
          shiny::fluidRow(
            shiny::column(2,
              shiny::actionButton("run_checks_btn", "執行所有規則",
                                  class = "btn-primary", icon = shiny::icon("play"))
            ),
            shiny::column(10, shiny::uiOutput("run_checks_status_ui"))
          ),
          shiny::br(),
          shiny::div(class = "kit-table-scroll",
            DT::dataTableOutput("check_results_dt")
          ),
          shiny::br(),
          shiny::fluidRow(
            shiny::column(4,
              shiny::downloadButton("dl_check_results", "匯出違規結果 CSV",
                                    class = "btn-outline-secondary")
            ),
            shiny::column(4,
              shiny::actionButton("push_to_flag", "套用至 FLAG tab",
                                  class = "btn-warning", icon = shiny::icon("flag"))
            )
          )
        )
      )
    ),

    # ── Tab 3: 建立標記 (個別) ─────────────────────────────────
    bslib::nav_panel(
      title = "建立標記 (個別)",
      bslib::card(
        bslib::card_header("匯入既有標記（選填）"),
        bslib::card_body(
          shiny::fluidRow(
            shiny::column(6,
              shiny::h6("方式 A — 匯入不合理值檢查表 CSV"),
              shiny::p(class = "text-muted small",
                       "欄位需包含：ID | 欄位 | 處置 | 說明"),
              shiny::fileInput("import_checklist", NULL, accept = ".csv",
                               buttonLabel = "選擇檔案", placeholder = "未選取檔案"),
              shiny::actionButton("do_import_checklist", "套用匯入",
                                  class = "btn-outline-secondary btn-sm"),
              shiny::uiOutput("import_checklist_status_ui")
            ),
            shiny::column(6,
              shiny::h6("方式 B — 匯入 T/F 矩陣 CSV"),
              shiny::p(class = "text-muted small",
                       "首欄為 ID，其餘欄為 TRUE / FALSE"),
              shiny::fileInput("import_tf", NULL, accept = ".csv",
                               buttonLabel = "選擇檔案", placeholder = "未選取檔案"),
              shiny::actionButton("do_import_tf", "套用匯入",
                                  class = "btn-outline-secondary btn-sm"),
              shiny::uiOutput("import_tf_status_ui")
            )
          )
        )
      ),

      bslib::card(
        bslib::card_header("新增標記"),
        bslib::card_body(
          kit_tab_guide(
            goal   = "管理格子層級標記",
            steps  = "選擇 ID 與欄位（可搜尋），設定處置後按「新增」；每個 ID × 欄位 組合只能出現一次。",
            output = "標記檢查表 CSV 或 T/F 矩陣 CSV"
          ),
          shiny::fluidRow(
            shiny::column(3,
              shiny::selectizeInput("new_id", "ID",
                choices = NULL, options = list(create = FALSE, placeholder = "搜尋或輸入 ID"),
                width = "100%")
            ),
            shiny::column(3,
              shiny::selectizeInput("new_col", "欄位",
                choices = NULL, options = list(create = FALSE, placeholder = "搜尋或輸入欄位名稱"),
                width = "100%")
            ),
            shiny::column(2,
              shiny::selectInput("new_action", "處置",
                choices = c("排除" = "排除", "不排除" = "不排除"),
                width = "100%")
            ),
            shiny::column(3,
              shiny::textInput("new_note", "說明", value = "不合理值", width = "100%")
            ),
            shiny::column(1,
              shiny::div(style = "margin-top:25px;",
                shiny::actionButton("add_flag", "新增", class = "btn-primary btn-sm")
              )
            )
          ),
          shiny::uiOutput("add_flag_msg_ui")
        )
      ),

      bslib::card(
        bslib::card_header(
          shiny::div(class = "d-flex justify-content-between align-items-center",
            shiny::span("標記清單"),
            shiny::div(
              shiny::downloadButton("dl_flag_table", "匯出標記檢查表 CSV",
                                    class = "btn-sm btn-outline-secondary"),
              shiny::tags$span(class = "mx-1"),
              shiny::downloadButton("dl_tf_matrix", "匯出 T/F 矩陣 CSV",
                                    class = "btn-sm btn-outline-secondary")
            )
          )
        ),
        bslib::card_body(
          shiny::uiOutput("flag_count_ui"),
          shiny::div(class = "d-flex align-items-center gap-2 mb-2",
            shiny::actionButton("batch_delete_flags", "刪除選取列",
                                class = "btn-danger btn-sm",
                                icon  = shiny::icon("trash")),
            shiny::span(class = "text-muted small",
                        "點擊列可選取（可多選），再按「刪除選取列」批次移除")
          ),
          shiny::div(class = "kit-table-scroll",
            DT::dataTableOutput("flag_dt")
          )
        )
      )
    ),

    # ── Tab 4: 乾淨資料 ────────────────────────────────────────
    bslib::nav_panel(
      title = "乾淨資料",
      bslib::card(
        bslib::card_header("產生乾淨資料表"),
        bslib::card_body(
          kit_tab_guide(
            goal   = "以 T/F 矩陣產生乾淨資料表",
            steps  = "選擇 T/F 來源後，按「產生乾淨資料表」；標記為「排除」的格子將替換為 NA。",
            output = "清理後資料（CSV / SAV），預覽受影響列（NA 格子高亮）"
          ),
          shiny::fluidRow(
            shiny::column(4,
              shiny::radioButtons("clean_tf_source", "T/F 矩陣來源",
                choices = c("使用 FLAG tab 的標記" = "flag",
                            "自訂匯入 T/F CSV"     = "custom"),
                selected = "flag")
            ),
            shiny::column(8,
              shiny::conditionalPanel("input.clean_tf_source == 'custom'",
                shiny::fileInput("custom_tf_file", "選擇自訂 T/F CSV",
                                 accept = ".csv", width = "100%"),
                shiny::uiOutput("custom_tf_status_ui")
              )
            )
          ),
          shiny::actionButton("run_clean", "產生乾淨資料表",
                              class = "btn-primary", icon = shiny::icon("broom")),
          shiny::br(), shiny::br(),
          shiny::uiOutput("clean_status_ui")
        )
      ),

      bslib::card(
        bslib::card_header("清理摘要"),
        bslib::card_body(
          shiny::uiOutput("clean_stats_ui")
        )
      ),

      bslib::card(
        bslib::card_header("預覽（最多 10 列受影響列，NA 格子以灰色標示）"),
        bslib::card_body(
          shiny::div(class = "kit-table-scroll",
            DT::dataTableOutput("clean_preview_dt")
          )
        )
      ),

      bslib::card(
        bslib::card_header("匯出"),
        bslib::card_body(
          shiny::downloadButton("dl_clean_csv", "匯出 CSV", class = "btn-outline-secondary"),
          shiny::tags$span(class = "mx-2"),
          shiny::downloadButton("dl_clean_sav", "匯出 SAV (SPSS)", class = "btn-outline-secondary")
        )
      )
    ),

    # ── Tab 5: HELP ────────────────────────────────────────────
    help_tab_content()
  )
)
