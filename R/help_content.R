#' 說明 tab：規則建立教學頁面
#'
#' 回傳一個包含所有教學內容的 bslib::nav_panel，
#' 說明 9 種條件類型、且/或 組合、Filter 子集篩選，
#' 以及完整工作流程。
#' @export
help_tab_content <- function() {

  # ── 共用 helper ──────────────────────────────────────────────
  code_block <- function(..., summary_text = "展開看範例程式（多數情況可先略過）", open = FALSE) {
    txt <- paste0(..., collapse = "")
    lines <- unlist(strsplit(txt, "\n", fixed = TRUE))
    # Remove leading/trailing empty lines and shared indentation.
    while (length(lines) > 0 && !nzchar(trimws(lines[1]))) lines <- lines[-1]
    while (length(lines) > 0 && !nzchar(trimws(lines[length(lines)]))) lines <- lines[-length(lines)]
    if (length(lines) > 0) {
      non_empty <- lines[nzchar(trimws(lines))]
      lead_n <- min(nchar(sub("^([[:space:]]*).*", "\\1", non_empty)))
      if (is.finite(lead_n) && lead_n > 0) {
        lines <- sub(sprintf("^[[:space:]]{0,%d}", lead_n), "", lines, perl = TRUE)
      }
    }
    txt <- paste(lines, collapse = "\n")
    shiny::tags$details(
      class = "mb-2",
      open = if (isTRUE(open)) "open" else NULL,
      shiny::tags$summary(
        class = "fw-semibold text-success",
        style = "cursor:pointer; user-select:none;",
        summary_text
      ),
      shiny::tags$pre(
        class = "p-2 rounded mt-2 mb-0",
        style = paste(
          "background:#f0f4f0; border:1px solid #c8d8ca; font-size:0.82rem;",
          "text-align:left !important; margin-left:0; white-space:pre; overflow-x:auto;"
        ),
        shiny::HTML(htmltools::htmlEscape(txt))
      )
    )
  }

  badge_type <- function(label, color = "#d9f2d9") {
    is_light_green <- tolower(color) == "#d9f2d9"
    text_color <- if (is_light_green) "#1f3a1f" else "#ffffff"
    border_css <- if (is_light_green) "1px solid #9ac89a" else "1px solid transparent"
    shiny::tags$span(
      class = "badge rounded-pill me-1",
      style = paste0(
        "background-color:", color, "; color:", text_color, "; border:", border_css, ";",
        "font-size:0.78rem;"
      ),
      label
    )
  }

  menu_chip <- function(label, color = "#d9f2d9") {
    is_light_green <- tolower(color) == "#d9f2d9"
    text_color <- if (is_light_green) "#1f3a1f" else "#ffffff"
    border_css <- if (is_light_green) "1px solid #9ac89a" else "1px solid transparent"
    shiny::tags$span(
      class = "badge rounded-pill",
      style = paste0(
        "background:", color, "; color:", text_color, "; border:", border_css, ";",
        "font-size:0.74rem; padding:0.2rem 0.5rem; font-weight:600;"
      ),
      label
    )
  }

  menu_rule <- function(...) {
    shiny::tags$div(
      class = "d-flex flex-wrap align-items-center gap-1",
      style = "line-height:1.6;",
      ...
    )
  }

  operator_legend <- shiny::tags$div(
    class = "alert alert-success py-2 px-3 mb-3",
    style = "background:#eef8ef; border-color:#c8e6cb; color:#1f1f1f;",
    shiny::tags$div(class = "fw-semibold mb-1", "規則選單運算詞彙對照"),
    shiny::tags$div(
      class = "d-flex flex-wrap align-items-center",
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", ">"), menu_chip("大於")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "<"), menu_chip("小於")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", ">="), menu_chip("大於等於")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "<="), menu_chip("小於等於")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "=="), menu_chip("等於")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "!="), menu_chip("不等於")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "%in%"), menu_chip("屬於")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "&"), menu_chip("且")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "|"), menu_chip("或")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "!"), menu_chip("非")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "abs"), menu_chip("絕對值")
      ),
      shiny::tags$span(
        class = "d-inline-flex align-items-center",
        style = "gap:0.45rem; margin-right:0.9rem; margin-bottom:0.35rem;",
        shiny::tags$code(style = "color:#1f1f1f; background:#dfece0;", "is.na / !is.na"), menu_chip("未填答區 / 已填答區")
      )
    )
  )

  rule_table <- function(rows) {
    shiny::tags$table(
      class = "table table-sm table-bordered",
      style = "font-size:0.82rem; background:#fff;",
      shiny::tags$thead(
        class = "table-success",
        shiny::tags$tr(
          shiny::tags$th("condition 欄位"),
          shiny::tags$th("模擬規則選單操作"),
          shiny::tags$th("target_cols"),
          shiny::tags$th("description")
        )
      ),
      shiny::tags$tbody(
        lapply(rows, function(r) {
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code(r[[1]])),
            shiny::tags$td(if (length(r) >= 4) r[[4]] else "—"),
            shiny::tags$td(shiny::tags$code(r[[2]])),
            shiny::tags$td(r[[3]])
          )
        })
      )
    )
  }

  section_card <- function(icon_text, title, color = "#2d7535", ...) {
    bslib::card(
      class = "mb-3",
      bslib::card_header(
        shiny::div(
          class = "d-flex align-items-center gap-2",
          shiny::tags$span(
            style = paste0(
              "display:inline-block; width:1.8rem; height:1.8rem; line-height:1.8rem;",
              "border-radius:50%; background:", color, "; color:#111;",
              "text-align:center; font-size:0.9rem; font-weight:700;"
            ),
            icon_text
          ),
          shiny::tags$strong(title)
        )
      ),
      bslib::card_body(...)
    )
  }

  # ── 工作流程概覽 ───────────────────────────────────────────
  workflow_section <- shiny::div(
    shiny::h5(class = "text-success fw-bold mb-3", "工作流程概覽"),
    shiny::div(
      class = "d-flex flex-wrap align-items-center gap-2 mb-3",
      shiny::div(class = "badge bg-success fs-6 px-3 py-2", "1. 匯入資料"),
      shiny::tags$span(class = "text-muted fs-5", "\u2192"),
      shiny::div(class = "badge bg-info fs-6 px-3 py-2", "2. 建立規則 (批次)"),
      shiny::tags$span(class = "text-muted fs-5", "\u2192"),
      shiny::div(class = "badge bg-warning text-dark fs-6 px-3 py-2", "3. 建立標記 (個別)"),
      shiny::tags$span(class = "text-muted fs-5", "\u2192"),
      shiny::div(
        class = "badge fs-6 px-3 py-2",
        style = "background:#2778c4; color:#fff;",
        "4. 乾淨資料"
      )
    ),
    shiny::tags$ol(
      class = "mb-0",
      shiny::tags$li(shiny::tags$strong("匯入資料："), "上傳 CSV/SAV 資料檔，選擇 ID 欄位。"),
      shiny::tags$li(shiny::tags$strong("建立規則 (批次)："), "建立規則，執行規則以找出違規觀測，再「套用至建立標記 (個別)」。"),
      shiny::tags$li(shiny::tags$strong("建立標記 (個別)："), "管理標記清單（ID × 欄位 × 處置）；可手動新增/刪除，也可匯入既有標記表。"),
      shiny::tags$li(shiny::tags$strong("乾淨資料："), "依標記清單產生乾淨資料（被標記為「排除」的格子置換為 NA），並匯出。")
    )
  )

  # ── 名稱對照：主介面名稱 vs 說明版名稱 ────────────────────────
  type_name_mapping_section <- bslib::card(
    class = "mb-3",
    bslib::card_header(shiny::tags$strong("名稱對照（主介面 vs 說明版）")),
    bslib::card_body(
      shiny::tags$p(
        "主介面的規則類型下拉選單使用精簡名稱，方便快速閱讀；",
        "若要看較完整的功能說明，請對照下表的「說明版名稱」。"
      ),
      shiny::tags$table(
        class = "table table-sm table-bordered",
        style = "font-size:0.82rem; background:#fff;",
        shiny::tags$thead(
          class = "table-success",
          shiny::tags$tr(
            shiny::tags$th("主介面名稱"),
            shiny::tags$th("說明版名稱")
          )
        ),
        shiny::tags$tbody(
          shiny::tags$tr(shiny::tags$td("數值比較"), shiny::tags$td("數值比較（大於/小於）")),
          shiny::tags$tr(shiny::tags$td("缺失值"), shiny::tags$td("缺失值（NA）")),
          shiny::tags$tr(shiny::tags$td("範圍外"), shiny::tags$td("範圍外（上下限）")),
          shiny::tags$tr(shiny::tags$td("集合判斷"), shiny::tags$td("集合判斷（在清單中）")),
          shiny::tags$tr(shiny::tags$td("月齡邏輯"), shiny::tags$td("月齡邏輯（年*12+月）")),
          shiny::tags$tr(shiny::tags$td("訪問年月差"), shiny::tags$td("訪問年月差（時間差）")),
          shiny::tags$tr(shiny::tags$td("多欄加總"), shiny::tags$td("多欄加總（rowSums）")),
          shiny::tags$tr(shiny::tags$td("跨欄比較"), shiny::tags$td("跨欄比較（欄位對欄位）")),
          shiny::tags$tr(shiny::tags$td("自訂表達式"), shiny::tags$td("自訂表達式（進階）"))
        )
      ),
      shiny::div(
        class = "alert alert-info py-2 mb-0",
        shiny::tags$strong("\u2139 使用建議："),
        "先在主介面用精簡名稱選類型，再回到本頁查看對應的說明版名稱與範例。"
      )
    )
  )

  # ── 第一節：8 種條件類型 ────────────────────────────────────
  type_cards <- shiny::tagList(

    # 1. 數值比較
    section_card("1", "數值比較（compare）",
      shiny::tags$p(
        badge_type("使用情境"),
        "某欄位的值超出合理上/下限（單一閾值比較）。",
        "例：身高 < 20 代表記錄可能有誤；出生週數 > 1000 疑似單位混填。"
      ),
      shiny::tags$p(badge_type("UI 設定"), "選擇「數值比較」類型 → 選欄位 → 選運算子（大於、小於、大於等於、小於等於、等於、不等於）→ 輸入數值。"),
      shiny::tags$p(badge_type("生成表達式"), "運算子左邊為欄位名，右邊為數值，直接組成 R 比較式："),
      code_block("heigh < 20\npostn02 > 1000\npfb0501b == 0"),
      shiny::tags$p(badge_type("歷史範例", "#2778c4")),
      rule_table(list(
        list(
          "heigh < 20 | heigh > 130", "heigh", "12月齡身高異常（過小或過大）",
          menu_rule(shiny::tags$code("heigh"), menu_chip("小於"), "20", menu_chip("或"), shiny::tags$code("heigh"), menu_chip("大於"), "130")
        ),
        list(
          "postn02 > 1000", "postn02", "出生週數異常（疑似公克混填）",
          menu_rule(shiny::tags$code("postn02"), menu_chip("大於"), "1000")
        ),
        list(
          "pfb0501b == 0", "pfb0501b", "pfb0501b 為 0（不合理）",
          menu_rule(shiny::tags$code("pfb0501b"), menu_chip("等於"), "0")
        ),
        list(
          "food01a > 24", "food01a", "food01a 超過受訪月齡",
          menu_rule(shiny::tags$code("food01a"), menu_chip("大於"), "24")
        )
      ))
    ),

    # 2. 缺失值
    section_card("2", "缺失值（missing）",
      shiny::tags$p(
        badge_type("使用情境"),
        "檢查某欄位是否為缺失值（NA），或是否非缺失值但邏輯上應該是。",
        "例：照顧時數欄位遺漏，或某條件下欄位不應有值卻有值。"
      ),
      shiny::tags$p(badge_type("UI 設定"), "選擇「缺失值」類型 → 選欄位 → 選「未填答區」或「已填答區」。"),
      shiny::tags$p(badge_type("生成表達式")),
      code_block("is.na(pfb0501a)      # 欄位為缺失值\n!is.na(pfa0702)      # 欄位不為缺失值（常搭配跨欄規則）"),
      shiny::tags$p(badge_type("歷史範例", "#2778c4")),
      rule_table(list(
        list(
          "is.na(pfb0501a)", "pfb0501a", "照顧時數遺漏",
          menu_rule(menu_chip("未填答區"), "(", shiny::tags$code("pfb0501a"), ")")
        ),
        list("pfa07 == 1 & !is.na(pfa0702) & pfa0702 == 1",
             "pfa07,pfa0702", "pfa07=1（未申請）但 pfa0702 有值且=1，矛盾（含缺失值邏輯）",
             menu_rule(
               shiny::tags$code("pfa07"), menu_chip("等於"), "1",
               menu_chip("且"),
               menu_chip("已填答區"), "(", shiny::tags$code("pfa0702"), ")",
               menu_chip("且"),
               shiny::tags$code("pfa0702"), menu_chip("等於"), "1"
             ))
      ))
    ),

    # 3. 範圍外
    section_card("3", "範圍外（range）",
      shiny::tags$p(
        badge_type("使用情境"),
        "欄位值落在合理區間之外。",
        "例：12月齡身高應在 55-100 cm，超出者視為異常。",
        "產生器自動以「小於下限」或「大於上限」組成表達式。"
      ),
      shiny::tags$p(badge_type("UI 設定"), "選擇「範圍外」類型 → 選欄位 → 填入最小值和最大值。"),
      shiny::tags$p(badge_type("生成表達式")),
      code_block("heigh < 55 | heigh > 100\npostn03 < 0.5 | postn03 > 8"),
      shiny::tags$p(badge_type("說明"), "產生器使用", shiny::tags$code("|"), "（或），表示「低於下限或高於上限」即標記。"),
      shiny::tags$p(badge_type("歷史範例", "#2778c4")),
      rule_table(list(
        list(
          "heigh < 20 | heigh > 130", "heigh", "身高不合理範圍",
          menu_rule(shiny::tags$code("heigh"), menu_chip("小於"), "20", menu_chip("或"), shiny::tags$code("heigh"), menu_chip("大於"), "130")
        ),
        list(
          "postn03 > 200", "postn03", "出生體重異常（>200，疑似公斤混填，正常 200–4500g）",
          menu_rule(shiny::tags$code("postn03"), menu_chip("大於"), "200")
        )
      ))
    ),

    # 4. 集合判斷
    section_card("4", "集合判斷（inset）",
      shiny::tags$p(
        badge_type("使用情境"),
        "欄位值是否屬於（或不屬於）一組特定數值。",
        "例：親友問卷的 relationship 欄位出現 3 或 28，屬於異常編碼。"
      ),
      shiny::tags$p(badge_type("UI 設定"), "選擇「集合判斷」類型 → 選欄位 → 選「屬於」或「不屬於」→ 輸入值（以逗號分隔）。"),
      shiny::tags$p(badge_type("生成表達式")),
      code_block("relationship %in% c(3, 28)       # 屬於集合\nam %in% c(442, 1800)             # 屬於集合\n!tsorting %in% c(1, 2, 3)        # 不屬於集合（合法值以外）"),
      shiny::tags$p(badge_type("歷史範例", "#2778c4")),
      rule_table(list(
        list(
          "relationship == 3 | relationship == 28", "relationship", "親友問卷 relationship 值異常（3 或 28）",
          menu_rule(shiny::tags$code("relationship"), menu_chip("屬於"), "3、28")
        ),
        list(
          "am == 442 | am == 1800", "am", "教保開始時間異常（442 或 1800）",
          menu_rule(shiny::tags$code("am"), menu_chip("屬於"), "442、1800")
        )
      )),
      shiny::tags$p(
        class = "text-muted small mt-2",
        "歷史檔案以 == 並排寫法記錄，新版建立器統一改用", shiny::tags$code("%in% c(...)"), "。"
      )
    ),

    # 5. 月齡邏輯
    section_card("5", "月齡邏輯（age_months）",
      shiny::tags$p(
        badge_type("使用情境"),
        "以「年 × 12 + 月」計算的月齡數值與其他欄位做比較。",
        "常見場景：計算照顧者/孩子的實際月齡，判斷是否超過應有的上限。"
      ),
      shiny::tags$p(badge_type("UI 設定"),
        "選擇「月齡邏輯」類型 → 選「年欄位」、「月欄位」→ 選比較運算子 → 輸入閾值或比較欄位名。"
      ),
      shiny::tags$p(badge_type("生成表達式")),
      code_block("pfb03a * 12 + pfb03b > int_months    # 照顧起始超過月齡\npfb03a * 12 + pfb03b > 36           # 月齡超過 36 個月"),
      shiny::tags$p(badge_type("說明"),
        "產生器以", shiny::tags$code("年欄位 * 12 + 月欄位"), "組成月齡，再接上比較式。",
        "右側可填一個固定數字（如 36），也可填另一個欄位名（如 int_months）。"
      ),
      shiny::tags$p(badge_type("歷史範例", "#2778c4")),
      rule_table(list(
        list(
          "pfb03a * 12 + pfb03b > int_months", "pfb03a,pfb03b", "照顧起始月齡超過受訪月齡",
          menu_rule(shiny::tags$code("pfb03a"), "×12 +", shiny::tags$code("pfb03b"), menu_chip("大於"), shiny::tags$code("int_months"))
        )
      ))
    ),

    # 6. 訪問年月差
    section_card("6", "訪問年月差（visit_gap）",
      shiny::tags$p(
        badge_type("使用情境"),
        "檢查測量日期（年/月）與訪問日期（年/月）的差距是否過大。",
        "這是歷史規則中高頻格式，常見閾值為 6 個月。"
      ),
      shiny::tags$p(badge_type("UI 設定"),
        "選擇「訪問年月差」→ 選測量年欄位、測量月欄位、訪問年欄位、訪問月欄位 → 設定比較符號與月差閾值。"
      ),
      shiny::tags$p(badge_type("生成表達式")),
      code_block(
        "abs(heighy - int_y) * 12 + abs(heighm - int_m) > 6\n",
        "abs(weighty - int_y) * 12 + abs(weightm - int_m) > 6"
      ),
      shiny::tags$p(badge_type("歷史範例", "#2778c4")),
      rule_table(list(
        list("abs(heighy - int_y) * 12 + abs(heighm - int_m) > 6",
             "heighm,heighy,int_m,int_y", "身高測量時間與訪問時間差距超過6個月",
             menu_rule(menu_chip("絕對值"), "(", shiny::tags$code("heighy"), "-", shiny::tags$code("int_y"), ") ×12 +", menu_chip("絕對值"), "(", shiny::tags$code("heighm"), "-", shiny::tags$code("int_m"), ")", menu_chip("大於"), "6")),
        list("abs(weighty - int_y) * 12 + abs(weightm - int_m) > 6",
             "weightm,weighty,int_m,int_y", "體重測量時間與訪問時間差距超過6個月",
             menu_rule(menu_chip("絕對值"), "(", shiny::tags$code("weighty"), "-", shiny::tags$code("int_y"), ") ×12 +", menu_chip("絕對值"), "(", shiny::tags$code("weightm"), "-", shiny::tags$code("int_m"), ")", menu_chip("大於"), "6"))
      ))
    ),

    # 7. 多欄加總
    section_card("7", "多欄加總（rowsums）",
      shiny::tags$p(
        badge_type("使用情境"),
        "對同一觀測的多個欄位加總後與閾值比較，常用於邏輯一致性檢查。",
        "例：同住人員標記欄全為 0 但主欄位=1，表示有同住卻無任何同住人員被勾選。"
      ),
      shiny::tags$p(badge_type("UI 設定"),
        "選擇「多欄加總」類型 → 選多個欄位（可複選）→ 選比較運算子 → 輸入閾值 → 設定 na.rm（是否忽略缺失值）。"
      ),
      shiny::tags$p(badge_type("生成表達式")),
      code_block(
        "rowSums(cbind(pfb0601, pfb0602, pfb0603), na.rm = TRUE) == 0\n",
        "rowSums(cbind(pfb0701, pfb0702, pfb0703), na.rm = TRUE) > 1"
      ),
      shiny::tags$p(badge_type("說明"),
        "產生器以", shiny::tags$code("rowSums(cbind(...), na.rm=TRUE)"), "組成加總式。",
        shiny::tags$code("na.rm = TRUE"), "表示忽略 NA，不會因為缺值而使整個 rowSum 變為 NA。"
      ),
      shiny::tags$p(badge_type("歷史範例", "#2778c4")),
      rule_table(list(
        list(
          "pfb06 == 1 & rowSums(cbind(pfb0601, pfb0602, pfb0603, pfb0604, pfb0605), na.rm=T) == 0",
          "pfb06,pfb0601,pfb0602,pfb0603",
          "同住邏輯：pfb06=1 表示有同住，但同住人員全未勾選",
          menu_rule(shiny::tags$code("pfb06"), menu_chip("等於"), "1", menu_chip("且"), menu_chip("多欄加總"), "(", shiny::tags$code("pfb0601~pfb0605"), ")", menu_chip("等於"), "0")
        ),
        list(
          "pfb07 == 1 & rowSums(cbind(pfb0701, pfb0702, pfb0703, pfb0705), na.rm=T) == 0",
          "pfb07,pfb0701,pfb0702",
          "同床邏輯：pfb07=1 表示有同床，但同床人員全未勾選",
          menu_rule(shiny::tags$code("pfb07"), menu_chip("等於"), "1", menu_chip("且"), menu_chip("多欄加總"), "(", shiny::tags$code("pfb0701~pfb0705"), ")", menu_chip("等於"), "0")
        )
      ))
    ),

    # 8. 跨欄比較
    section_card("8", "跨欄比較（cross）",
      shiny::tags$p(
        badge_type("使用情境"),
        "兩個欄位之間存在矛盾或不一致的邏輯關係。",
        "例：pfa07=1（未申請育嬰假），但 pfa0702=1（有申請），兩者矛盾。",
        "也包含一欄為編碼、另一欄為說明之間的一致性。"
      ),
      shiny::tags$p(badge_type("UI 設定"),
        "選擇「跨欄比較」類型 → 第一行選「欄位 1、運算子、值（或欄位 2）」",
        "→ 第二行選連接詞（且/或）→ 繼續添加條件行。"
      ),
      shiny::tags$p(badge_type("生成表達式")),
      code_block(
        "# 且型矛盾（同時為真代表矛盾）\n",
        "pfa07 == 1 & !is.na(pfa0702) & pfa0702 == 1\n",
        "pfa07 == 2 & (pfa0701 == 0 | pfa0702 == 0)\n\n",
        "# 直接欄位對欄位\n",
        "postn02 > 36 & postn0502 == 1    # 週數>36 但標記為早產，矛盾"
      ),
      shiny::tags$p(badge_type("說明"),
        "跨欄規則通常包含多個條件行，以且連接。",
        "每個條件行代表「某欄位符合某條件」，所有行同時為 TRUE 時才標記。"
      ),
      shiny::tags$p(badge_type("歷史範例", "#2778c4")),
      rule_table(list(
        list(
          "pfa07 == 1 & !is.na(pfa0702) & pfa0702 == 1",
          "pfa07,pfa0702",
          "pfa07=1（未申請）但 pfa0702=1（有申請），矛盾",
          menu_rule(
            shiny::tags$code("pfa07"), menu_chip("等於"), "1",
            menu_chip("且"),
            menu_chip("已填答區"), "(", shiny::tags$code("pfa0702"), ")",
            menu_chip("且"),
            shiny::tags$code("pfa0702"), menu_chip("等於"), "1"
          )
        ),
        list(
          "pfa07 == 2 & (pfa0701 == 0 | pfa0702 == 0)",
          "pfa07,pfa0701,pfa0702",
          "pfa07=2（有申請）但 pfa0701/02=0（未申請），矛盾",
          menu_rule(shiny::tags$code("pfa07"), menu_chip("等於"), "2", menu_chip("且"), "(", shiny::tags$code("pfa0701"), menu_chip("等於"), "0", menu_chip("或"), shiny::tags$code("pfa0702"), menu_chip("等於"), "0", ")")
        ),
        list(
          "pfa0701 == 0 & pfa070101 %in% c(1, 2)",
          "pfa0701,pfa070101",
          "pfa0701=0 但 pfa070101 有合法值，矛盾",
          menu_rule(shiny::tags$code("pfa0701"), menu_chip("等於"), "0", menu_chip("且"), shiny::tags$code("pfa070101"), menu_chip("屬於"), "1、2")
        ),
        list(
          "pfb07 == 2 & pfb0701 != 9996",
          "pfb07,pfb0701",
          "pfb07=2（無同床）但 pfb0701 有值",
          menu_rule(shiny::tags$code("pfb07"), menu_chip("等於"), "2", menu_chip("且"), shiny::tags$code("pfb0701"), menu_chip("不等於"), "9996")
        )
      ))
    ),

    # 9. 自訂表達式
    section_card("9", "自訂表達式（custom）", color = "#616161",
      shiny::tags$p(
        badge_type("使用情境", "#616161"),
        "以上七種類型無法涵蓋的複雜規則，直接撰寫任意 R 邏輯表達式。",
        "條件需能逐列（row-wise）求值，回傳一個與資料列數等長的邏輯向量（TRUE/FALSE）。"
      ),
      shiny::tags$p(badge_type("UI 設定", "#616161"), "選擇「自訂」類型 → 在文字框中輸入完整 R 表達式。"),
      shiny::tags$p(badge_type("生成表達式", "#616161"), "直接使用使用者輸入的字串，不做任何轉換："),
      code_block(
        "# 複合邏輯\n",
        "postn02 > 36 & postn0502 == 1\n\n",
        "# 字串比對\n",
        "grepl('^\\.', as.character(open_text))\n\n",
        "# 時間差\n",
        "as.numeric(difftime(date2, date1, units='days')) > 365\n\n",
        "# 條件型缺失（MCAR 檢查）\n",
        "tsorting == 1 & is.na(con01)\n\n",
        "# 函數應用\n",
        "nchar(trimws(as.character(id_field))) != 8"
      ),
      shiny::tags$p(
        badge_type("新手速查表", "#616161"),
        "先看白話語意再寫條件，常見規則可直接套用下面模板。"
      ),
      operator_legend,
      shiny::tags$table(
        class = "table table-sm table-bordered",
        style = "font-size:0.82rem; background:#fff;",
        shiny::tags$thead(
          class = "table-success",
          shiny::tags$tr(
            shiny::tags$th("語法 / 運算子"),
            shiny::tags$th("這是什麼"),
            shiny::tags$th("用途"),
            shiny::tags$th("白話語意"),
            shiny::tags$th("歷史規則例子")
          )
        ),
        shiny::tags$tbody(
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("==, !=, >, >=, <, <=")),
            shiny::tags$td("比較運算子（大於、小於、大於等於、小於等於、等於、不等於）"),
            shiny::tags$td("檢查欄位值是否等於 / 不等於 / 大小於某值"),
            shiny::tags$td("這個欄位是不是超過（或低於）我設定的門檻"),
            shiny::tags$td(shiny::tags$code("postn02 > 1000"))
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("&, |, !")),
            shiny::tags$td("邏輯運算子（且/或/非）"),
            shiny::tags$td("把多個條件連在一起，或反轉條件"),
            shiny::tags$td("同時滿足、任一滿足、或「不是這樣」"),
            shiny::tags$td(shiny::tags$code("pfa07 == 1 & !is.na(pfa0702) & pfa0702 == 1"))
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("( )")),
            shiny::tags$td("括號"),
            shiny::tags$td("控制且 / 或的計算順序"),
            shiny::tags$td("先算括號內，再算外面，避免語意跑掉"),
            shiny::tags$td(shiny::tags$code("pfa07 == 2 & (pfa0701 == 0 | pfa0702 == 0)"))
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("is.na(x), !is.na(x)")),
            shiny::tags$td("未填答區 / 已填答區"),
            shiny::tags$td("判斷欄位是否未填答（空值）或已填答"),
            shiny::tags$td("這格有沒有填答案"),
            shiny::tags$td(shiny::tags$code("is.na(pfb0501a)"))
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("abs(x)")),
            shiny::tags$td("絕對值函數"),
            shiny::tags$td("只看差距大小，不看正負方向"),
            shiny::tags$td("不管早或晚，只要時間差太大就標記"),
            shiny::tags$td(shiny::tags$code("abs(heighy - int_y) * 12 + abs(heighm - int_m) > 6"))
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("%in%")),
            shiny::tags$td("集合判斷"),
            shiny::tags$td("檢查值是否在指定名單裡"),
            shiny::tags$td("這個值是不是在「不合理代碼清單」中"),
            shiny::tags$td(shiny::tags$code("pfa070101 %in% c(1, 2)"))
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("rowSums(cbind(...), na.rm = TRUE)")),
            shiny::tags$td("多欄位逐列加總"),
            shiny::tags$td("同一列把多個欄位加總後比較"),
            shiny::tags$td("子題加總結果和主題目有沒有衝突"),
            shiny::tags$td(shiny::tags$code("rowSums(cbind(pfb0601, pfb0602, pfb0603), na.rm = TRUE) == 0"))
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("+, -, *, /")),
            shiny::tags$td("四則運算"),
            shiny::tags$td("做月齡、時間差、比例等計算"),
            shiny::tags$td("先把欄位換算成可比較的同一單位"),
            shiny::tags$td(shiny::tags$code("pfb03a * 12 + pfb03b > int_months"))
          )
        )
      ),
      shiny::div(
        class = "alert alert-info mt-2 py-2",
        shiny::tags$strong("\u2139 新手安全提醒："),
        shiny::tags$ul(
          class = "mb-0",
          shiny::tags$li("混用且 / 或時，建議一定加括號（例如 A & (B | C)），避免語意和預期不同。"),
          shiny::tags$li("若要判斷「已填答區」，請寫 ", shiny::tags$code("!is.na(x)"), "，不要寫 ", shiny::tags$code("x != NA"), "。"),
          shiny::tags$li("先用 1 條規則小範圍測試，再批次加入，避免一次加太多而難除錯。")
        )
      ),
      shiny::div(
        class = "alert alert-warning mt-2 mb-0 py-2",
        shiny::tags$strong("\u26a0 注意："),
        "自訂表達式在", shiny::tags$code("eval(parse(text = condition), envir = data)"),
        "中執行，欄位名直接對應資料框的欄位。",
        "請確認欄位名稱拼寫正確，且表達式能正確回傳邏輯向量。",
        "執行錯誤時該條規則會被略過（不會中斷整體執行）。"
      )
    )
  )

  # ── 第二節：且 / 或 條件組合 ───────────────────────────────
  and_or_section <- bslib::card(
    class = "mb-3",
    bslib::card_header(shiny::tags$strong("且 / 或 條件組合與結合順序")),
    bslib::card_body(

      shiny::tags$p(
        "規則建立器允許在同一條規則中新增多個條件行，並以",
        shiny::tags$code("且"), "或", shiny::tags$code("或"), "連接（內部值為 AND / OR）："
      ),
      operator_legend,
      shiny::tags$ul(
        shiny::tags$li(
          shiny::tags$strong("且（AND / &）："),
          "所有行的條件同時為 TRUE 時才標記。",
          "適用於「欄位 A 符合某值，且欄位 B 也符合某值」的跨欄矛盾。"
        ),
        shiny::tags$li(
          shiny::tags$strong("或（OR / |）："),
          "任一行的條件為 TRUE 時即標記。",
          "適用於「值過大或過小」（範圍外）或多個異常編碼之一。"
        )
      ),

      shiny::tags$hr(style = "margin: 0.75rem 0;"),

      shiny::tags$h6(class = "fw-bold", "\u2139 結合順序：由上而下，左結合（Left-Associative）"),
      shiny::tags$p(
        "建立器採用", shiny::tags$strong("左結合"), "方式組合條件：",
        "從第 1 列開始，每次將「目前累積的結果」與「下一列」以連接詞結合，並自動加上括號。",
        "結果永遠是明確的，不受 R 內建的且/或優先序影響。"
      ),

      shiny::tags$p(badge_type("結合規則圖示")),
      shiny::tags$table(
        class = "table table-sm table-bordered",
        style = "font-size:0.82rem; background:#fff;",
        shiny::tags$thead(
          class = "table-success",
          shiny::tags$tr(
            shiny::tags$th("條件列設定"),
            shiny::tags$th("產生的表達式"),
            shiny::tags$th("語意說明")
          )
        ),
        shiny::tags$tbody(
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("A 且 B")),
            shiny::tags$td(shiny::tags$code("(A & B)")),
            shiny::tags$td("A 且 B")
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("A 且 B 且 C")),
            shiny::tags$td(shiny::tags$code("((A & B) & C)")),
            shiny::tags$td("A 且 B 且 C")
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("A 或 B 且 C")),
            shiny::tags$td(shiny::tags$code("((A | B) & C)")),
            shiny::tags$td(shiny::HTML("先算「A 或 B」，結果再且 C"))
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("A 且 B 或 C")),
            shiny::tags$td(shiny::tags$code("((A & B) | C)")),
            shiny::tags$td(shiny::HTML("先算「A 且 B」，結果再或 C"))
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("A 或 B 或 C 且 D")),
            shiny::tags$td(shiny::tags$code("(((A | B) | C) & D)")),
            shiny::tags$td(shiny::HTML("依序累積，最後且 D"))
          )
        )
      ),

      shiny::div(
        class = "alert alert-warning py-2 mb-3",
        shiny::tags$strong("\u26a0 請在新增規則前確認預覽："),
        shiny::tags$br(),
        "condition 預覽框會即時顯示建立器產生的完整表達式（含括號）。",
        shiny::tags$strong("請仔細對照括號結構是否符合您的邏輯意圖，"),
        "再按「新增規則」。",
        shiny::tags$br(),
        "如果需要", shiny::tags$strong("不同於左結合的括號方式"),
        "（例如", shiny::tags$code("A & (B | C)"),
        "），請改用「自訂表達式」類型，手動輸入完整表達式。"
      ),

      shiny::tags$p(badge_type("範例 1：全且（跨欄矛盾）")),
      code_block(
        "# 第 1 列：pfa07 == 1\n",
        "# 連接詞：且\n",
        "# 第 2 列：pfa0702 == 1\n",
        "# 預覽：(pfa07 == 1 & pfa0702 == 1)"
      ),

      shiny::tags$p(badge_type("範例 2：全或（範圍外）")),
      code_block(
        "# 第 1 列：heigh < 20\n",
        "# 連接詞：或\n",
        "# 第 2 列：heigh > 130\n",
        "# 預覽：(heigh < 20 | heigh > 130)"
      ),

      shiny::tags$p(badge_type("範例 3：混用且/或（左結合）")),
      code_block(
        "# 第 1 列：pfb06 == 1\n",
        "# 連接詞：且\n",
        "# 第 2 列（rowsums）：rowSums(cbind(a,b,c), na.rm=T) == 0\n",
        "# 連接詞：或\n",
        "# 第 3 列：is.na(pfb06)\n",
        "# 預覽：((pfb06 == 1 & rowSums(cbind(a,b,c), na.rm=T) == 0) | is.na(pfb06))\n",
        "# 語意：（同住=1 且 無同住人員記錄）或（同住欄位缺值）"
      ),

      shiny::tags$hr(style = "margin: 0.75rem 0;"),
      shiny::tags$p(badge_type("歷史資料實例（且/或）", "#2778c4")),
      shiny::tags$table(
        class = "table table-sm table-bordered",
        style = "font-size:0.82rem; background:#fff;",
        shiny::tags$thead(
          class = "table-success",
          shiny::tags$tr(
            shiny::tags$th("歷史 condition"),
            shiny::tags$th("模擬規則選單操作"),
            shiny::tags$th("建議 target_cols"),
            shiny::tags$th("白話語意")
          )
        ),
        shiny::tags$tbody(
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("am > pm & am < 2359")),
            shiny::tags$td(menu_rule(shiny::tags$code("am"), menu_chip("大於"), shiny::tags$code("pm"), menu_chip("且"), shiny::tags$code("am"), menu_chip("小於"), "2359")),
            shiny::tags$td(shiny::tags$code("am,pm")),
            shiny::tags$td("開始時間晚於結束時間，且開始時間仍在合理時段（不是隔天）=> 時間邏輯矛盾。")
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("pfb03a * 12 + pfb03b > int_months")),
            shiny::tags$td(menu_rule(shiny::tags$code("pfb03a"), "×12 +", shiny::tags$code("pfb03b"), menu_chip("大於"), shiny::tags$code("int_months"))),
            shiny::tags$td(shiny::tags$code("pfb03a,pfb03b,int_months")),
            shiny::tags$td("照顧起始月齡加總超過受訪月齡，不可能成立。")
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("pfa070101a * 12 + pfa070101b > 24 | (pfa070101a + int_months / 12) > 3")),
            shiny::tags$td(menu_rule(shiny::tags$code("pfa070101a"), "×12 +", shiny::tags$code("pfa070101b"), menu_chip("大於"), "24", menu_chip("或"), "(", shiny::tags$code("pfa070101a"), "+", shiny::tags$code("int_months"), "/12", ")", menu_chip("大於"), "3")),
            shiny::tags$td(shiny::tags$code("pfa070101a,pfa070101b,int_months")),
            shiny::tags$td("符合或其一就標記：超過 24 個月或超過子女滿 3 歲門檻。")
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("pfa07 == 1 & !is.na(pfa0702) & pfa0702 == 1")),
            shiny::tags$td(menu_rule(shiny::tags$code("pfa07"), menu_chip("等於"), "1", menu_chip("且"), menu_chip("已填答區"), "(", shiny::tags$code("pfa0702"), ")", menu_chip("且"), shiny::tags$code("pfa0702"), menu_chip("等於"), "1")),
            shiny::tags$td(shiny::tags$code("pfa07,pfa0702")),
            shiny::tags$td("互斥題矛盾：主題目說「未申請」，子題卻出現「有申請」且非缺值。")
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("basic09 == 1 & con01 != 5   （Filter: tsorting == 1）")),
            shiny::tags$td(menu_rule(shiny::tags$code("basic09"), menu_chip("等於"), "1", menu_chip("且"), shiny::tags$code("con01"), menu_chip("不等於"), "5")),
            shiny::tags$td(shiny::tags$code("basic09,con01")),
            shiny::tags$td("子群限定後檢查：只在幼兒園樣本內判斷教保邏輯是否矛盾。")
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::tags$code("postn0513 == 1 & rowSums(across(postn0501:postn0512) != 0) > 0")),
            shiny::tags$td(menu_rule(shiny::tags$code("postn0513"), menu_chip("等於"), "1", menu_chip("且"), menu_chip("多欄加總"), "(", shiny::tags$code("postn0501:postn0512"), menu_chip("不等於"), "0", ")", menu_chip("大於"), "0")),
            shiny::tags$td(shiny::tags$code("postn0513,postn0501:postn0512")),
            shiny::tags$td("主題與子題矛盾：主題說「無特殊狀況」，但細項仍有一個以上被勾選。")
          )
        )
      )
    )
  )

  # ── 第三節：Filter（子集篩選）──────────────────────────────
  filter_section <- bslib::card(
    class = "mb-3",
    bslib::card_header(shiny::tags$strong("Filter（子集篩選）")),
    bslib::card_body(
      shiny::tags$p(
        "Filter 欄位讓規則只在資料的特定子集上執行，而不是對所有列都套用。",
        "例如：只對「托育類型 = 幼兒園（tsorting == 1）」的樣本檢查托育矛盾。"
      ),
      shiny::tags$p(
        "執行邏輯（簡化）："
      ),
      code_block(
        "sub_df <- df[eval(parse(text = filter), envir = df), ]   # 先縮小資料\n",
        "flag   <- eval(parse(text = condition), envir = sub_df)   # 再套用條件"
      ),
      shiny::tags$p(badge_type("使用情境")),
      shiny::tags$ul(
        shiny::tags$li("某欄位只在特定波次或特定受訪者類型中有意義。"),
        shiny::tags$li("跨欄矛盾只在某類型下才有邏輯意義。"),
        shiny::tags$li("需要排除已知特殊值（如 9996 = 不適用）後才做比較。")
      ),
      shiny::tags$p(badge_type("歷史範例", "#2778c4")),
      rule_table(list(
        list(
          "basic09 == 1 & con01 != 5",
          "basic09,con01",
          "幼兒園但托育類型矛盾【Filter: tsorting == 1】",
          menu_rule(shiny::tags$code("basic09"), menu_chip("等於"), "1", menu_chip("且"), shiny::tags$code("con01"), menu_chip("不等於"), "5")
        ),
        list(
          "pfa070202b > 24",
          "pfa070202b",
          "母親第二次育嬰假月數異常【無 Filter，對所有人套用】",
          menu_rule(shiny::tags$code("pfa070202b"), menu_chip("大於"), "24")
        )
      )),
      shiny::div(
        class = "alert alert-info py-2 mb-0",
        shiny::tags$strong("\u2139 提示："),
        "Filter 建立器和 condition 建立器共享相同的條件行介面，",
        "差別在於 Filter 的結果用來縮小資料範圍，condition 的結果才是判斷「是否標記」。",
        "Filter 欄位可以留空，代表對全部資料套用該規則。"
      )
    )
  )

  # ── 第四節：歷史規則格式盤點與選單覆蓋 ─────────────────────
  coverage_section <- bslib::card(
    class = "mb-3",
    bslib::card_header(shiny::tags$strong("歷史規則格式盤點與選單覆蓋")),
    bslib::card_body(
      shiny::tags$p(
        "已盤點歷史規則檔（kit_m03 / kit_m36，single + cross），目前高頻格式都已有對應選單。"
      ),
      shiny::tags$table(
        class = "table table-sm table-bordered",
        style = "font-size:0.82rem; background:#fff;",
        shiny::tags$thead(
          class = "table-success",
          shiny::tags$tr(
            shiny::tags$th("歷史格式"),
            shiny::tags$th("對應選單"),
            shiny::tags$th("範例"),
            shiny::tags$th("模擬規則選單操作"),
            shiny::tags$th("白話語意")
          )
        ),
        shiny::tags$tbody(
          shiny::tags$tr(
            shiny::tags$td("單欄比較 / 閾值 / 等值"),
            shiny::tags$td("數值比較、範圍外、集合判斷"),
            shiny::tags$td(shiny::tags$code("postn02 > 1000")),
            shiny::tags$td(menu_rule(shiny::tags$code("postn02"), menu_chip("大於"), "1000")),
            shiny::tags$td("某個欄位值超出合理範圍，直接標記。")
          ),
          shiny::tags$tr(
            shiny::tags$td("缺失值檢查"),
            shiny::tags$td("缺失值"),
            shiny::tags$td(shiny::tags$code("is.na(pfb0501a)")),
            shiny::tags$td(menu_rule(menu_chip("未填答區"), "(", shiny::tags$code("pfb0501a"), ")")),
            shiny::tags$td("這題應該要有值，卻是空白。")
          ),
          shiny::tags$tr(
            shiny::tags$td("年/月轉月齡"),
            shiny::tags$td("月齡邏輯"),
            shiny::tags$td(shiny::tags$code("pfb03a * 12 + pfb03b > int_months")),
            shiny::tags$td(menu_rule(shiny::tags$code("pfb03a"), "×12 +", shiny::tags$code("pfb03b"), menu_chip("大於"), shiny::tags$code("int_months"))),
            shiny::tags$td("起始月齡不可能大於當前受訪月齡。")
          ),
          shiny::tags$tr(
            shiny::tags$td("測量年月 vs 訪問年月差"),
            shiny::tags$td("訪問年月差"),
            shiny::tags$td(shiny::tags$code("abs(heighy - int_y) * 12 + abs(heighm - int_m) > 6")),
            shiny::tags$td(menu_rule(menu_chip("絕對值"), "(", shiny::tags$code("heighy"), "-", shiny::tags$code("int_y"), ") ×12 +", menu_chip("絕對值"), "(", shiny::tags$code("heighm"), "-", shiny::tags$code("int_m"), ")", menu_chip("大於"), "6")),
            shiny::tags$td("測量日期和訪問日期差太久，資料可信度低。")
          ),
          shiny::tags$tr(
            shiny::tags$td("多欄加總一致性"),
            shiny::tags$td("多欄加總"),
            shiny::tags$td(shiny::tags$code("rowSums(cbind(...), na.rm = TRUE) > 0")),
            shiny::tags$td(menu_rule(menu_chip("多欄加總"), "(", shiny::tags$code("欄位群組"), ")", menu_chip("大於"), "0")),
            shiny::tags$td("主題目與子題加總結果互相矛盾。")
          ),
          shiny::tags$tr(
            shiny::tags$td("跨欄矛盾"),
            shiny::tags$td("跨欄比較 + 且/或 組合"),
            shiny::tags$td(shiny::tags$code("pfa07 == 1 & pfa0702 == 1")),
            shiny::tags$td(menu_rule(shiny::tags$code("pfa07"), menu_chip("等於"), "1", menu_chip("且"), shiny::tags$code("pfa0702"), menu_chip("等於"), "1")),
            shiny::tags$td("一題說「沒有」，另一題卻說「有」，兩題互斥。")
          ),
          shiny::tags$tr(
            shiny::tags$td("子群限定後再檢查"),
            shiny::tags$td("Filter（選填）+ 任一條件型別"),
            shiny::tags$td(shiny::tags$code("filter: tsorting == 1; condition: basic09 == 1 & con01 != 5")),
            shiny::tags$td(menu_rule("Filter:", shiny::tags$code("tsorting"), menu_chip("等於"), "1", "；condition:", shiny::tags$code("basic09"), menu_chip("等於"), "1", menu_chip("且"), shiny::tags$code("con01"), menu_chip("不等於"), "5")),
            shiny::tags$td("只在幼兒園子樣本中檢查教保邏輯，不把全部樣本一起算。")
          ),
          shiny::tags$tr(
            shiny::tags$td("函數型複合條件"),
            shiny::tags$td("自訂表達式"),
            shiny::tags$td(shiny::tags$code("rowSums(across(postn0501:postn0512) != 0) > 0")),
            shiny::tags$td(menu_rule(menu_chip("多欄加總"), "(", shiny::tags$code("postn0501:postn0512"), menu_chip("不等於"), "0", ")", menu_chip("大於"), "0")),
            shiny::tags$td("需要函數與欄位範圍運算，超出一般模板時使用。")
          ),
          shiny::tags$tr(
            shiny::tags$td("函數型/複合表達式"),
            shiny::tags$td("自訂表達式"),
            shiny::tags$td(shiny::tags$code("grepl('^\\\\.', as.character(x))")),
            shiny::tags$td(menu_rule(menu_chip("函數判斷"), "grepl('^\\\\.', as.character(", shiny::tags$code("x"), "))")),
            shiny::tags$td("字串樣式檢查（例如不合法開頭字元）。")
          )
        )
      ),
      shiny::div(
        class = "alert alert-info py-2 mb-0",
        shiny::tags$strong("target_cols 作用域提醒："),
        "大量規則時，若每條都套用完整 target_cols，乾淨資料可能出現整列大量 NA。",
        shiny::tags$br(),
        "建議在「套用至建立標記」時依情境選擇作用欄位範圍：",
        shiny::tags$ul(
          shiny::tags$li("完整：依規則 target_cols 全部套用（最完整）"),
          shiny::tags$li("保守（第一欄）：每條規則只取第一個 target 欄位"),
          shiny::tags$li("保守（排除參考欄位）：排除 int_months / int_y / int_m 再套用")
        )
      )
    )
  )

  # ── 第五節：新手助理友善操作建議 ─────────────────────────────
  assistant_tips_section <- bslib::card(
    class = "mb-3",
    bslib::card_header(shiny::tags$strong("新手助理友善操作建議")),
    bslib::card_body(
      shiny::tags$ol(
        shiny::tags$li(shiny::tags$strong("先做小規則測試："), "每次先新增 1~3 條規則，確認結果正確，再批次匯入大量規則。"),
        shiny::tags$li(shiny::tags$strong("先看 condition 預覽再存："), "若預覽不符合語意（括號、且/或、比較欄位），先修正再「新增規則」。"),
        shiny::tags$li(shiny::tags$strong("Filter 預設收合，必要才用："), "只有在子群規則（例如 tsorting == 1）時才展開 Filter。"),
        shiny::tags$li(shiny::tags$strong("套用到標記時先用保守模式："), "若擔心過度標記，先用「第一欄」或「排除參考欄位」模式。"),
        shiny::tags$li(shiny::tags$strong("先看小樣本再全量："), "先在一小段資料驗證規則方向，再跑全資料。"),
        shiny::tags$li(shiny::tags$strong("保留匯出中間成果："), "每次大改規則後都匯出規則表與標記表，方便追蹤版本。")
      ),
      shiny::div(
        class = "alert alert-success py-2 mb-0",
        shiny::tags$strong("建議工作節奏："),
        "匯入資料 -> 建立 1 條規則 -> 執行 -> 套用至標記 -> 檢查 10 筆 -> 再擴充規則。"
      )
    )
  )

  # ── 第六節：完整工作流程 ────────────────────────────────────
  workflow_detail <- bslib::card(
    class = "mb-3",
    bslib::card_header(shiny::tags$strong("從規則到標記的完整步驟")),
    bslib::card_body(
      shiny::tags$ol(
        shiny::tags$li(
          shiny::tags$strong("匯入資料（匯入資料 tab）："),
          "上傳 CSV 或 SAV 檔，選擇 ID 欄位（通常為 release_id 或類似唯一識別碼）。"
        ),
        shiny::tags$li(
          shiny::tags$strong("建立規則（建立規則 (批次) tab）："),
          shiny::tags$ul(
            shiny::tags$li("填寫規則 ID（如 R001）、分組、說明。"),
            shiny::tags$li("使用「條件建立器」選擇條件類型並填寫參數。"),
            shiny::tags$li("（選填）使用「Filter 建立器」限制執行範圍。"),
            shiny::tags$li("確認「作用欄位」是否正確（builder 會自動偵測，也可手動補充）。"),
            shiny::tags$li("點「新增規則」，規則加入下方規則清單。"),
            shiny::tags$li("也可點「匯入」按鈕，從既有 CSV 規則表批次匯入。")
          )
        ),
        shiny::tags$li(
          shiny::tags$strong("執行規則（建立規則 (批次) tab）："),
          "點「執行規則」，系統逐條套用規則，回傳所有違規觀測的 ID 和規則資訊。"
        ),
        shiny::tags$li(
          shiny::tags$strong("套用至建立標記（建立規則 (批次) tab）："),
          shiny::tags$ul(
            shiny::tags$li("點「套用至建立標記 tab」，選擇處置方式（排除 / 不排除）。"),
            shiny::tags$li("確認視窗顯示每條規則的違規筆數及作用欄位，確認後點「確認套用」。"),
            shiny::tags$li("系統以「ID × 欄位」為單位，將違規觀測寫入建立標記 tab 的標記清單。"),
            shiny::tags$li("已存在的相同 ID × 欄位 組合不會重複新增。")
          )
        ),
        shiny::tags$li(
          shiny::tags$strong("管理標記（建立標記 (個別) tab）："),
          "可直接在表格中修改「處置」和「說明」，或刪除不需要的標記。",
          "可匯入既有標記表（CSV），也可匯出標記表和對應的 T/F 矩陣 CSV。"
        ),
        shiny::tags$li(
          shiny::tags$strong("取得乾淨資料（乾淨資料 tab）："),
          "點「產生乾淨資料表」，被標記為「排除」的儲存格置換為 NA。",
          "預覽有修改的列，確認後匯出乾淨 CSV。"
        )
      ),
      shiny::div(
        class = "alert alert-success py-2 mt-2 mb-0",
        shiny::tags$strong("\u2714 作用欄位（target_cols）是關鍵："),
        "規則執行的單位是「觀測（ID）」，但標記的單位是「儲存格（ID × 欄位）」。",
        "作用欄位告訴系統哪幾個欄位應該被標記。若作用欄位為空，該規則的違規將無法套用至建立標記。",
        shiny::tags$br(),
        "匯入舊版規則表（使用 ; 分隔欄位名）時，系統會自動轉換為 , 分隔，無需手動修改。"
      )
    )
  )

  # ── 組裝整頁 ─────────────────────────────────────────────
  bslib::nav_panel(
    "說明",
    shiny::div(
      class = "container-fluid py-3",
      style = "max-width: 960px;",

      shiny::h4(class = "text-success fw-bold mb-3", "規則建立教學"),

      bslib::card(
        class = "mb-3 border-success",
        bslib::card_header(shiny::tags$strong("快速導覽（點一下可跳到段落）")),
        bslib::card_body(
          shiny::div(
            class = "d-flex flex-wrap gap-2",
            shiny::tags$a(class = "btn btn-outline-success btn-sm", href = "#help-overview", "工作流程概覽"),
            shiny::tags$a(class = "btn btn-outline-success btn-sm", href = "#help-name-map", "名稱對照"),
            shiny::tags$a(class = "btn btn-outline-success btn-sm", href = "#help-types", "9 種條件類型"),
            shiny::tags$a(class = "btn btn-outline-success btn-sm", href = "#help-and-or", "且 / 或 條件組合"),
            shiny::tags$a(class = "btn btn-outline-success btn-sm", href = "#help-filter", "Filter 子集篩選"),
            shiny::tags$a(class = "btn btn-outline-success btn-sm", href = "#help-coverage", "歷史規則格式盤點"),
            shiny::tags$a(class = "btn btn-outline-success btn-sm", href = "#help-beginner-tips", "新手操作建議"),
            shiny::tags$a(class = "btn btn-outline-success btn-sm", href = "#help-workflow-detail", "完整工作流程")
          ),
          shiny::div(
            class = "alert alert-light border mt-3 mb-0 py-2",
            shiny::tags$strong("新手建議怎麼看："),
            "先讀「工作流程概覽」與「新手操作建議」；",
            "遇到特定規則需求時，再跳到對應的條件類型。",
            "看到「展開看範例程式」再按需要打開即可。"
          )
        )
      ),

      shiny::div(id = "help-overview"),
      bslib::card(
        class = "mb-4",
        bslib::card_body(workflow_section)
      ),

      shiny::div(id = "help-name-map"),
      shiny::h5(class = "text-success fw-bold mt-4 mb-2", "名稱對照（主介面 vs 說明版）"),
      shiny::p(class = "text-muted mb-2", "不知道該選哪一類型時，先看這張對照表；熟悉後可略過。"),
      type_name_mapping_section,

      shiny::div(id = "help-types"),
      shiny::h5(class = "text-success fw-bold mt-4 mb-2", "第一節：9 種條件類型"),
      shiny::p(class = "text-muted mb-2", "只需閱讀你目前要建立的規則類型，不必一次看完。"),
      type_cards,

      shiny::div(id = "help-and-or"),
      shiny::h5(class = "text-success fw-bold mt-4 mb-2", "第二節：且 / 或 條件組合"),
      shiny::p(class = "text-muted mb-2", "當一條規則含多個條件時再看這節；單一條件可先略過。"),
      and_or_section,

      shiny::div(id = "help-filter"),
      shiny::h5(class = "text-success fw-bold mt-4 mb-2", "第三節：Filter 子集篩選"),
      shiny::p(class = "text-muted mb-2", "只有規則要限定子族群時才需要 Filter；否則可留空。"),
      filter_section,

      shiny::div(id = "help-coverage"),
      shiny::h5(class = "text-success fw-bold mt-4 mb-2", "第四節：歷史規則格式盤點"),
      shiny::p(class = "text-muted mb-2", "此節用於比對舊規則來源；一般日常建立規則可快速瀏覽。"),
      coverage_section,

      shiny::div(id = "help-beginner-tips"),
      shiny::h5(class = "text-success fw-bold mt-4 mb-2", "第五節：新手助理操作建議"),
      shiny::p(class = "text-muted mb-2", "時間有限時，優先看本節與「完整工作流程」。"),
      assistant_tips_section,

      shiny::div(id = "help-workflow-detail"),
      shiny::h5(class = "text-success fw-bold mt-4 mb-2", "第六節：完整工作流程"),
      workflow_detail
    )
  )
}
