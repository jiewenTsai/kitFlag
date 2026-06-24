# kitFlag：不合理值標記工具

支援資料的不合理值檢查與標記，包含：

- 規則式批次檢查（建立規則 -> 執行規則）
- 儲存格層級標記（`ID × 欄位 × 處置 × 說明`）
- 乾淨資料產生（標記為「排除」的格子轉為 `NA`）

為了資料安全性考量，`kitFlag` 目前提供本機安裝與執行。

## 功能

- **匯入資料**：上傳 CSV / SAV、選擇 ID 欄位、資料預覽
- **建立規則 (批次)**：以規則建立器產生 `condition` / `filter`，執行後可批次套用到標記
- **建立標記 (個別)**：管理標記清單（新增、編修、批次刪除、匯入）
- **乾淨資料**：依標記結果產生清理後資料，預覽受影響列並下載
- **說明**：規則類型、歷史格式盤點、流程與實例

## 使用：快速開始

### 方法1. For Windows（若使用釋出版）

最簡單的方法（僅 Windows）：

1. 從右側 `Releases` 下載壓縮檔並解壓縮。  
2. 進入資料夾後，雙擊 `run.bat`（或名為 `run` 的執行檔）。

### 方法2. For Mac/Linux/Windows（R 方式）

可在 R / RStudio / Positron / Terminal 中操作（建議 R 4.2+）。

R 安裝連結：https://cran.csie.ntu.edu.tw/

1. 使用 `pak` 安裝（建議）

```r
install.packages("pak") # 若尚未安裝 pak
pak::pkg_install("jiewenTsai/kitFlag")
```

2. 安裝後直接執行

```r
kitFlag::run_kitflag()
```

> 必要套件安裝完成後，瀏覽器會自動開啟本機介面。

## 使用流程摘要

| 步驟 | 分頁 | 動作 |
|------|------|------|
| 1 | 匯入資料 | 上傳資料檔（CSV/SAV）-> 選擇 ID 欄位 |
| 2 | 建立規則 (批次) | 建立規則 -> 執行規則 -> 檢視違規結果 -> 套用至建立標記 |
| 3 | 建立標記 (個別) | 檢查與編修標記清單 -> 匯出標記表或 T/F 矩陣 |
| 4 | 乾淨資料 | 使用 FLAG 或自訂 T/F 產生乾淨資料 -> 預覽 -> 匯出 CSV/SAV |
| 5 | 說明 | 查看規則類型範例、歷史格式對照與操作建議 |

## 規則語法說明（Base R）

- `condition`：以 Base R 條件字串撰寫，透過 `eval(parse(...))` 執行  
  例：`pfb03a * 12 + pfb03b > int_months`
- `filter`（選填）：先限定子群再套用 `condition`  
  例：`tsorting == 1`
- `target_cols`：決定違規後要標記哪些欄位（避免套用範圍過大）

## 專案結構（主要檔案）

- `inst/shiny-app/ui.R`：頁面配置與元件
- `inst/shiny-app/server.R`：reactive 流程、規則建立器、套用與下載
- `R/flag_pipeline.R`：規則檢查、標記合併、遮罩邏輯
- `R/io_data.R`：CSV/SAV 讀寫與編碼處理
- `R/help_content.R`：說明分頁內容

## 備註

- 大資料量標記下，`建立標記` 表格使用 server-side DataTable 以提升穩定性。
- `FLAG -> T/F` 與 `T/F -> clean` 已向量化，改善大量資料運算速度。
