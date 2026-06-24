# kitFlag Release Smoke Checklist (5 minutes)

Goal: verify core user flow works end-to-end before release.

## 0) Startup (30 sec)

- [ ] Run `shiny::runApp("app.R")` from project root.
- [ ] App opens without startup error.
- [ ] Header text shows `kitFlag — 不合理值標記工具`.
- [ ] Tabs are named:
  - [ ] `匯入資料`
  - [ ] `建立規則 (批次)`
  - [ ] `建立標記 (個別)`
  - [ ] `乾淨資料`
  - [ ] `說明`

## 1) Import Data (30 sec)

- [ ] In `匯入資料`, upload a test CSV (or SAV).
- [ ] ID column selector appears and can be changed.
- [ ] Preview table renders first 10 rows.

## 2) Build + Run Rule (1 min)

- [ ] Go to `建立規則 (批次)`.
- [ ] Add one simple rule (e.g. `數值比較`: `postn02 > 1000`).
- [ ] Confirm condition preview is generated.
- [ ] Click `新增規則` and verify rule appears in rules table.
- [ ] Click `執行規則` and verify status panel updates.

## 3) Push to FLAG (1 min)

- [ ] Click `套用至建立標記`.
- [ ] In modal, verify summary table shows rule and `target_cols`.
- [ ] Choose action (`排除` or `不排除`) and confirm push.
- [ ] Notification shows before/after flag count.
- [ ] Go to `建立標記 (個別)` and confirm rows appear in table.

## 4) FLAG Operations (45 sec)

- [ ] Edit one row `處置` and one row `說明`; changes persist.
- [ ] Multi-select a few rows and click `刪除選取列`; deletion works.
- [ ] `匯出標記檢查表 CSV` downloads as `.csv`.
- [ ] `匯出 T/F 矩陣 CSV` downloads as `.csv` (not `.htm`).

## 5) Clean Data (1 min)

- [ ] In `乾淨資料`, source = `使用 FLAG tab 的標記`.
- [ ] Click `產生乾淨資料表`; progress bar appears.
- [ ] Clean summary appears (`替換為 NA 的格子數`, etc.).
- [ ] Preview table shows affected rows and NA highlighting.
- [ ] `匯出 CSV` works and downloads as `.csv`.

## 6) Help Page Spot Check (30 sec)

- [ ] `說明` tab opens normally.
- [ ] Code blocks are left-aligned and readable.
- [ ] Workflow badges are readable (especially `4. 乾淨資料`).
- [ ] New sections exist (e.g. historical format coverage).

## 7) High-volume Sanity (optional, 30 sec)

- [ ] Push a large rule set and confirm app remains responsive.
- [ ] `建立標記 (個別)` table still renders under large row count.
- [ ] Batch delete remains usable for large tables.

---

## Release Decision

- [ ] PASS: all critical checks (0-5) passed.
- [ ] PASS with known warnings (list below).
- [ ] BLOCKED: release stopped; issue(s) recorded.

Known warnings / notes:

- `vroom parsing issues` warning can appear for source CSV typing inconsistencies; does not always block core flow.
