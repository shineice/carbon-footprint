# ===================================================================
# config.R  —  路徑與全域常數集中管理
# 所有腳本皆應在開頭 source("R/config.R")，不再於各腳本內自行定義
# ===================================================================

# ------------------------------------------------------------------
# 0) 根目錄（所有相對路徑的起點）
# ------------------------------------------------------------------
BASE_DIR    <- "C:/Users/Nana/Desktop/work"
PLANT30_DIR <- file.path(BASE_DIR, "Plant30")

# SAP 原始資料（工單生產/耗用）存放位置
DATA_DIR_LA30 <- "C:/Users/Nana/Cedars Digital/Fuming Chen - 05. AE/06. 產品碳足跡活動數據(原始資料)/Plant-LA30"

# SQLite 資料庫
DB_PATH       <- "C:/Users/Nana/Carbon_Footprint_AE.db"
DB_NODES_PATH <- "C:/Users/Nana/nodes_view.db"

# ------------------------------------------------------------------
# 1) 目標成品清單（14 個）
# ------------------------------------------------------------------
keep_materials <- c(
  "LTL.2300250Y",        "94601-052230A000-D",
  "94601-045450B000",    "LTL.180121A",
  "94601-050740B000",    "LTL.210252A",
  "94601-049330C000-D",  "LTL.210080BY",
  "94601-044250D000-D",  "LTL.170241CY",
  "94602-010640C000",    "LTL.190051B",
  "94401-001460L000",    "LTC.180015J"
)

# ------------------------------------------------------------------
# 2) 單位換算表（BOM & 淨重共用）
# ------------------------------------------------------------------
uom_map <- tibble::tribble(
  ~from_uom, ~to_uom, ~factor, ~default_uom,
  # 件數
  "SPC", "PC",   1/1000, "PC",
  "PC",  "PC",   1,      "PC",
  "KPC", "PC",   1000,   "PC",
  # 重量
  "MG",  "G",    1e-3,   "G",
  "G",   "G",    1,      "G",
  "KG",  "G",    1000,   "G",
  # 長度
  "CM",  "M",    0.01,   "M",
  "MM",  "M",    0.001,  "M",
  "M",   "M",    1,      "M"
)

# ------------------------------------------------------------------
# 3) Step 01 — 資料載入路徑
# ------------------------------------------------------------------
PATH_ORDER_OUTPUT    <- file.path(DATA_DIR_LA30, "01. 工單生產數量/Plant-LA30-2024.XLSX")
PATH_CONSUMPTION_DIR <- file.path(DATA_DIR_LA30, "03. 工單耗用數量")
OUT_MERGED_XLSX      <- file.path(BASE_DIR, "output/Plant-LA30_盤查標的.xlsx")

# ------------------------------------------------------------------
# 4) Step 03a — 淨重整併路徑
# ------------------------------------------------------------------
WEIGHT_DIR   <- file.path(PLANT30_DIR, "03.淨重/01. 淨重作業區")
PATH_AE11    <- file.path(WEIGHT_DIR, "01.零件&淨重清單_20251126.xlsx")
PATH_AE12    <- file.path(WEIGHT_DIR, "02.原料編號淨重_20251203_更新.xlsx")
PATH_PLM     <- file.path(WEIGHT_DIR, "06. PLM_零件資料(CCL分類).xlsx")
PATH_ZCI05   <- file.path(WEIGHT_DIR, "07.料號主檔(ZCI05).xlsx")
PATH_M0810   <- file.path(WEIGHT_DIR, "2025M08-10.xlsx")
PATH_MAP_NEW_OLD <- file.path(PLANT30_DIR, "00.AE參考資料/AE_新舊料號對照表.xlsx")
PATH_MANUAL_WEIGHT <- file.path(PLANT30_DIR, "03.淨重/LA30_淨重整併結果.xlsx")
OUT_WEIGHT_XLSX    <- file.path(PLANT30_DIR, "03.淨重/LA30_淨重整併結果_latest.xlsx")

# ------------------------------------------------------------------
# 5) Step 04 — 供應商對應路徑
# ------------------------------------------------------------------
VENDOR_SRC_DIR <- file.path(PLANT30_DIR, "04.供應商上游運輸/運輸原始資料")
PATH_VENDOR_A  <- file.path(VENDOR_SRC_DIR, "AE-Material-Vendor List-A版.xlsx")
PATH_VENDOR_B  <- file.path(VENDOR_SRC_DIR, "AE-Material-Vendor List-B版.xlsx")
PATH_VENDOR_SAP <- file.path(VENDOR_SRC_DIR, "Plant-LA30.xlsx")
OUT_VENDOR_XLSX  <- file.path(BASE_DIR, "output/供應商對應_latest.xlsx")

# ------------------------------------------------------------------
# 6) Step 05 — 工時路徑
# ------------------------------------------------------------------
PATH_WORKHOUR_DIR <- file.path(PLANT30_DIR, "06.能資源分配/02. 工單生產工時/AE-2024工時")
OUT_WORKHOUR_XLSX <- file.path(BASE_DIR, "output/工時分配_latest.xlsx")

# ------------------------------------------------------------------
# 7) Step 06 — 碳係數路徑
# ------------------------------------------------------------------
FACTOR_DIR  <- file.path(PLANT30_DIR, "05.係數")
PATH_FUMING <- file.path(FACTOR_DIR, "高碳排放量供應商挑選_v1_20251106.xlsx")
PATH_CCL    <- file.path(FACTOR_DIR, "2. CCL node (碳係數)_可以參考光寶本來選哪個係數.xlsx")
PATH_APOS   <- file.path(FACTOR_DIR, "3. APOS Cumulative LCIA v3.11(GWP100)(顧問).xlsx")
OUT_FACTOR_XLSX <- file.path(BASE_DIR, "output/係數_latest.xlsx")

# ------------------------------------------------------------------
# 8) Step 07 — 目標標的輸出路徑
# ------------------------------------------------------------------
OUT_TARGET_NODES_XLSX <- file.path(FACTOR_DIR, "filtered_nodes_leftjoin_result.xlsx")
OUT_TARGET_ORDER_XLSX <- file.path(BASE_DIR, "output/目標標的_工單_latest.xlsx")

# ------------------------------------------------------------------
# 9) 建立輸出資料夾（若不存在）
# ------------------------------------------------------------------
dir.create(file.path(BASE_DIR, "output"), showWarnings = FALSE)
