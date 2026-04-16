# AE Plant-LA30 產品碳足跡分析

本專案用於計算 AE 工廠（Plant-LA30）產品碳足跡的 R 分析流程。資料來源為 SAP 工單系統，透過 BOM 展開、供應商配對、淨重整併、碳係數配對等步驟，最終輸出 14 個目標成品的碳足跡活動數據。

---

## 目錄

- [目錄結構](#目錄結構)
- [安裝套件](#安裝套件)
- [使用方式](#使用方式)
- [執行流程](#執行流程)
- [腳本說明](#腳本說明)
- [config.R 設定說明](#configr-設定說明)
- [目標成品清單](#目標成品清單)
- [輸出結果](#輸出結果)
- [archive 目錄說明](#archive-目錄說明)

---

## 目錄結構

```
work/
├── README.md
├── .gitignore
├── 00_run_all.R                    ← 一鍵執行全流程
├── R/
│   ├── config.R                    ← 路徑 & 常數集中管理
│   ├── utils.R                     ← 共用工具函式
│   ├── 01_data_load.R              ← Step 0: 讀取工單生產 & 耗用資料
│   ├── 02_bom_table.R              ← Step 1: BOM 展開，建立 nodes_view（核心）
│   ├── 03a_net_weight.R            ← Step 2a: 多來源淨重整併
│   ├── 03b_weight_validation.R     ← Step 2b: 淨重驗算，計算運輸活動量
│   ├── 04_vendor_match.R           ← Step 2d: 供應商配對
│   ├── 05_workhour.R               ← Step 2c: 工時分攤計算
│   ├── 06_emission_factor.R        ← Step 3: 碳排放係數配對（APOS/CCL/Fuming）
│   └── 07_target_output.R          ← Step 4: 目標標的篩選輸出
└── archive/                        ← 舊版 & 片段腳本（保留供參考）
```

---

## 安裝套件

在 R console 中執行以下指令安裝所有必要套件：

```r
install.packages(c(
  "dplyr",
  "tidyr",
  "purrr",
  "stringr",
  "stringi",
  "readxl",
  "openxlsx",
  "fuzzyjoin",
  "stringdist",
  "DBI",
  "RSQLite",
  "igraph"
))
```

> **注意**：`igraph` 僅供 `archive/` 目錄中的舊版腳本使用，主流程不依賴此套件。

---

## 使用方式

### 前置設定

開啟 `R/config.R`，設定根目錄與各來源資料路徑：

```r
BASE_DIR <- "C:/your/path/to/work"   # 修改為實際根目錄
```

詳細設定說明請參考 [config.R 設定說明](#configr-設定說明)。

### 一鍵執行全流程

在 `work/` 目錄下執行：

```r
source("00_run_all.R")
```

### 執行單一步驟

可依需求單獨執行特定腳本，例如：

```r
source("R/02_bom_table.R")   # 僅執行 BOM 展開
source("R/06_emission_factor.R")  # 僅執行碳係數配對
```

---

## 執行流程

```
[Step 0] 讀取 SAP 工單資料
         ├── 生產量（工單數量）
         └── 耗用量（原料消耗）
              ↓
[Step 1] BOM 展開
         └── 建立 nodes_view（所有後續步驟的基礎資料表）
              ↓
[Step 2a] 淨重整併（多來源優先順序）
          ae12 → ae11 → PLM → M0810 → ZCI05
          └── 含系列平均補值（缺漏料號自動補齊）
              ↓
[Step 2b] 淨重驗算
          └── 計算運輸活動量（ton）
              ↓
         ┌────────────────────┐
[Step 2c] 工時分攤             │  [Step 2d] 供應商配對
  半成品 → 成品               │    A版料號 → B版料號
  計算全廠工時佔比             │    → A群組 → B群組 → SAP地址
         └─────────────────────┘
              ↓
[Step 3]  碳係數配對
          Fuming → CCL → APOS 模糊比對（GWP100）
              ↓
[Step 4]  目標標的輸出
          └── 14 個成品的原料清冊 + 碳排放係數
```

---

## 腳本說明

| 腳本檔案 | 對應步驟 | 說明 |
|---|---|---|
| `00_run_all.R` | 全流程 | 依序 `source` 所有步驟腳本，一鍵執行完整流程 |
| `R/config.R` | 設定 | 集中管理所有路徑常數、參數設定，修改此檔即可調整資料來源 |
| `R/utils.R` | 工具 | 跨腳本共用的工具函式（字串處理、檔案讀寫等） |
| `R/01_data_load.R` | Step 0 | 讀取 SAP 工單生產量與耗用量原始資料 |
| `R/02_bom_table.R` | Step 1 | BOM 展開核心邏輯，產出 `nodes_view`，為後續所有步驟的計算基礎 |
| `R/03a_net_weight.R` | Step 2a | 整併多來源淨重資料（ae12、ae11、PLM、M0810、ZCI05），缺漏值以系列平均補齊 |
| `R/03b_weight_validation.R` | Step 2b | 以整併後淨重進行驗算，計算各料號的運輸活動量（單位：ton） |
| `R/04_vendor_match.R` | Step 2d | 供應商配對，依 A版料號 → B版料號 → A群組 → B群組 → SAP地址 優先順序逐層比對 |
| `R/05_workhour.R` | Step 2c | 工時分攤計算，將半成品工時攤分至對應成品，計算全廠工時佔比 |
| `R/06_emission_factor.R` | Step 3 | 碳排放係數配對，依 Fuming → CCL → APOS 順序比對，APOS 使用模糊比對，取 GWP100 數值 |
| `R/07_target_output.R` | Step 4 | 篩選 14 個目標成品，輸出含原料清冊與碳係數的最終結果至 `output/` |

---

## config.R 設定說明

`R/config.R` 集中管理所有路徑與參數，修改此檔後不需改動其他腳本即可切換資料來源。

主要設定項目如下：

```r
# ── 根目錄 ──────────────────────────────────────────────
BASE_DIR <- "C:/Users/Nana/Desktop/work"

# ── 輸出目錄（自動建立）────────────────────────────────
OUTPUT_DIR <- file.path(BASE_DIR, "output")

# ── SAP 工單資料來源 ────────────────────────────────────
SAP_PRODUCTION_FILE <- file.path(BASE_DIR, "data/sap_production.xlsx")
SAP_CONSUMPTION_FILE <- file.path(BASE_DIR, "data/sap_consumption.xlsx")

# ── 淨重資料來源（多來源優先順序）──────────────────────
AE12_FILE   <- file.path(BASE_DIR, "data/ae12.xlsx")
AE11_FILE   <- file.path(BASE_DIR, "data/ae11.xlsx")
PLM_FILE    <- file.path(BASE_DIR, "data/plm.xlsx")
M0810_FILE  <- file.path(BASE_DIR, "data/m0810.xlsx")
ZCI05_FILE  <- file.path(BASE_DIR, "data/zci05.xlsx")

# ── 供應商資料 ──────────────────────────────────────────
VENDOR_FILE <- file.path(BASE_DIR, "data/vendor.xlsx")

# ── 碳排放係數資料庫 ────────────────────────────────────
FUMING_FILE <- file.path(BASE_DIR, "data/fuming.xlsx")
CCL_FILE    <- file.path(BASE_DIR, "data/ccl.xlsx")
APOS_FILE   <- file.path(BASE_DIR, "data/apos.xlsx")

# ── 目標成品清單 ────────────────────────────────────────
TARGET_PRODUCTS <- c(
  "LTL.2300250Y", "94601-052230A000-D", "94601-045450B000",
  "LTL.180121A",  "94601-050740B000",   "LTL.210252A",
  "94601-049330C000-D", "LTL.210080BY", "94601-044250D000-D",
  "LTL.170241CY", "94602-010640C000",  "LTL.190051B",
  "94401-001460L000",   "LTC.180015J"
)
```

> 請根據實際環境修改 `BASE_DIR` 及各資料檔案路徑。

---

## 目標成品清單

本專案共分析以下 14 個目標成品：

| # | 料號 |
|---|------|
| 1 | LTL.2300250Y |
| 2 | 94601-052230A000-D |
| 3 | 94601-045450B000 |
| 4 | LTL.180121A |
| 5 | 94601-050740B000 |
| 6 | LTL.210252A |
| 7 | 94601-049330C000-D |
| 8 | LTL.210080BY |
| 9 | 94601-044250D000-D |
| 10 | LTL.170241CY |
| 11 | 94602-010640C000 |
| 12 | LTL.190051B |
| 13 | 94401-001460L000 |
| 14 | LTC.180015J |

---

## 輸出結果

所有分析結果自動輸出至 `output/` 資料夾（若不存在則自動建立）。

主要輸出檔案包含：

- 各目標成品的**原料清冊**（含 BOM 層級、料號、淨重）
- 各原料的**碳排放係數**（GWP100，來源標記 Fuming / CCL / APOS）
- **運輸活動量**彙總（ton）
- **工時分攤**比例表

---

## archive 目錄說明

`archive/` 目錄保留舊版與探索性腳本，供參考使用，**不納入主流程執行**。

| 類型 | 說明 |
|---|---|
| 舊版工時腳本 | 已由 `R/05_workhour.R` 取代的早期版本 |
| 驗算片段腳本 | 用於中間結果核對的臨時腳本 |
| 中間製品探索腳本 | 探索 BOM 層級與中間製品結構時的草稿 |

> `archive/` 中的部分腳本依賴 `igraph` 套件進行 BOM 網絡分析，與主流程邏輯不同，請注意路徑設定可能需要獨立調整。
