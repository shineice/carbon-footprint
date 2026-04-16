# ===================================================================
# 01_data_load.R  —  Step 0：讀取工單生產 & 耗用數量
# 依賴：R/config.R
# 輸出：order_output_all、order_consumption、merged_data
#        output/Plant-LA30_盤查標的.xlsx
# ===================================================================

source("R/config.R")

library(readxl)
library(purrr)
library(openxlsx)

# ------------------------------------------------------------------
# 1) 工單生產數量表（單一 XLSX）
# ------------------------------------------------------------------
log_msg("讀取工單生產數量表...")

order_output_all <- tryCatch(
  read_excel(PATH_ORDER_OUTPUT) %>%
    rename(
      Order                = 1,
      Plant                = 2,
      Material_Number      = 3,
      Material_Description = 4,
      Order_qty            = 5,
      Delivered_qty        = 6
    ),
  error = function(e) stop("❌ 無法讀取工單生產數量表：", conditionMessage(e))
)

log_msg(sprintf("✅ 工單生產數量表：%d 筆", nrow(order_output_all)))

# ------------------------------------------------------------------
# 2) 工單耗用數量表（多季 XLSX 合併）
# ------------------------------------------------------------------
log_msg("讀取工單耗用數量表...")

consumption_files <- list.files(
  PATH_CONSUMPTION_DIR,
  pattern     = "Plant-LA30-2024Q.*\\.XLSX$",
  full.names  = TRUE,
  ignore.case = TRUE
)

if (length(consumption_files) == 0)
  stop("❌ 找不到耗用數量 XLSX，請確認路徑：", PATH_CONSUMPTION_DIR)

order_consumption <- consumption_files %>%
  map_dfr(~ read_excel(.x) %>% mutate(Source_file = basename(.x))) %>%
  rename(
    Order                  = 1,
    Plant                  = 2,
    Component_Material     = 3,
    Component_Description  = 4,
    Requirement_qty        = 5,
    Quantity_withdrawn     = 6,
    Base_UoM               = 7,
    Vendor                 = 8
  ) %>%
  # 只保留 order_output_all 中存在的工單
  filter(Order %in% order_output_all$Order)

log_msg(sprintf("✅ 工單耗用數量表：%d 筆（來自 %d 個檔案）",
                nrow(order_consumption), length(consumption_files)))

# ------------------------------------------------------------------
# 3) 差異檢查
# ------------------------------------------------------------------
missing_in_consumption <- setdiff(order_output_all$Order, order_consumption$Order)
missing_in_output      <- setdiff(order_consumption$Order, order_output_all$Order)

log_msg(sprintf("出現在 Output 但不在 Consumption 的工單：%d 筆", length(missing_in_consumption)))
log_msg(sprintf("出現在 Consumption 但不在 Output 的工單：%d 筆", length(missing_in_output)))

# ------------------------------------------------------------------
# 4) 合併（以工單為鍵）
# ------------------------------------------------------------------
products_set <- unique(order_output_all$Material_Number)

merged_data <- order_consumption %>%
  left_join(
    order_output_all %>%
      select(Order, Plant, Material_Number, Material_Description, Delivered_qty),
    by = c("Order", "Plant")
  ) %>%
  transmute(
    Order,
    Plant,
    FG_Material        = Material_Number,
    FG_Description     = Material_Description,
    Delivered_qty,
    Component_Material,
    Quantity_withdrawn,
    Base_UoM,
    Vendor,
    料別       = if_else(Component_Material %in% products_set, "非原料", "原料"),
    需繼續展開 = 料別 == "非原料"
  )

# ------------------------------------------------------------------
# 5) 輸出 Excel
# ------------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "生產數量表"); writeData(wb, "生產數量表", order_output_all)
addWorksheet(wb, "耗用數量表"); writeData(wb, "耗用數量表", order_consumption)
addWorksheet(wb, "merge_data");  writeData(wb, "merge_data",  merged_data)

saveWorkbook(wb, OUT_MERGED_XLSX, overwrite = TRUE)
log_msg("✅ 已輸出：", OUT_MERGED_XLSX)
