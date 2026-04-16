# ===================================================================
# 檔案名稱：工時驗算2.R
# 用途：比對工時原始資料 vs 工單主表，找出未能配對的工時記錄；
#        並彙總目標成品料號的工時總量
# 依賴資料：order_output_all、workhour_raw、keep_materials
#           （workhour_raw 須先從 Excel 讀入）
# 輸出：workhour_unmatched、keep_material_workhour_raw（無輸出至檔案）
# 執行順序：可在 02.BOM_Table.R 之後單獨執行，作為稽核片段
# 備註：【片段腳本】非完整獨立腳本，用於工時資料的差異稽核
# ===================================================================

order_keys <- order_output_all %>%
  distinct(Plant, Order, Material_Number)

workhour_unmatched <- workhour_raw %>%
  anti_join(
    order_keys,
    by = c(
      "Plant" = "Plant",
      "Order Number" = "Order",
      "Material Number" = "Material_Number"
    )
  )

workhour_unmatched_keep <- workhour_unmatched %>%
  filter(`Material Number` %in% keep_materials)


keep_material_workhour_raw <- workhour_raw %>%
  filter(`Material Number` %in% keep_materials) %>%
  group_by(
    Plant,
    `Material Number`,
    `Material Description`
  ) %>%
  summarise(
    Total_WorkHour_All = sum(WorkHour_All, na.rm = TRUE),
    .groups = "drop"
  )