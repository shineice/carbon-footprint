# ===================================================================
# 檔案名稱：工時比例分配_20260102.R
# 用途：工時分攤計算（簡易版）—— 讀取單一工時 Excel，計算半成品→
#        成品分攤及各成品工時占全廠比例
# 依賴資料：order_output_all、nodes_view、keep_materials、semi_materials
#           （須先執行 02.BOM_Table.R）
#           Plant-LA30-2024.xlsx
# 輸出：target_vs_plant（工時比例，無輸出至檔案）
# 執行順序：第 3 步（在 02.BOM_Table.R 之後）
# 備註：【中間版】已由 工時計算比例_20260210.R 取代，
#        該版本支援多月份檔案合併並包含輸出，建議優先使用新版
# ===================================================================

library(dplyr)
library(readxl)

# 1) 讀取工時資料
path_workhour <- "C:/Users/Nana/Desktop/work/Plant30/06.能資源分配/02. 工單生產工時/Plant-LA30-2024.xlsx"

workhour_raw <- read_excel(path_workhour)

workhour <- workhour_raw %>%
  transmute(
    Plant         = Plant,
    Order         = `Order Number`,
    Material_Number = `Material Number`,
    WorkHour_All  = WorkHour_All
  )

# 2) 掛回 order_output_all
order_output_all_wh <- order_output_all %>%
  left_join(workhour, by = c("Plant", "Order", "Material_Number")) %>%
  mutate(
    WorkHour_All = coalesce(WorkHour_All, 0)
  )

##未減特殊工單
material_prod_hours <- order_output_all_wh %>%
  group_by(Plant, Material_Number) %>%
  summarise(
    Total_Produced_Qty = sum(Delivered_qty, na.rm = TRUE),
    Total_WorkHour_All = sum(WorkHour_All, na.rm = TRUE),
    .groups = "drop"
  )

semi_to_root_qty <- nodes_view %>%
  filter(
    Root_Material %in% keep_materials,
    Child_Material %in% semi_materials
  ) %>%
  group_by(Plant, Semi_Material = Child_Material, Root_Material) %>%
  summarise(
    Qty_Semi_used_in_Root = sum(`Child_Root_Sum_Qty`, na.rm = TRUE),
    .groups = "drop"
  )


semi_hours_by_root <- semi_to_root_qty %>%
  left_join(
    material_prod_hours,
    by = c("Plant", "Semi_Material" = "Material_Number")
  ) %>%
  mutate(
    WorkHour_S_to_Root = if_else(
      Total_Produced_Qty > 0,
      Total_WorkHour_All * Qty_Semi_used_in_Root / Total_Produced_Qty,
      0
    )
  )

root_direct_hours <- material_prod_hours %>%
  filter(Material_Number %in% keep_materials) %>%
  transmute(
    Plant,
    Root_Material = Material_Number,
    Root_Direct_WorkHr = Total_WorkHour_All,
    Root_Total_Produced_Qty = Total_Produced_Qty
  )

semi_hours_per_root <- semi_hours_by_root %>%
  group_by(Plant, Root_Material) %>%
  summarise(
    Semi_WorkHr_to_Root = sum(WorkHour_S_to_Root, na.rm = TRUE),
    .groups = "drop"
  )

target_workhour_summary <- root_direct_hours %>%
  full_join(semi_hours_per_root, by = c("Plant", "Root_Material")) %>%
  mutate(
    Root_Direct_WorkHr   = coalesce(Root_Direct_WorkHr, 0),
    Semi_WorkHr_to_Root  = coalesce(Semi_WorkHr_to_Root, 0),
    Total_WorkHr_for_Root = Root_Direct_WorkHr + Semi_WorkHr_to_Root
  )

target_workhour_summary <- target_workhour_summary %>%
  mutate(
    WorkHr_per_unit_Root = if_else(
      Root_Total_Produced_Qty > 0,
      Total_WorkHr_for_Root / Root_Total_Produced_Qty,
      NA_real_
    )
  )

plant_total_hours <- order_output_all_wh %>%
  group_by(Plant) %>%
  summarise(
    Plant_Total_WorkHr = sum(WorkHour_All, na.rm = TRUE),
    .groups = "drop"
  )

target_vs_plant <- target_workhour_summary %>%
  group_by(Plant) %>%
  mutate(
    All_Target_WorkHr = sum(Total_WorkHr_for_Root, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  left_join(plant_total_hours, by = "Plant") %>%
  mutate(
    Share_of_Plant_WorkHr_for_this_Root =
      Total_WorkHr_for_Root / Plant_Total_WorkHr,
    Share_of_Plant_WorkHr_for_all_Targets =
      All_Target_WorkHr / Plant_Total_WorkHr
  )

