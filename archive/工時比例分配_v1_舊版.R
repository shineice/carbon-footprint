# ===================================================================
# 檔案名稱：工時比例分配.R
# 用途：從工時 Excel 讀入資料，計算半成品→成品工時分攤，
#        產生各成品工時占全廠比例
# 依賴資料：order_output_all、nodes_view、edges、semi_materials
#           （須先執行 02.BOM_Table.R）
#           Plant-LA30-2024_workinghour.xlsx
# 輸出：target_vs_plant（工時比例）
# 執行順序：第 3 步（在 02.BOM_Table.R 之後）
# 備註：【舊版】已由 02.工單生產工時/工時計算比例_20260210.R 取代，
#        該版本支援多月份檔案合併並包含輸出，建議優先使用新版
# ===================================================================

library(dplyr)
library(readxl)

# =========================================================
# 1) 讀取工時資料
# =========================================================
path_workhour <- "C:/Users/Nana/Desktop/work/Plant30/06.能資源分配/02. 工單生產工時/Plant-LA30-2024_workinghour.xlsx"

workhour_raw <- read_excel(path_workhour)

workhour <- workhour_raw %>%
  transmute(
    Plant           = Plant,
    Order           = `Order Number`,
    Material_Number = `Material Number`,
    WorkHour_All    = WorkHour_All
  )

# =========================================================
# 2) 掛回工單主表
# =========================================================
order_output_all_wh <- order_output_all %>%
  left_join(
    workhour,
    by = c("Plant", "Order", "Material_Number")
  ) %>%
  mutate(
    WorkHour_All = coalesce(WorkHour_All, 0)
  )

# =========================================================
# 3) 各料號「生產量 × 生產工時」
# =========================================================
material_prod_hours <- order_output_all_wh %>%
  group_by(Plant, Material_Number) %>%
  summarise(
    Total_Produced_Qty = sum(Delivered_qty, na.rm = TRUE),
    Total_WorkHour_All = sum(WorkHour_All, na.rm = TRUE),
    .groups = "drop"
  )

# =========================================================
# 4) 半成品「全廠實際耗用量」（來自領料表 edges）
# =========================================================
semi_total_consumed <- edges %>%
  filter(
    Component_Material %in% semi_materials
  ) %>%
  group_by(
    Plant,
    Semi_Material = Component_Material
  ) %>%
  summarise(
    Total_Consumed_Qty = sum(Quantity_withdrawn, na.rm = TRUE),
    .groups = "drop"
  )

# =========================================================
# 5) 定義「有效 Root（成品）」範圍（鎖邊界）
# =========================================================
valid_roots <- nodes_view %>%
  distinct(
    Plant,
    Root_Material
  )

# =========================================================
# 6) 半成品 → 成品 的耗用量（BOM 展開）
# =========================================================
semi_to_root_qty <- nodes_view %>%
  filter(
    Child_Material %in% semi_materials
  ) %>%
  semi_join(
    valid_roots,
    by = c("Plant", "Root_Material")
  ) %>%
  group_by(
    Plant,
    Semi_Material = Child_Material,
    Root_Material
  ) %>%
  summarise(
    Qty_Semi_used_in_Root = sum(Child_Root_Sum_Qty, na.rm = TRUE),
    .groups = "drop"
  )

# =========================================================
# 7) 半成品工時分攤（B 方案）
# =========================================================
semi_hours_by_root <- semi_to_root_qty %>%
  left_join(
    material_prod_hours,
    by = c("Plant", "Semi_Material" = "Material_Number")
  ) %>%
  left_join(
    semi_total_consumed,
    by = c("Plant", "Semi_Material")
  ) %>%
  mutate(
    # 生產 vs 耗用安全閥
    Consumption_to_Production_Factor = if_else(
      Total_Produced_Qty > 0,
      pmin(1, Total_Consumed_Qty / Total_Produced_Qty),
      0
    ),
    # 當期可進成品的半成品工時
    Semi_WorkHr_Eligible = Total_WorkHour_All * Consumption_to_Production_Factor,
    # 分攤至各成品
    WorkHour_S_to_Root = if_else(
      Total_Consumed_Qty > 0,
      Semi_WorkHr_Eligible * Qty_Semi_used_in_Root / Total_Consumed_Qty,
      0
    )
  )

# =========================================================
# 8) 成品「自身直接工時」（只限有效 Root）
# =========================================================
root_direct_hours <- material_prod_hours %>%
  inner_join(
    valid_roots,
    by = c("Plant", "Material_Number" = "Root_Material")
  ) %>%
  transmute(
    Plant,
    Root_Material = Material_Number,
    Root_Direct_WorkHr = Total_WorkHour_All,
    Root_Total_Produced_Qty = Total_Produced_Qty
  )

# =========================================================
# 9) 彙總「半成品 → 成品」工時
# =========================================================
semi_hours_per_root <- semi_hours_by_root %>%
  group_by(
    Plant,
    Root_Material
  ) %>%
  summarise(
    Semi_WorkHr_to_Root = sum(WorkHour_S_to_Root, na.rm = TRUE),
    .groups = "drop"
  )

# =========================================================
# 10) 成品總工時
# =========================================================
target_workhour_summary <- root_direct_hours %>%
  full_join(
    semi_hours_per_root,
    by = c("Plant", "Root_Material")
  ) %>%
  mutate(
    Root_Direct_WorkHr  = coalesce(Root_Direct_WorkHr, 0),
    Semi_WorkHr_to_Root = coalesce(Semi_WorkHr_to_Root, 0),
    Total_WorkHr_for_Root = Root_Direct_WorkHr + Semi_WorkHr_to_Root
  ) %>%
  mutate(
    WorkHr_per_unit_Root = if_else(
      Root_Total_Produced_Qty > 0,
      Total_WorkHr_for_Root / Root_Total_Produced_Qty,
      NA_real_
    )
  )

# =========================================================
# 11) 全廠工時
# =========================================================
plant_total_hours <- order_output_all_wh %>%
  group_by(Plant) %>%
  summarise(
    Plant_Total_WorkHr = sum(WorkHour_All, na.rm = TRUE),
    .groups = "drop"
  )

# =========================================================
# 12) 成品工時占全廠比例
# =========================================================
target_vs_plant <- target_workhour_summary %>%
  group_by(Plant) %>%
  mutate(
    All_Target_WorkHr = sum(Total_WorkHr_for_Root, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  left_join(
    plant_total_hours,
    by = "Plant"
  ) %>%
  mutate(
    Share_of_Plant_WorkHr_for_this_Root =
      Total_WorkHr_for_Root / Plant_Total_WorkHr,
    Share_of_Plant_WorkHr_for_all_Targets =
      All_Target_WorkHr / Plant_Total_WorkHr
  )
