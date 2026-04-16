# ===================================================================
# 05_workhour.R  —  Step 05：工時計算與分配
# 依賴：R/config.R、R/utils.R
#        nodes_view、edges、order_output_all（01_data_load.R）
#        PATH_WORKHOUR_DIR（AE-2024工時 XLSX）
# 輸出：target_vs_plant（記憶體）、OUT_WORKHOUR_XLSX
# ===================================================================

source("R/config.R")
source("R/utils.R")

library(dplyr)
library(readxl)
library(purrr)
library(openxlsx)

# ------------------------------------------------------------------
# 1) 讀取工時資料（合併資料夾內所有 2024*.XLSX）
# ------------------------------------------------------------------
output_files <- list.files(PATH_WORKHOUR_DIR, pattern = "2024.*\\.XLSX$",
                           full.names = TRUE, ignore.case = TRUE)
log_msg("找到工時檔案：", length(output_files), " 個")

workhour_raw_new <- output_files %>%
  map_dfr(~ read_excel(.x) %>% mutate(Source_file = basename(.x))) %>%
  rename(Plant = 1, Order = 2, Material_Number = 3, Material_Description = 4, Labor_hour = 6, Fac_Hour = 7)
log_msg("已整合工時資料，共 ", nrow(workhour_raw_new), " 筆資料")

# ------------------------------------------------------------------
# 2) 工時彙整（每張工單）
# ------------------------------------------------------------------
workhour <- workhour_raw_new %>%
  transmute(
    Plant           = Plant,
    Order           = `Order`,
    Material_Number = `Material_Number`,
    WorkHour_All    = Labor_hour + Fac_Hour
  )

workhour_cross_mon <- workhour %>%
  group_by(Plant, Order, Material_Number) %>%
  summarise(WorkHour_All = sum(WorkHour_All, na.rm = TRUE), .groups = "drop")

# ------------------------------------------------------------------
# 3) 工單 + 工時合併
# ------------------------------------------------------------------
order_output_all_wh <- order_output_all %>%
  left_join(workhour_cross_mon, by = c("Plant", "Order", "Material_Number")) %>%
  mutate(WorkHour_All = coalesce(WorkHour_All, 0))

# ------------------------------------------------------------------
# 4) 料號生產工時彙總
# ------------------------------------------------------------------
material_prod_hours <- order_output_all_wh %>%
  group_by(Plant, Material_Number) %>%
  summarise(
    Total_Produced_Qty  = sum(Delivered_qty,   na.rm = TRUE),
    Total_WorkHour_All  = sum(WorkHour_All,     na.rm = TRUE),
    .groups = "drop"
  )

# ------------------------------------------------------------------
# 5) 半成品耗用量
# ------------------------------------------------------------------
semi_materials <- nodes_view %>%
  filter(!(Child_Material %in% keep_materials), 料別 != "原料") %>%
  pull(Child_Material) %>%
  unique()

semi_total_consumed <- edges %>%
  filter(Component_Material %in% semi_materials) %>%
  group_by(Plant, Semi_Material = Component_Material) %>%
  summarise(Total_Consumed_Qty = sum(Quantity_withdrawn, na.rm = TRUE), .groups = "drop")

valid_roots <- nodes_view %>% distinct(Plant, Root_Material)

semi_to_root_qty <- nodes_view %>%
  filter(Child_Material %in% semi_materials) %>%
  semi_join(valid_roots, by = c("Plant", "Root_Material")) %>%
  group_by(Plant, Semi_Material = Child_Material, Root_Material) %>%
  summarise(Qty_Semi_used_in_Root = sum(Child_Root_Sum_Qty, na.rm = TRUE), .groups = "drop")

# ------------------------------------------------------------------
# 6) 半成品工時分配至根料號
# ------------------------------------------------------------------
semi_hours_by_root <- semi_to_root_qty %>%
  left_join(material_prod_hours, by = c("Plant", "Semi_Material" = "Material_Number")) %>%
  left_join(semi_total_consumed, by = c("Plant", "Semi_Material")) %>%
  mutate(
    Consumption_to_Production_Factor = if_else(Total_Produced_Qty > 0,
      pmin(1, Total_Consumed_Qty / Total_Produced_Qty), 0),
    Semi_WorkHr_Eligible = Total_WorkHour_All * Consumption_to_Production_Factor,
    WorkHour_S_to_Root   = if_else(Total_Consumed_Qty > 0,
      Semi_WorkHr_Eligible * Qty_Semi_used_in_Root / Total_Consumed_Qty, 0)
  )

# ------------------------------------------------------------------
# 7) 根料號直接工時
# ------------------------------------------------------------------
root_direct_hours <- material_prod_hours %>%
  inner_join(valid_roots, by = c("Plant", "Material_Number" = "Root_Material")) %>%
  transmute(Plant, Root_Material = Material_Number,
            Root_Direct_WorkHr = Total_WorkHour_All, Root_Total_Produced_Qty = Total_Produced_Qty)

semi_hours_per_root <- semi_hours_by_root %>%
  group_by(Plant, Root_Material) %>%
  summarise(Semi_WorkHr_to_Root = sum(WorkHour_S_to_Root, na.rm = TRUE), .groups = "drop")

# ------------------------------------------------------------------
# 8) 目標料號工時彙總
# ------------------------------------------------------------------
target_workhour_summary <- root_direct_hours %>%
  full_join(semi_hours_per_root, by = c("Plant", "Root_Material")) %>%
  mutate(
    Root_Direct_WorkHr    = coalesce(Root_Direct_WorkHr,   0),
    Semi_WorkHr_to_Root   = coalesce(Semi_WorkHr_to_Root,  0),
    Total_WorkHr_for_Root = Root_Direct_WorkHr + Semi_WorkHr_to_Root,
    WorkHr_per_unit_Root  = if_else(Root_Total_Produced_Qty > 0,
      Total_WorkHr_for_Root / Root_Total_Produced_Qty, NA_real_)
  )

plant_total_hours <- order_output_all_wh %>%
  group_by(Plant) %>%
  summarise(Plant_Total_WorkHr = sum(WorkHour_All, na.rm = TRUE), .groups = "drop")

target_vs_plant <- target_workhour_summary %>%
  group_by(Plant) %>%
  mutate(All_Target_WorkHr = sum(Total_WorkHr_for_Root, na.rm = TRUE)) %>%
  ungroup() %>%
  left_join(plant_total_hours, by = "Plant") %>%
  mutate(
    Share_of_Plant_WorkHr_for_this_Root   = Total_WorkHr_for_Root / Plant_Total_WorkHr,
    Share_of_Plant_WorkHr_for_all_Targets = All_Target_WorkHr    / Plant_Total_WorkHr
  )

# ------------------------------------------------------------------
# 輸出 Excel
# ------------------------------------------------------------------
openxlsx::write.xlsx(
  x = list(
    "SAP_ALL"                = workhour_raw_new,
    "workhour_cross_mon_sum" = workhour_cross_mon,
    "order_output_all_wh"    = order_output_all_wh,
    "target_vs_plant"        = target_vs_plant,
    "semi_hours_by_root"     = semi_hours_by_root
  ),
  file = OUT_WORKHOUR_XLSX, overwrite = TRUE
)
log_msg("已輸出：", OUT_WORKHOUR_XLSX)
