# ===================================================================
# 03b_weight_validation.R  —  Step 03b：淨重驗算（活動量計算）
# 依賴：R/config.R、R/utils.R
#        nodes_view（02_bom_table.R）、final_weight_df_out（03a_net_weight.R）
# 輸出：raw_stage_activity_df、missing_weight（記憶體）
# ===================================================================

source("R/config.R")
source("R/utils.R")

library(dplyr)

# ------------------------------------------------------------------
# 1) 建立原始活動底表（篩目標料號 & 原料）
# ------------------------------------------------------------------
run_id <- format(Sys.time(), "%Y%m%d_%H%M%S")

raw_stage_base <- nodes_view %>%
  filter(Root_Material %in% keep_materials) %>%
  filter(料別 == "原料") %>%
  transmute(
    Plant           = norm_chr(Plant),
    Root_Material   = norm_chr(Root_Material),
    Root_Desc       = norm_chr(Root_Desc),
    Prod_Qty_PC     = as_num(`Root的生產總量`),
    Declared_Uom    = "PC",
    Parent_Material = norm_chr(`Parent_Material`),
    Child_Material  = norm_chr(Child_Material),
    Child_Desc      = norm_chr(Child_Desc),
    Issue_Uom       = norm_chr(Child_UoM),
    Activity_Issue  = as_num(Child_Root_Sum_Qty)
  ) %>%
  filter(!is.na(Activity_Issue), Activity_Issue > 0) %>%
  distinct(Plant, Root_Material, Parent_Material, Child_Material, .keep_all = TRUE) %>%
  mutate(run_id = run_id)

# ------------------------------------------------------------------
# 2) 淨重維度表（來自 03a 產出）
# ------------------------------------------------------------------
weight_dim <- final_weight_df_out %>%
  transmute(
    Child_Material = norm_chr(Material),
    Unit_Weight_G  = as_num(net_weight_std),
    Weight_Uom     = "G",
    Weight_Note    = norm_chr(備註)
  ) %>%
  distinct(Child_Material, .keep_all = TRUE)

# ------------------------------------------------------------------
# 3) 計算運輸活動量（ton）
# ------------------------------------------------------------------
raw_stage_activity_df <- raw_stage_base %>%
  left_join(weight_dim, by = "Child_Material") %>%
  mutate(
    unit_conv_g_to_kg      = 1 / 1000,
    Activity_Transport_Ton = if_else(
      !is.na(Activity_Issue) & Activity_Issue > 0 & !is.na(Unit_Weight_G) & Unit_Weight_G > 0,
      Activity_Issue * Unit_Weight_G / 1e6,
      NA_real_
    ),
    Activity_Transport_Uom = "ton"
  ) %>%
  select(run_id, Plant, Root_Material, Root_Desc, Prod_Qty_PC, Declared_Uom,
         Child_Material, Child_Desc, Activity_Issue, Issue_Uom,
         Unit_Weight_G, Weight_Uom, unit_conv_g_to_kg,
         Activity_Transport_Ton, Activity_Transport_Uom, Weight_Note)

# ------------------------------------------------------------------
# 4) 缺重量報告
# ------------------------------------------------------------------
missing_weight <- raw_stage_activity_df %>%
  filter(is.na(Unit_Weight_G) | Unit_Weight_G <= 0)

log_msg("raw_stage_activity_df rows: ", nrow(raw_stage_activity_df))
log_msg("missing weight rows: ",        nrow(missing_weight))
