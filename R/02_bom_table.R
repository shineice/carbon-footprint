# =============================================================
# 檔案名稱：02_bom_table.R
# 用途    ：BOM 分析（半成品使用率、成品耗用比例；排除自我相依工單）
# 依賴    ：R/config.R（DB_PATH, DB_NODES_PATH, BASE_DIR, keep_materials, uom_map）
#           R/utils.R （norm_chr, safe_chr, as_num, log_msg）
#           前置資料：order_output_all, order_consumption
# 輸出    ：output/BOM_result_YYYYMMDD_HHMM.xlsx、SQLite DB_PATH
# =============================================================

source("R/config.R")
source("R/utils.R")

library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(openxlsx)
library(DBI)
library(RSQLite)

# =========================================================
# 0) 前置：集合與料別標記
# =========================================================
produced_set <- unique(order_output_all$Material_Number)      # 生產的料號
consumed_set <- unique(order_consumption$Component_Material)  # 耗用的料號

# 是否再被使用：生產的料號是否也有被耗用（=半成品）
order_output_all <- order_output_all %>%
  mutate(是否再被使用 = if_else(Material_Number %in% consumed_set, "是", "否"))

# 料別：耗用的料號是否也被生產（是→非原料=半成品；否→原料）
order_consumption <- order_consumption %>%
  mutate(料別 = if_else(Component_Material %in% produced_set, "非原料", "原料"))

# =========================
# 1) UoM 換算（來自 config.R 的 uom_map）
# =========================
default_uom_by_mat <- order_consumption %>%
  group_by(Component_Material) %>%
  summarize(default_uom = first(Base_UoM), .groups = "drop")

# =========================
# 2) 建 Edges（工單 → 工單）與自我相依分離
# =========================
edges_raw <- order_consumption %>%
  left_join(
    order_output_all %>%
      select(Order, Plant,
             Parent_Material     = Material_Number,
             Parent_Description  = Material_Description,
             Parent_Delivered_qty = Delivered_qty),
    by = c("Order", "Plant")
  ) %>%
  transmute(
    Plant, Order,
    Parent_Material, Parent_Description, Parent_Delivered_qty,
    Component_Material, Component_Description,
    Quantity_withdrawn, Base_UoM, Vendor,
    Component_Class = 料別
  )

# 排除整筆自己領自己的工單，而不是只刪除自己領自己的資料列
bad_orders_all <- edges_raw %>%
  filter(!is.na(Parent_Material), !is.na(Component_Material),
         Parent_Material == Component_Material) %>%
  distinct(Order, Plant) %>%
  mutate(reason = "Parent_Material == Component_Material in same Order")

# 主表：從此刻開始，「邊」資料以整筆排除後為準
edges_raw_clean <- edges_raw %>%
  anti_join(bad_orders_all, by = c("Order", "Plant"))

# 保留自我相依列表供稽核（用 clean 前的 raw 抓）
edges_self_ref <- edges_raw %>%
  filter(Parent_Material == Component_Material) %>%
  mutate(異常說明 = "同工單自我相依（整筆工單已排除）")

# 主表移除自耗列，但保留該料號在其他工單的關係
edges <- edges_raw_clean %>%
  anti_join(
    edges_raw_clean %>%
      filter(Parent_Material == Component_Material) %>%
      select(Order, Plant, Parent_Material, Component_Material),
    by = c("Order", "Plant", "Parent_Material", "Component_Material")
  )

# =========================
# 3) 單位標準化（數量換算 + 單位統一）
# =========================
edges_std <- edges %>%
  left_join(default_uom_by_mat, by = "Component_Material") %>%
  left_join(uom_map, by = c("Base_UoM" = "from_uom")) %>%
  mutate(
    factor       = coalesce(factor, 1),
    Quantity_std = Quantity_withdrawn * factor,
    UoM_std      = coalesce(to_uom, Base_UoM)
  ) %>%
  select(-factor)

# =========================
# 4) per-unit 平均（父→子）與父料總產量（排除自耗工單）
# =========================
order_output_all_clean <- order_output_all %>%
  anti_join(bad_orders_all, by = c("Order", "Plant"))

parent_totals <- order_output_all_clean %>%
  anti_join(
    edges_self_ref %>% select(Order, Plant, Parent_Material),
    by = c("Material_Number" = "Parent_Material", "Order", "Plant")
  ) %>%
  group_by(Plant, Material_Number) %>%
  summarize(
    Parent_qty_all  = sum(Delivered_qty, na.rm = TRUE),
    Parent_Desc_any = first(na.omit(Material_Description)),
    .groups = "drop"
  )

edges_per_unit <- edges_std %>%
  filter(!is.na(Parent_Material), !is.na(Component_Material)) %>%
  group_by(Plant, Parent_Material, Component_Material,
           Component_Description, UoM_std, Component_Class) %>%
  summarize(Child_qty_sum = sum(Quantity_std, na.rm = TRUE), .groups = "drop") %>%
  left_join(
    parent_totals %>%
      select(Plant, Material_Number, Parent_qty_all, Parent_Desc_any),
    by = c("Plant" = "Plant", "Parent_Material" = "Material_Number")
  ) %>%
  mutate(
    Parent_qty_sum     = Parent_qty_all,
    Parent_Description = coalesce(Parent_Desc_any, Parent_Material),
    Child_per_unit     = ifelse(Parent_qty_sum > 0,
                                Child_qty_sum / Parent_qty_sum,
                                NA_real_),
    Child_UoM          = UoM_std
  ) %>%
  select(Plant, Parent_Material, Parent_Description,
         Component_Material, Component_Description, Component_Class,
         Child_qty_sum, Parent_qty_sum, Child_per_unit, Child_UoM)

# =========================
# 5) 半成品集合與使用量
# =========================
semi_materials <- intersect(produced_set, consumed_set)

semi_out_total <- order_output_all_clean %>%
  anti_join(edges_self_ref %>% select(Order, Plant, Parent_Material),
            by = c("Material_Number" = "Parent_Material", "Order", "Plant")) %>%
  filter(Material_Number %in% semi_materials) %>%
  group_by(Plant, Material_Number) %>%
  summarise(
    總生產量   = sum(Delivered_qty, na.rm = TRUE),
    半成品名稱 = first(na.omit(Material_Description)),
    .groups    = "drop"
  ) %>%
  rename(半成品料號 = Material_Number)

semi_consumed_total <- edges_per_unit %>%
  group_by(Plant, Component_Material, Child_UoM) %>%
  summarise(耗用量 = sum(Child_qty_sum, na.rm = TRUE), .groups = "drop") %>%
  rename(半成品料號 = Component_Material, 半成品UoM = Child_UoM)

semi_usage_summary <- semi_out_total %>%
  left_join(semi_consumed_total, by = c("Plant", "半成品料號")) %>%
  mutate(
    半成品UoM = coalesce(半成品UoM, "PC"),
    耗用量    = coalesce(耗用量, 0),
    實際數量  = 總生產量 - 耗用量,
    庫存量    = if_else(實際數量 < 0, abs(實際數量), 0),
    盤查數量  = if_else(實際數量 < 0, 0, 實際數量),
    使用率    = ifelse(總生產量 > 0, 耗用量 / 總生產量, 1)
  )

semi_df_per_unit <- edges_per_unit %>%
  filter(Parent_Material %in% semi_materials) %>%
  transmute(
    Plant, Parent_Material, Parent_Description,
    Component_Material, Component_Description, Component_Class,
    Child_Parent_per_unit = Child_per_unit,
    Child_UoM, Child_qty_sum
  )

# =========================
# 6) BFS 展開（半成品）
# =========================
bfs_expand <- function(df_per_unit, roots, max_depth = 5,
                       should_descend = function(row) row$料別 == "非原料") {
  all_levels <- list()
  current <- roots
  for (d in 1:max_depth) {
    lvl <- current %>%
      left_join(df_per_unit, by = c("Plant" = "Plant", "Material" = "Parent_Material")) %>%
      mutate(
        Child                 = Component_Material,
        Child_Desc            = Component_Description,
        Child_Parent_per_unit = Child_Parent_per_unit,
        Child_Qty_per_unit    = Child_Parent_per_unit * Qty_per_unit
      ) %>%
      { df <- .
        if (!"Child_qty_sum"   %in% names(df)) df$Child_qty_sum   <- NA_real_
        if (!"Child_qty_sum.x" %in% names(df)) df$Child_qty_sum.x <- NA_real_
        if (!"Child_qty_sum.y" %in% names(df)) df$Child_qty_sum.y <- NA_real_
        df$`Child_Material總量` <- dplyr::coalesce(df$Child_qty_sum.y, df$Child_qty_sum.x, df$Child_qty_sum)
        dplyr::select(df, -tidyselect::matches("^Child_qty_sum(\\.x|\\.y)?$"))
      } %>%
      select(
        Plant, Root_Material, Root_Desc,
        Parent_Material = Material, Parent_Desc, Parent_UoM,
        Depth, Path,
        總生產量, 耗用量, 實際數量, 庫存量, 盤查數量, 使用率,
        Child_Material = Child, Child_Desc,
        Child_Parent_per_unit, Child_Qty_per_unit, Child_UoM,
        料別 = Component_Class, `Child_Material總量`
      ) %>%
      distinct()
    if (nrow(lvl) == 0) break
    lvl <- lvl %>%
      mutate(cycle_flag = if_else(
        !is.na(Child_Material) &
          str_detect(Path, paste0("(^|>)", stringr::fixed(Child_Material), "($|>)")),
        TRUE, FALSE)) %>%
      filter(is.na(Child_Material) | !cycle_flag)
    all_levels[[d]] <- lvl
    next_parent <- lvl %>%
      filter(!is.na(Child_Material), !is.na(Child_Qty_per_unit), Child_Qty_per_unit > 0) %>%
      rowwise() %>% filter(should_descend(cur_data())) %>% ungroup() %>%
      transmute(
        Plant, Root_Material, Root_Desc,
        Material    = Child_Material, Parent_Desc = Child_Desc,
        Parent_UoM  = Child_UoM, Depth = d,
        Path        = paste0(Path, ">", Child_Material),
        總生產量, 耗用量, 實際數量, 庫存量, 盤查數量, 使用率,
        `Child_Material總量`, Qty_per_unit = Child_Qty_per_unit
      ) %>%
      distinct()
    current <- next_parent
  }
  dplyr::bind_rows(all_levels)
}

semi_roots <- semi_usage_summary %>%
  filter(實際數量 > 0) %>%
  transmute(
    Plant, Root_Material = 半成品料號, Root_Desc = 半成品名稱,
    Material = 半成品料號, Parent_Desc = 半成品名稱, Parent_UoM = 半成品UoM,
    總生產量, 耗用量, 實際數量, 庫存量, 盤查數量, 使用率,
    `Child_Material總量` = NA_real_, Qty_per_unit = 1,
    Depth = 0L, Path = paste0(半成品料號)
  )

semi_tree <- bfs_expand(semi_df_per_unit, semi_roots, max_depth = 3,
                        should_descend = function(row) row$料別 == "非原料")

semi_unconsumed_expanded <- semi_tree %>%
  mutate(Child_Material應盤查量 = 盤查數量 * Child_Parent_per_unit) %>%
  select(Plant, Path, Parent_Material, Parent_Desc, Parent_UoM,
         總生產量, 耗用量, 殘餘 = 實際數量, 庫存量, 盤查數量, 使用率,
         Child_Material, Child_Desc, Child_Parent_per_unit, Child_UoM,
         `Child_Material總量`, 料別, Child_Material應盤查量)

# =========================
# 7) BFS 展開（以成品 root 為基準）
# =========================
is_leaf <- function(mat) !(mat %in% produced_set)

used_by_others <- edges %>% pull(Component_Material) %>% unique()

root_totals <- order_output_all_clean %>%
  anti_join(edges_self_ref %>% select(Order, Plant, Parent_Material),
            by = c("Material_Number" = "Parent_Material", "Order", "Plant")) %>%
  group_by(Plant, Material_Number) %>%
  summarize(Root_Delivered = sum(Delivered_qty, na.rm = TRUE), .groups = "drop")

roots <- order_output_all_clean %>%
  filter(!(Material_Number %in% used_by_others)) %>%
  distinct(Plant, Material_Number, Material_Description) %>%
  transmute(
    Plant, Root_Material = Material_Number, Root_Desc = Material_Description,
    Material = Material_Number, Parent_Desc = Material_Description,
    Qty_per_unit = 1, Depth = 0L, Path = paste0(Material_Number)
  )

expand_one_level_by_material <- function(df_per_unit, current_nodes) {
  current_nodes %>%
    left_join(df_per_unit, by = c("Plant" = "Plant", "Material" = "Parent_Material")) %>%
    mutate(
      Child              = Component_Material,
      Child_Desc         = Component_Description,
      Child_Qty_per_unit = Child_per_unit * Qty_per_unit
    ) %>%
    select(
      Plant, Root_Material, Root_Desc,
      Parent = Material, Parent_Desc, Qty_per_unit, Depth, Path,
      Child, Child_Desc, Child_Qty_per_unit, Child_UoM,
      原料耗用總量 = Child_qty_sum, 母料生產總量 = Parent_qty_sum,
      料別 = Component_Class
    ) %>%
    distinct()
}

all_levels <- list()
current <- roots
for (d in 1:5) {
  lvl <- expand_one_level_by_material(edges_per_unit, current)
  if (nrow(lvl) == 0) break
  lvl <- lvl %>%
    mutate(cycle_flag = if_else(
      !is.na(Child) & str_detect(Path, paste0("(^|>)", stringr::fixed(Child), "($|>)")),
      TRUE, FALSE)) %>%
    filter(is.na(Child) | !cycle_flag)
  all_levels[[d]] <- lvl
  next_parent <- lvl %>%
    filter(!is.na(Child)) %>%
    mutate(is_leaf_child = is_leaf(Child)) %>%
    filter(!is_leaf_child, !is.na(Child_Qty_per_unit), Child_Qty_per_unit > 0) %>%
    transmute(
      Plant, Root_Material, Root_Desc,
      Material = Child, Parent_Desc = Child_Desc,
      Qty_per_unit = Child_Qty_per_unit, Depth = d,
      Path = paste0(Path, ">", Child)
    ) %>%
    distinct()
  current <- next_parent
}
edges_expanded <- bind_rows(all_levels)

# =========================
# 8) nodes_view
# =========================
material_usage_in_root <- edges_expanded %>%
  filter(!is.na(Child)) %>%
  group_by(Root_Material, Child) %>%
  summarize(Material_in_root_qty_per_unit = sum(Child_Qty_per_unit, na.rm = TRUE), .groups = "drop")

parent_usage_in_root <- material_usage_in_root %>%
  rename(Parent = Child, Parent_in_root_qty_per_unit = Material_in_root_qty_per_unit)

child_usage_in_root <- material_usage_in_root %>%
  rename(Child_in_root_qty_per_unit = Material_in_root_qty_per_unit)

parent_prod_sum <- edges_per_unit %>%
  distinct(Parent_Material, Parent_qty_sum) %>%
  rename(`Parent_Material生產量` = Parent_qty_sum)

parent_child_cross <- edges_per_unit %>%
  transmute(
    Plant, Parent_Material,
    Child_Material        = Component_Material,
    Child_Material_Qty    = Child_qty_sum,
    Child_Parent_per_unit = Child_per_unit,
    Child_UoM,
    料別_cross            = Component_Class
  )

root_info <- root_totals %>%
  rename(Root_Material = Material_Number, `Root的生產總量` = Root_Delivered)

nodes_view <- edges_expanded %>%
  filter(!is.na(Child)) %>%
  left_join(root_info,            by = c("Plant", "Root_Material")) %>%
  left_join(parent_usage_in_root, by = c("Root_Material", "Parent")) %>%
  left_join(child_usage_in_root,  by = c("Root_Material", "Child")) %>%
  left_join(parent_prod_sum,      by = c("Parent" = "Parent_Material")) %>%
  left_join(parent_child_cross,
            by = c("Plant", "Parent" = "Parent_Material", "Child" = "Child_Material", "Child_UoM")) %>%
  mutate(
    Child_UoM_final = Child_UoM,
    料別 = coalesce(料別, 料別_cross),
    Parent_in_root_qty_per_unit = dplyr::if_else(
      is.na(Parent_in_root_qty_per_unit) & Parent == Root_Material,
      1, Parent_in_root_qty_per_unit)
  ) %>%
  mutate(
    Parent_in_root_abs = coalesce(Parent_in_root_qty_per_unit, 0) * coalesce(`Root的生產總量`, 0),
    Child_in_root_abs  = coalesce(Child_in_root_qty_per_unit, 0)  * coalesce(`Root的生產總量`, 0),
    Qty_per_unit_ratio = if_else(
      coalesce(Parent_in_root_qty_per_unit, 0) > 0,
      coalesce(Child_in_root_qty_per_unit, 0) / coalesce(Parent_in_root_qty_per_unit, 0),
      NA_real_)
  ) %>%
  transmute(
    Plant, Root_Material, Root_Desc, Depth, Path,
    Parent_Material = Parent, Parent_Desc, `Parent_Material生產量`,
    Child_Material = Child, Child_Desc,
    Child_UoM = Child_UoM_final, 料別, Child_Material_Qty,
    `Parent_Material總耗用量` = Parent_in_root_abs,
    Child_Parent_per_unit,
    Parent_in_root_qty_per_unit,
    `Child_Root_Qty_per_unit` = Parent_in_root_qty_per_unit * Child_Parent_per_unit,
    `Root的生產總量`,
    `Child_Root_Sum_Qty` = `Child_Root_Qty_per_unit` * `Root的生產總量`
  ) %>%
  arrange(Plant, Root_Material, Depth, Parent_Material, Child_Material)

# 只保留目標成品，且料別為原料
nodes_view_keep <- nodes_view %>%
  filter(Root_Material %in% keep_materials) %>%
  filter(料別 == "原料")

# =========================
# 9) 葉節點、循環疑慮
# =========================
leaves <- edges_expanded %>%
  mutate(is_leaf_child = if_else(!is.na(Child), !(Child %in% produced_set), FALSE)) %>%
  filter(is_leaf_child, !is.na(Child_Qty_per_unit)) %>%
  transmute(Plant, Root_Material, Root_Desc,
            Leaf_Material = Child, Leaf_Desc = Child_Desc,
            Qty_per_unit = Child_Qty_per_unit, UoM = Child_UoM) %>%
  group_by(Plant, Root_Material, Root_Desc, Leaf_Material, Leaf_Desc, UoM) %>%
  summarize(Qty_per_unit = sum(Qty_per_unit, na.rm = TRUE), .groups = "drop")

cycles_suspects <- bind_rows(all_levels) %>%
  filter(!is.na(Child)) %>%
  mutate(cycle_flag = str_detect(Path, paste0("(^|>)", stringr::fixed(Child), "($|>)"))) %>%
  filter(cycle_flag) %>%
  select(Plant, Path, Parent, Child) %>%
  distinct()

# =========================
# 10) 輸出 Excel + SQLite
# =========================
output_path <- file.path(BASE_DIR, "output",
                         paste0("BOM_result_", format(Sys.time(), "%Y%m%d_%H%M"), ".xlsx"))

openxlsx::write.xlsx(
  x = list(
    "BOM_nodes_view"      = nodes_view_keep,
    "BOM_edges_per_unit"  = edges_per_unit,
    "Self_ref_list"       = edges_self_ref,
    "Semi_usage_summary"  = semi_usage_summary,
    "Semi_unconsumed_exp" = semi_unconsumed_expanded,
    "Leaf_summary"        = leaves,
    "Cycle_suspects"      = cycles_suspects
  ),
  file      = output_path,
  overwrite = TRUE
)
log_msg("BOM Excel 已輸出：", output_path)

con <- DBI::dbConnect(RSQLite::SQLite(), DB_PATH)
DBI::dbWriteTable(con, "generate_consumption",     edges_raw,                overwrite = TRUE)
DBI::dbWriteTable(con, "semi_unconsumed_expanded",  semi_unconsumed_expanded, overwrite = TRUE)
DBI::dbWriteTable(con, "nodes_view",                nodes_view,               overwrite = TRUE)
DBI::dbWriteTable(con, "Order_Consumption",         edges_std,                overwrite = TRUE)
DBI::dbDisconnect(con)
log_msg("SQLite 已更新：", DB_PATH)
