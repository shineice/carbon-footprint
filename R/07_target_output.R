# ===================================================================
# 07_target_output.R  —  Step 07：目標標的節點 & 工單輸出
# 依賴：R/config.R、R/utils.R
#        nodes_view、edges（02_bom_table.R）
#        result_with_apos（06_emission_factor.R）
# 輸出：OUT_TARGET_NODES_XLSX、OUT_TARGET_ORDER_XLSX
# ===================================================================

source("R/config.R")
source("R/utils.R")

library(dplyr)
library(openxlsx)

# ------------------------------------------------------------------
# 1) 從 nodes_view 篩目標料號的原料子節點
# ------------------------------------------------------------------
filtered_nodes <- nodes_view %>%
  filter(
    Root_Material %in% keep_materials,
    料別 == "原料"
  )

log_msg("filtered_nodes: ", nrow(filtered_nodes), " 列")

# 欄名容錯
if ("Child_material" %in% names(filtered_nodes) && !("Child_Material" %in% names(filtered_nodes))) {
  filtered_nodes <- filtered_nodes %>% rename(Child_Material = Child_material)
}

# ------------------------------------------------------------------
# 2) left_join 係數結果（result_with_apos）
# ------------------------------------------------------------------
child_keys <- filtered_nodes %>%
  distinct(Child_Material) %>%
  filter(!is.na(Child_Material), Child_Material != "") %>%
  pull(Child_Material)

result_filtered <- result_with_apos %>%
  filter(Material %in% child_keys)

joined_out <- filtered_nodes %>%
  left_join(result_filtered, by = c("Child_Material" = "Material"), suffix = c("", ".result"))

write.xlsx(joined_out, OUT_TARGET_NODES_XLSX, overwrite = TRUE)
log_msg(sprintf(
  "child_keys: %d 筆；result 篩後: %d 筆；輸出列數: %d 列；檔案：%s",
  length(child_keys), nrow(result_filtered), nrow(joined_out), OUT_TARGET_NODES_XLSX
))

# ------------------------------------------------------------------
# 3) 從 nodes_view 建 parent_root_map，找 target_parents，
#    從 edges semi_join → edges_raw_keep
# ------------------------------------------------------------------
parent_root_map <- nodes_view %>%
  distinct(Plant, Root_Material, Parent_Material)

target_parents <- parent_root_map %>%
  filter(Root_Material %in% keep_materials) %>%
  distinct(Plant, Parent_Material)

edges_raw_keep <- edges %>%
  semi_join(target_parents, by = c("Plant", "Parent_Material"))

wb <- createWorkbook()
addWorksheet(wb, "目標標的_工單")
writeData(wb, "目標標的_工單", edges_raw_keep)
saveWorkbook(wb, OUT_TARGET_ORDER_XLSX, overwrite = TRUE)
log_msg("已輸出工單：", OUT_TARGET_ORDER_XLSX)
