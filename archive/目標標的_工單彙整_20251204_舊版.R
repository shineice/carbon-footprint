# ===================================================================
# 檔案名稱：目標標的_工單彙整_20251204.R
# 用途：從 nodes_view 與 edges 找出目標成品相關的父料工單，
#        輸出目標標的_工單.xlsx（與 05.係數/目標標的.R 功能相似）
# 依賴資料：nodes_view、edges（須先執行 02.BOM_Table.R）
# 輸出：目標標的_工單.xlsx
# 執行順序：第 2 步（在 02.BOM_Table.R 之後，可替代 05.係數/目標標的.R）
# 備註：【舊版】與 05.係數/目標標的.R 功能重疊，建議統一使用其中一個
# ===================================================================

keep_materials <- c(
  "LTL.2300250Y",       "94601-052230A000-D",
  "94601-045450B000",        "LTL.180121A",
  "94601-050740B000",   "LTL.210252A",
  "94601-049330C000-D", "LTL.210080BY",
  "94601-044250D000-D", "LTL.170241CY",
  "94602-010640C000",   "LTL.190051B",
  "94401-001460L000",   "LTC.180015J"
)
# 2) 從 nodes_view 建立 Parent_Material → Root_Material 的對照表
#    （帶 Plant，避免不同廠混在一起）
parent_root_map <- nodes_view %>%
  distinct(
    Plant,
    Root_Material,
    Parent_Material
  )

# 3) 找出「最終 Root_Material 在 keep_materials 裡」的 Parent 列表
target_parents <- parent_root_map %>%
  filter(Root_Material %in% keep_materials) %>%
  distinct(Plant, Parent_Material)

# 4) 回到 edges_raw，只保留這些 Parent_Material 的資料列
edges_raw_keep <- edges %>%
  semi_join(target_parents, by = c("Plant", "Parent_Material"))

wb <- createWorkbook()
addWorksheet(wb, "目標標的_工單")
writeData(wb, "目標標的_工單", edges_raw_keep)

# 3) 檔名與儲存 ----------------------------------------------
out_path <- "C:/Users/Nana/Desktop/work/Plant30/目標標的_工單.xlsx"
saveWorkbook(wb, out_path, overwrite = TRUE)