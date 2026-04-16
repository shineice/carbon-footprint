# ===================================================================
# 檔案名稱：工時驗算.R
# 用途：識別並標記自我相依工單（Parent_Material == Component_Material），
#        供稽核使用
# 依賴資料：edges_raw（須先執行 02.BOM_Table.R）、keep_materials
# 輸出：bad_orders_all、edges_raw_clean、edges_self_ref_Keep（無輸出至檔案）
# 執行順序：可在 02.BOM_Table.R 之後單獨執行，作為稽核片段
# 備註：【片段腳本】非完整獨立腳本，部分邏輯已整合至 02.BOM_Table.R
# ===================================================================

#排除整筆自己領自己的工單，而不是只有刪除自己領自己的資料列
bad_orders_all <- edges_raw %>%
  filter(!is.na(Parent_Material), !is.na(Component_Material),
         Parent_Material == Component_Material) %>%
  distinct(Order, Plant) %>%
  mutate(reason = "Parent_Material == Component_Material in same Order")

# 主表：從此刻開始，「邊」資料以整筆排除後為準
edges_raw_clean <- edges_raw %>%
  anti_join(bad_orders_all, by = c("Order","Plant"))

# 1️⃣ 找出「有發生自我相依」的工單（只判斷，不做刪除）
self_ref_orders <- edges_raw %>%
  filter(
    !is.na(Parent_Material),
    !is.na(Component_Material),
    Parent_Material == Component_Material
  ) %>%
  distinct(Order, Plant) %>%
  mutate(reason = "Parent_Material == Component_Material")

# 2️⃣ 該自我相依工單的「所有領用料」（完整工單）
edges_self_ref_Keep <- edges_raw %>%
  filter(Parent_Material%in%keep_materials)%>%
  semi_join(self_ref_orders, by = c("Order", "Plant")) %>%
  mutate(異常說明 = "此工單曾發生自我相依（整筆標示）")

edges_self_ref_Keepo <- edges_self_ref %>%
filter(Parent_Material%in%keep_materials)
