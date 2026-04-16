# ===================================================================
# 檔案名稱：中間製品過濾.R
# 用途：從工單資料識別中間製品（非原料）vs 最終成品，
#        用 igraph 建立工單依存關係圖，並計算各工單的碳排彙總
# 依賴資料：order_output_all、order_consumption、merged_data
#           （須先執行 01.合併資料(生產&耗用).R）
# 輸出：intermediate（中間製品清單）、final_products（成品清單）、
#        CO2e_with_intermediate（含中間品碳排的工單彙總）
# 執行順序：第 1 步（在 01.合併資料(生產&耗用).R 之後）
# 備註：【片段腳本】CO2e_component 欄位需另外計算後才可執行後半段；
#        igraph 視覺化部分適合互動式探索，不建議放在自動化流程中
# ===================================================================

intermediate <- order_output_all %>%
  filter(Material_Number %in% order_consumption$Component_Material)

final_products <- order_output_all %>%
  filter(!Material_Number %in% order_consumption$Component_Material)

cat("非原料工單數：", nrow(intermediate), "\n")
cat("原料工單數：", nrow(final_products), "\n")

library(igraph)

relations <- order_consumption %>%
  inner_join(order_output_all, by = c("Component_Material" = "Material_Number")) %>%
  select(parent_order = Order.y, child_order = Order.x)

g <- graph_from_data_frame(relations)
plot(g, vertex.size = 6, vertex.label = NA)


# 先算每張工單的總碳排
CO2e_by_order <- merged_data %>%
  group_by(Order) %>%
  summarise(CO2e_self = sum(CO2e_component, na.rm = TRUE))

# 若半成品被上層使用，將其碳排加總給上層工單
CO2e_with_intermediate <- CO2e_by_order %>%
  left_join(relations, by = c("Order" = "child_order")) %>%
  group_by(parent_order) %>%
  summarise(CO2e_total = sum(CO2e_self, na.rm = TRUE))