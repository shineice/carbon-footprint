# ===================================================================
# 03a_net_weight.R  —  Step 03a：淨重 & 毛重整併
# 依賴：R/config.R、R/utils.R、nodes_view（02_bom_table.R 產出）
# 輸出：final_weight_df_out（記憶體）、OUT_WEIGHT_XLSX、DB_PATH weight 表
# ===================================================================

source("R/config.R")
source("R/utils.R")

library(readxl)
library(dplyr)
library(stringr)
library(openxlsx)
library(fuzzyjoin)

# ------------------------------------------------------------------
# 2) Base：從 nodes_view 取工單領用料號（Child_Material）
# ------------------------------------------------------------------
base_df <- nodes_view %>%
  transmute(
    Plant         = norm_chr(Plant),
    Material      = norm_chr(Child_Material),
    Material_Desc = norm_chr(Child_Desc)
  ) %>%
  distinct(Material, .keep_all = TRUE)

# ------------------------------------------------------------------
# 3) 新舊料號對照（Old -> New）
# ------------------------------------------------------------------
map_raw <- read_excel(PATH_MAP_NEW_OLD)
col_old <- names(map_raw)[str_detect(names(map_raw), regex("Old\\s*part\\s*number|BU\\s*Part\\s*Number", ignore_case = TRUE))][1]
col_new <- names(map_raw)[str_detect(names(map_raw), regex("New\\s*part\\s*number|Material\\s*Number", ignore_case = TRUE))][1]

map_new_old <- map_raw %>%
  transmute(Old_Material = norm_chr(.data[[col_old]]), New_Material = norm_chr(.data[[col_new]])) %>%
  filter(Old_Material != "", New_Material != "") %>%
  distinct()

# ------------------------------------------------------------------
# 4) ae11
# ------------------------------------------------------------------
ae11_df <- read_excel(PATH_AE11, sheet = "淨重") %>%
  transmute(
    Material         = norm_chr(`Material`),
    ae11_net_weight  = as_num(`Net Weight`),
    ae11_uom         = norm_chr(`Base Unit of Measure`),
    ae11_default_uom = norm_chr(`預設單位`),
    ae11_source_file = basename(PATH_AE11)
  ) %>%
  filter(Material != "") %>%
  distinct(Material, .keep_all = TRUE)

# ------------------------------------------------------------------
# 5) ae12
# ------------------------------------------------------------------
ae12_df <- read_excel(PATH_AE12, sheet = "工作表2") %>%
  transmute(
    Material          = norm_chr(`Material`),
    ae12_desc         = norm_chr(`Material_Desc`),
    ae12_v18pn        = norm_chr(`V18 PN`),
    ae12_net_weight   = as_num(`04-01.Net weight`),
    ae12_uom          = norm_chr(`04-03.UOM(淨重單位)`),
    ae12_gross_weight = as_num(`04-02.GrossWeight`),
    ae12_source_file  = basename(PATH_AE12)
  ) %>%
  filter(Material != "") %>%
  distinct(Material, .keep_all = TRUE)

# ------------------------------------------------------------------
# 6) PLM
# ------------------------------------------------------------------
plm_df <- read_excel(PATH_PLM, sheet = "工作表1") %>%
  transmute(
    Material          = norm_chr(`01-01.料號`),
    plm_material_ccl  = norm_chr(`01-02.料號-CCL`),
    plm_default_uom   = norm_chr(`01-03.預設單位`),
    plm_net_weight    = as_num(`02-01.Net Weight(PLM)`),
    plm_uom           = norm_chr(`02-02.Weight Unit(PLM)`),
    plm_carbon_factor = as_num(`03-01.Carbon Factor(PLM)`),
    plm_cf_uom        = norm_chr(`03-02.Carbon Factor Unit(PLM)`),
    plm_source_file   = basename(PATH_PLM)
  ) %>%
  filter(Material != "") %>%
  distinct(Material, .keep_all = TRUE)

# ------------------------------------------------------------------
# 7) 2025M08-10
# ------------------------------------------------------------------
m0810_df <- read_excel(PATH_M0810, sheet = "Sheet1") %>%
  transmute(
    Material           = norm_chr(`Material`),
    m0810_desc         = norm_chr(`Description`),
    m0810_net_weight   = as_num(`Net weight`),
    m0810_uom          = norm_chr(`UOM...5`),
    m0810_gross_weight = as_num(`GrossWeight`),
    m0810_gross_uom    = norm_chr(`UOM...8`),
    m0810_basic_desc   = norm_chr(`Basic Material`),
    m0810_source_file  = basename(PATH_M0810)
  ) %>%
  filter(Material != "") %>%
  distinct(Material, .keep_all = TRUE)

# ------------------------------------------------------------------
# 8) ZCI05
# ------------------------------------------------------------------
zci05_df <- read_excel(PATH_ZCI05, sheet = "工作表1") %>%
  transmute(
    Material           = norm_chr(`02.Material`),
    zci05_net_weight   = as_num(`04-01.Net weight`),
    zci05_net_uom      = norm_chr(`04-03.UOM`),
    zci05_gross_weight = as_num(`04-02.GrossWeight`),
    zci05_gross_uom    = norm_chr(`04-03.UOM`),
    zci05_basic_desc   = norm_chr(`05.Basic Material`),
    zci05_source_file  = basename(PATH_ZCI05)
  ) %>%
  filter(Material != "") %>%
  distinct(Material, .keep_all = TRUE)

# ------------------------------------------------------------------
# 9) 依來源優先序整併
# ------------------------------------------------------------------
joined <- base_df %>%
  left_join(ae12_df,  by = "Material") %>%
  left_join(ae11_df,  by = "Material") %>%
  left_join(plm_df,   by = "Material") %>%
  left_join(m0810_df, by = "Material") %>%
  left_join(zci05_df, by = "Material") %>%
  mutate(main_desc = Material_Desc)

stage1 <- joined %>%
  mutate(
    net_weight = coalesce(ae12_net_weight, ae11_net_weight, plm_net_weight, m0810_net_weight, zci05_net_weight),
    net_weight_uom = case_when(
      !is.na(ae12_net_weight)  ~ ae12_uom,
      !is.na(ae11_net_weight)  ~ ae11_uom,
      !is.na(plm_net_weight)   ~ plm_uom,
      !is.na(m0810_net_weight) ~ m0810_uom,
      !is.na(zci05_net_weight) ~ zci05_net_uom,
      TRUE ~ NA_character_
    ),
    gross_weight = coalesce(ae12_gross_weight, m0810_gross_weight, zci05_gross_weight),
    gross_weight_uom = case_when(
      !is.na(ae12_gross_weight)  ~ ae12_uom,
      !is.na(m0810_gross_weight) ~ m0810_gross_uom,
      !is.na(zci05_gross_weight) ~ zci05_gross_uom,
      TRUE ~ NA_character_
    ),
    備註 = case_when(
      !is.na(ae12_net_weight)  ~ "ae12更新",
      !is.na(ae11_net_weight)  ~ "ae11",
      !is.na(plm_net_weight)   ~ "PLM",
      !is.na(m0810_net_weight) ~ "2025M08-10",
      !is.na(zci05_net_weight) ~ "ZCI05",
      TRUE ~ "無淨重資料"
    )
  ) %>%
  mutate(net_weight = if_else(!is.na(net_weight) & net_weight == 0, NA_real_, net_weight))

# ------------------------------------------------------------------
# 10) 系列平均估值
# ------------------------------------------------------------------
stage2 <- stage1 %>%
  mutate(
    series = str_extract(Material, "^[^\\.-]+"),
    net_weight_valid = ifelse(is.na(net_weight) | net_weight <= 0, NA_real_, net_weight)
  )

series_best <- stage2 %>%
  group_by(series, net_weight_uom) %>%
  summarise(avg_weight = mean(net_weight_valid, na.rm = TRUE), n = sum(!is.na(net_weight_valid)), .groups = "drop") %>%
  filter(n > 0, is.finite(avg_weight)) %>%
  group_by(series) %>%
  arrange(desc(n), desc(avg_weight)) %>%
  slice(1) %>%
  ungroup() %>%
  rename(series_avg = avg_weight, series_uom = net_weight_uom, series_n = n)

stage2 <- stage2 %>%
  left_join(series_best, by = "series") %>%
  mutate(
    need_fill_series = is.na(net_weight) | net_weight <= 0,
    net_weight     = ifelse(need_fill_series & !is.na(series_avg), series_avg, net_weight),
    net_weight_uom = ifelse(need_fill_series & !is.na(series_avg), series_uom, net_weight_uom),
    備註 = case_when(
      need_fill_series & !is.na(series_avg) ~ paste0(備註, "；系列平均估算"),
      TRUE ~ 備註
    )
  )

# ------------------------------------------------------------------
# 11) 描述近似補值
# ------------------------------------------------------------------
ref_pool <- zci05_df %>%
  filter(!is.na(zci05_basic_desc), zci05_basic_desc != "", !is.na(zci05_net_weight), zci05_net_weight > 0) %>%
  transmute(
    ref_desc  = normalize_desc(zci05_basic_desc),
    ref_uom   = norm_chr(zci05_net_uom),
    ref_wt_g  = uom_to_g(zci05_net_weight, zci05_net_uom)
  ) %>%
  filter(!is.na(ref_wt_g), ref_wt_g > 0) %>%
  mutate(first_token = word(ref_desc, 1)) %>%
  group_by(ref_desc, ref_uom, first_token) %>%
  summarise(ref_avg_g = mean(ref_wt_g, na.rm = TRUE), ref_n = n(), .groups = "drop")

need_tbl <- stage2 %>%
  filter((is.na(net_weight) | net_weight <= 0) & !is.na(main_desc) & main_desc != "") %>%
  transmute(Material, main_desc_norm = normalize_desc(main_desc),
            first_token = word(normalize_desc(main_desc), 1), series, series_uom)

cand <- fuzzyjoin::stringdist_left_join(
  need_tbl,
  ref_pool %>% semi_join(need_tbl %>% distinct(first_token), by = "first_token"),
  by = c("main_desc_norm" = "ref_desc"), method = "jw",
  max_dist = 1 - 0.88, distance_col = "dist"
) %>%
  filter(!is.na(ref_avg_g)) %>%
  mutate(score = (1 - dist) * 0.8 + log1p(ref_n) * 0.2) %>%
  group_by(Material) %>%
  slice_max(score, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(Material, ref_avg_g, ref_uom, ref_n, dist)

stage3 <- stage2 %>%
  left_join(cand, by = "Material") %>%
  mutate(
    need_fill_desc  = (is.na(net_weight) | net_weight <= 0) & !is.na(ref_avg_g),
    fill_uom_choice = case_when(
      need_fill_desc & !is.na(series_uom) ~ series_uom,
      need_fill_desc ~ "G",
      TRUE ~ net_weight_uom
    ),
    fill_value     = if_else(need_fill_desc, from_g(ref_avg_g, fill_uom_choice), NA_real_),
    net_weight     = if_else(need_fill_desc, fill_value, net_weight),
    net_weight_uom = if_else(need_fill_desc, fill_uom_choice, net_weight_uom),
    備註 = case_when(
      need_fill_desc ~ paste0(備註, "；描述近似估填(ZCI05)"),
      TRUE ~ 備註
    )
  )

# ------------------------------------------------------------------
# 12) 新舊料號覆蓋
# ------------------------------------------------------------------
new_lookup <- stage3 %>%
  transmute(New_Material = Material, new_net_weight = net_weight, new_net_uom = net_weight_uom) %>%
  filter(New_Material != "", !is.na(new_net_weight), new_net_weight > 0,
         !is.na(new_net_uom), new_net_uom != "") %>%
  distinct(New_Material, .keep_all = TRUE)

stage4 <- stage3 %>%
  left_join(map_new_old, by = c("Material" = "Old_Material")) %>%
  left_join(new_lookup, by = "New_Material") %>%
  mutate(
    need_override_by_new = !is.na(New_Material) & !is.na(new_net_weight) & new_net_weight > 0,
    net_weight     = if_else(need_override_by_new, new_net_weight, net_weight),
    net_weight_uom = if_else(need_override_by_new, new_net_uom, net_weight_uom),
    備註 = case_when(
      need_override_by_new ~ paste0(備註, "；舊料號以新版淨重覆蓋(", New_Material, ")"),
      TRUE ~ 備註
    )
  )

# ------------------------------------------------------------------
# 13) 手動回填
# ------------------------------------------------------------------
manual_fill <- read_excel(PATH_MANUAL_WEIGHT, sheet = "最終結果") %>%
  transmute(
    Material       = str_trim(as.character(Material)), series = as.character(series),
    net_weight_m   = as.numeric(net_weight), net_uom_m = str_trim(as.character(net_weight_uom)),
    gross_weight_m = as.numeric(gross_weight), gross_uom_m = str_trim(as.character(gross_weight_uom)),
    manual_note_m  = as.character(備註)
  ) %>%
  filter(Material != "") %>%
  distinct(Material, series, .keep_all = TRUE)

final_weight_df <- stage4 %>%
  mutate(Material = str_trim(as.character(Material)), series = as.character(series),
         net_weight_before_manual = net_weight, net_weight_uom_before_manual = net_weight_uom) %>%
  left_join(manual_fill, by = c("Material", "series")) %>%
  mutate(
    need_manual_net = is.na(net_weight) | net_weight == 0,
    net_weight = if_else(need_manual_net & !is.na(net_weight_m) & net_weight_m > 0, net_weight_m, net_weight),
    net_weight_uom = if_else(need_manual_net & !is.na(net_weight_m) & net_weight_m > 0 &
                               (is.na(net_weight_uom) | net_weight_uom == ""), net_uom_m, net_weight_uom),
    need_manual_gross = is.na(gross_weight) | gross_weight == 0,
    gross_weight = if_else(need_manual_gross & !is.na(gross_weight_m) & gross_weight_m > 0,
                           gross_weight_m, gross_weight),
    gross_weight_uom = if_else(need_manual_gross & !is.na(gross_weight_m) & gross_weight_m > 0 &
                                 (is.na(gross_weight_uom) | gross_weight_uom == ""), gross_uom_m, gross_weight_uom),
    備註 = case_when(
      need_manual_net & !is.na(net_weight_m) & net_weight_m > 0 ~ paste0(備註, "；淨重以手動表補值"),
      TRUE ~ 備註
    )
  ) %>%
  select(-net_weight_m, -net_uom_m, -gross_weight_m, -gross_uom_m, -need_manual_net, -need_manual_gross)

# ------------------------------------------------------------------
# 14) 毛重補值 & 修正
# ------------------------------------------------------------------
final_weight_df <- final_weight_df %>%
  mutate(
    need_fill_gw = is.na(gross_weight) | gross_weight <= 0,
    gross_weight = if_else(need_fill_gw & !is.na(net_weight) & net_weight > 0, net_weight, gross_weight),
    gross_weight_uom = if_else(need_fill_gw & !is.na(net_weight_uom) & net_weight_uom != "", net_weight_uom, gross_weight_uom),
    備註 = case_when(need_fill_gw & !is.na(net_weight) ~ paste0(備註, "；毛重以淨重估填"), TRUE ~ 備註)
  ) %>%
  mutate(
    need_fix = !is.na(gross_weight) & !is.na(net_weight) & gross_weight < net_weight,
    gross_weight = if_else(need_fix, net_weight, gross_weight),
    gross_weight_uom = if_else(need_fix, net_weight_uom, gross_weight_uom),
    備註 = case_when(need_fix ~ paste0(備註, "；毛重小於淨重，已修正"), TRUE ~ 備註)
  ) %>%
  select(-need_fix)

# ------------------------------------------------------------------
# 15) 標準化單位
# ------------------------------------------------------------------
final_weight_df_std <- final_weight_df %>%
  left_join(uom_map %>% rename(net_from_uom = from_uom, net_to_uom = to_uom, net_factor = factor, net_default_uom = default_uom),
            by = c("net_weight_uom" = "net_from_uom")) %>%
  mutate(
    net_factor         = coalesce(net_factor, 1),
    net_weight_std     = if_else(!is.na(net_weight) & net_weight > 0, net_weight * net_factor, NA_real_),
    net_weight_uom_std = coalesce(net_to_uom, net_weight_uom)
  ) %>%
  select(-net_to_uom) %>%
  left_join(uom_map %>% rename(gross_from_uom = from_uom, gross_to_uom = to_uom, gross_factor = factor, gross_default_uom = default_uom),
            by = c("gross_weight_uom" = "gross_from_uom")) %>%
  mutate(
    gross_factor         = coalesce(gross_factor, 1),
    gross_weight_std     = if_else(!is.na(gross_weight) & gross_weight > 0, gross_weight * gross_factor, NA_real_),
    gross_weight_uom_std = coalesce(gross_to_uom, gross_weight_uom)
  )

final_weight_df_out <- final_weight_df_std %>%
  select(Plant, Material, Material_Desc,
         net_weight, net_weight_uom, gross_weight, gross_weight_uom,
         net_weight_std, net_weight_uom_std, gross_weight_std, gross_weight_uom_std, 備註)

# ------------------------------------------------------------------
# 輸出 Excel
# ------------------------------------------------------------------
wb <- createWorkbook()
for (sheet_name in c("Base_from_nodes_view", "Map_OldNew", "ae11", "ae12_update", "PLM",
                     "2025M08-10", "ZCI05", "Stage1_priority", "Stage2_series",
                     "Stage3_desc", "Stage4_oldnew", "Final")) {
  addWorksheet(wb, sheet_name)
}
writeData(wb, "Base_from_nodes_view", base_df)
writeData(wb, "Map_OldNew",           map_new_old)
writeData(wb, "ae11",                 ae11_df)
writeData(wb, "ae12_update",          ae12_df)
writeData(wb, "PLM",                  plm_df)
writeData(wb, "2025M08-10",           m0810_df)
writeData(wb, "ZCI05",                zci05_df)
writeData(wb, "Stage1_priority",      stage1)
writeData(wb, "Stage2_series",        stage2)
writeData(wb, "Stage3_desc",          stage3)
writeData(wb, "Stage4_oldnew",        stage4)
writeData(wb, "Final",                final_weight_df_out)
saveWorkbook(wb, OUT_WEIGHT_XLSX, overwrite = TRUE)
log_msg("完成輸出：", OUT_WEIGHT_XLSX)

con <- DBI::dbConnect(RSQLite::SQLite(), DB_PATH)
DBI::dbWriteTable(con, "weight", final_weight_df_out, overwrite = TRUE)
DBI::dbDisconnect(con)
log_msg("已寫入資料庫：", DB_PATH)
