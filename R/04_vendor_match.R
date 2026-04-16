# ===================================================================
# 04_vendor_match.R  —  Step 04：供應商對應（多層配對）
# 依賴：R/config.R、R/utils.R、nodes_view（02_bom_table.R）
#        PATH_VENDOR_A、PATH_VENDOR_B、PATH_VENDOR_SAP
# 輸出：final_output_all（記憶體）、OUT_VENDOR_XLSX
# ===================================================================

source("R/config.R")
source("R/utils.R")

library(readxl)
library(dplyr)
library(stringr)
library(tidyr)
library(openxlsx)
library(purrr)
library(stringi)

# ------------------------------------------------------------------
# 參數
# ------------------------------------------------------------------
LIMIT_DESC_BY_PLANT <- FALSE   # TRUE = 同 Plant 才允許用同描述回填

# ------------------------------------------------------------------
# 0) base_df（以 Material 為主鍵全集）
# ------------------------------------------------------------------
base_df <- nodes_view %>%
  transmute(
    Plant         = norm_chr(Plant),
    Material      = norm_chr(Child_Material),
    Material_Desc = norm_chr(Child_Desc)
  ) %>%
  distinct(Material, .keep_all = TRUE)

# ------------------------------------------------------------------
# 1) 讀取 A / B / SAP
# ------------------------------------------------------------------
map_A <- read_excel(PATH_VENDOR_A) %>%
  transmute(
    A_Material           = norm_chr(`02-01.Material`),
    A_MaterialGroup      = norm_chr(`02-02.Material Group`),
    A_MaterialGroup_Desc = norm_chr(`02-03.Material Group Desc.`),
    A_Vendor             = norm_chr(`03-01.Vendor`),
    A_Vendor_SearchTerm1 = norm_chr(`03-02.Search Term 1`),
    A_Incoterms_1        = norm_chr(`04-01.Incoterms`),
    A_Incoterms_2        = norm_chr(`04-02.Incoterms (Part 2)`),
    A_Plant              = norm_chr(`01.Plant`)
  ) %>% filter(!is.na(A_Material), A_Material != "")

map_B <- read_excel(PATH_VENDOR_B) %>%
  transmute(
    B_Material      = norm_chr(`01-01.Material`),
    B_Material_Desc = norm_chr(`01-02.Material Description`),
    B_MaterialGroup = norm_chr(`01-03.MaterialGroup`),
    B_Vendor        = norm_chr(`02-01.Vendor`),
    B_Vendor_Name   = norm_chr(`02-02.Vendor Name`),
    B_Country       = norm_chr(`03-01.Country`),
    B_City          = norm_chr(`03-02.City`),
    B_Street        = norm_chr(`03-03.Street`)
  ) %>% filter(!is.na(B_Material), B_Material != "")

sap_vendor_master <- read_excel(PATH_VENDOR_SAP) %>%
  transmute(
    SAP_Vendor     = norm_chr(Vendor),
    SAP_VName1     = norm_chr(`Vendor Name1`),
    SAP_VName2     = norm_chr(`Vendor Name2`),
    SAP_VName3     = norm_chr(`Vendor Name3`),
    SAP_VName4     = norm_chr(`Vendor Name4`),
    SAP_Country    = norm_chr(Country),
    SAP_PostalCode = norm_chr(PostalCode),
    SAP_District   = norm_chr(District),
    SAP_City       = norm_chr(City),
    SAP_Street     = norm_chr(Street),
    SAP_Telephone  = norm_chr(Telephone)
  ) %>% distinct(SAP_Vendor, .keep_all = TRUE)

# ------------------------------------------------------------------
# 2) Group 後援代表 Vendor（眾數）
# ------------------------------------------------------------------
A_group_vendor <- pick_group_vendor(map_A, "A_MaterialGroup", "A_Vendor") %>%
  left_join(map_A %>% select(A_MaterialGroup, A_MaterialGroup_Desc) %>% distinct(),
            by = "A_MaterialGroup")

B_group_vendor <- pick_group_vendor(map_B, "B_MaterialGroup", "B_Vendor")

# ------------------------------------------------------------------
# 3) 對應流程：A:Material → B:Material → A:Group → B:Group
# ------------------------------------------------------------------
all_materials <- base_df %>% select(Material)

# 3-1 A:Material
match_A_mat <- all_materials %>%
  left_join(map_A, by = c("Material" = "A_Material")) %>%
  filter(!is.na(A_Vendor) & A_Vendor != "") %>%
  mutate(主對應來源 = "A版", 對應策略 = "A:Material", 備註 = NA_character_)

# 3-2 B:Material（排除上一步）
remaining_after_A <- all_materials %>%
  anti_join(match_A_mat %>% select(Material), by = "Material")

match_B_mat <- remaining_after_A %>%
  left_join(map_B, by = c("Material" = "B_Material")) %>%
  filter(!is.na(B_Vendor) & B_Vendor != "") %>%
  mutate(主對應來源 = "B版", 對應策略 = "B:Material", 備註 = NA_character_)

# 3-3 A:Group（只在 A/B 料號皆未命中時，才用 '-' 前綴當 Group）
remaining_after_AB <- all_materials %>%
  anti_join(bind_rows(match_A_mat, match_B_mat) %>% select(Material), by = "Material") %>%
  mutate(Est_Group = extract_prefix_group(Material)) %>%
  filter(!is.na(Est_Group) & Est_Group != "")

match_A_grp <- remaining_after_AB %>%
  left_join(A_group_vendor, by = c("Est_Group" = "A_MaterialGroup")) %>%
  left_join(
    map_A %>%
      select(A_MaterialGroup, A_Vendor, A_Vendor_SearchTerm1, A_Incoterms_1, A_Incoterms_2, A_Plant) %>%
      distinct(),
    by = c("Est_Group" = "A_MaterialGroup", "A_Vendor" = "A_Vendor")
  ) %>%
  left_join(
    map_A %>% select(A_MaterialGroup, A_MaterialGroup_Desc) %>% distinct(),
    by = c("Est_Group" = "A_MaterialGroup")
  ) %>%
  filter(!is.na(A_Vendor) & A_Vendor != "") %>%
  mutate(主對應來源 = "A版", 對應策略 = "A:Group(EstPrefix)",
         備註 = "A/B 皆無料號命中；以 Material '-' 前綴作 Group 推估（A）")

# 3-4 B:Group（排除已被 A:Group 命中的）
remaining_after_ABAG <- all_materials %>%
  anti_join(bind_rows(match_A_mat, match_B_mat, match_A_grp) %>% select(Material), by = "Material") %>%
  mutate(Est_Group = extract_prefix_group(Material)) %>%
  filter(!is.na(Est_Group) & Est_Group != "")

match_B_grp <- remaining_after_ABAG %>%
  left_join(B_group_vendor, by = c("Est_Group" = "B_MaterialGroup")) %>%
  left_join(
    map_B %>%
      select(B_MaterialGroup, B_Vendor, B_Vendor_Name, B_Country, B_City, B_Street) %>%
      distinct(),
    by = c("Est_Group" = "B_MaterialGroup", "B_Vendor" = "B_Vendor")
  ) %>%
  filter(!is.na(B_Vendor) & B_Vendor != "") %>%
  mutate(主對應來源 = "B版", 對應策略 = "B:Group(EstPrefix)",
         備註 = "A/B 皆無料號命中；以 Material '-' 前綴作 Group 推估（B）")

# 匯總 + 取最早命中的一筆
matched_all <- bind_rows(
  match_A_mat %>% mutate(命中來源步驟 = 1L),
  match_B_mat %>% mutate(命中來源步驟 = 2L),
  match_A_grp %>% mutate(命中來源步驟 = 3L),
  match_B_grp %>% mutate(命中來源步驟 = 4L)
)

matched_best <- matched_all %>%
  arrange(Material, 命中來源步驟) %>%
  group_by(Material) %>%
  slice_min(命中來源步驟, with_ties = FALSE) %>%
  ungroup()

# ------------------------------------------------------------------
# 4) 最終供應商欄位（Vendor → SAP），並合併 base/A/B
# ------------------------------------------------------------------
matched_final <- matched_best %>%
  mutate(
    Candidate_Vendor = coalesce(A_Vendor, B_Vendor),
    Candidate_Source = case_when(
      !is.na(A_Vendor) ~ "A",
      !is.na(B_Vendor) ~ "B",
      TRUE ~ NA_character_
    )
  ) %>%
  left_join(sap_vendor_master, by = c("Candidate_Vendor" = "SAP_Vendor")) %>%
  mutate(
    Final_Vendor_Code   = Candidate_Vendor,
    Final_Vendor_Name   = coalesce(SAP_VName1, B_Vendor_Name, A_Vendor_SearchTerm1),
    Final_Vendor_Source = case_when(
      !is.na(SAP_VName1)                        ~ "SAP Vendor Master",
      is.na(SAP_VName1) & !is.na(B_Vendor_Name) ~ "B_Vendor_Name",
      TRUE                                      ~ "A_Vendor_SearchTerm1"
    )
  ) %>%
  left_join(base_df, by = "Material") %>%
  left_join(map_A,   by = c("Material" = "A_Material")) %>%
  left_join(map_B,   by = c("Material" = "B_Material")) %>%
  mutate(
    B_Country = coalesce(B_Country.x, B_Country.y),
    B_City    = coalesce(B_City.x,    B_City.y),
    B_Street  = coalesce(B_Street.x,  B_Street.y)
  ) %>%
  select(-ends_with(".x"), -ends_with(".y")) %>%
  mutate(
    B_Country   = na_if(trimws(B_Country), ""),
    B_City      = na_if(trimws(B_City), ""),
    B_Street    = na_if(trimws(B_Street), ""),
    SAP_Country = coalesce(B_Country, SAP_Country),
    SAP_City    = coalesce(B_City,    SAP_City),
    SAP_Street  = coalesce(B_Street,  SAP_Street)
  )

# ------------------------------------------------------------------
# 5) 依「正規化描述鍵」回填 Final（只補沒有 Final 的列）
# ------------------------------------------------------------------
has_vendor <- function(x) {
  x <- trimws(as.character(x))
  nzchar(x) & x != "NA"
}

work_df <- base_df %>%
  dplyr::left_join(
    matched_final %>%
      dplyr::select(
        Material,
        Final_Vendor_Code, Final_Vendor_Name, Final_Vendor_Source,
        Candidate_Vendor,  Candidate_Source,
        命中來源步驟, 備註,
        B_Country, B_City, B_Street
      ),
    by = "Material"
  ) %>%
  dplyr::mutate(
    Desc_Key   = normalize_desc(Material_Desc),
    Donor_Code = dplyr::coalesce(Final_Vendor_Code, Candidate_Vendor),
    Donor_Name = Final_Vendor_Name,
    Donor_Source = dplyr::case_when(
      !is.na(Final_Vendor_Code)  & Final_Vendor_Code  != "" ~ dplyr::coalesce(Final_Vendor_Source, "Final"),
      !is.na(Candidate_Vendor)   & Candidate_Vendor   != "" ~ "CandidateVendor",
      TRUE ~ NA_character_
    )
  )

if (!"Donor_Code" %in% names(work_df)) work_df$Donor_Code <- NA_character_

if (isTRUE(LIMIT_DESC_BY_PLANT)) {
  desc_map_norm <- work_df %>%
    dplyr::filter(!is.na(Donor_Code) & Donor_Code != "") %>%
    dplyr::group_by(Plant, Desc_Key, Donor_Code, Donor_Name, Donor_Source) %>%
    dplyr::summarise(n = dplyr::n(), best_step = min(命中來源步驟, na.rm = TRUE), .groups = "drop") %>%
    dplyr::arrange(Plant, Desc_Key, best_step, dplyr::desc(n)) %>%
    dplyr::group_by(Plant, Desc_Key) %>%
    dplyr::slice(1) %>% dplyr::ungroup() %>%
    dplyr::transmute(
      Plant, Desc_Key,
      Desc_Vendor_Code   = Donor_Code,
      Desc_Vendor_Name   = Donor_Name,
      Desc_Vendor_Source = "Material_Desc回填(正規化,Plant)"
    )

  work_df <- work_df %>%
    dplyr::left_join(desc_map_norm, by = c("Plant", "Desc_Key")) %>%
    dplyr::mutate(
      Final_Vendor_Code   = dplyr::if_else(is.na(Final_Vendor_Code)   | Final_Vendor_Code   == "", Desc_Vendor_Code,   Final_Vendor_Code),
      Final_Vendor_Name   = dplyr::if_else(is.na(Final_Vendor_Name)   | Final_Vendor_Name   == "", Desc_Vendor_Name,   Final_Vendor_Name),
      Final_Vendor_Source = dplyr::if_else(is.na(Final_Vendor_Source) | Final_Vendor_Source == "", Desc_Vendor_Source, Final_Vendor_Source),
      備註 = dplyr::if_else((is.na(Candidate_Vendor) | Candidate_Vendor == "") & !is.na(Desc_Vendor_Code),
                           dplyr::coalesce(備註, "依 Material_Desc(正規化,同廠) 回填供應商"), 備註),
      Candidate_Vendor = dplyr::coalesce(Candidate_Vendor, Desc_Vendor_Code)
    )
} else {
  desc_map_norm <- work_df %>%
    dplyr::filter(!is.na(Donor_Code) & Donor_Code != "") %>%
    dplyr::group_by(Desc_Key, Donor_Code, Donor_Name, Donor_Source) %>%
    dplyr::summarise(n = dplyr::n(), best_step = min(命中來源步驟, na.rm = TRUE), .groups = "drop") %>%
    dplyr::arrange(Desc_Key, best_step, dplyr::desc(n)) %>%
    dplyr::group_by(Desc_Key) %>%
    dplyr::slice(1) %>% dplyr::ungroup() %>%
    dplyr::transmute(
      Desc_Key,
      Desc_Vendor_Code   = Donor_Code,
      Desc_Vendor_Name   = Donor_Name,
      Desc_Vendor_Source = "Material_Desc回填(正規化)"
    )

  work_df <- work_df %>%
    dplyr::left_join(desc_map_norm, by = "Desc_Key") %>%
    dplyr::mutate(
      Final_Vendor_Code   = dplyr::if_else(is.na(Final_Vendor_Code)   | Final_Vendor_Code   == "", Desc_Vendor_Code,   Final_Vendor_Code),
      Final_Vendor_Name   = dplyr::if_else(is.na(Final_Vendor_Name)   | Final_Vendor_Name   == "", Desc_Vendor_Name,   Final_Vendor_Name),
      Final_Vendor_Source = dplyr::if_else(is.na(Final_Vendor_Source) | Final_Vendor_Source == "", Desc_Vendor_Source, Final_Vendor_Source),
      備註 = dplyr::if_else((is.na(Candidate_Vendor) | Candidate_Vendor == "") & !is.na(Desc_Vendor_Code),
                           dplyr::coalesce(備註, "依 Material_Desc(正規化) 回填供應商"), 備註),
      Candidate_Vendor = dplyr::coalesce(Candidate_Vendor, Desc_Vendor_Code)
    )
}

# 回填後再補一次 SAP
work_df <- work_df %>%
  dplyr::select(-dplyr::starts_with("SAP_")) %>%
  dplyr::left_join(sap_vendor_master, by = c("Final_Vendor_Code" = "SAP_Vendor")) %>%
  dplyr::mutate(
    B_Country   = na_if(trimws(B_Country), ""),
    B_City      = na_if(trimws(B_City),    ""),
    B_Street    = na_if(trimws(B_Street),  ""),
    SAP_Country = coalesce(B_Country, SAP_Country),
    SAP_City    = coalesce(B_City,    SAP_City),
    SAP_Street  = coalesce(B_Street,  SAP_Street)
  )

matched_final <- work_df

# ------------------------------------------------------------------
# 6) 地址回填（同 Final_Vendor_Name → 補空白地址欄）
# ------------------------------------------------------------------
addr_cols <- c("SAP_Country", "SAP_PostalCode", "SAP_District", "SAP_City", "SAP_Street", "SAP_Telephone")
addr_core <- c("SAP_Country", "SAP_PostalCode", "SAP_District", "SAP_City", "SAP_Street")

mf0 <- matched_final %>%
  mutate(
    Name_Key    = normalize_name(Final_Vendor_Name),
    all_addr_na = if_all(all_of(addr_core), ~ is.na(.)),
    has_name    = !is.na(Name_Key) & Name_Key != ""
  )

donor_by_name <- mf0 %>%
  filter(has_name) %>%
  group_by(Name_Key) %>%
  summarise(
    across(all_of(addr_cols), mode_non_na, .names = "{.col}_donor"),
    .groups = "drop"
  )

before_na <- mf0 %>%
  filter(all_addr_na & has_name) %>%
  select(Material, Final_Vendor_Name, all_of(addr_cols))

mf1 <- mf0 %>%
  left_join(donor_by_name, by = "Name_Key") %>%
  mutate(
    SAP_Country    = if_else(all_addr_na, coalesce(SAP_Country,    SAP_Country_donor),    SAP_Country),
    SAP_PostalCode = if_else(all_addr_na, coalesce(SAP_PostalCode, SAP_PostalCode_donor), SAP_PostalCode),
    SAP_District   = if_else(all_addr_na, coalesce(SAP_District,   SAP_District_donor),   SAP_District),
    SAP_City       = if_else(all_addr_na, coalesce(SAP_City,       SAP_City_donor),       SAP_City),
    SAP_Street     = if_else(all_addr_na, coalesce(SAP_Street,     SAP_Street_donor),     SAP_Street),
    SAP_Telephone  = if_else(all_addr_na, coalesce(SAP_Telephone,  SAP_Telephone_donor),  SAP_Telephone)
  ) %>%
  select(-ends_with("_donor"))

after_na <- mf1 %>%
  filter(all_addr_na & has_name) %>%
  select(Material, Final_Vendor_Name, all_of(addr_cols))

d <- before_na %>%
  rename_with(~ paste0(.x, "_before"), all_of(addr_cols)) %>%
  left_join(
    after_na %>% rename_with(~ paste0(.x, "_after"), all_of(addr_cols)),
    by = c("Material", "Final_Vendor_Name")
  )

for (col in addr_cols) {
  d[[paste0(col, "_filled")]] <- is.na(d[[paste0(col, "_before")]]) &
    !is.na(d[[paste0(col, "_after")]])
}
d$any_filled <- rowSums(d[paste0(addr_cols, "_filled")], na.rm = TRUE) > 0
d <- d[d$any_filled, ]

matched_final <- mf1

# ------------------------------------------------------------------
# 8) 最終輸出（以 base_df 為骨架，不漏料號）
# ------------------------------------------------------------------
matched_final_unique <- mf1 %>%
  dplyr::arrange(Material, dplyr::coalesce(`命中來源步驟`, Inf)) %>%
  dplyr::group_by(Material) %>%
  dplyr::slice(1) %>%
  dplyr::ungroup()

final_output_all <- base_df %>%
  dplyr::left_join(
    matched_final_unique %>%
      dplyr::select(-Plant, -Material_Desc),
    by = "Material"
  ) %>%
  dplyr::select(-dplyr::ends_with(".x"), -dplyr::ends_with(".y")) %>%
  dplyr::arrange(Material, dplyr::coalesce(`命中來源步驟`, Inf))

n_base  <- nrow(base_df)
n_final <- nrow(final_output_all)
log_msg("base_df 筆數 = ", n_base)
log_msg("final_output_all 筆數 = ", n_final)
if (n_base != n_final) {
  warning("final_output_all 筆數與 base_df 不一致，請檢查是否有重複 Material 或 join 造成的膨脹/遺漏。")
}

unmatched_list <- final_output_all %>%
  dplyr::filter(is.na(Final_Vendor_Code) | Final_Vendor_Code == "") %>%
  dplyr::select(Plant, Material, Material_Desc, Final_Vendor_Code, Final_Vendor_Name,
                Candidate_Vendor, Candidate_Source, `命中來源步驟`, 備註, Desc_Key)

desc_issues_after <- final_output_all %>%
  dplyr::mutate(Desc_Key = normalize_desc(Material_Desc)) %>%
  dplyr::group_by(Desc_Key) %>%
  dplyr::summarise(
    n_rows        = dplyr::n(),
    n_with_vendor = sum(!is.na(Final_Vendor_Code) & Final_Vendor_Code != ""),
    n_without     = sum(is.na(Final_Vendor_Code)  | Final_Vendor_Code == ""),
    sample_codes  = paste(utils::head(unique(na.omit(Final_Vendor_Code)), 5), collapse = " | "),
    .groups = "drop"
  ) %>%
  dplyr::filter(n_with_vendor > 0 & n_without > 0) %>%
  dplyr::arrange(dplyr::desc(n_without))

if (isTRUE(LIMIT_DESC_BY_PLANT)) {
  donor_map_out <- matched_final %>%
    dplyr::filter(!is.na(Donor_Code) & Donor_Code != "") %>%
    dplyr::group_by(Plant, Desc_Key, Donor_Code, Donor_Name, Donor_Source) %>%
    dplyr::summarise(n = dplyr::n(), best_step = min(`命中來源步驟`, na.rm = TRUE), .groups = "drop") %>%
    dplyr::arrange(Plant, Desc_Key, best_step, dplyr::desc(n)) %>%
    dplyr::group_by(Plant, Desc_Key) %>%
    dplyr::slice(1) %>% dplyr::ungroup() %>%
    dplyr::transmute(Plant, Desc_Key, Desc_Vendor_Code = Donor_Code, Desc_Vendor_Name = Donor_Name,
                     Desc_Vendor_Source = "Material_Desc回填(正規化,Plant)")
} else {
  donor_map_out <- matched_final %>%
    dplyr::filter(!is.na(Donor_Code) & Donor_Code != "") %>%
    dplyr::group_by(Desc_Key, Donor_Code, Donor_Name, Donor_Source) %>%
    dplyr::summarise(n = dplyr::n(), best_step = min(`命中來源步驟`, na.rm = TRUE), .groups = "drop") %>%
    dplyr::arrange(Desc_Key, best_step, dplyr::desc(n)) %>%
    dplyr::group_by(Desc_Key) %>%
    dplyr::slice(1) %>% dplyr::ungroup() %>%
    dplyr::transmute(Desc_Key, Desc_Vendor_Code = Donor_Code, Desc_Vendor_Name = Donor_Name,
                     Desc_Vendor_Source = "Material_Desc回填(正規化)")
}

addr_filled_diff <- d %>%
  dplyr::select(Material, Final_Vendor_Name,
                dplyr::ends_with("_before"),
                dplyr::ends_with("_after"),
                dplyr::ends_with("_filled")) %>%
  dplyr::arrange(Material)

# ------------------------------------------------------------------
# 輸出 Excel
# ------------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Final");      writeData(wb, "Final",      final_output_all);   setColWidths(wb, "Final",      cols = 1:NCOL(final_output_all),   widths = "auto")
addWorksheet(wb, "Unmatched");  writeData(wb, "Unmatched",  unmatched_list);     setColWidths(wb, "Unmatched",  cols = 1:NCOL(unmatched_list),     widths = "auto")
addWorksheet(wb, "DescIssues"); writeData(wb, "DescIssues", desc_issues_after);  setColWidths(wb, "DescIssues", cols = 1:NCOL(desc_issues_after),   widths = "auto")
addWorksheet(wb, "DonorMap");   writeData(wb, "DonorMap",   donor_map_out);      setColWidths(wb, "DonorMap",   cols = 1:NCOL(donor_map_out),      widths = "auto")
addWorksheet(wb, "AddrFilled"); writeData(wb, "AddrFilled", addr_filled_diff);   setColWidths(wb, "AddrFilled", cols = 1:NCOL(addr_filled_diff),    widths = "auto")

saveWorkbook(wb, OUT_VENDOR_XLSX, overwrite = TRUE)
log_msg("已輸出：", OUT_VENDOR_XLSX)
log_msg("工作表：Final / Unmatched / DescIssues / DonorMap / AddrFilled")
