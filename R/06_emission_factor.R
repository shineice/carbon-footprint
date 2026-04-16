# ===================================================================
# 06_emission_factor.R  —  Step 06：碳排放係數配對
# 依賴：R/config.R、R/utils.R、base_df（02_bom_table.R）
#        PATH_FUMING、PATH_CCL、PATH_APOS
# 輸出：result_with_apos（記憶體）、OUT_FACTOR_XLSX
# ===================================================================

source("R/config.R")
source("R/utils.R")

library(readxl)
library(dplyr)
library(stringr)
library(tidyr)
library(fuzzyjoin)
library(purrr)
library(stringdist)
library(openxlsx)

# ------------------------------------------------------------------
# 內部輔助：電容描述解析與評分（保留完整業務邏輯）
# ------------------------------------------------------------------
parse_cap_desc <- function(desc) {
  d <- tolower(safe_chr(desc))
  list(
    desc_raw            = desc,
    want_mount_surface  = str_detect(d, "surface[- ]?mount|smd|smt"),
    want_mount_th       = str_detect(d, "through[- ]?hole|\\bth\\b"),
    want_type_electrolyte = str_detect(d, "electrolyt"),
    want_type_film      = str_detect(d, "\\bfilm\\b"),
    want_type_tantalum  = str_detect(d, "tantalum"),
    is_market           = str_detect(d, "market")
  )
}

score_cap_candidates <- function(parsed, apos_df) {
  apos_df %>%
    dplyr::mutate(
      APOS_Key_l = norm_chr(APOS_Key),
      APOS_Ref_l = norm_chr(coalesce(APOS_RefName, "")),
      txt        = stringr::str_c(APOS_Key_l, " ", APOS_Ref_l),

      has_surface     = stringr::str_detect(txt, "surface[- ]?mount"),
      has_th          = stringr::str_detect(txt, "through[- ]?hole"),
      has_electrolyte = stringr::str_detect(txt, "electrolyt"),
      has_film        = stringr::str_detect(txt, "\\bfilm\\b"),
      has_tantalum    = stringr::str_detect(txt, "tantalum"),
      is_production   = stringr::str_detect(APOS_Key_l, "\\bproduction\\b"),

      s_mount = 5 * (parsed$want_mount_surface & has_surface) +
                5 * (parsed$want_mount_th      & has_th),
      s_type  = 3 * (parsed$want_type_electrolyte & has_electrolyte) +
                3 * (parsed$want_type_film        & has_film) +
                3 * (parsed$want_type_tantalum    & has_tantalum),
      s_prod  = dplyr::case_when(
        parsed$is_market & is_production ~ 2,
        is_production                    ~ 1,
        TRUE                             ~ 0
      ),
      s_geo      = -geo_rank(APOS_Geography),
      total_score = s_mount + s_type + s_prod + s_geo,
      tie_dist   = stringdist::stringdist(
        norm_chr(parsed$desc_raw),
        norm_chr(coalesce(APOS_RefName, APOS_Key, "")),
        method = "osa"
      ),
      geo_r = geo_rank(APOS_Geography)
    )
}

pick_best_cap_factor <- function(desc, apos_df) {
  if (is.na(desc) || trimws(desc) == "") {
    return(tibble::tibble(
      desc_raw = desc,
      APOS_Key = NA_character_, APOS_RefName = NA_character_, APOS_Geography = NA_character_,
      has_surface = NA, has_th = NA, has_electrolyte = NA, has_film = NA, has_tantalum = NA,
      is_production = NA, s_mount = NA_real_, s_type = NA_real_, s_prod = NA_real_, s_geo = NA_real_,
      total_score = NA_real_, tie_dist = NA_real_, geo_r = NA_integer_
    ))
  }
  parsed <- parse_cap_desc(desc)
  scored <- score_cap_candidates(parsed, apos_df) %>%
    dplyr::arrange(dplyr::desc(total_score), tie_dist, geo_r)
  if (nrow(scored) == 0L) {
    tibble::tibble(
      desc_raw = desc,
      APOS_Key = NA_character_, APOS_RefName = NA_character_, APOS_Geography = NA_character_,
      has_surface = NA, has_th = NA, has_electrolyte = NA, has_film = NA, has_tantalum = NA,
      is_production = NA, s_mount = NA_real_, s_type = NA_real_, s_prod = NA_real_, s_geo = NA_real_,
      total_score = NA_real_, tie_dist = NA_real_, geo_r = NA_integer_
    )
  } else {
    scored %>%
      dplyr::slice(1L) %>%
      dplyr::select(dplyr::all_of(c(
        "APOS_Key", "APOS_RefName", "APOS_Geography",
        "has_surface", "has_th", "has_electrolyte", "has_film", "has_tantalum",
        "is_production", "s_mount", "s_type", "s_prod", "s_geo",
        "total_score", "tie_dist", "geo_r"
      ))) %>%
      dplyr::mutate(desc_raw = desc, .before = 1)
  }
}

# ------------------------------------------------------------------
# 1) 讀 Fuming（only LA30），建 fuming_map
# ------------------------------------------------------------------
fuming_raw <- read_excel(PATH_FUMING, sheet = 1)

fuming_map <- fuming_raw %>%
  mutate(
    `Plant Code` = norm_chr(`Plant Code`),
    工單領用料號  = norm_chr(`工單領用料號`),
    CCL分類      = norm_chr(`CCL分類`)
  ) %>%
  filter(`Plant Code` == "LA30") %>%
  distinct(工單領用料號, .keep_all = TRUE) %>%
  rename(
    Fuming_料號    = 工單領用料號,
    Fuming_CCL分類 = CCL分類
  )

# ------------------------------------------------------------------
# 2) 讀 CCL，建 ccl_map
# ------------------------------------------------------------------
ccl_raw <- read_excel(PATH_CCL, sheet = 1)

ccl_map <- ccl_raw %>%
  transmute(
    CCL_分類          = norm_chr(`01.CCL 分類`),
    光寶_原碳排係數    = `02-01-光寶原碳排放係數`,
    光寶_原係數單位    = `02-02.光寶原碳排放係數單位`,
    光寶_原係數來源    = `02-03.光寶原碳排放`
  ) %>%
  distinct(CCL_分類, .keep_all = TRUE)

# 併回 base
base_fuming_ccl <- base_df %>%
  mutate(
    Material      = norm_chr(Material),
    Material_Desc = safe_chr(Material_Desc),
    Plant         = norm_chr(Plant)
  ) %>%
  left_join(
    fuming_map %>% select(`Plant Code`, Fuming_料號, Fuming_CCL分類, everything()),
    by = c("Plant" = "Plant Code", "Material" = "Fuming_料號")
  ) %>%
  left_join(ccl_map, by = c("Fuming_CCL分類" = "CCL_分類")) %>%
  mutate(
    CCL_末段 = ifelse(!is.na(Fuming_CCL分類), last_token_after_slash(Fuming_CCL分類), NA_character_)
  )

# ------------------------------------------------------------------
# 3) 讀 APOS，建 apos_clean，做 stringdist_left_join（fuzzyjoin）
# ------------------------------------------------------------------
apos_raw <- read_excel(PATH_APOS, sheet = 1)

col_activity_name <- if ("Activity Name"           %in% names(apos_raw)) "Activity Name"           else names(apos_raw)[1]
col_activity_type <- if ("Activity Type"           %in% names(apos_raw)) "Activity Type"           else names(apos_raw)[4]
col_ref_name      <- if ("Reference Product Name"  %in% names(apos_raw)) "Reference Product Name"  else names(apos_raw)[2]
col_geo           <- if ("Geography"               %in% names(apos_raw)) "Geography"               else
                     if ("Location"                %in% names(apos_raw)) "Location"                else names(apos_raw)[3]

apos_clean <- apos_raw %>%
  transmute(
    APOS_Key       = norm_chr(.data[[col_activity_name]]),
    ActivityType   = norm_chr(.data[[col_activity_type]]),
    APOS_RefName   = norm_chr(.data[[col_ref_name]]),
    APOS_Geography = norm_chr(.data[[col_geo]])
  ) %>%
  filter(ActivityType == "ordinary transforming activity") %>%
  mutate(
    APOS_Key_Last = last_token_after_slash(APOS_Key),
    Geo_rank      = geo_rank(APOS_Geography)
  ) %>%
  filter(!is.na(APOS_Key_Last), APOS_Key_Last != "") %>%
  select(APOS_Key, APOS_Key_Last, APOS_RefName, APOS_Geography, Geo_rank)

left_for_join <- base_fuming_ccl %>%
  transmute(
    Material,
    Material_Desc = safe_chr(Material_Desc),
    CCL_末段      = safe_chr(CCL_末段)
  ) %>%
  filter(!is.na(CCL_末段), CCL_末段 != "") %>%
  distinct(Material, CCL_末段, .keep_all = TRUE)

right_for_join <- apos_clean %>%
  transmute(
    APOS_Key,
    APOS_Key_Last = safe_chr(APOS_Key_Last),
    APOS_RefName  = safe_chr(APOS_RefName),
    APOS_Geography,
    Geo_rank
  ) %>%
  distinct(APOS_Key, APOS_Key_Last, .keep_all = TRUE)

candidates_raw <- fuzzyjoin::stringdist_left_join(
  left_for_join, right_for_join,
  by           = c("CCL_末段" = "APOS_Key_Last"),
  method       = "osa",
  max_dist     = 1,
  distance_col = "join_dist"
)

if (nrow(candidates_raw) == 0L) {
  candidates <- left_for_join %>%
    transmute(Material, APOS_Key = NA_character_, APOS_RefName = NA_character_, APOS_Geography = NA_character_)
} else {
  candidates <- candidates_raw %>%
    mutate(
      tie_dist  = stringdist::stringdist(safe_chr(Material_Desc), safe_chr(APOS_RefName), method = "osa"),
      join_dist = ifelse(is.na(join_dist), Inf, join_dist),
      Geo_rank  = ifelse(is.na(Geo_rank),  999L, Geo_rank),
      tie_dist  = ifelse(is.na(tie_dist),  Inf, tie_dist)
    ) %>%
    group_by(Material) %>%
    arrange(join_dist, Geo_rank, tie_dist, .by_group = TRUE) %>%
    slice(1L) %>%
    ungroup() %>%
    select(Material, APOS_Key, APOS_RefName, APOS_Geography)
}

# ------------------------------------------------------------------
# 4) 電容描述精選（pick_best_cap_factor 批次配對）+ 回寫主表
# ------------------------------------------------------------------
source_tbl <- base_fuming_ccl %>%
  dplyr::transmute(Material, desc_for_match = Material_Desc) %>%
  dplyr::distinct(Material, .keep_all = TRUE)

best_map <- purrr::map2_dfr(
  source_tbl$desc_for_match,
  source_tbl$Material,
  ~ pick_best_cap_factor(.x, apos_clean) %>%
    dplyr::mutate(Material = .y, .before = 1)
)

result_with_apos <- base_fuming_ccl %>%
  dplyr::left_join(
    best_map %>% dplyr::select(Material, APOS_Key, APOS_RefName, APOS_Geography, total_score, tie_dist),
    by = "Material"
  )

# 最終輸出欄位
result_out <- result_with_apos %>%
  select(
    Plant, Material, Material_Desc,
    Fuming_CCL分類, CCL_末段,
    光寶_原碳排係數, 光寶_原係數單位, 光寶_原係數來源,
    tidyselect::any_of(c("供應商名稱")),
    APOS_Key, APOS_RefName, APOS_Geography
  )

# ------------------------------------------------------------------
# 輸出 Excel
# ------------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "係數_Final")
writeData(wb, "係數_Final", result_with_apos)
saveWorkbook(wb, OUT_FACTOR_XLSX, overwrite = TRUE)
log_msg("已輸出：", OUT_FACTOR_XLSX)
