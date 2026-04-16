# ===================================================================
# utils.R  —  共用工具函式
# 所有腳本皆應在開頭 source("R/utils.R")，不再於各腳本內重複定義
# ===================================================================

library(dplyr)
library(stringr)
library(stringi)

# ------------------------------------------------------------------
# 1) 基本字串處理
# ------------------------------------------------------------------

#' 去除前後空白並轉為字串
norm_chr <- function(x) trimws(as.character(x))

#' 同 norm_chr，但 NA 轉成空字串
safe_chr <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  trimws(x)
}

#' 轉數值（含千位逗號容錯）
as_num <- function(x) suppressWarnings(as.numeric(gsub(",", "", trimws(as.character(x)))))

#' NULL / 長度 0 時回傳預設值
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# ------------------------------------------------------------------
# 2) 描述正規化（供應商、係數配對用）
# ------------------------------------------------------------------

#' 全形→半形、小寫、去標點、壓縮空白
normalize_desc <- function(x) {
  x <- norm_chr(x)
  x <- stringi::stri_trans_nfkc(x)
  x <- tolower(x)
  x <- gsub("[\r\n\t]", " ", x)
  x <- gsub("[[:punct:]]", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

#' 供應商名稱正規化（小寫 + 全半形）
normalize_name <- function(x) {
  x <- trimws(as.character(x))
  x <- stringi::stri_trans_nfkc(x)
  tolower(x)
}

#' 取料號中 '-' 或 '.' 前的前綴（MaterialGroup 推估）
extract_prefix_group <- function(x) {
  x <- norm_chr(x)
  trimws(str_replace(x, "[-.].*$", ""))
}

#' 取字串最後一段（以 '/' 分隔）
last_token_after_slash <- function(x) {
  x <- norm_chr(x)
  ifelse(str_detect(x, "/"), str_replace(x, "^.*/", ""), x) |> trimws()
}

# ------------------------------------------------------------------
# 3) 重量單位換算
# ------------------------------------------------------------------

#' 將任意重量值轉換為公克
uom_to_g <- function(value, uom) {
  u <- toupper(trimws(as.character(uom)))
  mul <- dplyr::case_when(
    u %in% c("G", "GM", "GRAM", "GRAMS") ~ 1,
    u %in% c("KG", "KGM")                ~ 1000,
    u %in% c("MG")                       ~ 1/1000,
    TRUE                                 ~ NA_real_
  )
  value * mul
}

#' 從公克轉換為目標單位
from_g <- function(value_g, target_uom) {
  u <- toupper(trimws(as.character(target_uom)))
  mul <- dplyr::case_when(
    u %in% c("G", "GM", "GRAM", "GRAMS") ~ 1,
    u %in% c("KG", "KGM")                ~ 1/1000,
    u %in% c("MG")                       ~ 1000,
    TRUE                                 ~ NA_real_
  )
  value_g * mul
}

# ------------------------------------------------------------------
# 4) APOS 地理優先序（係數配對用）
# ------------------------------------------------------------------

#' GLO=1（最優）, ROW=2, RER=3, 其他=9
geo_rank <- function(x) {
  x2 <- toupper(safe_chr(x))
  dplyr::case_when(
    x2 == "GLO" ~ 1L,
    x2== "ROW"  ~ 2L,
    x2 == "RER" ~ 3L,
    TRUE         ~ 9L
  )
}

# ------------------------------------------------------------------
# 5) 向量工具
# ------------------------------------------------------------------

#' 取第一個非 NA 值，全 NA 則回傳 NA_character_
first_non_na <- function(x) {
  y <- x[!is.na(x)]
  if (length(y)) y[1] else NA_character_
}

#' 取眾數（最多出現的非 NA 值）
mode_non_na <- function(x) {
  y <- x[!is.na(x)]
  if (!length(y)) return(NA_character_)
  names(sort(table(y), decreasing = TRUE))[1]
}

# ------------------------------------------------------------------
# 6) 供應商配對：取群組代表 Vendor（眾數）
# ------------------------------------------------------------------
pick_group_vendor <- function(df, group_col, vendor_col) {
  df %>%
    filter(!is.na(.data[[group_col]]), .data[[group_col]] != "",
           !is.na(.data[[vendor_col]]), .data[[vendor_col]] != "") %>%
    count(.data[[group_col]], .data[[vendor_col]], sort = TRUE, name = "n") %>%
    group_by(.data[[group_col]]) %>%
    slice_max(n, n = 1, with_ties = FALSE) %>%
    ungroup()
}

# ------------------------------------------------------------------
# 7) 記錄工具
# ------------------------------------------------------------------

#' 帶時間戳的訊息輸出
log_msg <- function(...) message(format(Sys.time(), "[%H:%M:%S]"), " ", ...)
