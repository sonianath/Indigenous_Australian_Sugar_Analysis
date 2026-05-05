library(dplyr)
library(readr)
library(stringr)
library(gtsummary)
library(tibble)

#-----------------------------------
# 1. Read data
#-----------------------------------
df <- read_csv("max_scores.csv", show_col_types = FALSE)

#-----------------------------------
# 2. Recode servings
#-----------------------------------
recode_serving <- function(x) {
  x <- str_trim(as.character(x))
  
  case_when(
    is.na(x) ~ NA_real_,
    x == "" ~ NA_real_,
    tolower(x) %in% c("unknown", "unk", "don't know", "dont know", "not stated", "na", "n/a") ~ NA_real_,
    tolower(x) %in% c("none", "0", "0 servings") ~ 0,
    x == "Less than 1 serving" ~ 0.5,
    x == "1 serving" ~ 1,
    x == "2 servings" ~ 2,
    x == "3 servings" ~ 3,
    x == "4 servings" ~ 4,
    x == "5 servings" ~ 5,
    x == "6+ servings" ~ 6,
    TRUE ~ NA_real_
  )
}

#-----------------------------------
# 3. Helper functions
#-----------------------------------
sum_if_any <- function(...) {
  mat <- cbind(...)
  out <- rowSums(mat, na.rm = TRUE)
  out[rowSums(!is.na(mat)) == 0] <- NA_real_
  out
}

count_if_any <- function(...) {
  mat <- cbind(...)
  out <- rowSums(mat > 0, na.rm = TRUE)
  out[rowSums(!is.na(mat)) == 0] <- NA_real_
  out
}

cat_01_23_4 <- function(x) {
  case_when(
    is.na(x) ~ NA_character_,
    x <= 1 ~ "0-1",
    x <= 3 ~ "2-3",
    x >= 4 ~ "4+"
  )
}

#-----------------------------------
# 4. Make sure caries_exp is ordered
#-----------------------------------
df <- df %>%
  mutate(
    caries_exp = str_trim(as.character(caries_exp)),
    caries_exp = recode(
      caries_exp,
      "early caries experience" = "early_caries_experience",
      "early_caries_experience" = "early_caries_experience",
      "cavitated lesion" = "cavitated lesion",
      "absent" = "absent"
    ),
    caries_exp = factor(
      caries_exp,
      levels = c("absent", "early_caries_experience", "cavitated lesion"),
      ordered = TRUE
    )
  )

#-----------------------------------
# 5. Recode dietary components
#-----------------------------------
df <- df %>%
  mutate(
    fruit_day = recode_serving(`fruit_serving.factor`),
    juice_day = recode_serving(`juice_serving.factor`),
    sweetened_drink_day = recode_serving(`sweetened_drink.factor`),
    diet_drink_day = recode_serving(`diet_drink.factor`),
    cake_day = recode_serving(`cake_serving.factor`),
    sugar_day = recode_serving(`sugar_serving.factor`),
    confectionery_day = recode_serving(`confectionery_serving.factor`),
    syrups_day = recode_serving(`syrups_serving.factor`),
    bars_day = recode_serving(`bars_serving.factor`)
  )

#-----------------------------------
# 6. Create composite sugar exposures
#-----------------------------------
df <- df %>%
  mutate(
    sugary_drinks_day = sum_if_any(juice_day, sweetened_drink_day),
    sweet_snacks_day = sum_if_any(cake_day, confectionery_day, bars_day),
    added_sugar_day = sum_if_any(sugar_day, syrups_day),
    total_sugary_items_day = sum_if_any(
      juice_day, sweetened_drink_day, cake_day,
      sugar_day, confectionery_day, syrups_day, bars_day
    ),
    cariogenic_diet_score = total_sugary_items_day,
    sugar_exposures_day = count_if_any(
      juice_day, sweetened_drink_day, cake_day,
      sugar_day, confectionery_day, syrups_day, bars_day
    )
  )

#-----------------------------------
# 7. Categorise exposures
#-----------------------------------
df <- df %>%
  mutate(
    sugary_drinks_cat = cat_01_23_4(sugary_drinks_day),
    sweet_snacks_cat = cat_01_23_4(sweet_snacks_day),
    added_sugar_cat = cat_01_23_4(added_sugar_day),
    total_sugary_items_cat = cat_01_23_4(total_sugary_items_day),
    sugar_exposures_cat = cat_01_23_4(sugar_exposures_day),
    cariogenic_diet_score_cat = cat_01_23_4(cariogenic_diet_score)
  ) %>%
  mutate(
    across(
      c(
        sugary_drinks_cat,
        sweet_snacks_cat,
        added_sugar_cat,
        total_sugary_items_cat,
        sugar_exposures_cat,
        cariogenic_diet_score_cat
      ),
      ~ factor(.x, levels = c("0-1", "2-3", "4+"), ordered = TRUE)
    )
  )

#-----------------------------------
# 8. Missing-data audit
#-----------------------------------
missing_summary <- tibble(
  variable = c(
    "caries_exp",
    "juice_day", "sweetened_drink_day", "cake_day", "sugar_day",
    "confectionery_day", "syrups_day", "bars_day",
    "sugary_drinks_day", "sweet_snacks_day", "added_sugar_day",
    "total_sugary_items_day", "sugar_exposures_day"
  )
) %>%
  rowwise() %>%
  mutate(
    n_nonmissing = sum(!is.na(df[[variable]])),
    n_missing = sum(is.na(df[[variable]]))
  ) %>%
  ungroup()

write.csv(missing_summary, "missingness_summary.csv", row.names = FALSE)

#-----------------------------------
# 9. Denominator check
#-----------------------------------
sugar_cat_vars <- c(
  "sugary_drinks_cat",
  "sweet_snacks_cat",
  "added_sugar_cat",
  "total_sugary_items_cat",
  "sugar_exposures_cat",
  "cariogenic_diet_score_cat"
)

denominator_check <- tibble(
  variable = sugar_cat_vars,
  n_complete_with_caries = sapply(
    sugar_cat_vars,
    function(v) sum(!is.na(df[[v]]) & !is.na(df$caries_exp))
  )
)

write.csv(denominator_check, "denominator_check.csv", row.names = FALSE)

#-----------------------------------
# 10. Analysis dataset
#-----------------------------------
table_sugar <- df %>%
  filter(!is.na(caries_exp)) %>%
  select(caries_exp, all_of(sugar_cat_vars))

#-----------------------------------
# 11. Table 3
#-----------------------------------
tbl_sugar <- table_sugar %>%
  tbl_summary(
    by = caries_exp,
    statistic = all_categorical() ~ "{n} ({p}%)",
    digits = all_categorical() ~ c(0, 1),
    missing = "no"
  ) %>%
  add_overall() %>%
  add_p(
    test = all_categorical() ~ "fisher.test",
    pvalue_fun = ~ style_pvalue(.x, digits = 3)
  ) %>%
  bold_labels() %>%
  modify_header(label ~ "**Sugar category variable**") %>%
  modify_caption("**Sugar categories by caries experience**")

tbl_sugar

tbl_sugar_df <- as_tibble(tbl_sugar, col_labels = TRUE)
write.csv(tbl_sugar_df, "tbl_sugar_by_caries_expn.csv", row.names = FALSE)

#-----------------------------------
# 12. Optional sensitivity dataset
#-----------------------------------
strict_cc <- df %>%
  filter(
    !is.na(caries_exp),
    !is.na(juice_day),
    !is.na(sweetened_drink_day),
    !is.na(cake_day),
    !is.na(sugar_day),
    !is.na(confectionery_day),
    !is.na(syrups_day),
    !is.na(bars_day)
  )

write.csv(strict_cc, "strict_complete_case_dataset.csv", row.names = FALSE)
