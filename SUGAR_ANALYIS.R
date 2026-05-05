######### ################################## #############
########## SUGAR CONSUMPTION AND DEMOGRAPHIC VARIABLES #############
####################################################################
################# WRITTEN BY SONIA NATH #################
################# DATE 21-APR-2026 #################
### STEPS FOR ANALYISIS ##

#Clear existing data and graphics
rm(list=ls())
graphics.off()
setwd("~/Diet_sugar/Aboriginal_ssb/")

#Load Hmisc library
library(Hmisc)
library(tableone)
library(dplyr)
library(tibble)

#Read Data
data=read.csv("clean_data_281_15_01_25.csv")
################################################
###### 1. CHIECKING THE DATA #############
################################################

##CREATING LOCATION VARIABLE########
#Link: https://www.abs.gov.au/statistics/standards/australian-statistical-geography-standard-asgs-edition-3/jul2021-jun2026/remoteness-structure/remoteness-areas
table(data$RA_NAME_2021)
data <- data %>%
  mutate(remoteness = case_when(
    RA_NAME_2021 %in% c("Inner Regional Australia", "Outer Regional Australia") ~ "Regional",
    RA_NAME_2021 == "Major Cities of Australia" ~ "Metropolitan",
    TRUE ~ NA_character_  # Handle unexpected values as NA
  ))

data <- data %>%
  mutate(remoteness = factor(remoteness, levels = c("Metropolitan", "Regional")))

table(data$remoteness)
##CHECKING ALL THE VARIABLE########
table(data$Sex)
table(data$ind_indentity.factor)
table(data$people_stayed_category)
table(data$education.recode)
table(data$income.factor)
table(data$gen_health_rating.factor_srcombined)
table(data$oral_health_rating.factor_srcombined)
table(data$pay_100_recode)
table(data$healthcare_card.factor)
table(data$smoker.factor)
table(data$drink_alcohol.factor)
table(data$last_dent_visit.factor)
table(data$dentist_reason.factor)
table(data$dentist_cost.factor)
table(data$dental_caries_severe) ### Includes d4,d5,d6.
table(data$dental_caries_mild) ###Includes d3, d4,d5,d6 Moderate caries + Extensive (Cavitated Lesion)


#########################################################################################
################ 2.  Define variables and create the table 1 with demographic variables ###############
########################################################################################
vars <- c("age", "Sex", "ind_indentity.factor",
          "age_category", "remoteness",
          "education.recode", "income.factor",
          "healthcare_card.factor",
          "gen_health_rating.factor_srcombined",
          "smoker.factor",
          "drink_alcohol.factor",
          "last_dent_visit.factor",
          "dentist_reason.factor",
          "dentist_cost.factor",
          "pay_100_recode",
          "oral_health_rating.factor_srcombined",
          "dental_caries_severe"
)

# Create the table
tbl <- CreateTableOne(
  vars = vars,
  data = data,
  test = TRUE,
  includeNA = TRUE   # show NA as a level for categorical variables
)

# Print and save with missing counts shown
table_df <- print(
  tbl,
  showAllLevels = TRUE,
  quote = FALSE,
  missing = TRUE,       # adds missing data information
  printToggle = FALSE   
) |>
  as.data.frame() |>
  rownames_to_column("Variable")

write.csv(table_df, "tableone_output.csv", row.names = FALSE)


######################################################################
############ 3. CREATING THE CARIES VARIABLE ##########################
############################################################
# -----------------------------------# -----------------------------------
# Step 1: Function to keep only the highest ICDAS score in each cell
# -----------------------------------# -----------------------------------
highest_icdas <- function(x) {
  if (is.na(x) || trimws(x) == "") return(NA_character_)
  
  # Extract all numbers from the cell
  nums <- regmatches(tolower(x), gregexpr("\\d+", tolower(x)))[[1]]
  nums <- as.numeric(nums)
  
  if (length(nums) == 0 || all(is.na(nums))) return(NA_character_)
  
  paste0("d", max(nums, na.rm = TRUE))
}
# -----------------------------------# -----------------------------------
# Step 2: Convert Excel column letters to column numbers
# -----------------------------------# -----------------------------------
excel_col_to_num <- function(col) {
  letters <- unlist(strsplit(toupper(col), ""))
  sum((match(letters, LETTERS)) * 26^rev(seq_along(letters) - 1))
}
# -----------------------------------# -----------------------------------
# Step 3: Get the column positions for EL to FQ and create new columns
# -----------------------------------# -----------------------------------
start_col <- excel_col_to_num("EL")
end_col   <- excel_col_to_num("FQ")

# Select those columns
cols_to_process <- names(data)[start_col:end_col]

# Create new columns with suffix "_max"
for (col in cols_to_process) {
  new_col <- paste0(col, "_max")
  data[[new_col]] <- vapply(data[[col]], highest_icdas, character(1))
}

#Check one example
head(data[, c(cols_to_process[1], paste0(cols_to_process[1], "_max"))])

# -----------------------------------# -----------------------------------
# Step 3A: Creating new variable cavitated lesion (D3,D4, D5, D6 only)
# -----------------------------------# -----------------------------------
# Find all new columns ending with _max
max_cols <- names(data)[grepl("_max$", names(data))]

# Create row-level caries_severe:
# present = at least one _max column is d3, d4, d5, or d6
# absent  = all _max columns are d1, d2, or NA
data$caries_severe <- apply(data[, max_cols], 1, function(x) {
  x <- tolower(trimws(as.character(x)))
  
  if (any(x %in% c("d3","d4", "d5", "d6"), na.rm = TRUE)) {
    "present"
  } else {
    "absent"
  }
})
# Check the result
table(data$caries_severe, useNA = "ifany") 

# -----------------------------------# -----------------------------------
# Step 3B: Create caries_exp using the ICCMS criteria
##https://www.iccms-web.com/content/iccms-usage/research
# Creates into three groups; absent, initial, moderate, and extensive caries
# -----------------------------------# -----------------------------------
data$caries_exp <- apply(data[, max_cols], 1, function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x == ""] <- NA
  
  if (any(x %in% c("d5", "d6"), na.rm = TRUE)) {
    "extensive caries"
  } else if (any(x %in% c("d3", "d4"), na.rm = TRUE)) {
    "moderate caries"
  } else if (any(x %in% c("d1", "d2"), na.rm = TRUE)) {
    "initial caries"
  } else {
    "absent"
  }
})


table(data$caries_exp)
table(data$caries_severe)

#Save updated data
write.csv(data, "max_scores.csv", row.names = FALSE)

#############################################################################################################
################ 4. CARIES PREVALENCE BASED ON ICDAS2 AT PARTICIPANT (280) AND TOOOTH LEVEL (32*280=8960)
##############################################################################################################
# 1. Creating the prevalence table for caries at particpant level

df <- read.csv("max_scores.csv", stringsAsFactors = FALSE)

# Select the 32 ICDAS max-score columns
icdas <- df[, grep("^combd_ts[0-9]+_max$", names(df))]

# Convert to character and clean spaces/lowercase
icdas[] <- lapply(icdas, function(x) trimws(tolower(as.character(x))))

# Scores to summarise
scores <- paste0("d", 1:6)

# Participant-level prevalence:
# count participants who have at least one tooth with each score
prev_table <- data.frame(
  score = scores,
  n = sapply(scores, function(s) {
    sum(apply(icdas, 1, function(row) any(row == s, na.rm = TRUE)))
  })
)

# Add percentage
prev_table$percent <- round(prev_table$n / nrow(df) * 100, 1)

# Optional n (%) format
prev_table$summary <- paste0(prev_table$n, " (", prev_table$percent, "%)")

print(prev_table)

# 2. Creating the tooth level prevalence table for caries

# Flatten all tooth scores into one vector
all_scores <- unlist(icdas)

# Keep only d1 to d6
all_scores <- all_scores[all_scores %in% paste0("d", 1:6)]

freq_table <- as.data.frame(table(all_scores))
names(freq_table) <- c("score", "n")
freq_table$percent <- round(freq_table$n / sum(freq_table$n) * 100, 1)
freq_table$summary <- paste0(freq_table$n, " (", freq_table$percent, "%)")

print(freq_table)

# 3. GRAPHS
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# Select the 32 ICDAS max-score columns
icdas <- df[, grep("^combd_ts[0-9]+_max$", names(df))]

# Clean values
icdas[] <- lapply(icdas, function(x) trimws(tolower(as.character(x))))

# Define score order
score_levels <- paste0("d", 1:6)

# ------------------------------
# 1. Across all teeth
# ------------------------------
all_scores <- unlist(icdas)
all_scores <- all_scores[all_scores %in% score_levels]

freq_table <- data.frame(score = all_scores) %>%
  count(score) %>%
  complete(score = score_levels, fill = list(n = 0)) %>%
  mutate(
    percent = n / sum(n),
    score = factor(score, levels = score_levels)
  )

p1 <- ggplot(freq_table, aes(x = score, y = percent)) +
  geom_col(width = 0.7, fill = "#4C78A8") +
  geom_text(aes(label = percent(percent, accuracy = 0.1)),
            vjust = -0.4, size = 4.5) +
  scale_y_continuous(labels = percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Distribution of ICDAS Scores Across All Teeth",
    x = "ICDAS score",
    y = "Percentage of all teeth"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.minor = element_blank()
  )

print(p1)

# ------------------------------
# 2. Participant-level prevalence
# ------------------------------
prev_table <- data.frame(
  score = score_levels,
  n = sapply(score_levels, function(s) {
    sum(apply(icdas, 1, function(row) any(row == s, na.rm = TRUE)))
  })
) %>%
  mutate(
    percent = n / nrow(df),
    score = factor(score, levels = score_levels)
  )

p2 <- ggplot(prev_table, aes(x = score, y = percent)) +
  geom_col(width = 0.7, fill = "#F58518") +
  geom_text(aes(label = percent(percent, accuracy = 0.1)),
            vjust = -0.4, size = 4.5) +
  scale_y_continuous(labels = percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "Participant-Level Prevalence of ICDAS Scores",
    x = "ICDAS score",
    y = "Percentage of participants"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.minor = element_blank()
  )

print(p2)

common_theme <- theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 15),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.line = element_line(colour = "black"),
    axis.ticks = element_line(colour = "black")
  )

p1 <- ggplot(freq_table, aes(x = score, y = percent)) +
  geom_col(width = 0.65, fill = "#4C78A8") +
  geom_text(aes(label = percent(percent, accuracy = 0.1)),
            vjust = -0.35, size = 4.2, fontface = "bold") +
  scale_y_continuous(labels = percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Across All Teeth",
    x = "ICDAS score",
    y = "Percentage"
  ) +
  common_theme

p2 <- ggplot(prev_table, aes(x = score, y = percent)) +
  geom_col(width = 0.65, fill = "#F58518") +
  geom_text(aes(label = percent(percent, accuracy = 0.1)),
            vjust = -0.35, size = 4.2, fontface = "bold") +
  scale_y_continuous(labels = percent_format(accuracy = 1),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Participant Level",
    x = "ICDAS score",
    y = "Prevalence"
  ) +
  common_theme

print(p1)
print(p2)

library(patchwork)
p1 + p2

##############################################################################################
################ 5.  DEFINING VARIABLES AND CREATE THE TABLE 2 STRATIFIED BY CARIES ###############
# ##############################################################################################
-----------------------------
  # 1. Define variables
# -----------------------------
library(dplyr)
library(gtsummary)
library(flextable)

vars <- c(
  "age", "Sex", "ind_indentity.factor",
  "age_category", "remoteness",
  "education.recode", "income.factor",
  "healthcare_card.factor",
  "gen_health_rating.factor_srcombined",
  "smoker.factor",
  "drink_alcohol.factor",
  "last_dent_visit.factor",
  "dentist_reason.factor",
  "dentist_cost.factor",
  "pay_100_recode",
  "oral_health_rating.factor_srcombined"
)
# -----------------------------
# 2. Recode caries_exp as factor
# -----------------------------
data <- data %>%
  mutate(
    caries_exp = factor(
      caries_exp,
      levels = c("absent", "initial caries", "moderate caries","extensive caries")
    )
  )
# -----------------------------
# 3. Keep only needed variables
# -----------------------------
table_data <- data %>%
  dplyr::select(caries_exp, dplyr::all_of(vars))

# -----------------------------
# 4. Create Table 2 style summary
# -----------------------------
tbl2 <- table_data %>%
  tbl_summary(
    by = caries_exp,
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = list(
      all_continuous() ~ 1,
      all_categorical() ~ c(0, 1)
    ),
    missing = "ifany"
  ) %>%
  add_p(
    test = list(
      all_continuous() ~ "aov",
      all_categorical() ~ "chisq.test"
    ),
    pvalue_fun = ~style_pvalue(.x, digits = 3)
  ) %>%
  bold_labels() %>%
  modify_header(label ~ "**Variable**") %>%
  modify_caption("**Characteristics by caries experience**")

tbl2
tbl2 <- as_tibble(tbl2, col_labels = TRUE)
write.csv(tbl2, "tbl2.csv", row.names = FALSE)
## -----------------------------------
# Recreating table 2 
# -----------------------------------
library(dplyr)
library(tableone)

# -----------------------------------
# 1. Recode caries_exp as ordered factor
# -----------------------------------
data <- data %>%
  mutate(
    caries_exp = factor(
      caries_exp,
      levels = c("absent", "initial caries", "moderate caries", "extensive caries")
    )
  )

# -----------------------------------
# 2. Define variables
# -----------------------------------
vars <- c( "Sex", "ind_indentity.factor",
           "age_category", "remoteness",
           "education.recode", "income.factor",
           "healthcare_card.factor",
           "gen_health_rating.factor_srcombined",
           "smoker.factor",
           "drink_alcohol.factor",
           "last_dent_visit.factor",
           "dentist_reason.factor",
           "dentist_cost.factor",
           "pay_100_recode",
           "oral_health_rating.factor_srcombined"
)

factorVars <- c(
  "Sex", "ind_indentity.factor",
  "age_category", "remoteness", "income.factor", "education.recode",
  "healthcare_card.factor",
  "gen_health_rating.factor_srcombined",
  "smoker.factor",
  "drink_alcohol.factor",
  "last_dent_visit.factor",
  "dentist_reason.factor",
  "dentist_cost.factor",
  "pay_100_recode",
  "oral_health_rating.factor_srcombined"
)

# -----------------------------------
# 3. Recode unknown / blank values to NA
# -----------------------------------
data[factorVars] <- lapply(data[factorVars], function(x) {
  x <- as.character(x)
  x_clean <- trimws(tolower(x))
  
  x[x_clean %in% c("unknown", "rather not say", "unk", "don't know", "dont know", "not stated")] <- NA
  x[trimws(x) == ""] <- NA
  
  factor(x)
})

# Optional: remove rows with missing caries_exp
data_tab <- data %>%
  filter(!is.na(caries_exp))

# -----------------------------------
# 4. Create Table 2 with Overall column
# -----------------------------------
tab2 <- CreateTableOne(
  vars = vars,
  strata = "caries_exp",
  data = data_tab,
  factorVars = factorVars,
  test = TRUE,
  addOverall = TRUE,
  includeNA = TRUE
)

# -----------------------------------
# 5. Print table with missing data shown
# -----------------------------------
tab2_out <- print(
  tab2,
  showAllLevels = TRUE,
  quote = FALSE,
  noSpaces = TRUE,
  test = TRUE,
  missing = TRUE,
  printToggle = FALSE
)

tab2_data <- data.frame(
  Variable = rownames(tab2_out),
  tab2_out,
  row.names = NULL
)

write.csv(tab2_data, "Table2_caries_exp_overall.csv", row.names = FALSE)

############################################################################################################################
################ 6. DEFING SUGAR VARIABLES AND CREATING TABLE 3 STRATIFIED BY CARIES AND AMOUNT OF SUGAR CONSUMPTION ###############
# ############################################################################################################################
library(dplyr)
library(gtsummary)
library(flextable)
#--------------------------------------------------
# 1. Recode servings into numeric values per usual day
#--------------------------------------------------
recode_serving <- function(x) {
  x <- trimws(as.character(x))
  
  dplyr::case_when(
    is.na(x) ~ NA_real_,
    x == "" ~ NA_real_,
    tolower(x) %in% c("unknown", "unk", "don't know", "dont know", "not stated") ~ NA_real_,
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

# helper: row sum, but return NA if all components are missing
sum_if_any <- function(...) {
  mat <- cbind(...)
  out <- rowSums(mat, na.rm = TRUE)
  out[rowSums(!is.na(mat)) == 0] <- NA_real_
  out
}

# helper: count number of cariogenic exposures >0/day
count_if_any <- function(...) {
  mat <- cbind(...)
  out <- rowSums(mat > 0, na.rm = TRUE)
  out[rowSums(!is.na(mat)) == 0] <- NA_real_
  out
}

#--------------------------------------------------
# 2. Create single-food variables
#--------------------------------------------------
data <- data %>%
  mutate(
    fruit_day              = recode_serving(`fruit_serving.factor`),
    juice_day              = recode_serving(`juice_serving.factor`),
    sweetened_drink_day    = recode_serving(`sweetened_drink.factor`),
    diet_drink_day         = recode_serving(`diet_drink.factor`),
    cake_day               = recode_serving(`cake_serving.factor`),
    sugar_day              = recode_serving(`sugar_serving.factor`),
    confectionery_day      = recode_serving(`confectionery_serving.factor`),
    syrups_day             = recode_serving(`syrups_serving.factor`),
    bars_day               = recode_serving(`bars_serving.factor`)
  )

#--------------------------------------------------
# 3. Create combined dietary exposure variables
#--------------------------------------------------
data <- data %>%
  mutate(
    # sugary drinks
    sugary_drinks_day = sum_if_any(
      juice_day,
      sweetened_drink_day
    ),
    
    # sweet snacks / confectionery
    sweet_snacks_day = sum_if_any(
      cake_day,
      confectionery_day,
      bars_day
    ),
    
    # added sugar items
    added_sugar_day = sum_if_any(
      sugar_day,
      syrups_day
    ),
    
    # total sugary/cariogenic items per day
    total_sugary_items_day = sum_if_any(
      juice_day,
      sweetened_drink_day,
      cake_day,
      sugar_day,
      confectionery_day,
      syrups_day,
      bars_day
    ),
    
    # overall cariogenic diet score
    cariogenic_diet_score = total_sugary_items_day,
    
    # proxy for daily sugar exposure frequency:
    # number of cariogenic item types consumed at least once/day
    sugar_exposures_day = count_if_any(
      juice_day,
      sweetened_drink_day,
      cake_day,
      sugar_day,
      confectionery_day,
      syrups_day,
      bars_day
    )
  )

#--------------------------------------------------
# 4. Create grouped categories: 0-1, 2-3, 4+
#--------------------------------------------------
data <- data %>%
  mutate(
    sugary_drinks_cat = case_when(
      is.na(sugary_drinks_day) ~ NA_character_,
      sugary_drinks_day <= 1 ~ "0-1",
      sugary_drinks_day <= 3 ~ "2-3",
      sugary_drinks_day >= 4 ~ "4+"
    ),
    
    sweet_snacks_cat = case_when(
      is.na(sweet_snacks_day) ~ NA_character_,
      sweet_snacks_day <= 1 ~ "0-1",
      sweet_snacks_day <= 3 ~ "2-3",
      sweet_snacks_day >= 4 ~ "4+"
    ),
    
    added_sugar_cat = case_when(
      is.na(added_sugar_day) ~ NA_character_,
      added_sugar_day <= 1 ~ "0-1",
      added_sugar_day <= 3 ~ "2-3",
      added_sugar_day >= 4 ~ "4+"
    ),
    
    total_sugary_items_cat = case_when(
      is.na(total_sugary_items_day) ~ NA_character_,
      total_sugary_items_day <= 1 ~ "0-1",
      total_sugary_items_day <= 3 ~ "2-3",
      total_sugary_items_day >= 4 ~ "4+"
    ),
    
    sugar_exposures_cat = case_when(
      is.na(sugar_exposures_day) ~ NA_character_,
      sugar_exposures_day <= 1 ~ "0-1",
      sugar_exposures_day <= 3 ~ "2-3",
      sugar_exposures_day >= 4 ~ "4+"
    )
  ) %>%
  mutate(
    sugary_drinks_cat = factor(sugary_drinks_cat, levels = c("0-1", "2-3", "4+"), ordered = TRUE),
    sweet_snacks_cat = factor(sweet_snacks_cat, levels = c("0-1", "2-3", "4+"), ordered = TRUE),
    added_sugar_cat = factor(added_sugar_cat, levels = c("0-1", "2-3", "4+"), ordered = TRUE),
    total_sugary_items_cat = factor(total_sugary_items_cat, levels = c("0-1", "2-3", "4+"), ordered = TRUE),
    sugar_exposures_cat = factor(sugar_exposures_cat, levels = c("0-1", "2-3", "4+"), ordered = TRUE)
  )

#--------------------------------------------------
# 5. Check the new variables
#--------------------------------------------------
summary(data[, c(
  "fruit_day",
  "juice_day",
  "sweetened_drink_day",
  "diet_drink_day",
  "cake_day",
  "sugar_day",
  "confectionery_day",
  "syrups_day",
  "bars_day",
  "sugary_drinks_day",
  "sweet_snacks_day",
  "added_sugar_day",
  "total_sugary_items_day",
  "cariogenic_diet_score",
  "sugar_exposures_day",
  "sugary_drinks_cat",
  "sweet_snacks_cat",
  "added_sugar_cat",
  "total_sugary_items_cat",
  "sugar_exposures_cat"
)])


# -----------------------------------
# 1. Make sure caries_exp is ordered
# -----------------------------------
data <- data %>%
  mutate(
    caries_exp = factor(
      caries_exp,
      levels = c("absent", "initial caries", "moderate caries", "extensive caries")
    )
  )

# -----------------------------------
# 2. Select sugar category variables
# -----------------------------------
sugar_cat_vars <- c(
  "sugary_drinks_cat",
  "sweet_snacks_cat",
  "added_sugar_cat",
  "total_sugary_items_cat"
)

# keep only variables that actually exist in data
sugar_cat_vars <- sugar_cat_vars[sugar_cat_vars %in% names(data)]

# -----------------------------------
# 3. Create analysis dataset
# -----------------------------------
table_sugar <- data %>%
  dplyr::filter(!is.na(caries_exp)) %>%
  dplyr::select(caries_exp, dplyr::all_of(sugar_cat_vars))

# -----------------------------------
# 4. Create table
# -----------------------------------
tbl_sugar <- table_sugar %>%
  tbl_summary(
    by = caries_exp,
    statistic = all_categorical() ~ "{n} ({p}%)",
    digits = all_categorical() ~ c(0, 1),
    missing = "ifany"
  ) %>%
  add_overall() %>%
  add_p(
    test = all_categorical() ~ "chisq.test",
    pvalue_fun = ~ style_pvalue(.x, digits = 3)
  ) %>%
  bold_labels() %>%
  modify_header(label ~ "**Sugar category variable**") %>%
  modify_caption("**Sugar categories by caries experience**")

tbl_sugar_data <- as_tibble(tbl_sugar, col_labels = TRUE)
write.csv(tbl_sugar_data, "tbl_sugar_by_caries_exp.csv", row.names = FALSE)

##################################################################################
################ 7.  COUNTING THE NUMBER OF CARIOUS TOOTH IN EACH PARTICIPANT ###############
# ################################################################################

data$caries_number <- apply(data[, 176:207], 1, function(x) {
  x <- trimws(tolower(as.character(x)))
  sum(grepl("^d[1-6]$", x) & !is.na(x))
})

table(data$caries_number)

# ################################################################# 
################ 8.  SPEARMANS CORRELATION ANALYSIS ###############
# #################################################################
library(dplyr)
library(ggplot2)
library(patchwork)

# -----------------------------------
# helper function to format p-values
# -----------------------------------
fmt_p <- function(p) {
  if (is.na(p)) return("NA")
  if (p < 0.001) return("<0.001")
  sprintf("%.3f", p)
}

# -----------------------------------
# helper function to create plot
# -----------------------------------
make_sugar_plot_cor <- function(data, xvar, xlab, plot_title, point_color) {
  
  d <- data %>%
    dplyr::select(caries_number, all_of(xvar)) %>%
    dplyr::filter(!is.na(caries_number), !is.na(.data[[xvar]]))
  
  ct <- cor.test(
    d[[xvar]],
    d$caries_number,
    method = "spearman",
    exact = FALSE
  )
  
  n_obs <- nrow(d)
  rho   <- unname(ct$estimate)
  p_val <- ct$p.value
  
  stat_label <- paste0(
    "n = ", n_obs,
    "\nSpearman rho = ", sprintf("%.2f", rho),
    "\np = ", fmt_p(p_val)
  )
  
  ggplot(d, aes(x = .data[[xvar]], y = caries_number)) +
    geom_jitter(
      width = 0.15, height = 0.15,
      alpha = 0.25, size = 1.8, color = point_color
    ) +
    geom_smooth(
      method = "lm", se = TRUE,
      linewidth = 1.1, color = "#1B6CA8", fill = "#BFD7EA"
    ) +
    annotate(
      "text",
      x = Inf, y = Inf,
      label = stat_label,
      hjust = 1.05, vjust = 1.2,
      size = 3.8
    ) +
    labs(
      x = xlab,
      y = "Number of carious teeth",
      title = plot_title
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5, size = 12),
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "black"),
      panel.grid.minor = element_blank(),
      legend.position = "none"
    )
}

# -----------------------------------
# create the four plots
# -----------------------------------
p_sugary_drinks <- make_sugar_plot_cor(
  data,
  xvar = "sugary_drinks_day",
  xlab = "Sugary drinks per day",
  plot_title = "Sugary drinks",
  point_color = "#1B9E77"
)

p_sweet_snacks <- make_sugar_plot_cor(
  data,
  xvar = "sweet_snacks_day",
  xlab = "Sweet snacks per day",
  plot_title = "Sweet snacks",
  point_color = "#D95F02"
)

p_added_sugar <- make_sugar_plot_cor(
  data,
  xvar = "added_sugar_day",
  xlab = "Added sugar items per day",
  plot_title = "Added sugar",
  point_color = "#7570B3"
)

p_total_sugar <- make_sugar_plot_cor(
  data,
  xvar = "total_sugary_items_day",
  xlab = "Total sugary items per day",
  plot_title = "Total sugar",
  point_color = "#E7298A"
)

combined_plot <- (p_sugary_drinks | p_sweet_snacks) /
  (p_added_sugar | p_total_sugar) +
  plot_annotation(
    title = "Sugar consumption and number of carious teeth",
    theme = theme(
      plot.title = element_text(face = "bold", hjust = 0.5, size = 15)
    )
  )

combined_plot

library(svglite)
# Save as SVG
ggsave(
  filename = "combined_plot.svg",
  plot     = combined_plot,
  device   = "svg",
  width    = 12,      # adjust width in inches
  height   = 8,       # adjust height in inches
  dpi      = 300
)

# -----------------------------------
# CREATING THE CORRELATION TABLE
# -----------------------------------
library(dplyr)
library(purrr)
library(tibble)
library(flextable)
# -----------------------------------
# helper function to format p-values
# -----------------------------------
fmt_p <- function(p) {
  if (is.na(p)) return(NA_character_)
  if (p < 0.001) return("<0.001")
  sprintf("%.3f", p)
}
# -----------------------------------
# variables and labels
# -----------------------------------
sugar_vars <- c(
  "sugary_drinks_day",
  "sweet_snacks_day",
  "added_sugar_day",
  "total_sugary_items_day"
)

sugar_labels <- c(
  sugary_drinks_day       = "Sugary drinks per day",
  sweet_snacks_day        = "Sweet snacks per day",
  added_sugar_day         = "Added sugar items per day",
  total_sugary_items_day  = "Total sugary items per day"
)

# -----------------------------------
# create correlation results table
# -----------------------------------
cor_table <- purrr::map_dfr(sugar_vars, function(v) {
  
  d <- data %>%
    dplyr::select(caries_number, dplyr::all_of(v)) %>%
    dplyr::filter(!is.na(caries_number), !is.na(.data[[v]]))
  
  ct <- suppressWarnings(
    cor.test(
      d[[v]],
      d$caries_number,
      method = "spearman",
      exact = FALSE
    )
  )
  
  tibble::tibble(
    `Sugar consumption variable` = sugar_labels[[v]],
    n = nrow(d),
    `Spearman rho` = round(unname(ct$estimate), 3),
    `p-value` = fmt_p(ct$p.value)
  )
})

cor_table

ft_cor <- cor_table %>%
  flextable() %>%
  set_caption("Spearman correlations between sugar consumption measures and number of carious teeth") %>%
  bold(part = "header") %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "body") %>%
  autofit()

ft_cor

write.csv(cor_table, "sugar_caries_spearman_table.csv", row.names = FALSE)

# ################################################################## #################################################################