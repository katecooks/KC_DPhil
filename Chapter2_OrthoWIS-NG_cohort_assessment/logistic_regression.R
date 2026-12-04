
# Logistic regression for Chapter 2 - predictors of wound infection

library(readxl)
library(dplyr)
library(purrr)
library(tidyr)
library(broom)
library(ggplot2)

# Load data (raw OrthoWIS-NG metadata sheet)
data_path <- "data1_updated_v5.xlsx"

# Fix any date errors I may have missed
parse_date <- function(x) {
  if (is.na(x)) return(NA_character_)
  x <- trimws(x)
  if (x %in% c("not in spreadsheet","No record","?","")) return(NA_character_)
  if (grepl("^[0-9]{4,6}$", x))
    return(as.character(as.Date(as.numeric(x), origin="1899-12-30")))
  if (grepl("^\\d{4}-\\d{2}-\\d{2}", x)) return(substr(x,1,10))
  if (grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x))
    return(as.character(as.Date(x, format="%d/%m/%Y")))
  return(NA_character_)
}

# Set names

df <- read_excel(data_path, col_types = "text")
names(df) <- trimws(names(df))

df <- df %>%
  mutate(
    DOA  = as.Date(map_chr(DOA,  parse_date)),
    DOEX = as.Date(map_chr(DOEX, parse_date)),
    Infection_confirmed_NEW = as.Date(map_chr(Infection_confirmed_NEW, parse_date)),
    Age  = suppressWarnings(as.numeric(Age)),
    LOS  = as.numeric(DOEX - DOA)
  )

# Exclude pre-enrolment patients from regression

df <- df %>% filter(is.na(Infection_classification) |
                    Infection_classification != "Pre-enrolment")

# Create analysis variables 
df <- df %>%
  mutate(
    # Outcome
    infected = as.integer(!is.na(Infection_confirmed_NEW)),

    # Grouped injury mechanism (5 categories)
    inj_group = case_when(
      Injury_mechanism == "Accident"              ~ "Accident",
      Injury_mechanism == "Machete assault"       ~ "Machete assault",
      Injury_mechanism == "Gunshot assault"       ~ "Gunshot assault",
      Injury_mechanism == "Skin and soft tissue"  ~ "Skin and soft tissue",
      Injury_mechanism %in% c("Burn","TBS complication") ~ "Other",
      TRUE ~ NA_character_
    ),
    inj_group = factor(inj_group, levels = c("Accident","Machete assault",
                                              "Gunshot assault",
                                              "Skin and soft tissue","Other")),

    # Grouped body site (3 categories)
    site_group = case_when(
      Body_site_category %in% c("Leg","Tibia","Femur",
                                 "Foot","Ankle")             ~ "Lower limb",
      Body_site_category %in% c("Hand","Arm")               ~ "Upper limb",
      Body_site_category == "Multiple"                       ~ "Multiple",
      TRUE                                                   ~ NA_character_
    ),
    site_group = factor(site_group, levels = c("Lower limb","Upper limb","Multiple")),

    # Surgery 4 categories
    surg_cat4 = case_when(
      Surgery_categorised != "Surgery (skin breach)"  ~ "No surgery",
      Surgical_category   == "Debridement_closure"    ~ "Debridement",
      Surgical_category   %in% c("Internal_device",
                                  "External_device")  ~ "Fixation",
      Surgical_category   == "Amputation_only"        ~ "Amputation",
      TRUE                                            ~ "Debridement"  # fallback
    ),
    surg_cat4 = factor(surg_cat4, levels = c("No surgery","Debridement",
                                              "Fixation","Amputation")),

    # Admittance binary
    admit_community = as.integer(
      grepl("community", tolower(coalesce(Admittance,"")))
    )
  )

# Complete cases 
df_cc <- df %>%
  filter(!is.na(Age), !is.na(LOS), !is.na(inj_group), !is.na(site_group))

message(sprintf("Complete cases: %d (infected: %d, not infected: %d)",
                nrow(df_cc), sum(df_cc$infected), sum(!df_cc$infected)))

# Univariable logistic regression
predictors <- c("Age","LOS","inj_group","site_group","surg_cat4")

uni_results <- lapply(predictors, function(var) {
  formula <- as.formula(paste("infected ~", var))
  fit <- glm(formula, data = df_cc, family = binomial)
  tidy(fit, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(term != "(Intercept)") %>%
    mutate(predictor = var)
}) %>% bind_rows()

message("\nUnivariable results:")
print(uni_results %>%
  select(predictor, term, estimate, conf.low, conf.high, p.value) %>%
  mutate(across(c(estimate,conf.low,conf.high), ~round(.,2)),
         p.value = round(p.value, 3)))

# Multivariable logistic regression 
fit_multi <- glm(
  infected ~ Age + LOS + inj_group + site_group + surg_cat4,
  data   = df_cc,
  family = binomial
)

summary(fit_multi)

multi_results <- tidy(fit_multi, exponentiate = TRUE, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    label = case_when(
      term == "Age"                                    ~ "Age (per year)",
      term == "LOS"                                    ~ "Length of stay (per day)",
      term == "inj_groupMachete assault"               ~ "Injury: Machete assault vs Accident",
      term == "inj_groupGunshot assault"               ~ "Injury: Gunshot assault vs Accident",
      term == "inj_groupSkin and soft tissue"          ~ "Injury: Skin & soft tissue vs Accident",
      term == "inj_groupOther"                         ~ "Injury: Other (burn/TBS) vs Accident",
      term == "site_groupUpper limb"                   ~ "Body site: Upper limb vs Lower limb",
      term == "site_groupMultiple"                     ~ "Body site: Multiple vs Lower limb",
      term == "surg_cat4Debridement"                   ~ "Surgery: Debridement vs No surgery",
      term == "surg_cat4Fixation"                      ~ "Surgery: Fixation vs No surgery",
      term == "surg_cat4Amputation"                    ~ "Surgery: Amputation vs No surgery",
      TRUE                                             ~ term
    )
  )

message("\nMultivariable results:")
print(multi_results %>%
  select(label, estimate, conf.low, conf.high, p.value) %>%
  mutate(across(c(estimate,conf.low,conf.high), ~round(.,2)),
         p.value = round(p.value, 3)))

# Model fit 
message(sprintf("\nResidual deviance: %.1f (null: %.1f)",
                fit_multi$deviance, fit_multi$null.deviance))

# Nagelkerke pseudo R-squared
null_fit <- glm(infected ~ 1, data = df_cc, family = binomial)
n <- nrow(df_cc)
r2_cs <- 1 - exp((fit_multi$deviance - fit_multi$null.deviance)/n)
r2_max <- 1 - exp(-fit_multi$null.deviance/n)
r2_nag <- r2_cs / r2_max
message(sprintf("Nagelkerke R\u00b2: %.3f", r2_nag))

# Forest plot 
# Order labels for plot
label_order <- c(
  "Age (per year)",
  "Length of stay (per day)",
  "Injury: Machete assault vs Accident",
  "Injury: Gunshot assault vs Accident",
  "Injury: Skin & soft tissue vs Accident",
  "Injury: Other (burn/TBS) vs Accident",
  "Body site: Upper limb vs Lower limb",
  "Body site: Multiple vs Lower limb",
  "Surgery: Debridement vs No surgery",
  "Surgery: Fixation vs No surgery",
  "Surgery: Amputation vs No surgery"
)

multi_plot <- multi_results %>%
  mutate(
    label     = factor(label, levels = rev(label_order)),
    sig       = p.value < 0.05,
    p_label   = case_when(
      p.value < 0.001 ~ "p<0.001",
      p.value < 0.01  ~ sprintf("p=%.3f", p.value),
      TRUE            ~ sprintf("p=%.3f", p.value)
    )
  )

p_forest <- ggplot(multi_plot,
       aes(x = estimate, y = label,
           xmin = conf.low, xmax = conf.high,
           colour = sig)) +
  geom_vline(xintercept = 1, linetype = "dashed",
             colour = "grey60", linewidth = 0.5) +
  geom_errorbarh(height = 0.25, linewidth = 0.7) +
  geom_point(size = 3, shape = 18) +
  geom_text(aes(label = sprintf("OR %.2f (%.2f\u2013%.2f)\n%s",
                                 estimate, conf.low, conf.high, p_label)),
            hjust = -0.1, size = 2.8, colour = "grey30") +
  scale_colour_manual(values = c("TRUE" = "#3A7A5C", "FALSE" = "#999999"),
                      guide = "none") +
  scale_x_continuous(
    trans  = "log",
    breaks = c(0.25, 0.5, 1, 2, 4, 8, 16),
    labels = c("0.25","0.5","1","2","4","8","16"),
    limits = c(0.1, 30)
  ) +
  labs(
    x     = "Odds ratio (log scale)",
    y     = NULL,
    title = "Multivariable logistic regression: predictors of wound infection"
  ) +
  theme_classic(base_size = 11) +
  theme(
    axis.text.y        = element_text(size = 10),
    axis.text.x        = element_text(size = 9),
    axis.title.x       = element_text(size = 10),
    plot.title         = element_text(size = 11, face = "bold"),
    panel.grid.major.x = element_line(colour = "grey92", linewidth = 0.3)
  )

ggsave(
  "logistic_regression_forest.pdf",
  plot   = p_forest,
  width  = 10,
  height = 6,
  units  = "in"
)

message("Saved: logistic_regression_forest.pdf")

# Save results tables 
write.csv(uni_results,   "univariable_results.csv",   row.names = FALSE)
write.csv(multi_results, "multivariable_results.csv", row.names = FALSE)
message("Saved: univariable_results.csv, multivariable_results.csv")
