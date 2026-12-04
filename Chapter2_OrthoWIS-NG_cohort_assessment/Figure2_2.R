# The script that does it all
# Just kidding, all it does is make Figure 2.2

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(purrr)
library(patchwork)
library(forcats)
library(ggalluvial)
library(ComplexUpset)

# File path 
data_path <- "data1_updated_v5.xlsx"

# Load and parse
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

df <- read_excel(data_path, col_types = "text")
names(df) <- trimws(names(df))

df <- df %>%
  mutate(
    DOA  = as.Date(map_chr(DOA,  parse_date)),
    DOEX = as.Date(map_chr(DOEX, parse_date)),
    LOS  = as.numeric(DOEX - DOA),
    Age  = suppressWarnings(as.numeric(Age)),
    Infection_confirmed_NEW = as.Date(map_chr(Infection_confirmed_NEW, parse_date)),
    inf_class = case_when(
      Infection_classification == "Pre-enrolment"      ~ "Infected - unclassified",
      Infection_classification == "Hospital-acquired"  ~ "Hospital-acquired",
      Infection_classification == "Community-acquired" ~ "Community-acquired",
      Infection_classification == "Indeterminate"      ~ "Infected - unclassified",
      TRUE                                             ~ "Not infected"
    ),
    inf_class = factor(inf_class, levels = c(
      "Not infected","Community-acquired","Infected - unclassified","Hospital-acquired"
    )),
    inf_class_los = case_when(
      Infection_classification == "Pre-enrolment"      ~ NA_character_,
      Infection_classification == "Hospital-acquired"  ~ "Hospital-\nacquired",
      Infection_classification == "Community-acquired" ~ "Community-\nacquired",
      Infection_classification == "Indeterminate"      ~ "Indeterminate",
      TRUE                                             ~ "Not infected"
    ),
    inf_class_los = factor(inf_class_los, levels = c(
      "Not infected","Community-\nacquired","Indeterminate","Hospital-\nacquired"
    ))
  )

df_enrol <- df %>% filter(is.na(Infection_classification) |
                           Infection_classification != "Pre-enrolment")

# Colour palette 
inf_cols <- c(
  "Not infected"            = "#999999",
  "Community-acquired"      = "#E07B39",
  "Infected - unclassified" = "#E8C0E1",
  "Hospital-acquired"       = "#3A7A5C"
)

inf_class_los_cols <- c(
  "Not infected"          = "#999999",
  "Community-\nacquired"  = "#E07B39",
  "Indeterminate"         = "#E8C0E1",
  "Hospital-\nacquired"   = "#3A7A5C"
)

exit_cols <- c(
  "Discharged"  = "#27AE60", "Transferred" = "#2980B9",
  "Absconded"   = "#F39C12", "Deceased"    = "#C0392B",
  "Unknown"     = "#95A5A6"
)

theme_demo <- theme_classic(base_size = 12) +
  theme(
    plot.title         = element_text(size = 12, face = "bold"),
    axis.text          = element_text(size = 10),
    axis.title         = element_text(size = 11),
    legend.text        = element_text(size = 10),
    legend.title       = element_text(size = 10, face = "bold"),
    panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.3)
  )


# PLOT A: Age

df_age <- df_enrol %>%
  mutate(
    age_cat = case_when(
      Age >= 7  & Age <= 18 ~ "7–18",
      Age >= 19 & Age <= 30 ~ "19–30",
      Age >= 31 & Age <= 42 ~ "31–42",
      Age >= 43 & Age <= 54 ~ "43–54",
      Age >= 55 & Age <= 66 ~ "55–66",
      Age >= 67 & Age <= 78 ~ "67–78",
      Age >= 79 & Age <= 90 ~ "79–90",
      TRUE                  ~ "Unknown"
    ),
    age_cat = factor(age_cat, levels = c(
      "7–18","19–30","31–42","43–54","55–66","67–78","79–90","Unknown"
    ))
  )

pA <- ggplot(df_age, aes(x = age_cat, fill = inf_class)) +
  geom_bar(position = "stack", width = 0.7, colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = inf_cols, name = "Infection classification",
                    na.translate = FALSE) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 85)) +
  labs(x = "Age category", y = "Number of patients", title = "A") +
  theme_demo +
  theme(axis.title.x = element_text(face = "bold"))




# PLOT B: LOS

df_los <- df_enrol %>%
  filter(tolower(trimws(Exit_status)) == "discharged",
         !is.na(LOS), !is.na(inf_class_los))

group_counts_los <- df_los %>%
  count(inf_class_los) %>%
  mutate(label = paste0(inf_class_los, "\n(n=", n, ")"),
         label = factor(label, levels = paste0(
           levels(inf_class_los),
           "\n(n=", n[match(levels(inf_class_los), inf_class_los)], ")")))

df_los <- df_los %>%
  left_join(group_counts_los %>% select(inf_class_los, label), by = "inf_class_los") %>%
  mutate(label = factor(label, levels = levels(group_counts_los$label)))

pB <- ggplot(df_los, aes(x = label, y = LOS,
                          fill = inf_class_los, colour = inf_class_los)) +
  geom_violin(alpha = 0.3, trim = TRUE, scale = "width", linewidth = 0.4) +
  geom_boxplot(width = 0.15, outlier.shape = NA, alpha = 0.8,
               linewidth = 0.5, colour = "grey30") +
  geom_jitter(width = 0.08, size = 1.0, alpha = 0.5, shape = 16) +
  scale_fill_manual(values = inf_class_los_cols,   guide = "none") +
  scale_colour_manual(values = inf_class_los_cols, guide = "none") +
  scale_y_continuous(breaks = seq(0, 250, 50), limits = c(0, 255),
                     expand = c(0.02, 0)) +
  labs(x = NULL, y = "Length of stay (days)", title = "B") +
  theme_demo +
  theme(axis.text.x = element_text(size = 10, lineheight = 1.1))



# PLOT C: Exit status

df_exit <- df_enrol %>%
  mutate(
    exit_clean = case_when(
      grepl("discharg",          tolower(Exit_status)) ~ "Discharged",
      grepl("transfer",          tolower(Exit_status)) ~ "Transferred",
      grepl("abscond",           tolower(Exit_status)) ~ "Absconded",
      grepl("deceas|died|death", tolower(Exit_status)) ~ "Deceased",
      TRUE                                             ~ "Unknown"
    ),
    exit_clean = factor(exit_clean,
      levels = c("Discharged","Transferred","Absconded","Deceased","Unknown"))
  )

pC <- ggplot(df_exit, aes(x = exit_clean, fill = exit_clean)) +
  geom_bar(width = 0.7, colour = "white", linewidth = 0.3) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.4, size = 3, fontface = "bold") +
  scale_fill_manual(values = exit_cols, guide = "none") +
  scale_y_continuous(expand = c(0, 0), limits = c(0, 195)) +
  labs(x = "Exit status", y = "Number of patients", title = "C") +
  theme_demo



# PLOT D: Sankey — Injury mechanism -> Body site

df_sankey <- df %>%
  filter(
    !is.na(Injury_mechanism), trimws(coalesce(Injury_mechanism,"")) != "",
    Injury_mechanism != "NA",
    !is.na(Body_site_category), trimws(coalesce(Body_site_category,"")) != "",
    Body_site_category != "NA"
  ) %>%
  mutate(
    inf_status = case_when(
      Infection_classification == "Hospital-acquired"                   ~ "Hospital-acquired",
      Infection_classification == "Community-acquired"                  ~ "Community-acquired",
      Infection_classification %in% c("Indeterminate","Pre-enrolment") ~ "Infected - unclassified",
      TRUE                                                              ~ "Not infected"
    ),
    inf_status = factor(inf_status, levels = c(
      "Not infected","Community-acquired","Infected - unclassified","Hospital-acquired"
    )),
    Injury_mechanism = factor(trimws(Injury_mechanism),
      levels = c("Accident","Machete assault","Skin and soft tissue",
                 "Gunshot assault","Burn","TBS complication")),
    Body_site_category = factor(trimws(Body_site_category),
      levels = c("Leg","Tibia","Femur","Foot","Ankle","Multiple","Hand","Arm"))
  ) %>%
  filter(!is.na(inf_status), !is.na(Injury_mechanism), !is.na(Body_site_category)) %>%
  group_by(Injury_mechanism, Body_site_category, inf_status) %>%
  summarise(n = n(), .groups = "drop")

pD <- ggplot(df_sankey,
       aes(axis1 = Injury_mechanism, axis2 = Body_site_category,
           y = n, fill = inf_status)) +
  geom_alluvium(alpha = 0.75, width = 1/3, knot.pos = 0.4) +
  geom_stratum(width = 1/3, fill = "grey92", colour = "grey60", linewidth = 0.4) +
  geom_text(stat = "stratum",
            aes(label = after_stat(paste0(stratum, " (", count, ")"))),
            size = 3.5, fontface = "plain", colour = "grey20") +
  scale_fill_manual(values = inf_cols, name = "Infection classification",
                    na.value = NA, na.translate = FALSE) +
  scale_x_discrete(limits = c("Injury_mechanism","Body_site_category"),
                   labels = c("Injury mechanism","Body site"),
                   expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  coord_cartesian(xlim = c(1 - 1/3/2 - 0.05, 2 + 1/3/2 + 0.05), clip = "off") +
  labs(y = "Number of patients", title = "D") +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x        = element_text(size = 12, face = "bold"),
    axis.text.y        = element_text(size = 10),
    axis.title.x       = element_blank(),
    axis.title.y       = element_text(size = 11, face = "bold"),
    legend.position    = "none",
    panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.3),
    plot.title         = element_text(size = 12, face = "bold")
  )




# PLOT E: UpSet

has_kw <- function(val, keywords) {
  if (is.na(val)) return(0L)
  v <- tolower(val)
  if (any(sapply(keywords, function(k) grepl(k, v, fixed=TRUE)))) 1L else 0L
}

kw_deb <- c("debrid","debdrid")
kw_int <- c("k.wire","k wire","k-wire","kware","kwire","k. wire","k.ware","k. ware",
            "knee ware","orif","open reduction","internal fixation","stermin",
            "circlage","cyclage","ankle fixation","ankle reconstruction","transradius",
            "osteoclasis","arthrotomy","wire fixation","pin fixation")
kw_ext <- c("external device","external fixation","skeletal traction",
            "htst","ltst","l.t.s.t","bilateral external")
kw_amp <- c("amputat","a/k","a.k amputation","b/k","b/e","above knee amputation",
            "below knee amputation","below elbow amputation","a.k.a","a.k amp")
kw_ten <- c("tendon","tandon","repair","extensor","exploration","excision",
            "biopsy","fibulectomy","deglov")
kw_id  <- c("incision","drainage","i&d","l&d","inciscion","drainaige")

df_surg <- df %>%
  filter(Surgery_categorised == "Surgery (skin breach)") %>%
  mutate(
    Debridement       = sapply(Surgery_details, has_kw, kw_deb),
    Internal_fixation = sapply(Surgery_details, has_kw, kw_int),
    External_fixation = sapply(Surgery_details, has_kw, kw_ext),
    Amputation        = sapply(Surgery_details, has_kw, kw_amp),
    Tendon_soft       = sapply(Surgery_details, has_kw, kw_ten),
    Incision_drainage = sapply(Surgery_details, has_kw, kw_id),
    Debridement = case_when(
      Debridement==0 & Internal_fixation==0 & External_fixation==0 &
        Amputation==0 & Tendon_soft==0 & Incision_drainage==0 &
        grepl("Debridement", coalesce(Surgical_category,""), ignore.case=TRUE) ~ 1L,
      TRUE ~ Debridement),
    Internal_fixation = case_when(
      Debridement==0 & Internal_fixation==0 & External_fixation==0 &
        Amputation==0 & Tendon_soft==0 & Incision_drainage==0 &
        grepl("Internal", coalesce(Surgical_category,""), ignore.case=TRUE) ~ 1L,
      TRUE ~ Internal_fixation),
    External_fixation = case_when(
      Debridement==0 & Internal_fixation==0 & External_fixation==0 &
        Amputation==0 & Tendon_soft==0 & Incision_drainage==0 &
        grepl("External", coalesce(Surgical_category,""), ignore.case=TRUE) ~ 1L,
      TRUE ~ External_fixation),
    Amputation = case_when(
      Debridement==0 & Internal_fixation==0 & External_fixation==0 &
        Amputation==0 & Tendon_soft==0 & Incision_drainage==0 &
        grepl("Amputation", coalesce(Surgical_category,""), ignore.case=TRUE) ~ 1L,
      TRUE ~ Amputation),
    Debridement = if_else(
      (External_fixation==1L | Internal_fixation==1L) &
        Debridement==0L & !(as.integer(Patient)==21),
      1L, Debridement),
    inf_status = case_when(
      Infection_classification == "Hospital-acquired"                   ~ "Hospital-acquired",
      Infection_classification == "Community-acquired"                  ~ "Community-acquired",
      Infection_classification %in% c("Indeterminate","Pre-enrolment") ~ "Infected - unclassified",
      TRUE                                                              ~ "Not infected"
    ),
    inf_status = factor(inf_status, levels = c(
      "Not infected","Community-acquired","Infected - unclassified","Hospital-acquired"
    ))
  ) %>%
  rename(
    `Debridement`         = Debridement,
    `Internal fixation`   = Internal_fixation,
    `External fixation`   = External_fixation,
    `Amputation`          = Amputation,
    `Tendon/soft tissue`  = Tendon_soft,
    `Incision & drainage` = Incision_drainage
  ) %>%
  select(Patient, inf_status, `Debridement`, `Internal fixation`,
         `External fixation`, `Amputation`, `Tendon/soft tissue`,
         `Incision & drainage`) %>%
  as.data.frame()

proc_cols <- c("Debridement","Internal fixation","External fixation",
               "Amputation","Tendon/soft tissue","Incision & drainage")

pE <- upset(
  df_surg,
  intersect             = proc_cols,
  sort_sets             = "ascending",
  sort_intersections_by = "cardinality",
  base_annotations = list(
    "Number of patients" = intersection_size(
      bar_number_threshold = 1,
      text    = list(size = 3.5),
      mapping = aes(fill = inf_status)
    ) +
      scale_fill_manual(values = inf_cols, name = "Infection classification",
                        na.value = NA, na.translate = FALSE) +
      theme(legend.position  = "none")
  ),
  set_sizes = (
    upset_set_size(
      geom   = geom_bar(fill = "black"),
      filter_intersections = FALSE
    )
  ),
  themes = upset_modify_themes(list(
    "intersections_matrix" = theme(
      text         = element_text(size = 11),
      axis.text.x  = element_blank(),
      axis.ticks.x = element_blank(),
      axis.title.x = element_blank()
    ),
    "overall_sizes" = theme(
      text         = element_text(size = 10),
      axis.title.y = element_blank()
    ),
    "Number of patients" = theme(
      axis.title.y = element_text(size = 11),
      axis.text.y  = element_text(size = 10),
      axis.text.x  = element_blank(),
      axis.ticks.x = element_blank()
    )
  ))
)

# Add D label and "Surgical group" label via cowplot
pD_upset <- cowplot::ggdraw(pE) +
  cowplot::draw_label("D", x = 0.01, y = 0.98,
                      hjust = 0, vjust = 1,
                      size = 12, fontface = "bold") +
  cowplot::draw_label("Surgical group", x = 0.62, y = 0.01,
                      hjust = 0.5, vjust = 0,
                      size = 10, fontface = "bold")


# COMBINE

library(cowplot)

# Remove legend from A and B
pA_noleg <- pA + theme(legend.position = "none")
pB_noleg <- pB

# Extract shared legend
leg <- cowplot::get_legend(pA + theme(legend.position = "bottom"))

# Relabel plots
pC_sankey <- pD + labs(title = "C")
# pD_upset already built with D label above

# Row 1: A and B side by side
row1 <- plot_grid(pA_noleg, pB_noleg,
                  nrow = 1, rel_widths = c(1, 1))

# Legend row
leg_row <- plot_grid(leg)

# Row 2: Sankey full width
row2 <- plot_grid(pC_sankey)

# Row 3: UpSet full width
row3 <- plot_grid(pD_upset)

final <- plot_grid(
  row1,
  leg_row,
  row2,
  row3,
  ncol        = 1,
  rel_heights = c(1.1, 0.12, 1.1, 1.3)
)

ggsave(
  "combined_panel2.pdf",
  plot   = final,
  width  = 12,
  height = 16,
  units  = "in"
)
message("Saved: Fig2_2_combined_panel.pdf")
