# ============================================================
# Brassica N x Heatwave Experiment -- Flowering Phenology
# Reads Daily Floral Log from master Excel sheet
# Produces: (1) mean flowers/day line plot
#           (2) decline threshold table (25/50/75/90/100%)
#           (3) cumulative flowers per plant table
# ============================================================

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(gt)

# ------------------------------------------------------------
# 1. LOAD DATA
# ------------------------------------------------------------

FILE  <- "C:/Users/bunch/OneDrive - The Pennsylvania State University/Growth Chamber Study 2026/N_Heatwave_Datasheet_v2 March 2026.xlsx"
SHEET <- "Daily Floral Log"

raw <- read_excel(FILE, sheet = SHEET, skip = 2, col_names = TRUE)

# Keep only the 11 data columns; drop any overflow columns Excel exported
raw <- raw[, 1:11]

names(raw) <- c("Date", "Exp_Day", "Plant_ID", "Treatment", "N_Level",
                "First_Bud", "First_Flower", "Open_Flowers",
                "Floral_Area", "Observer", "Notes")

# ------------------------------------------------------------
# 2. CLEANING
# ------------------------------------------------------------

df <- raw %>%
  filter(!is.na(Plant_ID)) %>%
  mutate(
    Plant_ID     = str_trim(str_remove_all(Plant_ID, "`")),
    Treatment    = str_trim(Treatment),
    N_Level      = as.numeric(N_Level),
    Exp_Day      = as.numeric(Exp_Day),
    Open_Flowers = as.numeric(Open_Flowers),
    Open_Flowers = replace_na(Open_Flowers, 0)
  ) %>%
  filter(!is.na(Exp_Day))

# --- Known data-quality fixes ---

# Day 17: CLN-01 to CLN-05 mislabelled Treatment = H -> C
df <- df %>%
  mutate(Treatment = case_when(
    Exp_Day == 17 & Plant_ID %in% paste0("CLN-0", 1:5) ~ "C",
    TRUE ~ Treatment
  ))

# Day 20: CHN-11 mislabelled Treatment = H -> C
df <- df %>%
  mutate(Treatment = case_when(
    Exp_Day == 20 & Plant_ID == "CHN-11" ~ "C",
    TRUE ~ Treatment
  ))

# Days 24/29: CLN/CMN/CHN rows with Treatment = H -> C
df <- df %>%
  mutate(Treatment = case_when(
    Exp_Day %in% c(24, 29) &
      str_starts(Plant_ID, "C") &
      Treatment == "H" ~ "C",
    TRUE ~ Treatment
  ))

# Day 31: HKN-01 typo -> HLN-01; CHN rows with N_Level = 3 -> 8
df <- df %>%
  mutate(
    Plant_ID = if_else(Exp_Day == 31 & Plant_ID == "HKN-01", "HLN-01", Plant_ID),
    N_Level  = case_when(
      Exp_Day == 31 & str_starts(Plant_ID, "CHN") & N_Level == 3 ~ 8,
      TRUE ~ N_Level
    )
  )

# Day 34: duplicate CLN-06 -> keep first entry (= 2)
df <- df %>%
  group_by(Exp_Day, Plant_ID) %>%
  slice(1) %>%
  ungroup()

# Day 35: duplicate CLN-04 -> keep first entry (= 1)
# (already handled by the slice(1) above)

# Day 15: HMN-10 and HMN-11 labelled H High N -> treat as HHN-10/11
df <- df %>%
  mutate(
    Plant_ID = case_when(
      Exp_Day == 15 & Plant_ID == "HMN-10" & N_Level == 8 ~ "HHN-10",
      Exp_Day == 15 & Plant_ID == "HMN-11" & N_Level == 8 ~ "HHN-11",
      TRUE ~ Plant_ID
    )
  )

# Drop CHN-12 (data entry artifact -- plant did not exist)
df <- df %>% filter(Plant_ID != "CHN-12")

# Derive group label from Plant_ID prefix
df <- df %>%
  mutate(
    Group = case_when(
      str_starts(Plant_ID, "HLN") ~ "H Low N",
      str_starts(Plant_ID, "HMN") ~ "H Med N",
      str_starts(Plant_ID, "HHN") ~ "H High N",
      str_starts(Plant_ID, "CLN") ~ "C Low N",
      str_starts(Plant_ID, "CMN") ~ "C Med N",
      str_starts(Plant_ID, "CHN") ~ "C High N",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Group))

# Group factor order
group_levels <- c("H Low N", "H Med N", "H High N",
                  "C Low N", "C Med N", "C High N")
group_colors <- c("H Low N"  = "#378ADD",
                  "H Med N"  = "#5BA8F5",
                  "H High N" = "#A8D0F7",
                  "C Low N"  = "#1D9E75",
                  "C Med N"  = "#3DC99A",
                  "C High N" = "#A8E8CF")

df <- df %>% mutate(Group = factor(Group, levels = group_levels))

# Group sizes (n per group)
group_n <- df %>%
  group_by(Group) %>%
  summarise(n = n_distinct(Plant_ID), .groups = "drop")

# ------------------------------------------------------------
# 3. MEAN FLOWERS PER DAY (line plot)
# ------------------------------------------------------------

mean_daily <- df %>%
  group_by(Group, Exp_Day) %>%
  summarise(
    mean_flowers = mean(Open_Flowers, na.rm = TRUE),
    .groups = "drop"
  )

group_shapes <- c("H Low N"  = 16,   # filled circle
                  "H Med N"  = 17,   # filled triangle
                  "H High N" = 15,   # filled square
                  "C Low N"  = 16,   # open circle
                  "C Med N"  = 17,   # open triangle
                  "C High N" = 15)   # open square

p_mean <- ggplot(mean_daily, aes(x = Exp_Day, y = mean_flowers,
                                 color = Group, group = Group,
                                 shape = Group)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  scale_color_manual(values = group_colors) +
  scale_shape_manual(values = group_shapes) +
  scale_x_continuous(breaks = sort(unique(df$Exp_Day))) +
  labs(
    title = "Mean open flowers per plant per day",
    x = "Experiment day",
    y = "Mean open flowers",
    color = NULL,
    shape = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position  = "bottom",
    panel.grid.minor = element_blank(),
    axis.text.x      = element_text(angle = 45, hjust = 1)
  )
print(p_mean)

# ------------------------------------------------------------
# 4. DECLINE THRESHOLD TABLE (25 / 50 / 75 / 90 / 100%)
# ------------------------------------------------------------

# Helper: bounceback-corrected threshold day
# Returns the first day the mean is <= thresh after the last day
# it exceeds thresh (i.e. sustained decline, not transient dip).
sustained_threshold <- function(days, means, peak_idx, thresh) {
  post   <- seq_along(days)[seq_along(days) > peak_idx]
  if (length(post) == 0) return(NA_integer_)
  last_above <- max(c(0, post[means[post] > thresh]))
  candidates <- post[post > last_above & means[post] <= thresh]
  if (length(candidates) == 0) return(NA_integer_)
  days[min(candidates)]
}

threshold_rows <- lapply(group_levels, function(g) {
  d <- mean_daily %>% filter(Group == g) %>% arrange(Exp_Day)
  if (nrow(d) == 0) return(NULL)
  peak_val <- max(d$mean_flowers)
  peak_idx <- which.max(d$mean_flowers)
  peak_day <- d$Exp_Day[peak_idx]
  ff_day   <- min(df$Exp_Day[df$Group == g & df$Open_Flowers > 0], na.rm = TRUE)
  days  <- d$Exp_Day
  means <- d$mean_flowers
  tibble(
    Group      = g,
    n          = group_n$n[group_n$Group == g],
    First_flower = ff_day,
    Peak_day   = peak_day,
    Peak_mean  = round(peak_val, 2),
    `25% below` = sustained_threshold(days, means, peak_idx, peak_val * 0.75),
    `50% below` = sustained_threshold(days, means, peak_idx, peak_val * 0.50),
    `75% below` = sustained_threshold(days, means, peak_idx, peak_val * 0.25),
    `90% below` = sustained_threshold(days, means, peak_idx, peak_val * 0.10),
    `100% done` = sustained_threshold(days, means, peak_idx, 0)
  )
})

thresh_tbl <- bind_rows(threshold_rows) %>%
  mutate(across(c(`25% below`, `50% below`, `75% below`,
                  `90% below`, `100% done`),
                ~ if_else(is.na(.), "not yet", paste0("Day ", .))))

thresh_tbl %>%
  gt() %>%
  tab_header(title = "Mean abundance decline thresholds)") %>%
  fmt_number(columns = Peak_mean, decimals = 2) %>%
  cols_label(
    First_flower = "First flower",
    Peak_day     = "Peak day",
    Peak_mean    = "Peak mean"
  )

# ------------------------------------------------------------
# 5. CUMULATIVE FLOWERS PER PLANT TABLE
# ------------------------------------------------------------

cumulative <- df %>%
  group_by(Group, Plant_ID) %>%
  summarise(total = sum(Open_Flowers, na.rm = TRUE), .groups = "drop") %>%
  group_by(Group) %>%
  summarise(
    n              = n(),
    Group_total    = sum(total),
    Mean_per_plant = round(mean(total), 1),
    .groups        = "drop"
  ) %>%
  mutate(Group = factor(Group, levels = group_levels)) %>%
  arrange(Group)

cumulative %>%
  gt() %>%
  tab_header(title = "Cumulative flowers per plant (Days 13–36)") %>%
  cols_label(
    Group_total    = "Group total",
    Mean_per_plant = "Mean per plant"
  )


# ============================================================
# Brassica N x Heatwave -- Vegetative Growth Analysis
# Sheet: Master Data
# Measurements: Height (cm) and Leaf number at 6 timepoints
# ============================================================

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(gt)

FILE  <- "C:/Users/bunch/OneDrive - The Pennsylvania State University/Growth Chamber Study 2026/N_Heatwave_Datasheet_v2 March 2026.xlsx"
SHEET <- "Master Data"

# ------------------------------------------------------------
# 1. LOAD -- skip the 4-row header block, no col_names
# ------------------------------------------------------------

raw <- read_excel(FILE, sheet = SHEET, skip = 3, col_names = FALSE)

# Keep only the 20 data columns we need (A:T based on screenshot)
# Col 1=Plant_ID, 2=Treatment, 3=N_Level, 4=Rep
# Then pairs: Day5(5,6), Day10(7,8), Day15(9,10),
#             Day20(11,12), Day25(13,14), Day30(15,16),
#             Day35(17,18), Day40(19,20)
raw <- raw[, 1:20]

names(raw) <- c(
  "Plant_ID", "Treatment", "N_Level", "Rep",
  "Ht_D5",  "Lv_D5",
  "Ht_D10", "Lv_D10",
  "Ht_D15", "Lv_D15",
  "Ht_D20", "Lv_D20",
  "Ht_D25", "Lv_D25",
  "Ht_D30", "Lv_D30",
  "Ht_D35", "Lv_D35",
  "Ht_D40", "Lv_D40"
)

# ------------------------------------------------------------
# 2. CLEAN
# ------------------------------------------------------------

df <- raw %>%
  # Drop header rows that snuck through (Plant_ID == "Plant ID" etc)
  filter(!is.na(Plant_ID), !Plant_ID %in% c("Plant ID", "Plant IDs")) %>%
  mutate(
    Plant_ID  = str_trim(Plant_ID),
    Treatment = str_trim(Treatment),
    N_Level   = str_trim(N_Level),
    Rep       = as.numeric(Rep),
    # Replace "DEAD" and blank with NA, then coerce to numeric
    across(starts_with("Ht_") | starts_with("Lv_"),
           ~ as.numeric(na_if(str_trim(as.character(.)), "DEAD")))
  ) %>%
  filter(!is.na(Plant_ID)) %>%
  mutate(
    Group = case_when(
      str_starts(Plant_ID, "HLN") ~ "H Low N",
      str_starts(Plant_ID, "HMN") ~ "H Med N",
      str_starts(Plant_ID, "HHN") ~ "H High N",
      str_starts(Plant_ID, "CLN") ~ "C Low N",
      str_starts(Plant_ID, "CMN") ~ "C Med N",
      str_starts(Plant_ID, "CHN") ~ "C High N",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Group))

group_levels <- c("H Low N", "H Med N", "H High N",
                  "C Low N", "C Med N", "C High N")
group_colors <- c("H Low N"  = "#378ADD", "H Med N"  = "#5BA8F5",
                  "H High N" = "#A8D0F7", "C Low N"  = "#1D9E75",
                  "C Med N"  = "#3DC99A", "C High N" = "#A8E8CF")
group_shapes <- c("H Low N"  = 16, "H Med N"  = 17, "H High N" = 15,
                  "C Low N"  = 21, "C Med N"  = 24, "C High N" = 22)

df <- df %>% mutate(Group = factor(Group, levels = group_levels))

# ------------------------------------------------------------
# 3. PIVOT TO LONG FORMAT
# ------------------------------------------------------------

long <- df %>%
  pivot_longer(
    cols      = matches("^(Ht|Lv)_D"),
    names_to  = c("Metric", "Day"),
    names_pattern = "(Ht|Lv)_D(\\d+)",
    values_to = "Value"
  ) %>%
  mutate(
    Day    = as.numeric(Day),
    Metric = recode(Metric, "Ht" = "Height (cm)", "Lv" = "Leaf number")
  )

# ------------------------------------------------------------
# 4. MEAN PER GROUP PER DAY
# ------------------------------------------------------------

mean_veg <- long %>%
  group_by(Group, Day, Metric) %>%
  summarise(
    mean_val = mean(Value, na.rm = TRUE),
    se_val   = sd(Value, na.rm = TRUE) / sqrt(sum(!is.na(Value))),
    n        = sum(!is.na(Value)),
    .groups  = "drop"
  )

# ------------------------------------------------------------
# 5. PLOTS
# ------------------------------------------------------------

plot_veg <- function(metric_label) {
  ggplot(
    mean_veg %>% filter(Metric == metric_label),
    aes(x = Day, y = mean_val, color = Group, shape = Group, group = Group)
  ) +
    geom_line(linewidth = 0.9) +
    geom_point(size = 2.5) +
    geom_errorbar(aes(ymin = mean_val - se_val,
                      ymax = mean_val + se_val),
                  width = 0.5, linewidth = 0.5) +
    scale_color_manual(values = group_colors) +
    scale_shape_manual(values = group_shapes) +
    scale_x_continuous(breaks = sort(unique(mean_veg$Day))) +
    labs(
      title  = paste("Mean", metric_label, "over time"),
      x      = "Experiment day",
      y      = metric_label,
      color  = NULL,
      shape  = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      legend.position  = "bottom",
      panel.grid.minor = element_blank(),
      axis.text.x      = element_text(angle = 45, hjust = 1)
    )
}

p_height <- plot_veg("Height (cm)")
p_leaves <- plot_veg("Leaf number")

print(p_height)
print(p_leaves)

# ------------------------------------------------------------
# 6. MORTALITY TABLE (plants that went DEAD)
# ------------------------------------------------------------

# A plant is "dead" if it has NA for Ht at Day 40
mortality <- df %>%
  mutate(Dead = is.na(Ht_D40)) %>%
  group_by(Group) %>%
  summarise(
    n        = n(),
    n_dead   = sum(Dead),
    pct_dead = round(100 * mean(Dead), 1),
    .groups  = "drop"
  )

mortality %>%
  gt() %>%
  tab_header(title = "Plant mortality by Day 40") %>%
  cols_label(n_dead = "# dead", pct_dead = "% dead")

# ------------------------------------------------------------
# 7. FINAL SIZE SUMMARY TABLE (Day 40 survivors)
# ------------------------------------------------------------

final_size <- df %>%
  filter(!is.na(Ht_D40)) %>%
  group_by(Group) %>%
  summarise(
    n               = n(),
    Mean_height_cm  = round(mean(Ht_D40, na.rm = TRUE), 1),
    SE_height       = round(sd(Ht_D40, na.rm = TRUE) / sqrt(n()), 2),
    Mean_leaves     = round(mean(Lv_D40, na.rm = TRUE), 1),
    SE_leaves       = round(sd(Lv_D40, na.rm = TRUE) / sqrt(n()), 2),
    .groups = "drop"
  )

final_size %>%
  gt() %>%
  tab_header(title = "Final vegetative size — Day 40 survivors") %>%
  cols_label(
    Mean_height_cm = "Mean ht (cm)", SE_height   = "±SE",
    Mean_leaves    = "Mean leaves",  SE_leaves   = "±SE"
  )