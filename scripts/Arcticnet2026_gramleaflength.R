##################################################
### Visualizing Gram Leaf Length for ArcticNet ###
###            Dec 1, 2026                     ###
##################################################

source(file.path("scripts","00_packages.R")) # load the packages listed in the 00_packages.R file under scripts
# ==============================================================================
# IMPORT DATA ####
# ==============================================================================
#Import cleaned above ground data from 2026
leaflg26 <- read_csv("data/2026_leaflength_clean.csv") ##import cleaned leaf length file
canopy26 <- read_csv("data/2026_canopyheight_clean.csv", ##import cleaned leaf length file
                     col_types = cols(qne_species = col_character())) # read species columns as character, since it is reading it as lgl

#Import cleaned above ground data from 2025
gramleaf25 <- read_csv("data/2025_gramleaflength_clean.csv")%>% ##import cleaned leaf length file
  rename(length_cm = avg_height_cm)
head(gramleaf25)


#import 2026 long leaf data
long26 <-read_csv("raw_data/2026/long_leaf_measurements_2026_11_10.csv", 
                  skip = 2, #skip the first 2 rows since they include metadata
                  na = c("", "NA", "N/A", "na", "n/a", "NaN", "-", "#N/A", " "), #write all of these variations as na
                  col_types = cols(.default = col_character()), #read everything as text so typos like "0,32" or "o.40" are not lost
                  name_repair = tolower)%>%  #change heading names to lowercase
  mutate(
    monolith_id = str_pad(monolith_id, width = 2, side = "left", pad = "0"), #make sure all monolith IDs are two digits
    date      = dmy(date)                       # read date as date (YYYYMMDD)
    )
names(long26)

# ==============================================================================
# Quick clean long leaf data. 
# ==============================================================================
# Add treatment to the data
# Monolith treatments #
treatments<- tibble(
  monolith_id = c("M_01", "M_02", "M_03", "M_04", "M_05", "M_06", "M_07", "M_08", "M_09", "M_10", 
                  "M_11", "M_12", "M_13", "M_14", "M_15", "M_16", "M_17", "M_18", "M_19", "M_20", "M_21"),
  treatment = c("ext", "hw", "hw", "con", "con", "ext", "ext", "ext", "con", "ext", 
                "hw", "hw", "hw", "con", "con", "ext", "con", "ext", "hw", "con", "hw")
)

long26 <-long26 %>%
  left_join(treatments, by = "monolith_id")

# Add simulated date and experimental day to data for easier comparison to other years # 
actual_start    <- as.Date("2026-07-17")
simulated_start <- as.Date("2026-05-24") # this is the date that we were simulating the light and temp conditions for. Year is arbitrary.

long26_c <- long26 %>%
  mutate(
    exp_day = as.numeric(date - actual_start) + 1, #calculate the experimental day.
    sim_date = simulated_start + (date - actual_start) #calculate the simulated date
  )

head(long26_c)

## take only the longest graminoid leaves from each monolith
long_gram<- long26_c %>%
  pivot_longer(
    cols = matches("^longl[123]_(cm|func)$"),
    names_to = c("leaf_id", ".value"),
    names_pattern = "longl(\\d)_(cm|func)"
  ) %>%
  mutate(length_cm = as.numeric(cm)) %>%
  filter(func == "graminoid", !is.na(length_cm)) %>%
  group_by(date, sim_date, exp_day, monolith_id, treatment) %>%
  slice_max(length_cm, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(year = "2026") %>%
  select(date, sim_date, exp_day, monolith_id, treatment, length_cm, year, leaf_id)

long_gram_avg <- long_gram %>%
  group_by(treatment, exp_day) %>%
  summarise(
    mean_len = mean(length_cm, na.rm = TRUE),
    se_len   = sd(length_cm, na.rm = TRUE) / sqrt(sum(!is.na(length_cm))),
    n        = sum(!is.na(length_cm)),
    .groups  = "drop"
  )

# ==============================================================================
# Quick clean 2026 leaf length data. 
# ==============================================================================
# Keep only pots that have graminoids
keep_monoliths <- unique(long_gram$monolith_id)

# Per monolith, per date: mean / max / min across the three leaves
leaf_stats <- leaflg26 %>%
  filter(fxl_group == "graminoid") %>%       
  mutate(
    treatment = factor(treatment, levels = c("con", "hw", "ext")),
    mean_l = rowMeans(across(c(l1, l2, l3)), na.rm = TRUE),
    max_l  = pmax(l1, l2, l3, na.rm = TRUE),
    min_l  = pmin(l1, l2, l3, na.rm = TRUE)
  ) %>%
  filter(!is.na(mean_l))

leaf_cum <- leaf_stats %>%
  arrange(monolith_id, exp_day) %>%
  group_by(monolith_id) %>%
  mutate(
    mean_l_cum = cummax(mean_l),
    max_l_cum  = cummax(max_l),
    min_l_cum  = cummax(min_l)
  ) %>%
  ungroup() %>%
  select(exp_day, date, sim_date, monolith_id, treatment, fxl_group, mean_l_cum ,
         max_l_cum, min_l_cum)%>%
  filter(between(exp_day, 70, 108))

leaf_cum_trt <- leaf_cum %>%
  group_by(treatment, exp_day) %>%
  summarise(
    mean_l = mean(mean_l_cum, na.rm = TRUE),
    max_l  = mean(max_l_cum,  na.rm = TRUE),
    n      = n(),
    .groups = "drop"
  )

# ==============================================================================
# Quick clean 2025 leaf length data. 
# ==============================================================================
# Keep only pots that have graminoids
keep_monoliths <- unique(long_gram$monolith_id)

# Per monolith, per date: mean / max / min across the three leaves
leaf_stats <- gramleaf25 %>%
  mutate(
    treatment = factor(treatment, levels = c("con", "hw", "ext")),
    mean_l = rowMeans(across(c(l1, l2, l3)), na.rm = TRUE),
    max_l  = pmax(l1, l2, l3, na.rm = TRUE),
    min_l  = pmin(l1, l2, l3, na.rm = TRUE)
  ) %>%
  filter(!is.na(mean_l))

leaf_cum <- leaf_stats %>%
  arrange(monolith_id, exp_day) %>%
  group_by(monolith_id) %>%
  mutate(
    mean_l_cum = cummax(mean_l),
    max_l_cum  = cummax(max_l),
    min_l_cum  = cummax(min_l)
  ) %>%
  ungroup() %>%
  select(exp_day, date, sim_date, monolith_id, treatment, fxl_group, mean_l_cum ,
         max_l_cum, min_l_cum)%>%
  filter(between(exp_day, 70, 108))

leaf_cum_trt <- leaf_cum %>%
  group_by(treatment, exp_day) %>%
  summarise(
    mean_l = mean(mean_l_cum, na.rm = TRUE),
    max_l  = mean(max_l_cum,  na.rm = TRUE),
    n      = n(),
    .groups = "drop"
  )


# ==============================================================================
# Combine with 2025 
# ==============================================================================



##################################################################################
# VISUALIZATIONS
##################################################################################
treatment_cols <- c(
  con = "#4C72B0",   # blue
  hw  = "#DD8452",   # orange
  ext = "#55A868"    # green
)

##### Cumulative Leaf Length (no drops)
ggplot(leaf_cum_trt, aes(exp_day, mean_l, colour = treatment)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_colour_manual(values = treatment_cols,
                      labels = c(con = "Control", hw = "Heat wave", ext = "Extended")) +
  scale_x_continuous(breaks = seq(56, 108, by = 7)) +
  labs(x = "Experimental day",
       y = "Mean graminoid leaf length (cm)",
       colour = "Treatment") +
  theme_minimal()

#relative cumulative leaf length
baseline <- leaf_cum_trt %>%
  filter(exp_day == 70) %>%
  select(treatment, ref_mean = mean_l, ref_max = max_l)

leaf_cum_rel <- leaf_cum_trt %>%
  left_join(baseline, by = "treatment") %>%
  mutate(
    mean_rel = mean_l - ref_mean,     # 1 = same as day 70
    max_rel  = max_l  - ref_max,
    days_since_ref = exp_day - 70
  )

ggplot(leaf_cum_rel, aes(exp_day, mean_rel, colour = treatment)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_colour_manual(values = treatment_cols,
                      labels = c(con = "Control", hw = "Heat wave", ext = "Extended")) +
  scale_x_continuous(breaks = seq(56, 108, by = 7)) +
  labs(x = "Experimental day",
       y = "Mean graminoid leaf length (cm)",
       colour = "Treatment") +
  theme_minimal()
