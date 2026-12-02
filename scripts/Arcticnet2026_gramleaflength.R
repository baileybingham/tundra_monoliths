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

# ==============================================================================
# Quick clean 2025 leaf length data. 
# ==============================================================================
#remove monoliths that had zero graminoids
# Actually, every single monolith had at least a few blades, which would have been
# the longest leaf each week. 

# Per monolith, per date: mean / max / min across the three leaves
leaf_stats25 <- gramleaf25 %>%
  mutate(year = 2025)

leaf_stats26 <- leaf_stats %>%
  mutate(
    year = 2026,
    treatment = as.character(treatment)
  ) %>%
  select(year, date, sim_date, exp_day, monolith_id, treatment,
         length_cm = mean_l)

leaf_all <- bind_rows(leaf_stats25, leaf_stats26) %>%
  relocate(year)

## Edit exp_day to make it relative to the start of the heat wave
# In 2025, the heat wave started on day 63 and in 2026 it started on day 71
leaf_all <- leaf_all %>%
  mutate(
    trt_day = case_when(
      year == 2025 ~ exp_day - 62,
      year == 2026 ~ exp_day - 70
    )
  )

# ==============================================================================
# Transforming to cumulative, and relative values
# ==============================================================================
leaf_cum <- leaf_all %>%
  arrange(year, monolith_id, exp_day) %>%
  group_by(year, monolith_id) %>%
  mutate(
    cumlength_cm = cummax(replace_na(length_cm, -Inf)),
    cumlength_cm = na_if(cumlength_cm, -Inf)
  ) %>%
  ungroup() %>%
  select(year, exp_day, date, sim_date, trt_day, monolith_id, treatment, cumlength_cm) %>%
  filter(between(exp_day, 40, 120))

leaf_cum_trt <- leaf_cum %>%
  group_by(year, treatment, exp_day, trt_day) %>%
  summarise(
    mean_l = mean(cumlength_cm, na.rm = TRUE),
    max_l  = max(cumlength_cm,  na.rm = TRUE),
    n      = n(),
    .groups = "drop"
  )





##################################################################################
# VISUALIZATIONS
##################################################################################
treatment_cols <- c(
  con = "#2FA7DD",   # blue
  hw  = "#C00000",   # orange
  ext = "#92D050"    # green
)

##### Cumulative Leaf Length (no drops)
ggplot(leaf_cum_trt, aes(trt_day, mean_l, colour = treatment,
                         linetype = factor(year), shape = factor(year),
                         group = interaction(treatment, year))) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  scale_colour_manual(values = treatment_cols,
                      labels = c(con = "Control", hw = "Heat wave", ext = "Extended")) +
  scale_x_continuous(breaks = seq(0, 36, by = 7)) +
  labs(x = "Treatment Day",
       y = "Graminoid leaf length (cm)",
       colour = "Treatment") +
  theme_minimal()

##############################################################################
# Cumulative leaf length, relative to start of heat wave
##############################################################################

baseline <- leaf_cum %>%
  filter(trt_day == 0) %>%
  select(year, monolith_id, ref = cumlength_cm)

leaf_cum_rel <- leaf_cum %>%
  left_join(baseline, by = c("year", "monolith_id")) %>%
  mutate(length_rel = cumlength_cm - ref) %>%
  filter(between(trt_day, -7, 60))

ggplot(leaf_cum_rel, aes(trt_day, length_rel, colour = treatment,
                         linetype = factor(year), shape = factor(year),
                         group = interaction(treatment, year))) +
  annotate("rect", xmin = 1,  xmax = 14, ymin = -Inf, ymax = Inf,
           fill = "firebrick",   alpha = 0.12) +
  annotate("rect", xmin = 14, xmax = 32, ymin = -Inf, ymax = Inf,
           fill = "darkgreen", alpha = 0.12) +
  geom_smooth(se = FALSE, linewidth = 0.9)+
 # geom_smooth(method = "nls", formula = y ~ k * (exp(b * x) - 1) / b,
 #            method.args = list(start = list(k = 0.5, b = -0.01),
 #                                algorithm = "port",
 #                                lower = c(0, -1), upper = c(10, 1)),
 #             se = FALSE, linewidth = 0.9)+
 # geom_point(size = 2) +
  scale_colour_manual(values = treatment_cols,
                      labels = c(con = "Control", hw = "Heat wave", ext = "Extended")) +
  scale_x_continuous(breaks = seq(-7, 50, by = 7)) +
  coord_cartesian(xlim = c(0, 37))+
  labs(x = "Treatment Day",
       y = "Change in cumulative 
graminoid leaf length (cm)",
       colour = "Treatment",
       linetype = "Year") +
  theme_minimal()


#########################################
# Emphasizing the hw and extended
#########################################
# ------------------------------------------------------------------
# One loess per treatment x year, grid starts at day -7
# ------------------------------------------------------------------
fits <- leaf_cum_rel %>%
  group_by(treatment, year) %>%
  group_modify(~ {
    m <- suppressWarnings(loess(length_rel ~ trt_day, data = .x))
    tibble(trt_day = seq(-7, 37, by = 0.25),
           length_rel = suppressWarnings(
             predict(m, newdata = data.frame(trt_day = trt_day))))
  }) %>%
  ungroup() %>%
  mutate(treatment = as.character(treatment))

# ------------------------------------------------------------------
# 3. Shared line, days -7 to 14
#    -7 to 0: all three treatments averaged (all were ambient)
#     0 to 14: control + extended averaged
#    Each piece is re-zeroed at day 0 so everything is relative to day 0
# ------------------------------------------------------------------
pre <- fits %>%
  filter(trt_day <= 1) %>%
  group_by(year, trt_day) %>%
  summarise(length_rel = mean(length_rel), .groups = "drop") %>%
  group_by(year) %>%
  mutate(length_rel = length_rel - length_rel[trt_day == 1]) %>%
  ungroup()

mid <- fits %>%
  filter(treatment %in% c("con", "ext"), between(trt_day, 1, 14)) %>%
  group_by(year, trt_day) %>%
  summarise(length_rel = mean(length_rel), .groups = "drop") %>%
  group_by(year) %>%
  mutate(length_rel = length_rel - length_rel[trt_day == 1]) %>%
  ungroup()

pooled_fit <- bind_rows(filter(pre, trt_day < 1), mid) %>%
  mutate(treatment = "con")        # "con" so it takes the blue

# ------------------------------------------------------------------
# 4. Control and extended after day 14, both starting at the shared day-14 point
# ------------------------------------------------------------------
anchor <- mid %>%
  filter(trt_day == 14) %>%
  select(year, anchor = length_rel)

base14 <- fits %>%
  filter(treatment %in% c("con", "ext"), trt_day == 14) %>%
  select(treatment, year, base = length_rel)

after14 <- fits %>%
  filter(treatment %in% c("con", "ext"), trt_day >= 14) %>%
  left_join(base14, by = c("treatment", "year")) %>%
  left_join(anchor, by = "year") %>%
  mutate(length_rel = length_rel - base + anchor,
         thick = trt_day <= 32)

# ------------------------------------------------------------------
# 5. Heat wave: shares the line until day 0, then diverges (starts at 0)
# ------------------------------------------------------------------
hw_dat <- fits %>%
  filter(treatment == "hw", trt_day >= 1) %>%
  group_by(year) %>%
  mutate(length_rel = length_rel - length_rel[trt_day == 1]) %>%
  ungroup() %>%
  mutate(thick = trt_day <= 14)

# ------------------------------------------------------------------
# 6. Plot
# ------------------------------------------------------------------
ggplot(mapping = aes(trt_day, length_rel, colour = treatment,
                     linetype = factor(year),
                     group = interaction(treatment, year))) +
  annotate("rect", xmin = 1,  xmax = 14, ymin = -Inf, ymax = Inf,
           fill = "#C00000", alpha = 0.12) +
  annotate("rect", xmin = 14, xmax = 32, ymin = -Inf, ymax = Inf,
           fill = "#92D050", alpha = 0.12) +
  # thin tails
  geom_line(data = filter(hw_dat,  trt_day >= 14), linewidth = 0.7) +
  geom_line(data = filter(after14, trt_day >= 32), linewidth = 0.7) +
  # thick segments
  geom_line(data = filter(hw_dat,  thick), linewidth = 1.8) +
  geom_line(data = filter(after14, thick), linewidth = 1.8) +
  geom_line(data = pooled_fit,             linewidth = 1.8) +   # shared line drawn last
  scale_colour_manual(values = treatment_cols,
                      labels = c(con = "Control", hw = "Heat wave", ext = "Extended")) +
  scale_x_continuous(breaks = seq(-7, 49, by = 7)) +
  coord_cartesian(xlim = c(1, 40),ylim = c(0, 112.5)) +
  labs(x = "Treatment day",
       y = "Change in max leaf length\nsince treatment start (cm)",
       colour = "Treatment", linetype = "Year") +
  theme_bw(base_size = 18) +
  theme(text            = element_text(colour = "black"),
        axis.title      = element_text(size = 17, colour = "black"),
        axis.text       = element_text(size = 18, colour = "black"),
        legend.title    = element_text(size = 15, colour = "black"),
        legend.text     = element_text(size = 15, colour = "black"),
        legend.key.width = unit(0.8, "cm"))

# ------------------------------------------------------------------
# Plot difference from Control
# ------------------------------------------------------------------

# Reference: pooled con + ext before day 14, control alone from day 14
ref <- bind_rows(
  pooled_fit %>% filter(trt_day < 14) %>% select(year, trt_day, ref = length_rel),
  after14    %>% filter(treatment == "con") %>% select(year, trt_day, ref = length_rel)
)

# Extended: identical to the reference until day 14 (diff is exactly 0), then its own line
ext_diff <- bind_rows(
  pooled_fit %>% filter(trt_day < 14) %>% mutate(treatment = "ext"),
  after14    %>% filter(treatment == "ext") %>% select(year, trt_day, treatment, length_rel)
) %>%
  left_join(ref, by = c("year", "trt_day")) %>%
  mutate(diff = length_rel - ref)

# Heat wave: difference from the reference, forced to start at 0 on day 0
hw_diff <- hw_dat %>%
  left_join(ref, by = c("year", "trt_day")) %>%
  mutate(diff = length_rel - ref) %>%
  group_by(year) %>%
  mutate(diff = diff - diff[trt_day == 0]) %>%
  ungroup()

# Control = the zero line, as real data so it appears in the legend
con_diff <- expand.grid(year = unique(ext_diff$year), trt_day = seq(0, 37, by = 0.25)) %>%
  mutate(treatment = "con", diff = 0)

ggplot(mapping = aes(trt_day, diff, colour = treatment,
                     linetype = factor(year),
                     group = interaction(treatment, year))) +
  annotate("rect", xmin = 1,  xmax = 14, ymin = -Inf, ymax = Inf,
           fill = "firebrick", alpha = 0.12) +
  annotate("rect", xmin = 14, xmax = 32, ymin = -Inf, ymax = Inf,
           fill = "darkgreen", alpha = 0.12) +
  geom_line(data = hw_diff,  linewidth = 1.2) +
  geom_line(data = ext_diff, linewidth = 1.2) +
  geom_line(data = con_diff, linewidth = 1.2) +   # drawn last: sits on top of extended until day 14
  scale_colour_manual(values = treatment_cols,
                      labels = c(con = "Control", hw = "Heat wave", ext = "Extended")) +
  scale_x_continuous(breaks = seq(0, 35, by = 7)) +
  coord_cartesian(xlim = c(0, 37)) +
  labs(x = "Treatment day",
       y = "Difference in leaf growth\nfrom control (cm)",
       colour = "Treatment", linetype = "Year",
       caption = "0 = same as control. All treatments were identical at day 0; extended and control stayed identical until day 14.") +
  theme_minimal()

# ------------------------------------------------------------------
# Plot treatments seperately
# ------------------------------------------------------------------

# Control copied into each panel as a grey reference line
ctrl <- leaf_cum_rel %>%
  filter(treatment == "con") %>%
  select(-treatment)

# When each treatment was outside the ambient chamber
shade <- tibble::tribble(
  ~treatment, ~xmin, ~xmax,
  "hw",        1,     14,
  "ext",      14,     32
)

leaf_cum_rel %>%
  filter(treatment != "con") %>%
  ggplot(aes(trt_day, length_rel, linetype = factor(year), group = factor(year))) +
  geom_rect(data = shade, inherit.aes = FALSE,
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            fill = "grey70", alpha = 0.3) +
  geom_smooth(data = ctrl, colour = "grey40", se = FALSE, linewidth = 0.7) +
  geom_smooth(aes(colour = treatment), se = FALSE, linewidth = 0.9) +
  facet_wrap(~ treatment, labeller = as_labeller(c(hw = "Heat wave", ext = "Extended"))) +
  scale_colour_manual(values = treatment_cols, guide = "none") +
  scale_x_continuous(breaks = seq(0, 42, by = 7)) +
  labs(x = "Treatment day",
       y = "Change in cumulative\ngraminoid leaf length (cm)",
       linetype = "Year") +
  theme_minimal()

## relativizing the ext and heat wave seperately
# Rebase to the last measurement on or before day 14, per monolith, then keep day 14 onward
rebase14 <- function(d) {
  d %>%
    group_by(year, monolith_id) %>%
    arrange(trt_day, .by_group = TRUE) %>%
    mutate(ref14      = last(cumlength_cm[trt_day <= 14]),
           length_rel = cumlength_cm - ref14) %>%
    ungroup() %>%
    filter(trt_day >= 14)
}

# Heat wave panel: relative to day 0 (your existing length_rel)
hw_dat   <- leaf_cum_rel %>% filter(treatment == "hw")  %>% mutate(panel = "hw")
ctrl_hw  <- leaf_cum_rel %>% filter(treatment == "con") %>% mutate(panel = "hw")

# Extended panel: relative to day 14
ext_dat  <- leaf_cum_rel %>% filter(treatment == "ext") %>% rebase14() %>% mutate(panel = "ext")
ctrl_ext <- leaf_cum_rel %>% filter(treatment == "con") %>% rebase14() %>% mutate(panel = "ext")

lev <- c("hw", "ext")
trt  <- bind_rows(hw_dat, ext_dat)   %>% mutate(panel = factor(panel, levels = lev))
ctrl <- bind_rows(ctrl_hw, ctrl_ext) %>% mutate(panel = factor(panel, levels = lev))

shade <- tibble::tribble(
  ~panel, ~xmin, ~xmax,
  "hw",    1,     14,
  "ext",  14,     32
) %>% mutate(panel = factor(panel, levels = lev))

panel_labs <- c(hw  = "Heat wave (relative to day 0)",
                ext = "Warm autumn (relative to day 14)")

ggplot(trt, aes(trt_day, length_rel, linetype = factor(year), group = factor(year))) +
  geom_rect(data = shade, inherit.aes = FALSE,
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            fill = "grey70", alpha = 0.3) +
  geom_smooth(data = ctrl, colour = "grey40", se = FALSE, linewidth = 0.7) +
  geom_smooth(aes(colour = treatment), se = FALSE, linewidth = 0.9) +
  facet_wrap(~ panel, scales = "free", labeller = as_labeller(panel_labs)) +
  scale_colour_manual(values = treatment_cols, guide = "none") +
  scale_x_continuous(breaks = seq(0, 42, by = 7)) +
  labs(x = "Treatment day",
       y = "Change in cumulative 
  graminoid leaf length (cm)",
       linetype = "Year",
       caption = "Grey box = period when treatment was applied") +
  theme_minimal()


growth35 <- leaf_cum_rel %>%
  filter(trt_day <= 35) %>%
  group_by(year, monolith_id, treatment) %>%
  slice_max(trt_day, n = 1, with_ties = FALSE) %>%   # last measurement on or before day 35
  ungroup() %>%
  mutate(treatment = factor(treatment, levels = c("con", "hw", "ext")))

ggplot(growth35, aes(treatment, length_rel, fill = treatment, colour = treatment)) +
  geom_jitter(width = 0.15, size = 2, alpha = 0.7) +
  geom_violin(linewidth = 0.6,
              quantiles = 0.5,
              quantile.linetype = 1,
              quantile.linewidth = 1.5) +
    facet_wrap(.~year) +
  scale_fill_manual(values = scales::alpha(treatment_cols, 0.2), guide = "none") +
  scale_colour_manual(values = treatment_cols, guide = "none") +
  scale_x_discrete(labels = c(con = "Control", hw = "Heat wave", ext = "Extended")) +
  labs(x = NULL,
       y = "Total graminoid leaf growth (cm)") +
  theme_bw(base_size = 18) +
  theme(text            = element_text(colour = "black"),
        axis.title      = element_text(size = 17, colour = "black"),
        axis.text       = element_text(size = 15, colour = "black"),
        strip.text      = element_text(size = 22, face = "bold", colour = "black"),
        legend.title    = element_text(size = 15, colour = "black"),
        legend.text     = element_text(size = 15, colour = "black"),
        legend.key.width = unit(0.8, "cm"))
