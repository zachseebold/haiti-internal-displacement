#------------------------------------------------------------------------------
#Script: 01_clean_visualize_dtm.R
#
# Purpose:
# Clean International Organization for Migration Displacement Tracking
# Matrix, derive additional variables and prepare for analysis
#------------------------------------------------------------------------------
library(tidyverse)
library(purrr)
library(fixest)
library(car)
library(ggrepel)
library(readxl)
library(writexl)

#------------------------------------------------------------------------------
# Create plotting theme
#------------------------------------------------------------------------------
plot_theme <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

#------------------------------------------------------------------------------
# Clean dataset
#------------------------------------------------------------------------------
raw_files <- c(
  "data/raw/DTM_rd_1_Masterlist_December_2010.xls",
  "data/raw/DTM_rd_2_Masterlist_January_2011.xls",
  "data/raw/DTM_rd_3_Masterlist_March_2011.xls",
  "data/raw/DTM_rd_4_Masterlist_May_2011.xls",
  "data/raw/DTM_rd_5_Masterlist_July_2011.xls",
  "data/raw/DTM_rd_6_Masterlist_September_2011.xls",
  "data/raw/DTM_rd_7_Masterlist_December_2011.xls",
  "data/raw/DTM_rd_8_Masterlist_February_2012.xls",
  "data/raw/DTM_rd_9_Masterlist_April_2012.xls",
  "data/raw/DTM_rd_10_Masterlist_June_2012.xls"
) %>% set_names(1:10)

iom_dtm_raw <- raw_files %>%
  map(\(f) read_excel(f) %>% mutate(across(everything(), as.character))) %>%
  bind_rows(.id = "Round")

names(iom_dtm_raw) <- gsub("[ .]+", "_", names(iom_dtm_raw))

iom_dtm_clean <- iom_dtm_raw %>%
  unite(Presence_of_Toilets, Presence_of_Toilets, PresenceOfToilets, na.rm = TRUE) %>%
  unite(Water_Provision, Water_Provision, WaterProvision, na.rm = TRUE) %>%
  unite(Presence_of_Bathing, Presence_of_Bathing, PresenceOfBathing, na.rm = TRUE) %>%
  unite(Waste_Management, Waste_Management, WasteManagement, na.rm = TRUE) %>%
  mutate(
    Round = as.integer(Round),
    Date_of_Assessment = as.Date(
      lubridate::parse_date_time(Date_of_Assessment, orders = c("ymd", "ymd HMS", "d b Y"))
    ),
    Commune = str_squish(str_to_upper(Commune)),
    Communal_Section = str_squish(str_to_title(Communal_Section)),
    Commune_Section = paste(Commune, Communal_Section, sep = " | "),
    Number_of_People = as.numeric(gsub("[^0-9.-]", "", Number_of_people)),
    Number_of_Families = as.numeric(gsub("[^0-9.-]", "", Number_of_Families)),
    Female_Share = as.numeric(Female) / Number_of_People,
    Lat = as.numeric(Lat),
    Lon = as.numeric(Lon),
    Toilets = as.integer(Presence_of_Toilets == "Yes Toilets"),
    Water = as.integer(Water_Provision == "Yes Water"),
    Bathing = as.integer(Presence_of_Bathing == "Yes Bathing"),
    Waste = as.integer(Waste_Management == "Yes Waste"),
    CMA = as.integer(CMA_Presence == "Yes"),
    CMA_Agency = coalesce(Name_of_Agency, Name_of_Organization),
    Other_Service = as.integer(
      coalesce(Other_StakeHolder, Other_Organization_provide_Services) == "Yes Other Service"
    ),
    Committee = as.integer(Committee_Presence == "Yes"),
    Wash_Index = Toilets + Water + Bathing + Waste
  ) %>%
  select(
    Round, Date_of_Assessment, SSID, Camp_Name, Lat, Lon, AreaOfSite, SQMpp, Commune,
    Communal_Section, Commune_Section, Nature_of_Site, Type_of_Site, Classification,
    Number_of_People, Number_of_Families, Female_Share, Toilets, Water, Bathing, Waste,
    Wash_Index, CMA, CMA_Agency, Other_Service, Committee
  )

write_xlsx(iom_dtm_clean, path = "data/processed/iom_dtm_clean.xlsx")

#------------------------------------------------------------------------------
# Construct spontaneous round 1 baseline
#------------------------------------------------------------------------------
r1_spont <- iom_dtm_clean %>%
  filter(Round == 1, Type_of_Site == "Spontaneous") %>%
  pull(SSID)

r1_land <- iom_dtm_clean %>%
  filter(Round == 1) %>%
  select(SSID, r1_land = Nature_of_Site)

panel <- iom_dtm_clean %>%
  filter(SSID %in% r1_spont) %>%
  left_join(r1_land, by = "SSID") %>%
  arrange(SSID, Round) %>%
  group_by(SSID) %>%
  mutate(
    prev_round = lag(Round),
    next_round = lead(Round),
    consec = (Round - prev_round) == 1,
    log_y = log(pmax(Number_of_People, 1)),
    lag_log_y = lag(log_y),
    d_log_y = log_y - lag_log_y,
    lag_wash = lag(Wash_Index),
    d_wash = Wash_Index - lag_wash,
    d_pos = pmax(d_wash, 0),
    d_neg = pmin(d_wash, 0),   # signed convention (<= 0)
    lag_consec = lag(consec),
    lag_d_pos = lag(d_pos),
    lag_d_neg = lag(d_neg),
    is_priv = as.integer(r1_land == "Private"),
    closes_next = case_when(
      Round == 10 ~ NA_integer_,
      is.na(next_round) ~ 1L,
      next_round == Round + 1 ~ 0L,
      TRUE ~ NA_integer_ # skip next_round > Round + 1
    ),
    closes_next_any = case_when(
      Round == 10 ~ NA_integer_,
      next_round == Round + 1 ~ 0L,
      TRUE ~ 1L # permanently gone or skipped R+1
    )
  ) %>%
  ungroup() %>%
  filter(consec, !is.na(d_log_y))

#------------------------------------------------------------------------------
# Estimate panel models
#------------------------------------------------------------------------------
# Baseline contemporaneous first-difference model
mod <- feols(
  d_log_y ~ d_pos + d_neg | Commune_Section^Round,
  data = panel, cluster = ~SSID
)

# Lagged WASH -> next-period population growth
m_lag <- feols(
  d_log_y ~ lag_d_pos + lag_d_neg | Commune_Section^Round,
  data = filter(panel, lag_consec), cluster = ~SSID
)

# Extensive margin: camp closure
m_close <- feols(
  closes_next ~ d_pos + d_neg | Commune_Section^Round,
  data = panel, cluster = ~SSID
)
m_close_ctrl <- feols(
  closes_next ~ d_pos + d_neg + log_y + lag_wash | Commune_Section^Round,
  data = panel, cluster = ~SSID
)
m_close_ctrl_any <- feols(
  closes_next_any ~ d_pos + d_neg + log_y + lag_wash | Commune_Section^Round,
  data = panel, cluster = ~SSID
)

# Private vs. public land split
panel_tenure <- filter(panel, r1_land %in% c("Private", "Public"))

m_land <- feols(
  d_log_y ~ d_pos + d_neg | Commune_Section^Round,
  data = panel_tenure, split = ~r1_land, cluster = ~SSID
)
m_land_int <- feols(
  d_log_y ~ (d_pos + d_neg) * is_priv + lag_log_y + lag_wash | Commune_Section^Round,
  data = panel_tenure, cluster = ~SSID
)

#------------------------------------------------------------------------------
# Robustness checks and Wald symmetry tests
#------------------------------------------------------------------------------
cutoffs <- c(0.5, 1, 2, 3, 4, 5)
vcov_grid <- c(
  list(~SSID, ~Commune_Section),
  lapply(cutoffs, \(d) vcov_conley(lat = "Lat", lon = "Lon", cutoff = d))
)
names(vcov_grid) <- c("SSID", "Commune_Section", paste0(cutoffs, "km"))

wald_p <- sapply(vcov_grid, \(v) {
  V <- vcov(mod, vcov = v)
  linearHypothesis(mod, "d_pos - d_neg = 0", vcov. = V)$`Pr(>Chisq)`[2]
})
wald_p

p_wald_mod   <- sprintf("%.3f", wald_p[["SSID"]])
p_wald_close <- sprintf("%.3f", linearHypothesis(m_close_ctrl, "d_pos - d_neg = 0")$`Pr(>Chisq)`[2])

#------------------------------------------------------------------------------
# Generate regression tables
#------------------------------------------------------------------------------
setFixest_dict(c(
  d_log_y = "Δ log(Camp Pop.)",
  closes_next = "Closes Next Round",
  closes_next_any = "Absent Next Round",
  d_pos = "WASH Additions (Δ+)",
  d_neg = "WASH Removals (Δ−, signed)",
  lag_d_pos = "Lagged WASH Additions",
  lag_d_neg = "Lagged WASH Removals",
  is_priv = "Private Land (R1)",
  "d_pos:is_priv" = "WASH Additions × Private",
  "d_neg:is_priv" = "WASH Removals × Private",
  lag_log_y = "Lagged log(Pop.)",
  log_y = "log(Pop.)",
  lag_wash = "Lagged WASH Index",
  Commune_Section = "Commune × Section",
  Round = "DTM Round",
  SSID = "Camp (SSID)"
))

# Table 1: main intensive-margin and land tenure heterogeneity results
etable(
  mod, m_land[[1]], m_land[[2]], m_land_int,
  headers = c("Pooled", "Private Land", "Public Land", "Tenure Interaction"),
  digits = 3, digits.stats = 3,
  fitstat = ~ n + wr2 + ar2,
  extralines = list("Symmetry Wald p-val (Δ+ = Δ−)" = c(p_wald_mod, "", "", ""))
)

# Table 2: lagged dynamics and extensive-margin camp closure
etable(
  m_lag, m_close, m_close_ctrl, m_close_ctrl_any,
  headers = c("Lagged Growth", "Closure (Base)", "Closure (+ Ctrls)", "Any Exit (+ Ctrls)"),
  digits = 3, digits.stats = 3,
  fitstat = ~ n + wr2 + ar2,
  extralines = list("Symmetry Wald p-val (Δ+ = Δ−)" = c("", "", p_wald_close, ""))
)

# Table 3: spatial and cluster SE robustness for headline model
etable(
  m_land_int,
  vcov = vcov_grid,
  headers = names(vcov_grid),
  digits = 3, digits.stats = 3,
  fitstat = ~ n + wr2
)

# Table 4: spatial and cluster SE robustness for baseline
etable(
  mod,
  vcov = vcov_grid,
  headers = names(vcov_grid),
  digits = 3, digits.stats = 3,
  fitstat = ~ n + wr2,
  extralines = list("Symmetry Wald p-val (Δ+ = Δ−)" = sprintf("%.3f", wald_p))
)

#------------------------------------------------------------------------------
# Figure 1: marginal population growth from changes in WASH services: 
# public vs. private
#------------------------------------------------------------------------------
tenure_pal <- c("Private" = "#264653", "Public" = "#e76f51")
b <- coef(m_land_int)
V <- vcov(m_land_int)

lincom_pct <- function(terms, mult = 1) {
  est <- mult * sum(b[terms])
  se <- sqrt(sum(V[terms, terms]))
  tibble(
    pct = (exp(est) - 1) * 100,
    lo = (exp(est - 1.96 * se) - 1) * 100,
    hi = (exp(est + 1.96 * se) - 1) * 100
  )
}

fig1_df <- bind_rows(
  lincom_pct("d_pos", mult = 1) %>% mutate(Land = "Public",  Shock = "+1 WASH service"),
  lincom_pct(c("d_pos", "d_pos:is_priv"), mult = 1) %>% mutate(Land = "Private", Shock = "+1 WASH service"),
  lincom_pct("d_neg", mult = -1) %>% mutate(Land = "Public",  Shock = "−1 WASH service"),
  lincom_pct(c("d_neg", "d_neg:is_priv"), mult = -1) %>% mutate(Land = "Private", Shock = "−1 WASH service")
)

fig1 <- ggplot(fig1_df, aes(x = Shock, y = pct, color = Land)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_pointrange(
    aes(ymin = lo, ymax = hi),
    position = position_dodge(width = 0.35),
    size = 0.85, linewidth = 0.95
  ) +
  geom_text_repel(
    aes(label = sprintf("%+.1f%%", pct)),
    vjust = -1.25, size = 3.8, fontface = "bold", show.legend = FALSE,
    max.overlaps = Inf,
    point.padding = 0.2,
  ) +
  scale_color_manual(values = tenure_pal, labels = c("Private Land", "Public Land")) +
  labs(
    title = "WASH Service Changes and Concurrent Camp Population Growth",
    subtitle = "Contemporaneous % Change in Camp Population (95% Confidence Intervals; Commune-Section-Round Fixed Effects)",
    x = NULL, y = "% change in camp population", color = "Baseline Tenure"
  ) +
  plot_theme

ggsave("figures/fig1_wash_tenure_effects.png", fig1, width = 8, height = 5, dpi = 300)

# Shared cohort data for figures 2 & 4
cohort_df <- iom_dtm_clean %>%
  filter(SSID %in% r1_spont) %>%
  left_join(r1_land, by = "SSID") %>%
  filter(r1_land %in% c("Private", "Public"))

r1_counts <- cohort_df %>%
  filter(Round == 1) %>%
  count(r1_land, name = "n_r1")

#------------------------------------------------------------------------------
# Figure 2: camp survival rate across rounds 1-10: public vs. private
#------------------------------------------------------------------------------
fig2_df <- cohort_df %>%
  count(Round, r1_land, name = "n_open") %>%
  left_join(r1_counts, by = "r1_land") %>%
  mutate(pct_open = 100 * n_open / n_r1)

fig2 <- ggplot(fig2_df, aes(x = Round, y = pct_open, color = r1_land)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.8) +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(limits = c(35, 102), labels = \(x) paste0(x, "%")) +
  scale_color_manual(values = tenure_pal, labels = c("Private Land (N = 880)", "Public Land (N = 215)")) +
  labs(
    title = "Spontaneous Camp Closure by Land Tenure",
    subtitle = "Share of Round 1 Spontaneous Camps Remaining Active (Dec 2010 – Jun 2012)",
    x = "IOM DTM round", y = "% of round 1 camps active", color = "Baseline Tenure"
  ) +
  plot_theme

ggsave("figures/fig2_camp_survival_tenure.png", fig2, width = 8, height = 4.8, dpi = 300)

#------------------------------------------------------------------------------
# Figure 3: aid infrastructure volatility: consecutive WASH additions
# vs. removals
#------------------------------------------------------------------------------
fig3_df <- panel %>%
  mutate(
    Direction = case_when(
      d_wash > 0 ~ "WASH Added (+1 to +4)",
      d_wash < 0 ~ "WASH Removed (−1 to −4)",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Direction)) %>%
  count(Round, Direction) %>%
  mutate(n_signed = if_else(str_detect(Direction, "Removed"), -n, n))

fig3 <- ggplot(fig3_df, aes(x = factor(Round), y = n_signed, fill = Direction)) +
  geom_col(width = 0.65) +
  geom_hline(yintercept = 0, color = "grey25") +
  scale_y_continuous(labels = abs) +
  scale_fill_manual(values = c("WASH Added (+1 to +4)" = "#264653", "WASH Removed (−1 to −4)" = "#e76f51")) +
  labs(
    title = "Volatility of WASH Aid Infrastructure",
    subtitle = "Spontaneous Camps Gaining or Losing ≥1 WASH Service in Consecutive Rounds (30.5% Turnover)",
    x = "DTM round", y = "Number of camps experiencing change", fill = NULL
  ) +
  plot_theme

ggsave("figures/fig3_wash_volatility.png", fig3, width = 8, height = 4.8, dpi = 300)

#------------------------------------------------------------------------------
# Figure 4: presence of camp management by land tenure
#------------------------------------------------------------------------------
fig4_df <- cohort_df %>%
  group_by(Round, r1_land) %>%
  summarise(pct_cma = 100 * mean(CMA, na.rm = TRUE), .groups = "drop")

fig4 <- ggplot(fig4_df, aes(x = Round, y = pct_cma, color = r1_land)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.8) +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(limits = c(0, 35), labels = \(x) paste0(x, "%")) +
  scale_color_manual(values = tenure_pal, labels = c("Private Land", "Public Land")) +
  labs(
    title = "Declining Camp Management Agency (CMA) Presence",
    subtitle = "Share of Active Spontaneous Camps With a Formal CMA",
    x = "IOM DTM round", y = "% of active camps with a CMA", color = "Baseline Tenure"
  ) +
  plot_theme

ggsave("figures/fig4_cma_coverage_tenure.png", fig4, width = 8, height = 4.8, dpi = 300)
