# =====================================================================
# 02_prepare_data.R — cleans and joins every dataset used in "The AI Divide"
#
# Inputs  (data/):  Census BTOS Excel files, ACS 2020-2024 5-year state file,
#                   CBP 2023 establishments, BFS 2025 business applications
# Outputs (objects): national, sector, size, sector_size, state_ai, factors,
#                    headcount, model fits, and key numbers used in the text
#         (files):   data/clean/*.csv  (tidy versions offered for download)
# =====================================================================

pacman::p_load(tidyverse, readxl, lubridate)

btos <- "data/btos/"
first_period <- "202524" # First period of the current AI question (Nov 2025)
latest       <- "202622" # Most recent period: collected Oct 19 - Nov 2, 2026 (reference Oct 5-18)

# BTOS cells are text: "24.2%", "S" (suppressed by Census) or "." (not collected)
to_num <- function(x) suppressWarnings(parse_number(x, na = c("S", ".")))

# Read one BTOS sheet for one question/answer and reshape it to long format
read_btos <- function(file, sheet, question, answer = "Yes", group = NULL) {
  read_excel(paste0(btos, file), sheet = sheet) %>%
    filter(`Question ID` %in% question, Answer %in% answer) %>%
    select(any_of(c(group, "Question ID", "Answer")), matches("^\\d{6}$")) %>%
    pivot_longer(matches("^\\d{6}$"), names_to = "period", values_to = "value") %>%
    mutate(value = to_num(value)) %>%
    filter(period >= first_period)
}

# Estimates joined to their standard errors
btos_with_se <- function(file, question, answer = "Yes", group = NULL) {
  keys <- c(group, "Question ID", "Answer", "period")
  read_btos(file, "Response Estimates", question, answer, group) %>%
    left_join(read_btos(file, "Response Standard Errors", question, answer, group) %>%
                rename(se = value), by = keys)
}

# ---------------------------------------------------------------------
# National time series (Q7 = used AI in last two weeks; Q28 = expects to in next six months)
# ---------------------------------------------------------------------
dates <- read_excel(paste0(btos, "National.xlsx"), sheet = "Collection and Reference Dates") %>%
  filter(!is.na(Smpdt)) %>%
  transmute(period = as.character(Smpdt), ref_end = as_date(`Ref End`))

national <- btos_with_se("National.xlsx", c("7", "28")) %>%
  filter(!is.na(value)) %>%
  left_join(dates, by = "period") %>%
  mutate(ci_low = value - 1.96 * se, ci_high = value + 1.96 * se,
         series = if_else(`Question ID` == "7", "Using AI now", "Expect to use AI within 6 months"))

nat_ai <- filter(national, `Question ID` == "7")

# ---------------------------------------------------------------------
# Sectors (2-digit NAICS), latest period and full-year average
# ---------------------------------------------------------------------
sector_names <- c(
  "11" = "Agriculture", "21" = "Mining", "22" = "Utilities", "23" = "Construction",
  "31" = "Manufacturing", "42" = "Wholesale trade", "44" = "Retail trade",
  "48" = "Transportation & warehousing", "51" = "Information", "52" = "Finance & insurance",
  "53" = "Real estate", "54" = "Professional & technical services",
  "55" = "Management of companies", "56" = "Admin & support services",
  "61" = "Educational services", "62" = "Health care & social assistance",
  "71" = "Arts & recreation", "72" = "Accommodation & food services", "81" = "Other services")

sector_all <- btos_with_se("Sector.xlsx", "7", group = "Sector") %>%
  mutate(Sector = as.character(Sector)) %>%
  filter(Sector %in% names(sector_names))

sector <- sector_all %>%
  filter(period == latest, !is.na(value)) %>% # Agriculture and Management are suppressed ("S")
  mutate(sector_name = sector_names[Sector])

sector_year <- sector_all %>% # Full-year average, used for the industry-mix check
  group_by(Sector) %>%
  summarize(rate = mean(value, na.rm = TRUE), .groups = "drop")

# ---------------------------------------------------------------------
# Firm size (employees) and sector x firm size
# ---------------------------------------------------------------------
size_names <- c("A" = "1–4", "B" = "5–9", "C" = "10–19", "D" = "20–49",
                "E" = "50–99", "F" = "100–249", "G" = "250+")

size <- read_btos("Employment Size Class.xlsx", "Response Estimates", c("7", "28"), group = "Empsize") %>%
  filter(Empsize %in% names(size_names), period %in% c(first_period, latest)) %>%
  mutate(point = case_when(`Question ID` == "7" & period == first_period ~ "Nov 2025",
                           `Question ID` == "7" & period == latest ~ "Oct 2026",
                           `Question ID` == "28" & period == latest ~ "Expected in 6 months")) %>%
  filter(!is.na(point)) %>%
  transmute(size = factor(size_names[Empsize], levels = size_names),
            point = factor(point, levels = c("Nov 2025", "Oct 2026", "Expected in 6 months")),
            value)

sector_size <- read_btos("Sector by Employment Size Class.xlsx", "Response Estimates", "7",
                         group = c("Sector", "Empsize")) %>%
  mutate(Sector = as.character(Sector)) %>%
  filter(period == latest, Sector %in% sector$Sector, Empsize %in% names(size_names)) %>%
  transmute(sector_name = sector_names[Sector],
            size = factor(size_names[Empsize], levels = size_names),
            value)

# ---------------------------------------------------------------------
# States: full-year (25-period) average. Single two-week state estimates are
# too noisy to rank (median margin of error +/- 5.8 pts), so we average.
# Census excludes multi-state firms ("XX") from every state total.
# ---------------------------------------------------------------------
state_long <- btos_with_se("State.xlsx", "7", group = "State") %>%
  filter(!State %in% c("XX", "PR"))

state_ai <- state_long %>%
  group_by(State) %>%
  summarize(ai = mean(value, na.rm = TRUE),
            periods = sum(!is.na(value)),
            # Margin of error assuming independent periods (a lower bound: BTOS
            # re-surveys each panel every 12 weeks). We show a conservative 2x.
            moe_lower = 1.96 * sqrt(sum(se^2, na.rm = TRUE)) / sum(!is.na(se)),
            .groups = "drop") %>%
  mutate(moe = 2 * moe_lower,
         rank = rank(-round(ai, 1), ties.method = "min"),
         name = c(state.name, "District of Columbia")[match(State, c(state.abb, "DC"))],
         region = c(as.character(state.region), "South")[match(State, c(state.abb, "DC"))],
         region = recode(region, "North Central" = "Midwest"))

median_state <- median(state_ai$ai)
pa <- filter(state_ai, State == "PA")

# ---------------------------------------------------------------------
# Explanatory factors by state
# ---------------------------------------------------------------------
acs <- read_csv("data/acs/ACS_2020_2024_5yr_state_clean.csv", show_col_types = FALSE) %>%
  select(State, pct_bachelors_plus, pct_broadband)

cbp <- read_csv("data/external/CBP_2023_state_sector_establishments.csv",
                show_col_types = FALSE, col_types = cols(Sector = col_character()))
bfs <- read_csv("data/external/BFS_2025_state_business_applications.csv", show_col_types = FALSE)

# Industry mix: the AI-use rate each state WOULD have if every sector in it adopted
# at the national sector rate. Weights = the state's share of establishments by sector.
industry_mix <- cbp %>%
  filter(Sector != "Total") %>%
  group_by(State) %>%
  mutate(share = establishments / sum(establishments)) %>%
  ungroup() %>%
  inner_join(sector_year, by = "Sector") %>%
  group_by(State) %>%
  summarize(mix_predicted = sum(share * rate) / sum(share), .groups = "drop")

# Business formation: 2025 business applications per 100 existing establishments
formation <- bfs %>%
  inner_join(cbp %>% filter(Sector == "Total") %>% select(State, establishments), by = "State") %>%
  transmute(State, apps_per100 = 100 * business_applications_2025 / establishments)

factors <- state_ai %>%
  inner_join(acs, by = "State") %>%
  inner_join(industry_mix, by = "State") %>%
  inner_join(formation, by = "State")

# Models (51 observations: 50 states + DC)
m_base <- lm(ai ~ pct_bachelors_plus + pct_broadband, data = factors)
m_full <- lm(ai ~ pct_bachelors_plus + pct_broadband + log(apps_per100), data = factors)

factors <- factors %>%
  mutate(predicted_full = predict(m_full),
         gap_base = ai - predict(m_base),
         gap_full = ai - predicted_full)

# ---------------------------------------------------------------------
# AI's effect on headcount (Q9, asked only of businesses that use AI)
# ---------------------------------------------------------------------
q9 <- function(file, group = NULL, keep = NULL, label) {
  read_btos(file, "Response Estimates", "9", c("Increased", "Decreased"), group) %>%
    filter(period == latest, if (is.null(group)) TRUE else .data[[group]] == keep) %>%
    transmute(group = label, Answer, value)
}

headcount <- bind_rows(
  q9("National.xlsx", label = "All AI-using businesses"),
  q9("Employment Size Class.xlsx", "Empsize", "A", "1–4 employees"),
  q9("Employment Size Class.xlsx", "Empsize", "G", "250+ employees"),
  q9("Sector.xlsx", "Sector", "51", "Information sector"))

# ---------------------------------------------------------------------
# Tidy outputs for download (and for rebuilding charts in Datawrapper/Flourish)
# ---------------------------------------------------------------------
dir.create("data/clean", showWarnings = FALSE)
write_csv(national %>% select(series, period, ref_end, estimate = value, se, ci_low, ci_high),
          "data/clean/national_ai_use.csv")
write_csv(sector %>% select(sector = sector_name, naics = Sector, estimate = value, se),
          "data/clean/sector_ai_use_oct2026.csv")
write_csv(size, "data/clean/firm_size_ai_use.csv")
write_csv(factors %>%
            select(State, name, region, ai_use_full_year = ai, moe_conservative = moe, rank,
                   pct_bachelors_plus, pct_broadband, apps_per100, mix_predicted, predicted_full) %>%
            mutate(across(where(is.numeric), ~ round(.x, 2))),
          "data/clean/state_ai_use_and_factors.csv")
