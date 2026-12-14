# =====================================================================
# 01_get_external_data.R
# Downloads the two extra Census datasets used in "The AI Divide":
#   1. County Business Patterns 2023 (CBP): employer establishments by
#      state and 2-digit NAICS sector  -> industry-mix check
#   2. Business Formation Statistics (BFS): monthly business applications
#      by state, summed for calendar year 2025 -> new-business formation
#
# Run once from the project root. The Census API key is read from the
# CENSUS_API_KEY environment variable and is never written to disk:
#   Sys.setenv(CENSUS_API_KEY = "your-key")   # run in the console only
# =====================================================================

pacman::p_load(tidyverse, jsonlite)

dir.create("data/external", showWarnings = FALSE, recursive = TRUE)

state_abb <- tibble(
  fips = sprintf("%02d", c(1, 2, 4, 5, 6, 8, 9, 10, 11, 12, 13, 15:42, 44:51, 53:56)),
  State = c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL", "GA", "HI", "ID", "IL",
            "IN", "IA", "KS", "KY", "LA", "ME", "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE",
            "NV", "NH", "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI", "SC", "SD",
            "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI", "WY"))

# ---------------------------------------------------------------------
# 1. County Business Patterns 2023 (all establishment sizes, all legal forms)
# ---------------------------------------------------------------------
cbp_url <- paste0("https://api.census.gov/data/2023/cbp?get=NAICS2017,ESTAB",
                  "&for=state:*&EMPSZES=001&LFO=001&key=", Sys.getenv("CENSUS_API_KEY"))
cbp_raw <- fromJSON(cbp_url)

cbp <- as_tibble(cbp_raw[-1, ], .name_repair = ~ cbp_raw[1, ]) %>%
  filter(nchar(NAICS2017) == 2 | NAICS2017 %in% c("31-33", "44-45", "48-49")) %>%
  transmute(fips = state,
            Sector = if_else(NAICS2017 == "00", "Total", substr(NAICS2017, 1, 2)),
            establishments = as.numeric(ESTAB)) %>%
  filter(Sector != "99") %>% #99 = unclassified establishments
  inner_join(state_abb, by = "fips") %>%
  select(State, Sector, establishments) %>%
  arrange(State, Sector)

write_csv(cbp, "data/external/CBP_2023_state_sector_establishments.csv")

# ---------------------------------------------------------------------
# 2. Business Formation Statistics: business applications, calendar 2025
# ---------------------------------------------------------------------
bfs_raw <- read_csv("https://www.census.gov/econ/bfs/csv/bfs_monthly.csv", show_col_types = FALSE)

bfs <- bfs_raw %>%
  filter(sa == "U", naics_sector == "TOTAL", series == "BA_BA", year == 2025,
         geo %in% state_abb$State) %>%
  mutate(across(jan:dec, ~ parse_number(as.character(.x)))) %>%
  mutate(business_applications_2025 = jan + feb + mar + apr + may + jun +
                                       jul + aug + sep + oct + nov + dec) %>%
  select(State = geo, business_applications_2025) %>%
  arrange(State)

write_csv(bfs, "data/external/BFS_2025_state_business_applications.csv")
