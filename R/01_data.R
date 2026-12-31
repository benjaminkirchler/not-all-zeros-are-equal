###############################################################################
# 01_data.R
#
# Turns the raw ECHOES survey file into the analysis file (one row per
# respondent).
#   Step 1  load the raw data
#   Step 2  select and rename the variables we need
#   Step 3  check the raw values
#   Step 4  code the two votes and the order of the proposals
#   Step 5  mark the respondents with two zero amounts
#   Step 6  rank the amounts within each country
#   Step 7  group respondents by how often they use public transport
#   Step 8  final checks
#   Step 9  save
#
# Input:  data/raw/echoes_international_survey/international_survey.zip
# Output: data/processed/echoes_votes.rds
###############################################################################
# Run R/00_setup.R first (loads all packages), or run everything with masterfile.R.

# ---- Step 1: load the raw data ----------------------------------------------
raw_file <- "data/raw/echoes_international_survey/extracted/International survey/ECHOES_raw_data_int_survey.sav"
# The first time, unpack the original archive from Zenodo
if (!file.exists(raw_file)) {
  unzip("data/raw/echoes_international_survey/international_survey.zip",
        exdir = "data/raw/echoes_international_survey/extracted")
}
if (!file.exists(raw_file)) stop("Raw data not found. See data/raw/README.md.")

df_raw <- read_sav(raw_file)
dim(df_raw)

# ---- Step 2: select and rename the variables --------------------------------
# Careful with the two votes: Q21a_1 is the vote on the FARE per trip and Q21b_2
# the vote on the monthly TAX. The variable names in the archived codebook are the
# wrong way round ("monthly_vote" for Q21a, "pertrip_vote" for Q21b). The question
# texts in the codebook, the questionnaire and the SPSS file show which is which:
attr(df_raw$Q21b_2, "label")   # "... per month in taxes ..."

df <- df_raw %>%
  select(id             = ID,
         country        = country_sample,
         fare_bid       = bV17perTrip,       # fare increase per trip
         tax_bid        = bV17perMonth,      # tax increase per month
         fare_vote      = Q21a_1,            # 1 = yes, 2 = no
         tax_vote       = Q21b_2,            # 1 = yes, 2 = no
         order          = orderTransport,    # 1 = fare first, 2 = tax first
         transit_satisf = Q18,               # 9 = no public transport in the area
         trips          = Q20,               # trips per week, 5 categories
         age, gender, education, rural, employment,
         income_low     = income,            # 1 = income below the country threshold
         social_status,
         econ           = economic_outlook,  # 1 = left, 5 = right
         social         = social_outlook)    # 1 = left, 5 = right

# Keep the country names for the checks in 03_analysis.R
country_names <- names(attr(df_raw$country_sample, "labels"))

# Some amounts are stored as text with a decimal comma ("0,25"). We remove the
# SPSS labels and turn every variable into a number.
to_number <- function(x) {
  x <- as.character(zap_labels(x))
  x <- gsub(",", ".", trimws(x))
  as.numeric(x)
}
df <- df %>% mutate(across(everything(), to_number))

# ---- Step 3: check the raw values -------------------------------------------
# One row per person, 31 countries, and only the codes 1 and 2 for votes and order
stopifnot(nrow(df) == 18037)
stopifnot(!anyDuplicated(df$id))
stopifnot(length(unique(df$country)) == 31)
stopifnot(all(df$fare_vote %in% c(1, 2)), all(df$tax_vote %in% c(1, 2)), all(df$order %in% c(1, 2)))

# Missing values: only "trips" has any, because respondents without local public
# transport (transit_satisf = 9) were not asked this question
colSums(is.na(df))
stopifnot(all(is.na(df$trips) == (df$transit_satisf == 9)))

# ---- Step 4: code the votes and the order -----------------------------------
# We study opposition, so 1 = vote AGAINST the investment
df <- df %>%
  mutate(fare_no   = as.integer(fare_vote == 2),
         tax_no    = as.integer(tax_vote == 2),
         tax_first = as.integer(order == 2),
         first_no  = ifelse(tax_first == 1, tax_no, fare_no))   # vote on the first ballot

# Check the recoding
table(df$fare_vote, df$fare_no)
table(df$tax_vote, df$tax_no)
table(df$order, df$tax_first)

# ---- Step 5: respondents with two zero amounts ------------------------------
# The fare and the tax increase are always zero together. We check this first.
stopifnot(all((df$fare_bid == 0) == (df$tax_bid == 0)))

df <- df %>% mutate(zero_arm = fare_bid == 0 & tax_bid == 0)
table(df$zero_arm)

# ---- Step 6: payment level --------------------------------------------------
# Amounts differ between countries (currency and price level). We therefore rank
# them within each country: 0 = zero, 1 = lowest positive amount, ..., 5 = highest.
df <- df %>%
  group_by(country) %>%
  mutate(fare_rank = dense_rank(fare_bid) - 1L,
         tax_rank  = dense_rank(tax_bid) - 1L) %>%
  ungroup()

# In every country there are exactly six pairs of amounts, so fare and tax were
# drawn together. We check this first.
pairs_per_country <- df %>% distinct(country, fare_bid, tax_bid) %>% count(country)
stopifnot(nrow(pairs_per_country) == 31, all(pairs_per_country$n == 6))

# The two ranks still differ for 989 respondents, all of them in Poland, Romania
# and Sweden. There, one amount belongs to two pairs (fare 2 in Poland and Romania,
# tax 20 in Sweden), which shifts the ranks of the pairs above it. The analysis by
# travel frequency only uses respondents with equal ranks.
unequal_ranks <- df %>% filter(fare_rank != tax_rank) %>% count(country)
stopifnot(sum(unequal_ranks$n) == 989, nrow(unequal_ranks) == 3)
table(fare = df$fare_rank, tax = df$tax_rank)

# ---- Step 7: travel frequency -----------------------------------------------
# Respondents without local public transport stay missing.
df <- df %>%
  mutate(use = case_when(transit_satisf == 9 ~ NA_character_,
                         trips == 1 ~ "Rare",
                         trips == 2 ~ "1-4 trips",
                         trips >= 3 ~ "5+ trips"),
         use = factor(use, levels = c("Rare", "1-4 trips", "5+ trips")))
table(df$trips, df$use, useNA = "ifany")

# ---- Step 8: final checks ---------------------------------------------------
stopifnot(sum(df$zero_arm) == 3039)                          # sample of the main analysis
stopifnot(sum(!df$zero_arm) == 14998)                        # positive amounts
stopifnot(sum(is.na(df$use)) == 273)                         # no local public transport
stopifnot(sum(df$fare_rank == df$tax_rank & !df$zero_arm) == 14009)
# Not in the travel-frequency analysis: 273 without local public transport and 964
# others with unequal ranks. This leaves 16,800 respondents.
stopifnot(sum(!is.na(df$use) & df$fare_rank != df$tax_rank) == 964)
stopifnot(sum(!is.na(df$use) & df$fare_rank == df$tax_rank) == 16800)

# ---- Step 9: save -----------------------------------------------------------
df <- df %>%
  mutate(country_name = country_names[country]) %>%
  select(id, country, country_name, fare_bid, tax_bid, fare_no, tax_no, tax_first, first_no,
         zero_arm, fare_rank, tax_rank, use, transit_satisf, trips, age, gender, education, rural,
         employment, income_low, social_status, econ, social)

saveRDS(df, "data/processed/echoes_votes.rds")
message("01_data.R done: ", nrow(df), " respondents, ", sum(df$zero_arm), " with two zero amounts.")
