# ============================================================
# Replication of Table 1: First Generation Primary Completion
# Mazumder, Rosales-Rueda, Triyana (2019)
# ============================================================

library(tidyverse)
library(haven)
library(fixest)
library(modelsummary)
library(ggplot2)

# ============================================================
# 1. SET PATHS
# ============================================================

project_path <- "/Users/enricoalmadani/Desktop/UChicago/Classes/26_Winter_Quarter/ECON_21110/Project"
path_data    <- file.path(project_path, "data")
path_log     <- file.path(project_path, "log")
path_do      <- file.path(project_path, "do")

# ============================================================
# 2. LOAD DATA
# ============================================================

roster     <- read_dta(file.path(path_data, "roster.dta"))
inpres_new <- read_dta(file.path(path_data, "inpresdata.dta"))

# ============================================================
# 3. COLLAPSE INPRES TO DISTRICT LEVEL AND MERGE
# ============================================================

# inpresdata.dta is individual-level—collapse to one row per district

# Collapse inpresdata.dta from individual-level to district-level
# The following four variables are district-level characteristics from Duflo (2001)
# that were pre-merged onto individuals. They are constant within each district (birthpl):
#   nin   = number of INPRES schools constructed 1973-1978 per 1,000 school-age children
#   ch71  = number of school-age children in the district in 1971 (pre-program)
#   en71  = primary school enrollment rate in the district in 1971 (pre-program)
#   wsppc = allocation of the contemporaneous water & sanitation program 1973-1978
# Since all values are identical within a district, first() is equivalent to mean() or max()

inpres_district <- inpres_new %>%
  select(birthpl, nin, ch71, en71, wsppc) %>%
  group_by(birthpl) %>%
  summarise(
    nin   = first(nin),
    ch71  = first(ch71),
    en71  = first(en71),
    wsppc = first(wsppc)
  ) %>%
  ungroup()

cat("Unique districts in inpres:", nrow(inpres_district), "\n")
cat("nin summary:\n")
print(summary(inpres_district$nin))

# Use match() to merge — left_join has a type conflict issue with this data
roster_key <- as.character(roster$birth_provdist)
inpres_key <- as.character(inpres_district$birthpl)
idx        <- match(roster_key, inpres_key)

cat("Districts matched:", sum(!is.na(idx)), "\n")

df <- roster %>%
  mutate(
    nin   = inpres_district$nin[idx],
    ch71  = inpres_district$ch71[idx],
    en71  = inpres_district$en71[idx],
    wsppc = inpres_district$wsppc[idx]
  )

cat("Rows with nin present after merge:", sum(!is.na(df$nin)), "\n")

# ============================================================
# 4. CONSTRUCT OUTCOME: Primary School Completion
# ============================================================
# Indonesia has multiple school systems so there is no single variable for
# "completed primary" — we manually classify using education type (r_edu)
# and highest grade completed (r_edu_grade)
df <- df %>%
  mutate(
    completeprimary = case_when(
      r_edu >= 3  & r_edu < 10                ~ 1,        # beyond primary
      r_edu == 2  & r_edu_grade == 7          ~ 1,        # exactly primary
      r_edu == 72 & r_edu_grade == 7          ~ 1,        # islamic primary
      r_edu >= 60 & r_edu <= 63               ~ 1,        # college
      r_edu == 73 | r_edu == 74               ~ 1,        # islamic jr/hs
      r_edu == 10 | r_edu == 14 | r_edu > 74  ~ NA_real_, # exclude
      TRUE                                     ~ 0
    )
  )

# Harmonize across waves using MODE — matching Stata's egen mode(), max
# The same person appears up to 5 times across IFLS waves. We take the
# most frequently reported value, breaking ties by taking the higher value.
# This is more conservative than max() — a single wave reporting 1 does
# not override multiple waves reporting 0.
get_mode_max <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_real_)
  tab <- table(x)
  max_freq <- max(tab)
  candidates <- as.numeric(names(tab[tab == max_freq]))
  return(max(candidates))
}

df <- df %>%
  group_by(pidlink) %>%
  mutate(completeprimary = get_mode_max(completeprimary)) %>%
  ungroup()

# Fix edge case: person had only NA responses across all waves
# get_mode_max returns NA_real_ for these already, but just to be safe
df <- df %>%
  mutate(completeprimary = ifelse(is.infinite(completeprimary), NA, completeprimary))

# Verify
cat("completeprimary distribution:\n")
table(df$completeprimary, useNA = "always")

# ============================================================
# 5. CONSTRUCT TREATMENT AND COVARIATES
# ============================================================

df <- df %>%
  mutate(
    # JAVA INDICATOR
    # Flags whether the person was born on Java island (provinces 31-36)
    # Java is the largest and most developed island in Indonesia
    # Used as a demographic control to account for regional differences
    # Note: constructed but not directly included in the regression covariates
    birth_java = birth_prov %in% c("31", "32", "33", "34", "35", "36"),
    
    # ETHNICITY CONTROLS
    # eth_java = 1 if the person is ethnically Javanese (largest ethnic group in Indonesia)
    # Controlled for because Javanese have systematically different education outcomes
    # eth_miss = 1 if ethnicity is unknown — included as a separate dummy so that
    # filling eth_java missing values with 0 below does not bias the ethnicity coefficient
    eth_miss = as.numeric(is.na(eth_java)),
    eth_java = ifelse(is.na(eth_java), 0, eth_java),
    
    # TREATMENT: YOUNG COHORT INDICATOR
    # The INPRES program built schools between 1974-1978
    # young = 1: born 1963-1972, meaning they were aged 2-11 in 1974 => in primary school
    #            when INPRES schools were being constructed => EXPOSED to the program
    # young = 0: born 1950-1962, meaning they were aged 12+ in 1974 => already past
    #            primary school age when construction began => NOT exposed
    # This cohort cutoff is the first source of variation in the DiD design
    young = case_when(
      dob_y >= 1963 & dob_y <= 1972 ~ 1,
      dob_y >= 1950 & dob_y <  1963 ~ 0,
      TRUE ~ NA_real_
    ),
    
    # KEY DiD TREATMENT VARIABLE
    # youngXnin = young × nin, the interaction of:
    # young = cohort exposure (did this person's birth year fall within INPRES?)
    # nin = district intensity (how many INPRES schools were built per 1,000
    #       children in this person's birth district?)
    # This interaction captures BOTH sources of variation simultaneously:
    # the coefficient on youngXnin answers: "did exposed cohorts in high-intensity
    # districts complete primary school at higher rates than unexposed cohorts?"
    youngXnin = young * nin,
    
    # FACTOR VARIABLES FOR FIXED EFFECTS
    # feols() requires factor type to treat these as categorical fixed effects
    # dob_y_f: birth year fixed effects — absorb any nationwide year-of-birth trends
    # dob_m_f: birth month fixed effects — control for seasonal effects on schooling
    # birth_provdist_f: district fixed effects — absorb all time-invariant differences
    #                   between districts (e.g., geography, historical development)
    dob_y_f          = as.factor(dob_y),
    dob_m_f          = as.factor(dob_m),
    birth_provdist_f = as.factor(birth_provdist)
  )

# ============================================================
# 6. TAG ONE OBSERVATION PER PERSON (data is long across waves)
# ============================================================
# The IFLS surveys the same person across up to 5 waves, creating multiple
# rows per person. We need exactly one row per person for the regression
# to avoid double-counting observations.
# 
# Strategy: sort each person's rows by priority order, then tag row 1:
#   - wave: use earliest wave first
#   - dob_y, dob_m: use most consistent birth date
#   - desc(completeprimary): if education differs across waves, prefer the
#     row that says 1 (completed) over 0
#   - desc(eth_java), desc(male): prefer non-missing demographic info
df <- df %>%
  arrange(pidlink, wave, dob_y, dob_m,
          desc(completeprimary), eth_java, male) %>%  # drop desc() on last two
  group_by(pidlink) %>%
  mutate(tag_dob_y = row_number() == 1) %>%
  ungroup()

cat("Unique individuals tagged:", sum(df$tag_dob_y), "\n")
# ============================================================
# 7. DEFINE COVARIATE FORMULAS
# ============================================================

# Interactions of birth-year FE x district pre-program characteristics:
#   ch71  = number of children in district in 1971
#   en71  = enrollment rate in 1971
#   wsppc = water & sanitation program exposure
# District FE absorbed via | birth_provdist_f in feols

# Define two covariate strings to avoid repeating them in each feols() call:
#   cov_all    = used for pooled regression (All), includes male as a control
#   cov_bysex  = used for male/female split regressions, drops male since
#                the sample is already restricted to one sex

# Variables included:
#   youngXnin          = key DiD treatment variable (see step 5)
#   male               = sex indicator, controls for gender differences in completion
#   eth_java, eth_miss = Javanese ethnicity and missing ethnicity flag (see step 5)
#   dob_y_f:ch71       = birth year FE × district children in 1971
#   dob_y_f:en71       = birth year FE × district enrollment rate in 1971
#   dob_y_f:wsppc      = birth year FE × water & sanitation program allocation
#
# The three interaction terms (dob_y_f:ch71, en71, wsppc) are critical:
# INPRES targeted low-enrollment districts, so without these controls we would
# confuse the program's targeting with its effect. By interacting each birth year
# with the pre-program district characteristics, we allow districts that started
# with different conditions to have different time trends — this isolates the
# INPRES effect from pre-existing differences across districts.
#
# District FE (birth_provdist_f) are absorbed directly by feols via | birth_provdist_f
# rather than being listed here explicitly

cov_all   <- "youngXnin + male + eth_java + eth_miss +
               dob_y_f:ch71 + dob_y_f:en71 + dob_y_f:wsppc +
               dob_y_f + dob_m_f"

cov_bysex <- "youngXnin + eth_java + eth_miss +
               dob_y_f:ch71 + dob_y_f:en71 + dob_y_f:wsppc +
               dob_y_f + dob_m_f"
# ============================================================
# 8. PANEL A: FULL SAMPLE (born 1950-1972)
# ============================================================

# Filter to one obs per person (tag_dob_y == TRUE from step 6) and
# restrict to the full analysis window: born 1950-1972
# - Exposed group (young = 1): born 1963-1972, in primary school during INPRES
# - Comparison group (young = 0): born 1950-1962, too old for INPRES
df_main <- df %>%
  filter(tag_dob_y == TRUE,
         dob_y >= 1950, dob_y <= 1972)

# feols() from the fixest package runs OLS with high-dimensional fixed effects
# Formula structure: outcome ~ covariates | fixed_effects
#   completeprimary = outcome (binary: completed primary school)
#   cov_all         = covariate string defined in step 7
#   \| birth_provdist_f = district fixed effects absorbed by feols (faster than
#                        including them as dummies explicitly)
#   cluster = ~birth_provdist_f = standard errors clustered at district level
#             because observations within the same district are correlated

# All individuals (includes male as a control variable)                                                                 
panelA_all <- feols(
  as.formula(paste("completeprimary ~", cov_all, "| birth_provdist_f")),
  data = df_main, cluster = ~birth_provdist_f
)

# Males only (drop male dummy since sample is already restricted)
panelA_male <- feols(
  as.formula(paste("completeprimary ~", cov_bysex, "| birth_provdist_f")),
  data = filter(df_main, male == 1), cluster = ~birth_provdist_f
)

# Females only
panelA_female <- feols(
  as.formula(paste("completeprimary ~", cov_bysex, "| birth_provdist_f")),
  data = filter(df_main, male == 0), cluster = ~birth_provdist_f
)

# ============================================================
# 9. PANEL B: RESTRICTED SAMPLE (1957-1962 or 1968-1972)
# ============================================================

# Panel B sharpens the comparison by excluding cohorts born 1963-1967 who were
# "partially exposed" — they were aged 7-11 in 1974 meaning some may have
# started school before INPRES but finished after. Including them blurs the
# treatment/control distinction.
# 
# Restricted sample:
#   Comparison group: born 1957-1962 (aged 12-17 in 1974, clearly too old)
#   Exposed group:    born 1968-1972 (aged 2-6 in 1974, clearly young enough)
# This gives a cleaner "before vs after" comparison at the cost of sample size.
df_rest <- df %>%
  filter(tag_dob_y == TRUE,
         (dob_y >= 1957 & dob_y <= 1962) | (dob_y >= 1968 & dob_y <= 1972))

# Same three regressions as Panel A but on the restricted sample
# We expect slightly larger coefficients here since the exposed/unexposed
# groups are more clearly separated

# All
panelB_all <- feols(
  as.formula(paste("completeprimary ~", cov_all, "| birth_provdist_f")),
  data = df_rest, cluster = ~birth_provdist_f
)

# Males only
panelB_male <- feols(
  as.formula(paste("completeprimary ~", cov_bysex, "| birth_provdist_f")),
  data = filter(df_rest, male == 1), cluster = ~birth_provdist_f
)

# Females only
panelB_female <- feols(
  as.formula(paste("completeprimary ~", cov_bysex, "| birth_provdist_f")),
  data = filter(df_rest, male == 0), cluster = ~birth_provdist_f
)

# ============================================================
# 10. OUTPUT TABLE
# ============================================================

models <- list(
  "All (A)"    = panelA_all,
  "Male (A)"   = panelA_male,
  "Female (A)" = panelA_female,
  "All (B)"    = panelB_all,
  "Male (B)"   = panelB_male,
  "Female (B)" = panelB_female
)

# Print to console
modelsummary(
  models,
  coef_map = c("youngXnin" = "Born 1963-1972 x INPRES"),
  stars    = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  gof_map  = c("nobs", "r.squared")
)

# Save to LaTeX
modelsummary(
  models,
  coef_map = c("youngXnin" = "Born 1963-1972 x INPRES"),
  stars    = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  gof_map  = c("nobs", "r.squared"),
  output   = file.path(path_log, "table1_replication.tex")
)

cat("Done! Table saved to", file.path(path_log, "table1_replication.tex"), "\n")

# ============================================================
# OPTIONAL. Why Our Results Differ?
# ============================================================

# 1. Check Whether IFLS-East is Included in the roster.dta
# The Stata do file creates wave_east = cond(wave==6, 1, 0)
# IFLS-East is wave 6. Check if it exists in your roster:

cat("Wave distribution in roster:\n")
table(roster$wave, useNA = "always")

# IFLS-East covers 7 eastern provinces:
# East Nusa Tenggara, East Kalimantan, Southeast Sulawesi,
# Maluku, North Maluku, West Papua, Papua
# Province codes in Indonesia: 53, 64, 74, 81, 82, 91, 92
cat("\nProvince distribution:\n")
table(roster$birth_prov, useNA = "always")

# Quick summary
cat("\nIFLS-East observations (wave == 6):", sum(roster$wave == 6, na.rm = TRUE), "\n")
cat("Total observations:", nrow(roster), "\n")

# 2. Is INPRES data different from what the paper used?
# The paper reports these summary statistics for nin (Table 1 notes):
# Mean ~ 1.98 schools per 1,000 children
# Our inpresdata.dta gives mean = 2.33

# Compare district counts
cat("Districts in our inpresdata:", nrow(inpres_district), "\n")
cat("Paper reports: ~300 districts (IFLS + IFLS-East)\n")

# Compare nin distribution
cat("\nOur nin summary:\n")
print(summary(inpres_district$nin))

cat("\nPaper's reported nin mean: ~1.98\n")
cat("Our nin mean:", mean(inpres_district$nin, na.rm = TRUE), "\n")
cat("Difference:", mean(inpres_district$nin, na.rm=TRUE) - 1.98, "\n")

# Check if inpres_distcode (the official but empty file) has MORE districts
# even if the variables are NA --- this tells us if we're missing districts
inpres_official <- read_dta(file.path(path_data, "inpres_distcode.dta"))
cat("\nDistricts in official inpres_distcode:", nrow(inpres_official), "\n")
cat("Districts in our inpresdata:", nrow(inpres_district), "\n")
cat("Missing districts:", nrow(inpres_official) - nrow(inpres_district), "\n")

# Check which districts are in the official file but NOT in our data
official_districts <- as.character(inpres_official$birth_provdist)
our_districts      <- as.character(inpres_district$birthpl)
missing_districts  <- setdiff(official_districts, our_districts)
cat("\nDistricts in official file but missing from our data:\n")
print(missing_districts)

# ============================================================
# SAVE TABLE 1 DATASET before df is overwritten by Table 2
# ============================================================
# df currently = roster with nin merged + completeprimary + all covariates
# We save it here so the extension event study can use it later
df_t1 <- df

# ============================================================
# Replication of Table 2: Second Generation EBTANAS Score
# Mazumder, Rosales-Rueda, Triyana (2019)
# ============================================================

# ============================================================
# 1. LOAD DATA
# ============================================================

# children.dta: parent-child matched dataset. Each row is a child.
#   pidlink     = child's unique ID
#   mom_*       = mother's characteristics (birth year, birth district, etc.)
#   dad_*       = father's characteristics
#   dob_y/dob_m = child's birth year and month
#   male        = child's sex
children <- read_dta(file.path(path_data, "children.dta"))

# edu.dta: children's EBTANAS national primary school exam scores
#   z_totprim   = standardized total exam score (mean 0, SD 1 within each exam year)
#                 this is the KEY OUTCOME for Table 2
#   prim_examyr = year the child took the exam
edu <- read_dta(file.path(path_data, "edu.dta"))

# ============================================================
# 2. MERGE INPRES ONTO CHILDREN — SEPARATELY FOR MOM AND DAD
# ============================================================

# Mother's INPRES variables — keyed on mother's birth district
mom_idx <- match(as.character(children$mom_birthprovdis), inpres_key)
cat("Mom districts matched:", sum(!is.na(mom_idx)), "\n")

# Father's INPRES variables — keyed on father's birth district
dad_idx <- match(as.character(children$dad_birthprovdis), inpres_key)
cat("Dad districts matched:", sum(!is.na(dad_idx)), "\n")

children <- children %>%
  mutate(
    mom_nin   = inpres_district$nin[mom_idx],
    mom_ch71  = inpres_district$ch71[mom_idx],
    mom_en71  = inpres_district$en71[mom_idx],
    mom_wsppc = inpres_district$wsppc[mom_idx],
    dad_nin   = inpres_district$nin[dad_idx],
    dad_ch71  = inpres_district$ch71[dad_idx],
    dad_en71  = inpres_district$en71[dad_idx],
    dad_wsppc = inpres_district$wsppc[dad_idx]
  )

# ============================================================
# 3. CONSTRUCT prim_examyr AND MERGE WITH EDUCATION DATA
# ============================================================

# prim_examyr does not exist as a single column in edu.dta
# The exam year is stored wave-by-wave as sch_examyear1_w2 through sch_examyear1_w6
# We coalesce across waves taking the first non-missing value per child
edu <- edu %>%
  mutate(
    prim_examyr = coalesce(
      sch_examyear1_w2,
      sch_examyear1_w3,
      sch_examyear1_w4,
      sch_examyear1_w5,
      sch_examyear1_w6
    )
  )

# Merge edu onto children many-to-one on pidlink
# z_totprim    = standardized primary exam score (our outcome)
# prim_examyr  = year of exam (used as fixed effect in regression)
# Note: the Stata filter prim_examyr > 1986 & < 2015 will drop implausibly
# early exam years (some go back to 1975) at the regression stage
df <- children %>%
  left_join(
    edu %>% select(pidlink, z_totprim, prim_examyr),
    by = "pidlink"
  )

cat("Rows after merging with edu:", nrow(df), "\n")
cat("Children with z_totprim:", sum(!is.na(df$z_totprim)), "\n")
cat("Children with prim_examyr:", sum(!is.na(df$prim_examyr)), "\n")

# ============================================================
# 6. CONSTRUCT PARENTAL TREATMENT VARIABLES
# ============================================================

# For BOTH mother and father, we construct the same DiD variables as Table 1:
#   [parent]_young    = 1 if parent born 1963-1972 (exposed to INPRES)
#                     = 0 if parent born 1950-1962 (too old for INPRES)
#   [parent]_youngXnin = young × nin = the DiD treatment interaction
#                        "was the parent born at the right time AND in a
#                         district that got many new schools?"
# This is the intergenerational extension: instead of asking "did YOU
# benefit from INPRES?" we ask "did YOUR PARENT benefit from INPRES?"
# and then measure the effect on the CHILD's test score.

df <- df %>%
  mutate(
    # MOTHER'S treatment
    # mom_yob = mother's year of birth
    # mom_nin = INPRES intensity in mother's birth district
    mom_young = case_when(
      mom_yob >= 1963 & mom_yob <= 1972 ~ 1,  # mother was exposed to INPRES
      mom_yob >= 1950 & mom_yob <  1963 ~ 0,  # mother too old for INPRES
      TRUE ~ NA_real_
    ),
    mom_youngXnin = mom_young * mom_nin,  # key maternal DiD term
    
    # FATHER'S treatment
    # dad_yob = father's year of birth
    # dad_nin = INPRES intensity in father's birth district
    dad_young = case_when(
      dad_yob >= 1963 & dad_yob <= 1972 ~ 1,  # father was exposed to INPRES
      dad_yob >= 1950 & dad_yob <  1963 ~ 0,  # father too old for INPRES
      TRUE ~ NA_real_
    ),
    dad_youngXnin = dad_young * dad_nin,  # key paternal DiD term
    
    # Fix: ensure month of birth is integer (avoids factor level mismatches)
    dad_mob = as.integer(dad_mob),
    mom_mob = as.integer(mom_mob)
  )

# ============================================================
# 7. CONSTRUCT CHILD-LEVEL COVARIATES
# ============================================================

# Ethnicity: take the max across waves (= 1 if ever self-identified as Javanese)
# Same logic as Table 1 — fill missing with 0 and flag with eth_miss
df <- df %>%
  group_by(pidlink) %>%
  mutate(eth_java = max(eth_java, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    eth_java = ifelse(is.infinite(eth_java), NA, eth_java),
    eth_miss = as.numeric(is.na(eth_java)),
    eth_java = ifelse(is.na(eth_java), 0, eth_java)
  )

# Birth order: ch_first = 1 if child is firstborn
# Firstborn children tend to receive more parental investment, so we control for it
# Primary: use ch_birth_order if available
# Fallback: identify the child with the earliest birth year within each mother's children
df <- df %>%
  mutate(ch_first = ifelse(!is.na(ch_birth_order),
                           as.numeric(ch_birth_order == 1), NA)) %>%
  group_by(mom_pidlink) %>%
  mutate(
    min_dob_y = min(dob_y, na.rm = TRUE),
    ch_first  = case_when(
      !is.na(ch_first)   ~ ch_first,       # use birth order if available
      dob_y == min_dob_y ~ 1,              # earliest born = firstborn
      !is.na(dob_y)      ~ 0,              # others = not firstborn
      TRUE               ~ NA_real_
    )
  ) %>%
  select(-min_dob_y) %>%
  ungroup()

# ============================================================
# 8. TAG ONE OBSERVATION PER CHILD
# ============================================================

# Children appear across multiple waves — keep one row per child.
# Prioritize rows with a valid test score, then sort by exam year,
# mother's birth info, and child's birth date.
df <- df %>%
  arrange(pidlink,
          desc(!is.na(z_totprim)),   # prefer rows with a test score
          prim_examyr,
          mom_birthprovdis, mom_yob, mom_mob,
          dob_y, dob_m) %>%
  group_by(pidlink) %>%
  mutate(tag = row_number() == 1) %>%
  ungroup()

cat("Unique children tagged:", sum(df$tag), "\n")

# ============================================================
# 9. FACTOR VARIABLES AND COVARIATE FORMULAS
# ============================================================
df <- df %>%
  mutate(
    mom_yob_f           = as.factor(mom_yob),
    mom_mob_f           = as.factor(mom_mob),
    dad_yob_f           = as.factor(dad_yob),
    dad_mob_f           = as.factor(dad_mob),
    dob_y_f             = as.factor(dob_y),
    dob_m_f             = as.factor(dob_m),
    prim_examyr_f       = as.factor(prim_examyr),
    mom_birthprovdis_f  = as.factor(mom_birthprovdis),  # note: no trailing 't'
    dad_birthprovdis_f  = as.factor(dad_birthprovdis)
  )

# MATERNAL covariates (all children — includes male as control)
#   mom_youngXnin          = key DiD: mother's cohort × her district intensity
#   mom_yob_f:mom_ch71/en71/wsppc = birth year FE × pre-program district chars
#                            (controls for non-random program targeting)
#   mom_yob_f, mom_mob_f   = mother's birth year and month FE
#   dob_y_f, dob_m_f       = child's birth year and month FE
#   eth_java, eth_miss      = child's ethnicity controls
#   ch_first               = firstborn indicator (more parental investment)
#   male                   = child's sex
#   prim_examyr_f          = exam year FE (controls for exam difficulty changes)
# District FE: mom_birthprovdis_f absorbed via | in feols
cov_mom <- "mom_youngXnin +
            mom_yob_f:mom_ch71 + mom_yob_f:mom_en71 + mom_yob_f:mom_wsppc +
            mom_yob_f + mom_mob_f +
            dob_y_f + dob_m_f +
            eth_java + eth_miss + ch_first + male +
            prim_examyr_f"

# Same but for male/female split (drop male since sample is already one sex)
cov_mom_bysex <- "mom_youngXnin +
                  mom_yob_f:mom_ch71 + mom_yob_f:mom_en71 + mom_yob_f:mom_wsppc +
                  mom_yob_f + mom_mob_f +
                  dob_y_f + dob_m_f +
                  eth_java + eth_miss + ch_first +
                  prim_examyr_f"

# PATERNAL covariates — same structure but using dad's birth year and district
cov_dad <- "dad_youngXnin +
            dad_yob_f:dad_ch71 + dad_yob_f:dad_en71 + dad_yob_f:dad_wsppc +
            dad_yob_f + dad_mob_f +
            dob_y_f + dob_m_f +
            eth_java + eth_miss + ch_first + male +
            prim_examyr_f"

cov_dad_bysex <- "dad_youngXnin +
                  dad_yob_f:dad_ch71 + dad_yob_f:dad_en71 + dad_yob_f:dad_wsppc +
                  dad_yob_f + dad_mob_f +
                  dob_y_f + dob_m_f +
                  eth_java + eth_miss + ch_first +
                  prim_examyr_f"

# ============================================================
# 10. PANEL A: FULL SAMPLE (parent born 1950-1972)
# ============================================================
# Sample filters (matching Stata):
#   tag == TRUE           → one obs per child
#   mom/dad_yob 1950-1972 → parent in the analysis birth window
#   prim_examyr 1987-2014 → valid exam year range
# District FE and clustering at PARENT's birth district (not child's) —
# because treatment varies at the parent's birth district level

# --- MATERNAL ---
panelA_mom_all <- feols(
  as.formula(paste("z_totprim ~", cov_mom, "| mom_birthprovdis_f")),
  data    = filter(df, tag == TRUE,
                   mom_yob >= 1950, mom_yob <= 1972,
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~mom_birthprovdis_f
)

panelA_mom_boys <- feols(
  as.formula(paste("z_totprim ~", cov_mom_bysex, "| mom_birthprovdis_f")),
  data    = filter(df, tag == TRUE, male == 1,
                   mom_yob >= 1950, mom_yob <= 1972,
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~mom_birthprovdis_f
)

panelA_mom_girls <- feols(
  as.formula(paste("z_totprim ~", cov_mom_bysex, "| mom_birthprovdis_f")),
  data    = filter(df, tag == TRUE, male == 0,
                   mom_yob >= 1950, mom_yob <= 1972,
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~mom_birthprovdis_f
)

# --- PATERNAL ---
panelA_dad_all <- feols(
  as.formula(paste("z_totprim ~", cov_dad, "| dad_birthprovdis_f")),
  data    = filter(df, tag == TRUE,
                   dad_yob >= 1950, dad_yob <= 1972,
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~dad_birthprovdis_f
)

panelA_dad_boys <- feols(
  as.formula(paste("z_totprim ~", cov_dad_bysex, "| dad_birthprovdis_f")),
  data    = filter(df, tag == TRUE, male == 1,
                   dad_yob >= 1950, dad_yob <= 1972,
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~dad_birthprovdis_f
)

panelA_dad_girls <- feols(
  as.formula(paste("z_totprim ~", cov_dad_bysex, "| dad_birthprovdis_f")),
  data    = filter(df, tag == TRUE, male == 0,
                   dad_yob >= 1950, dad_yob <= 1972,
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~dad_birthprovdis_f
)

# ============================================================
# 11. PANEL B: RESTRICTED SAMPLE
# ============================================================
# Exclude partially exposed parents (born 1963-1967, aged 7-11 in 1974)
# Comparison: parent born 1957-1962 (clearly too old)
# Exposed:    parent born 1968-1972 (clearly young enough)

# --- MATERNAL ---
panelB_mom_all <- feols(
  as.formula(paste("z_totprim ~", cov_mom, "| mom_birthprovdis_f")),
  data    = filter(df, tag == TRUE,
                   (mom_yob >= 1957 & mom_yob <= 1962) |
                     (mom_yob >= 1968 & mom_yob <= 1972),
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~mom_birthprovdis_f
)

panelB_mom_boys <- feols(
  as.formula(paste("z_totprim ~", cov_mom_bysex, "| mom_birthprovdis_f")),
  data    = filter(df, tag == TRUE, male == 1,
                   (mom_yob >= 1957 & mom_yob <= 1962) |
                     (mom_yob >= 1968 & mom_yob <= 1972),
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~mom_birthprovdis_f
)

panelB_mom_girls <- feols(
  as.formula(paste("z_totprim ~", cov_mom_bysex, "| mom_birthprovdis_f")),
  data    = filter(df, tag == TRUE, male == 0,
                   (mom_yob >= 1957 & mom_yob <= 1962) |
                     (mom_yob >= 1968 & mom_yob <= 1972),
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~mom_birthprovdis_f
)

# --- PATERNAL ---
panelB_dad_all <- feols(
  as.formula(paste("z_totprim ~", cov_dad, "| dad_birthprovdis_f")),
  data    = filter(df, tag == TRUE,
                   (dad_yob >= 1957 & dad_yob <= 1962) |
                     (dad_yob >= 1968 & dad_yob <= 1972),
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~dad_birthprovdis_f
)

panelB_dad_boys <- feols(
  as.formula(paste("z_totprim ~", cov_dad_bysex, "| dad_birthprovdis_f")),
  data    = filter(df, tag == TRUE, male == 1,
                   (dad_yob >= 1957 & dad_yob <= 1962) |
                     (dad_yob >= 1968 & dad_yob <= 1972),
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~dad_birthprovdis_f
)

panelB_dad_girls <- feols(
  as.formula(paste("z_totprim ~", cov_dad_bysex, "| dad_birthprovdis_f")),
  data    = filter(df, tag == TRUE, male == 0,
                   (dad_yob >= 1957 & dad_yob <= 1962) |
                     (dad_yob >= 1968 & dad_yob <= 1972),
                   prim_examyr > 1986, prim_examyr < 2015),
  cluster = ~dad_birthprovdis_f
)

# ============================================================
# 12. OUTPUT TABLES
# ============================================================

models_A <- list(
  "Mom All"   = panelA_mom_all,
  "Mom Boys"  = panelA_mom_boys,
  "Mom Girls" = panelA_mom_girls,
  "Dad All"   = panelA_dad_all,
  "Dad Boys"  = panelA_dad_boys,
  "Dad Girls" = panelA_dad_girls
)

models_B <- list(
  "Mom All"   = panelB_mom_all,
  "Mom Boys"  = panelB_mom_boys,
  "Mom Girls" = panelB_mom_girls,
  "Dad All"   = panelB_dad_all,
  "Dad Boys"  = panelB_dad_boys,
  "Dad Girls" = panelB_dad_girls
)

cat("\n=== PANEL A: FULL SAMPLE ===\n")
modelsummary(
  models_A,
  coef_map = c("mom_youngXnin" = "Mother Born 1963-1972 x INPRES",
               "dad_youngXnin" = "Father Born 1963-1972 x INPRES"),
  stars    = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  gof_map  = c("nobs", "r.squared")
)

cat("\n=== PANEL B: RESTRICTED SAMPLE ===\n")
modelsummary(
  models_B,
  coef_map = c("mom_youngXnin" = "Mother Born 1968-1972 x INPRES",
               "dad_youngXnin" = "Father Born 1968-1972 x INPRES"),
  stars    = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  gof_map  = c("nobs", "r.squared")
)

# ============================================================
# Extension: Dynamic DiD / Event Study
# Mazumder, Rosales-Rueda, Triyana (2019) Replication
# ============================================================
# The original paper collapses all exposed cohorts (born 1963-1972)
# into a single binary `young` dummy. This extension replaces that
# with birth-year-specific coefficients interacted with INPRES
# intensity (nin), producing an event study plot that:
#   (1) Tests parallel pre-trends formally (pre-1963 coefficients)
#   (2) Reveals within-treatment heterogeneity (partial vs full exposure)
#   (3) Shows the dose-response pattern across birth cohorts
#
# Two versions:
#   Version 1: nin continuous — faithful to the paper's design
#   Version 2: high_nin binary — median split, easier to plot
#
# Uses df_t1 saved before Table 2 overwrote df
# ============================================================

# ============================================================
# 1. BUILD EVENT STUDY SAMPLE FROM df_t1
# ============================================================
# df_t1 = Table 1 roster dataset with nin, completeprimary,
# tag_dob_y, birth_provdist_f, dob_y_f, eth_java, eth_miss
# all already constructed — nothing to rebuild

df_event <- df_t1 %>%
  filter(
    tag_dob_y == TRUE,               # one obs per person (same as Table 1)
    dob_y >= 1950 & dob_y <= 1972,   # full cohort window
    !is.na(nin),
    !is.na(completeprimary)
  ) %>%
  mutate(
    # Binary treatment for Version 2: above-median INPRES intensity
    high_nin = as.integer(nin > median(nin, na.rm = TRUE))
  )

cat("Event study sample N:", nrow(df_event), "\n")
cat("nin median (used for high_nin split):", median(df_event$nin, na.rm = TRUE), "\n")
cat("Birth year range:", range(df_event$dob_y), "\n")

# ============================================================
# i(dob_y, nin, ref = 1962) creates one interaction per birth year:
#   dob_y_t × nin  for all t ≠ 1962
# β_t = in birth year t, effect of 1 extra INPRES school per 1,000 children
#       on primary completion, relative to the reference cohort born in 1962
# Pre-1963 β_t should be ~0 (parallel trends)
# Post-1963 β_t should rise (treatment effect, larger for later cohorts)
# The trend controls (i(dob_y, en71/ch71/wsppc)) mirror Table 1 exactly

es_continuous <- feols(
  completeprimary ~
    i(dob_y, nin,   ref = 1962) +    # main: birth year × nin
    i(dob_y, en71,  ref = 1962) +    # trend control: enrollment
    i(dob_y, ch71,  ref = 1962) +    # trend control: children per capita
    i(dob_y, wsppc, ref = 1962) +    # trend control: govt spending
    eth_java + eth_miss               # individual controls
    | birth_provdist_f + dob_y_f,    # district FE + birth-year FE
  data    = df_event,
  cluster = ~birth_provdist_f
)

summary(es_continuous)


# ============================================================
# 4. EXTRACT COEFFICIENTS FOR PLOTTING
# ============================================================

extract_event_coefs <- function(model, var_name) {
  coefs <- coef(model)
  ses   <- se(model)
  idx   <- grep(paste0(":", var_name, "$"), names(coefs))

  # Parse birth year from names like "dob_y::1963:nin"
  years <- as.integer(
    gsub(".*::(\\d+):.*", "\\1", names(coefs)[idx])
  )

  tibble(
    year  = years,
    coef  = coefs[idx],
    se    = ses[idx],
    ci_lo = coefs[idx] - 1.96 * ses[idx],
    ci_hi = coefs[idx] + 1.96 * ses[idx]
  ) %>%
  # Reference year: β = 0 by construction
  add_row(year = 1962, coef = 0, se = 0, ci_lo = 0, ci_hi = 0) %>%
  arrange(year)
}

coefs_continuous <- extract_event_coefs(es_continuous, "nin")

cat("\nContinuous nin coefficients:\n")
print(coefs_continuous)

# ============================================================
# 5. PLOT EVENT STUDY
# ============================================================

p_continuous <- ggplot(coefs_continuous, aes(x = year, y = coef)) +

  # Shaded regions: pre-program (gray), partial exposure (yellow)
  annotate("rect", xmin = 1950, xmax = 1962.5,
           ymin = -Inf, ymax = Inf, fill = "#f0f0f0", alpha = 0.6) +
  annotate("rect", xmin = 1962.5, xmax = 1967.5,
           ymin = -Inf, ymax = Inf, fill = "#fff3cd", alpha = 0.5) +

  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray40", linewidth = 0.5) +
  geom_vline(xintercept = 1962.5, linetype = "solid",
             color = "gray30", linewidth = 0.6) +

  geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi),
              fill = "#2c7bb6", alpha = 0.15) +
  geom_line(color  = "#2c7bb6", linewidth = 0.8) +
  geom_point(color = "#2c7bb6", size = 2) +

  annotate("text", x = 1955, y = max(coefs_continuous$ci_hi, na.rm=TRUE) * 0.9,
           label = "Pre-program\n(parallel trends test)",
           size = 3, color = "gray40", hjust = 0.5) +
  annotate("text", x = 1965, y = max(coefs_continuous$ci_hi, na.rm=TRUE) * 0.9,
           label = "Partial\nexposure",
           size = 3, color = "#b8860b", hjust = 0.5) +
  annotate("text", x = 1970, y = max(coefs_continuous$ci_hi, na.rm=TRUE) * 0.9,
           label = "Full\nexposure",
           size = 3, color = "#2c7bb6", hjust = 0.5) +

  scale_x_continuous(breaks = seq(1950, 1972, by = 2)) +
  labs(
    title    = "Event Study: Effect of INPRES on Primary School Completion",
    subtitle = "Continuous treatment (nin). Reference year: 1962.",
    x        = "Birth year",
    y        = expression(hat(beta)[t] ~ "(coefficient on birth year × nin)"),
    caption  = paste(
      "Notes: Each point is the interaction of birth-year dummy × nin from feols().",
      "Specification includes district and birth-year FE, trend controls interacted",
      "with en71/ch71/wsppc, clustered SEs at district level. 95% CIs shaded.",
      "Gray = pre-program; yellow = partial exposure (1963-1967); white = full exposure (1968-1972)."
    )
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 12),
    plot.subtitle      = element_text(size = 9, color = "gray40"),
    plot.caption       = element_text(size = 7, color = "gray50", hjust = 0),
    axis.text.x        = element_text(angle = 45, hjust = 1),
    panel.grid.major.y = element_line(color = "gray90", linewidth = 0.3)
  )

print(p_continuous)
ggsave(file.path(project_path, "output", "event_study_continuous.pdf"),
       p_continuous, width = 8, height = 5)

# ============================================================
# 8. FORMAL PRE-TREND WALD TEST
# ============================================================
# Test whether all pre-1963 coefficients are jointly zero.
# Failure to reject supports the parallel trends assumption.

pre_names_cont <- names(coef(es_continuous)) %>%
  grep(":nin$", ., value = TRUE) %>%
  grep(paste(1950:1961, collapse="|"), ., value = TRUE)

pre_names_bin <- names(coef(es_binary)) %>%
  grep(":high_nin$", ., value = TRUE) %>%
  grep(paste(1950:1961, collapse="|"), ., value = TRUE)

cat("\n--- Pre-trend Wald test: continuous nin ---\n")
print(wald(es_continuous, keep = pre_names_cont))

cat("\n--- Pre-trend Wald test: binary high_nin ---\n")
print(wald(es_binary, keep = pre_names_bin))

# ============================================================
# 9. SEX-SPLIT EVENT STUDY — continuous nin
# ============================================================
# Table 1 shows female effect (0.026*) > male (0.020, insig)
# If INPRES drove primary completion more for girls, we expect
# post-1963 coefficients to be larger/more positive for females

es_female <- feols(
  completeprimary ~
    i(dob_y, nin,   ref = 1962) +
    i(dob_y, en71,  ref = 1962) +
    i(dob_y, ch71,  ref = 1962) +
    i(dob_y, wsppc, ref = 1962) +
    eth_java + eth_miss
  | birth_provdist_f + dob_y_f,
  data    = filter(df_event, male == 0),
  cluster = ~birth_provdist_f
)

es_male <- feols(
  completeprimary ~
    i(dob_y, nin,   ref = 1962) +
    i(dob_y, en71,  ref = 1962) +
    i(dob_y, ch71,  ref = 1962) +
    i(dob_y, wsppc, ref = 1962) +
    eth_java + eth_miss
  | birth_provdist_f + dob_y_f,
  data    = filter(df_event, male == 1),
  cluster = ~birth_provdist_f
)

# Extract coefficients for each sex
coefs_female <- extract_event_coefs(es_female, "nin") %>%
  mutate(sex = "Female")
coefs_male   <- extract_event_coefs(es_male,   "nin") %>%
  mutate(sex = "Male")

coefs_bysex <- bind_rows(coefs_female, coefs_male)

# ============================================================
# 10. PLOT: SEX-SPLIT — side by side panels
# ============================================================

p_bysex <- ggplot(coefs_bysex, aes(x = year, y = coef)) +
  
  annotate("rect", xmin = 1950, xmax = 1962.5,
           ymin = -Inf, ymax = Inf, fill = "#f0f0f0", alpha = 0.6) +
  annotate("rect", xmin = 1962.5, xmax = 1967.5,
           ymin = -Inf, ymax = Inf, fill = "#fff3cd", alpha = 0.5) +
  
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray40", linewidth = 0.5) +
  geom_vline(xintercept = 1962.5, linetype = "solid",
             color = "gray30", linewidth = 0.6) +
  
  geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi,
                  fill = sex), alpha = 0.15) +
  geom_line(aes(color = sex), linewidth = 0.8) +
  geom_point(aes(color = sex), size = 2) +
  
  scale_color_manual(values = c("Female" = "#d7191c",
                                "Male"   = "#2c7bb6")) +
  scale_fill_manual(values  = c("Female" = "#d7191c",
                                "Male"   = "#2c7bb6")) +
  
  facet_wrap(~sex, ncol = 2) +
  
  scale_x_continuous(breaks = seq(1950, 1972, by = 4)) +
  
  labs(
    title    = "Event Study by Sex: Effect of INPRES on Primary School Completion",
    subtitle = "Continuous treatment (nin). Reference year: 1962.",
    x        = "Birth year",
    y        = expression(hat(beta)[t] ~ "(coefficient on birth year × nin)"),
    caption  = paste(
      "Notes: Separate feols() by sex. Specification includes district and birth-year FE,",
      "trend controls interacted with en71/ch71/wsppc, clustered SEs at district level.",
      "95% CIs shaded. Gray = pre-program; yellow = partial exposure (1963-1967)."
    )
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 12),
    plot.subtitle      = element_text(size = 9, color = "gray40"),
    plot.caption       = element_text(size = 7, color = "gray50", hjust = 0),
    axis.text.x        = element_text(angle = 45, hjust = 1),
    panel.grid.major.y = element_line(color = "gray90", linewidth = 0.3),
    legend.position    = "none",
    strip.text         = element_text(face = "bold", size = 11)
  )

print(p_bysex)
ggsave(file.path(project_path, "output", "event_study_bysex.pdf"),
       p_bysex, width = 10, height = 5)

# ============================================================
# 11. PLACEBO TEST — Fake Cutoff at 1956
# ============================================================
# If the DiD design is valid, a fake treatment cutoff should
# produce a coefficient near zero and insignificant.
#
# Strategy:
#   - Restrict to PRE-PROGRAM cohorts only (born 1950-1962)
#   - Pretend INPRES started in 1956 instead of 1963
#   - young_placebo = 1 if born 1956-1962 (fake "exposed")
#   - young_placebo = 0 if born 1950-1955 (fake "control")
#   - Run the exact same regression as Table 1
#
# Null hypothesis: coefficient on young_placebo × nin = 0
# If we reject → pre-existing trends are driving Table 1
# If we fail to reject → design is valid

df_placebo <- df_t1 %>%
  filter(
    tag_dob_y == TRUE,
    dob_y >= 1950 & dob_y <= 1962,   # pre-program cohorts only
    !is.na(nin),
    !is.na(completeprimary)
  ) %>%
  mutate(
    # Fake treatment: born 1956-1962 = "exposed", 1950-1955 = "control"
    young_placebo    = case_when(
      dob_y >= 1956 & dob_y <= 1962 ~ 1,
      dob_y >= 1950 & dob_y <  1956 ~ 0,
      TRUE ~ NA_real_
    ),
    youngXnin_placebo = young_placebo * nin
  )

cat("Placebo sample N:", nrow(df_placebo), "\n")
cat("Fake exposed (1956-1962):", sum(df_placebo$young_placebo == 1, na.rm=TRUE), "\n")
cat("Fake control (1950-1955):", sum(df_placebo$young_placebo == 0, na.rm=TRUE), "\n")

# ============================================================
# 12. RUN PLACEBO REGRESSIONS
# ============================================================
# Exact same specification as Table 1 — just swap youngXnin
# for youngXnin_placebo and restrict to pre-program cohorts

cov_placebo_all <- "youngXnin_placebo + male + eth_java + eth_miss +
                    dob_y_f:ch71 + dob_y_f:en71 + dob_y_f:wsppc +
                    dob_y_f + dob_m_f"

cov_placebo_sex <- "youngXnin_placebo + eth_java + eth_miss +
                    dob_y_f:ch71 + dob_y_f:en71 + dob_y_f:wsppc +
                    dob_y_f + dob_m_f"

# All
placebo_all <- feols(
  as.formula(paste("completeprimary ~", cov_placebo_all, "| birth_provdist_f")),
  data    = df_placebo,
  cluster = ~birth_provdist_f
)

# Female only
placebo_female <- feols(
  as.formula(paste("completeprimary ~", cov_placebo_sex, "| birth_provdist_f")),
  data    = filter(df_placebo, male == 0),
  cluster = ~birth_provdist_f
)

# Male only
placebo_male <- feols(
  as.formula(paste("completeprimary ~", cov_placebo_sex, "| birth_provdist_f")),
  data    = filter(df_placebo, male == 1),
  cluster = ~birth_provdist_f
)

cat("\n=== PLACEBO TEST RESULTS (fake cutoff 1956) ===\n")
modelsummary(
  list("All" = placebo_all, "Female" = placebo_female, "Male" = placebo_male),
  coef_map = c("youngXnin_placebo" = "Placebo (born 1956-1962) × INPRES"),
  stars    = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  gof_map  = c("nobs", "r.squared")
)

# Extract key numbers for comparison with Table 1
placebo_coef_all    <- coef(placebo_all)["youngXnin_placebo"]
placebo_se_all      <- se(placebo_all)["youngXnin_placebo"]
placebo_pval_all    <- pvalue(placebo_all)["youngXnin_placebo"]

table1_coef <- 0.024   # our Table 1 Panel A all-sample estimate
table1_se   <- 0.013

cat("\n--- Comparison ---\n")
cat(sprintf("Table 1 (real cutoff 1963):  β = %.4f, SE = %.4f\n",
            table1_coef, table1_se))
cat(sprintf("Placebo (fake cutoff 1956):  β = %.4f, SE = %.4f, p = %.4f\n",
            placebo_coef_all, placebo_se_all, placebo_pval_all))

# ============================================================
# 13. PLOT: Placebo vs Real Coefficient
# ============================================================
# Visual comparison of placebo vs real Table 1 estimates
# across all, female, male subgroups

real_ests <- tibble(
  group = c("All", "Female", "Male"),
  est   = c(0.024, 0.026, 0.020),
  se    = c(0.013, 0.014, 0.016),
  type  = "Real (cutoff 1963)"
)

placebo_ests <- tibble(
  group = c("All", "Female", "Male"),
  est   = c(
    coef(placebo_all)["youngXnin_placebo"],
    coef(placebo_female)["youngXnin_placebo"],
    coef(placebo_male)["youngXnin_placebo"]
  ),
  se    = c(
    se(placebo_all)["youngXnin_placebo"],
    se(placebo_female)["youngXnin_placebo"],
    se(placebo_male)["youngXnin_placebo"]
  ),
  type  = "Placebo (fake cutoff 1956)"
)

plot_data <- bind_rows(real_ests, placebo_ests) %>%
  mutate(
    ci_lo = est - 1.96 * se,
    ci_hi = est + 1.96 * se,
    group = factor(group, levels = c("All", "Female", "Male")),
    type  = factor(type,  levels = c("Real (cutoff 1963)",
                                     "Placebo (fake cutoff 1956)"))
  )

p_placebo <- ggplot(plot_data,
                    aes(x = group, y = est,
                        color = type, shape = type)) +
  
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray40", linewidth = 0.5) +
  
  geom_pointrange(aes(ymin = ci_lo, ymax = ci_hi),
                  position = position_dodge(width = 0.5),
                  linewidth = 0.8, size = 0.8) +
  
  scale_color_manual(values = c("Real (cutoff 1963)"        = "#2c7bb6",
                                "Placebo (fake cutoff 1956)" = "#d7191c")) +
  scale_shape_manual(values = c("Real (cutoff 1963)"        = 16,
                                "Placebo (fake cutoff 1956)" = 17)) +
  
  labs(
    title    = "Placebo Test: Real vs Fake Treatment Cutoff",
    subtitle = "Placebo uses pre-program cohorts only (1950–1962), fake cutoff at 1956.",
    x        = NULL,
    y        = expression(hat(beta) ~ "(effect of nin on primary completion)"),
    color    = NULL, shape = NULL,
    caption  = paste(
      "Notes: Blue = real Table 1 Panel A estimates (cutoff 1963, born 1950-1972).",
      "Red = placebo estimates using only pre-program cohorts (born 1950-1962)",
      "with a fake cutoff at 1956. Same specification as Table 1 in both cases.",
      "Clustered SEs at district level. 95% CIs shown."
    )
  ) +
  
  theme_classic(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 12),
    plot.subtitle      = element_text(size = 9, color = "gray40"),
    plot.caption       = element_text(size = 7, color = "gray50", hjust = 0),
    legend.position    = c(0.75, 0.88),
    legend.background  = element_rect(fill = "white", color = "gray80"),
    panel.grid.major.y = element_line(color = "gray90", linewidth = 0.3)
  )

print(p_placebo)
ggsave(file.path(project_path, "output", "placebo_test.pdf"),
       p_placebo, width = 7, height = 5)

# ============================================================
# 14. PRETRENDS POWER ANALYSIS (Roth, 2022)
# ============================================================
# Passing a Wald pre-trend test does NOT guarantee parallel trends —
# the test may simply lack power to detect economically meaningful
# violations (Roth 2022, AER P&P).
#
# The pretrends package computes:
#   (1) Power: probability of rejecting the pre-trend test if a
#       linear trend of slope δ were actually present
#   (2) Least detectable trend: smallest slope our test can detect
#       at 80% power
#
# If power is high → our F=0.97 (p=0.48) is informative
# If power is low  → we cannot make strong parallel-trends claims

# install.packages("pretrends")  # run once if needed
library(pretrends)

# ---- Extract event study coefficients ----
all_coefs <- coef(es_continuous)
all_vcov  <- vcov(es_continuous)

# Match interaction term names: "dob_y::YEAR:nin"
es_names  <- grep("^dob_y::\\d+:nin$", names(all_coefs), value = TRUE)
es_years  <- as.integer(gsub("dob_y::(\\d+):nin", "\\1", es_names))
ord       <- order(es_years)
es_names  <- es_names[ord]
es_years  <- es_years[ord]

betahat_es <- all_coefs[es_names]
sigma_es   <- all_vcov[es_names, es_names]

# Pre- and post-period indices (ref year 1962 excluded by construction)
pre_idx  <- which(es_years < 1962)   # 1950-1961: 12 pre-periods
post_idx <- which(es_years > 1962)   # 1963-1972: 10 post-periods

numPre  <- length(pre_idx)
numPost <- length(post_idx)

cat(sprintf("Pre-periods: %d (years %d-%d)\n",
            numPre, min(es_years[pre_idx]), max(es_years[pre_idx])))
cat(sprintf("Post-periods: %d (years %d-%d)\n",
            numPost, min(es_years[post_idx]), max(es_years[post_idx])))

betahat_pre <- betahat_es[pre_idx]
sigma_pre   <- sigma_es[pre_idx, pre_idx]

# Relative time for pre-period (-12 to -1 relative to 1962)
rel_time_pre <- es_years[pre_idx] - 1962

# ---- OLS slope through pre-period coefficients ----
slope_ols <- coef(lm(betahat_pre ~ rel_time_pre))[["rel_time_pre"]]
cat(sprintf("\nOLS slope through pre-period coefs: %.5f per year\n", slope_ols))

# ---- Run pretrends power analysis ----

# deltatrue must be a vector: slope × relative_time for each pre-period
delta_vec <- slope_ols * rel_time_pre
# Compute power against a hypothesized linear trend equal to the OLS slope
pt_result <- pretrends(
  betahat = betahat_pre,
  sigma   = sigma_pre,
  tVec    = rel_time_pre,
  deltatrue   = delta_vec
)

cat("\n=== PRETRENDS POWER ANALYSIS ===\n")
print(pt_result)

# Also test against a range of economically meaningful slopes
# e.g., what slope can we rule out at 80% power?
slopes_to_test <- seq(-0.02, 0.02, by = 0.005)

power_at_slope <- sapply(slopes_to_test, function(s) {
  tryCatch(
    pretrends(betahat_pre, sigma_pre, rel_time_pre,
              deltatrue = s * rel_time_pre)$df_power$Power[1],
    error = function(e) NA_real_
  )
})

power_df <- tibble(slope = slopes_to_test, power = power_at_slope)
cat("\nPower at various hypothesized slopes:\n")
print(power_df)

slope_80 <- slopes_to_test[which.min(abs(power_at_slope - 0.80))]
cat(sprintf("\nApprox slope detectable at 80%% power: %.4f per year\n", slope_80))
cat(sprintf("As fraction of Table 1 estimate (0.024): %.1f%%\n",
            abs(slope_80) / 0.024 * 100))

# Power curve plot
power_df_clean <- power_df %>% filter(!is.na(power))

p_power <- ggplot(power_df_clean, aes(x = slope, y = power)) +
  geom_hline(yintercept = 0.80, linetype = "dashed",
             color = "gray40", linewidth = 0.5) +
  geom_vline(xintercept = 0, linetype = "dotted",
             color = "gray40", linewidth = 0.4) +
  geom_line(color = "#2c7bb6", linewidth = 1) +
  geom_point(color = "#2c7bb6", size = 2.5) +
  annotate("text", x = 0.012, y = 0.83,
           label = "80% power threshold", size = 3, color = "gray40") +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_x_continuous(breaks = slopes_to_test) +
  labs(
    title    = "Pre-trend Test: Power Against Linear Violation",
    subtitle = "How likely would our Wald test detect a confounding trend of slope δ?",
    x        = "Hypothesized linear trend slope (δ per year, probability units)",
    y        = "Power of pre-trend Wald test",
    caption  = paste(
      "Notes: Based on Roth (2022). Power computed for joint Wald test of",
      "12 pre-period coefficients (born 1950-1961) against null of no pre-trend.",
      "Clustered SEs at district level. Continuous treatment (nin) specification."
    )
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 12),
    plot.subtitle      = element_text(size = 9, color = "gray40"),
    plot.caption       = element_text(size = 7, color = "gray50", hjust = 0),
    panel.grid.major.y = element_line(color = "gray90", linewidth = 0.3),
    axis.text.x        = element_text(angle = 45, hjust = 1)
  )

print(p_power)
ggsave(file.path(project_path, "output", "pretrends_power.pdf"),
       p_power, width = 7, height = 5)

# ============================================================
# RAW PARALLEL TRENDS PLOT
# High vs Low nin districts: primary completion rate over birth year
# ============================================================
df_trends <- df_t1 %>%
  filter(
    tag_dob_y == TRUE,
    dob_y >= 1950 & dob_y <= 1972,
    !is.na(nin),
    !is.na(completeprimary)
  ) %>%
  mutate(
    intensity = ifelse(nin > median(nin, na.rm = TRUE),
                       "High INPRES intensity", "Low INPRES intensity")
  )

# Collapse to birth-year × intensity group means
df_trends_agg <- df_trends %>%
  group_by(dob_y, intensity) %>%
  summarise(
    mean_completion = mean(completeprimary, na.rm = TRUE),
    se_completion   = sd(completeprimary, na.rm = TRUE) /
      sqrt(n()),
    n               = n(),
    .groups = "drop"
  ) %>%
  mutate(
    ci_lo = mean_completion - 1.96 * se_completion,
    ci_hi = mean_completion + 1.96 * se_completion
  )

cat("Group means by year (first few rows):\n")
print(head(df_trends_agg, 10))

p_rawtrends <- ggplot(df_trends_agg,
                      aes(x = dob_y, y = mean_completion,
                          color = intensity, fill = intensity)) +
  
  # Pre/post shading
  annotate("rect", xmin = 1950, xmax = 1962.5,
           ymin = -Inf, ymax = Inf,
           fill = "gray90", alpha = 0.4) +
  annotate("rect", xmin = 1962.5, xmax = 1967.5,
           ymin = -Inf, ymax = Inf,
           fill = "#fffacd", alpha = 0.5) +
  
  # Treatment cutoff line
  geom_vline(xintercept = 1962.5, linetype = "solid",
             color = "gray30", linewidth = 0.7) +
  
  # CI ribbon
  geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi),
              alpha = 0.15, color = NA) +
  
  # Lines and points
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5, shape = 21,
             aes(fill = intensity), color = "white") +
  
  # Labels for the regions
  annotate("text", x = 1956, y = 0.97,
           label = "Pre-INPRES", size = 3, color = "gray40") +
  annotate("text", x = 1965, y = 0.97,
           label = "Partially exposed\n(born 1963–1967)", 
           size = 3, color = "gray40", lineheight = 0.9) +
  annotate("text", x = 1970, y = 0.97,
           label = "Fully exposed\n(born 1968–1972)", 
           size = 3, color = "gray40", lineheight = 0.9) +
  
  scale_color_manual(values = c(
    "High INPRES intensity" = "#d7191c",
    "Low INPRES intensity"  = "#2c7bb6"
  )) +
  scale_fill_manual(values = c(
    "High INPRES intensity" = "#d7191c",
    "Low INPRES intensity"  = "#2c7bb6"
  )) +
  
  scale_x_continuous(breaks = seq(1950, 1972, by = 2)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  
  labs(
    title    = "Primary School Completion by INPRES Intensity and Birth Year",
    subtitle = "High vs. low intensity districts (split at median nin = 1.775).",
    x        = "Birth year",
    y        = "Primary school completion rate",
    color    = NULL, fill = NULL,
    caption  = paste(
      "Notes: Each point is the mean primary completion rate for individuals",
      "born in that year, by district INPRES intensity group (above/below median nin).",
      "Shaded bands are 95% CIs. Gray = pre-program; yellow = partial exposure.",
      "Vertical line at 1962 marks the last pre-INPRES birth cohort."
    )
  ) +
  
  theme_classic(base_size = 11) +
  theme(
    plot.title         = element_text(face = "bold", size = 12),
    plot.subtitle      = element_text(size = 9, color = "gray40"),
    plot.caption       = element_text(size = 7, color = "gray50", hjust = 0),
    legend.position    = c(0.15, 0.15),
    legend.background  = element_rect(fill = "white", color = "gray80"),
    panel.grid.major.y = element_line(color = "gray90", linewidth = 0.3),
    axis.text.x        = element_text(angle = 45, hjust = 1)
  )

print(p_rawtrends)
ggsave(file.path(project_path, "output", "parallel_trends_raw.pdf"),
       p_rawtrends, width = 9, height = 5)

# ============================================================
# EXTENSION 2: INPRES EFFECTS ON SECONDARY & HIGHER EDUCATION
# First generation only (mirrors Table 1 structure)
# Primary estimates reproduced from Table 1
# ============================================================

df_ext2_clean <- df_t1 %>%
  filter(
    tag_dob_y == TRUE,
    dob_y %in% 1950:1972,
    !is.na(nin),
    !is.na(completeprimary)
  ) %>%
  mutate(
    complete_secondary = as.numeric(
      r_jrhigh == 1 | r_jrvoc == 1 |
        r_srhigh == 1 | r_srvoc == 1 |
        r_coll   == 1 | r_uni   == 1
    ),
    complete_higher = as.numeric(
      r_srhigh == 1 | r_srvoc == 1 |
        r_coll   == 1 | r_uni   == 1
    ),
    trend_en71  = dob_y * en71,
    trend_ch71  = dob_y * ch71,
    trend_wsppc = dob_y * wsppc
  )

outcomes <- c("complete_secondary", "complete_higher")
labels   <- c("Secondary", "Higher (SMA+)")

run_ext2 <- function(data) {
  results <- list()
  for (oc in outcomes) {
    fml_all <- as.formula(paste0(
      oc, " ~ young:nin + trend_en71 + trend_ch71 + trend_wsppc + ",
      "male + eth_java + eth_miss + factor(dob_m) | ",
      "birth_provdist + dob_y"
    ))
    fml_sex <- as.formula(paste0(
      oc, " ~ young:nin + trend_en71 + trend_ch71 + trend_wsppc + ",
      "eth_java + eth_miss + factor(dob_m) | ",
      "birth_provdist + dob_y"
    ))
    d_male   <- droplevels(filter(data, male == 1))
    d_female <- droplevels(filter(data, male == 0))
    results[[paste0(oc,"_all")]]    <- feols(fml_all, data = data,     cluster = ~birth_provdist)
    results[[paste0(oc,"_male")]]   <- feols(fml_sex, data = d_male,   cluster = ~birth_provdist)
    results[[paste0(oc,"_female")]] <- feols(fml_sex, data = d_female, cluster = ~birth_provdist)
  }
  results
}

print_ext2 <- function(res, panel_label) {
  cat(sprintf("\n=== %s ===\n", panel_label))
  for (i in seq_along(outcomes)) {
    oc <- outcomes[i]
    cat(sprintf("\n--- %s ---\n", labels[i]))
    for (grp in c("all", "male", "female")) {
      m  <- res[[paste0(oc, "_", grp)]]
      b  <- coef(m)["young:nin"]
      s  <- se(m)["young:nin"]
      p  <- pvalue(m)["young:nin"]
      st <- ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", "")))
      cat(sprintf("%-8s %.3f%s (%.3f) p=%.3f N=%d\n",
                  grp, b, st, s, p, nobs(m)))
    }
  }
}

cat("\n=== PANEL A: Full sample ===\n")
res_a <- run_ext2(df_ext2_clean)
print_ext2(res_a, "Panel A")

df_ext2_b <- df_ext2_clean %>%
  filter((dob_y >= 1957 & dob_y <= 1962) | (dob_y >= 1968 & dob_y <= 1972))

cat("\n=== PANEL B: Restricted sample ===\n")
res_b <- run_ext2(df_ext2_b)
print_ext2(res_b, "Panel B")

# EXTENSION 2: COEFFICIENT PLOT — EDUCATION LADDER

# Build data frame of estimates
# Panel A — All sample (primary from Table 1)
coef_data <- data.frame(
  level   = rep(c("Primary", "Secondary", "Higher (SMA+)"), 2),
  panel   = rep(c("Panel A (1950–1972)", "Panel B (Restricted)"), each = 3),
  coef    = c(
    # Panel A: all
    0.024, 
    coef(res_a[["complete_secondary_all"]])["young:nin"],
    coef(res_a[["complete_higher_all"]])["young:nin"],
    # Panel B: all
    0.032,
    coef(res_b[["complete_secondary_all"]])["young:nin"],
    coef(res_b[["complete_higher_all"]])["young:nin"]
  ),
  se = c(
    # Panel A
    0.011,
    se(res_a[["complete_secondary_all"]])["young:nin"],
    se(res_a[["complete_higher_all"]])["young:nin"],
    # Panel B
    0.011,
    se(res_b[["complete_secondary_all"]])["young:nin"],
    se(res_b[["complete_higher_all"]])["young:nin"]
  )
) %>%
  mutate(
    ci_lo = coef - 1.96 * se,
    ci_hi = coef + 1.96 * se,
    level = factor(level, levels = c("Primary", "Secondary", "Higher (SMA+)"))
  )

p_ladder <- ggplot(coef_data,
                   aes(x = level, y = coef,
                       color = panel, group = panel)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi),
                width = 0.1, linewidth = 0.7,
                position = position_dodge(width = 0.3)) +
  geom_point(size = 3, position = position_dodge(width = 0.3)) +
  geom_line(linewidth = 0.6,
            position = position_dodge(width = 0.3)) +
  scale_color_manual(values = c(
    "Panel A (1950–1972)"  = "#2c7bb6",
    "Panel B (Restricted)" = "#d7191c"
  )) +
  scale_y_continuous(limits = c(-0.02, 0.06)) +
  labs(
    title    = "INPRES Effects Along the Education Ladder",
    subtitle = "DiD coefficient (young × nin) by education outcome. All sample.",
    x        = "Education level",
    y        = expression(hat(beta) ~ "(effect of nin on completion)"),
    color    = NULL,
    caption  = paste(
      "Notes: Points are DiD coefficients from equation (1) with outcome",
      "variable changed. Primary estimates from Table 1.",
      "Bars are 95% confidence intervals.",
      "Specifications mirror Table 1."
    )
  ) +
  theme_classic(base_size = 11) +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    plot.subtitle   = element_text(size = 9, color = "gray40"),
    plot.caption    = element_text(size = 7, color = "gray50", hjust = 0),
    legend.position = c(0.75, 0.85),
    legend.background = element_rect(fill = "white", color = "gray80")
  )

print(p_ladder)
ggsave(file.path(project_path, "output", "education_ladder.pdf"),
       p_ladder, width = 7, height = 5)
cat("Saved education_ladder.pdf\n")