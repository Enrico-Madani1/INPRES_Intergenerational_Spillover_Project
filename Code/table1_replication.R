# ============================================================
# Replication of Table 1: First Generation Primary Completion
# Mazumder, Rosales-Rueda, Triyana (2019)
# ============================================================

library(tidyverse)
library(haven)
library(fixest)
library(modelsummary)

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
# I run two versions:
#   Version 1: nin continuous (faithful to the paper's design)
#   Version 2: high_nin binary (easier to plot and interpret)
# ============================================================
