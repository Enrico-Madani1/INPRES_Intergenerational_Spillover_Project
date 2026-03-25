# Import packages
library(tidyverse)
library(haven)
library(fixest)

# ============================================================
# Replication of Table 1: First Generation Primary Completion
# Mazumder, Rosales-Rueda, Triyana (2019)
# ============================================================

# Project root
project_path <- "/Users/enricoalmadani/Desktop/UChicago/Classes/26_Winter_Quarter/ECON_21110/Project"

# Subfolders
path_data <- file.path(project_path, "data")
path_log  <- file.path(project_path, "log")
path_do   <- file.path(project_path, "do")

# Read data
roster <- read_dta(file.path(path_data, "roster.dta"))
inpres_codes <- read_dta(file.path(path_data, "inpres_distcode.dta"))

# Understanding and exporting the variables in roster
var_dictionary <- tibble(
  variable = names(roster),
  description = map_chr(
    roster,
    ~ {
      lab <- attr(.x, "label")
      ifelse(is.null(lab), "", lab)
    }
  ),
  class = map_chr(roster, ~ paste(class(.x), collapse = ", "))
)

head(var_dictionary, 20)

write_csv(
  var_dictionary,
  file.path(path_log, "roster_variable_dictionary.csv")
)

# Understanding and exporting the variables in inpres_distcode
var_dictionary_inpres <- tibble(
  variable = names(inpres_codes),
  description = map_chr(
    inpres_codes,
    ~ {
      lab <- attr(.x, "label")
      ifelse(is.null(lab), "", lab)
    }
  ),
  class = map_chr(inpres_codes, ~ paste(class(.x), collapse = ", "))
)
head(var_dictionary_inpres, 20)
write_csv(
  var_dictionary_inpres,
  file.path(path_log, "inpres_distcode_variable_dictionary.csv")
)

# Check the actual contents of inpres_codes
cat("Dimensions of inpres_codes:\n")
dim(inpres_codes)

cat("\nHow many non-missing values per column:\n")
inpres_codes %>%
  summarise(across(everything(), ~ sum(!is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "n_nonmissing") %>%
  filter(n_nonmissing > 0) %>%
  print(n = 50)

cat("\nFirst 5 rows of inpres_codes:\n")
print(inpres_codes[1:5, 1:10])

# nin is empty, but we can construct it from its components
# nin = total INPRES schools / children in 1971
inpres_codes <- inpres_codes %>%
  mutate(nin = totin / ch71)

# Verify it looks reasonable
cat("nin summary after construction:\n")
summary(inpres_codes$nin)

# Now redo the merge using match()
roster_key <- as.character(roster$birth_provdist)
inpres_key <- as.character(inpres_codes$birth_provdist)
idx <- match(roster_key, inpres_key)

df <- roster %>%
  mutate(
    nin   = inpres_codes$nin[idx],
    ch71  = inpres_codes$ch71[idx],
    en71  = inpres_codes$en71[idx],
    wsppc = inpres_codes$wsppc[idx]
  )

cat("Rows with nin present:", sum(!is.na(df$nin)), "\n")
cat("nin summary in merged df:\n")
summary(df$nin)
