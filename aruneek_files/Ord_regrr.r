# Press Ctrl+Shift+S to run all w/o echo

if (requireNamespace("rstudioapi", quietly = TRUE)) {
  current_path <- rstudioapi::getActiveDocumentContext()$path
  setwd(dirname(current_path))
  message("Working directory set to: ", getwd())
} else {
  stop("Please run this in RStudio with rstudioapi installed.")
}

cat("\014") # Clears console

library(readr)
library(dplyr)
library(ordinal)
library(gofcat)
library(brant)
library(MASS)
library(rms)
library(car)

infected = 1 # Sets which group to target (>1 year always)
omit_a_few_vars = 0 # Omits a covariate: presence of physical comorbidities

df <- read_csv("../data_merged/over_1_year_ordregrr.csv", show_col_types = FALSE)
if (infected == 1) {
  df <- read_csv("../data_merged/over_1_year_infected_ordregrr.csv", show_col_types = FALSE) 
  df <- df %>% filter(covid_grp != "none")
}

df$age_z <- scale(df$age)
df$vaccinecovidsequenceupd[df$vaccinecovidsequenceupd == 2] <- 1
df <- df[df$has_mentalhealthissues == 0, ]

response_vars <- c("panas_pa_score", "panas_na_score", "GAD_New", "PHQ9_New")

for (y in response_vars) {
  
  df_y <- df[!is.na(df[[y]]), ]
  # DO NOT USE employment_status: it is very unreliable in our data
  formula_str <- paste0(y, " ~ covid_grp + gender + age_z + region + education_upd + has_comorbidities")
  if (infected == 1) {
    formula_str <- paste0(y, " ~ covid_grp + timesince_inf1 + has_multiple_infections + vaccinecovidsequenceupd + gender + age_z + region + education_upd + has_comorbidities")
  }
  if (omit_a_few_vars == 1) {
    formula_str <- sub("\\+ has_comorbidities", "", formula_str)
  }

  formula <- as.formula(formula_str)
  
  df_y[[y]] <- ordered(df_y[[y]])
  
  df_y <- df_y %>%
    mutate(
      covid_grp = factor(covid_grp),
      gender = factor(gender),
      region = relevel(factor(region), ref = "rural"),
      employment_status = factor(employment_status),
      education_upd = factor(education_upd),
      has_multiple_infections = factor(has_multiple_infections),
      vaccinecovidsequenceupd = factor(vaccinecovidsequenceupd),
      has_comorbidities = factor(has_comorbidities),
      has_mentalhealthissues = factor(has_mentalhealthissues)
    )
  
  if (infected == 1) {
    df_y$covid_grp <- relevel(df_y$covid_grp, ref = "mild")
  } else {
    df_y$covid_grp <- relevel(df_y$covid_grp, ref = "none")
  }
  
  model <- clm(formula, data = df_y, link = "logit")
  # model <- polr(formula, data = df_y, method = "logistic") # Uncomment if using brant::brant(model)
  # model <- orm(formula, data = df_y, x = TRUE, y = TRUE)
  # print(Olinks(model))
  
  
  cat("\n\n======================\nModel for:", y, "\n")
  # print(summary(model)) # Reproduced Python results!
  print(round(coef(summary(model)), 2))
  # print(round(confint(model, method = "profile"),2))
  
  ## Time for diagnostics
  ## See https://journals.sagepub.com/doi/pdf/10.1177/1536867X1701700308
  ## See https://joss.theoj.org/papers/10.21105/joss.04382
  ## See Applied Logistic Regression (Wiley (2013))
  
  # print(hosmerlem(model)) # Not well-suited to detect lack of fit associated with categorical predictors
  # print(lipsitz(model)) # Not well-suited to detect lack of fit associated with categorical predictors
  # print(pulkroben(model, test = 'chisq', tables=FALSE))
  # print(brant.test(model)) # Detects satisfaction of proportional-odds assumption
  # print(brant::brant(model)) # Doesn't run on clm models; only for polyr
  # print(nominal_test(model)) # Too many NAs.
  # print(Rsquared(model, measure = 'ugba')) # Just for fun
  # print(erroR(model, type = 'misclass'))
}
