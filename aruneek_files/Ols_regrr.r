rm(list = ls())
if (!is.null(dev.list())) dev.off()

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
library(MASS)
library(boot)
library(sensemakr)
library(BayesFactor)

take_all = 0 # If set to 1, includes  <=1 year (15 mild, all twicevaxxed); ALWAYS set to 0
infected = 0 # Sets which group to target
stratify = 0 # Only chooses mild patients for analysis for determining effect of vax

boot_fn <- function(data, indices) {
  boot_sample <- data[indices, ]
  model <- try(lm(formula, data = boot_sample), silent = TRUE)
  
  if (inherits(model, "try-error")) {
    return(rep(NA, length(coef(lm(formula, data = data)))))
  }
  
  coef_full <- coef(model)
  coef_names <- names(coef(lm(formula, data = data)))
  
  out <- setNames(rep(NA, length(coef_names)), coef_names)
  out[names(coef_full)] <- coef_full
  
  return(out)
}

df <- read_csv("../data_merged/over_1_year_ordregrr.csv", show_col_types = FALSE)
if (take_all == 1) {
  df <- read_csv("../data_merged/overall_ordregrr.csv", show_col_types = FALSE)
}
if (infected == 1) {
  df <- read_csv("../data_merged/over_1_year_infected_ordregrr.csv", show_col_types = FALSE) 
  if (take_all == 1) {
    df <- read_csv("../data_merged/overall_infected_ordregrr.csv", show_col_types = FALSE)
  }
  df <- df %>% filter(covid_grp != "none")
}

df$vaccinecovidsequenceupd[df$vaccinecovidsequenceupd == 2] <- 1
df <- df[df$has_mentalhealthissues == 0, ]

response_vars <- c('ONEBACK_dPrime' ,'ONEBACK_avgRT' ,'TWOBACK_dPrime' ,'TWOBACK_avgRT' ,'STROOP_avgRT' ,'STROOP_rAEI_RT' ,'MST_LDI' ,'MST_testing_avgRT' ,'CognitiveCompositeScore' ,'MentalCompositeScore')

for (y in response_vars) {
  
  df_y <- df[!is.na(df[[y]]), ]
  if (stratify == 1) {
    df_y <- df_y[df_y$covid_grp == "mild", ]
  }
  
  formula_str <- paste0(y, " ~ covid_grp + gender + age**2 + age + GAD_New + PHQ9_New + has_comorbidities + education_upd + region")
  if (infected == 1) {
    formula_str <- paste0(y, " ~ covid_grp + timesince_inf1 + has_multiple_infections + vaccinecovidsequenceupd + gender + age**2 + age + GAD_New + PHQ9_New + has_comorbidities + education_upd + region")
  }
  if (y == "MentalCompositeScore") {
    formula_str <- sub("GAD_New \\+ PHQ9_New \\+", "", formula_str)
    formula_str <- sub("\\+ age\\**2", "", formula_str)
  }
  if (stratify == 1) {
    formula_str <- sub("covid_grp \\+", "", formula_str)
  }
  
  formula <- as.formula(formula_str)
  
  df_y <- df_y %>%
    mutate(
      covid_grp = factor(covid_grp),
      gender = factor(gender),
      region = relevel(factor(region), ref = "rural"),
      employment_status = relevel(factor(employment_status), ref = "Student"),
      education_upd = factor(education_upd),
      has_multiple_infections = factor(has_multiple_infections),
      vaccinecovidsequenceupd = factor(vaccinecovidsequenceupd),
      has_comorbidities = factor(has_comorbidities),
      has_mentalhealthissues = factor(has_mentalhealthissues)
      # GAD_New = factor(GAD_New), # Continuous or categorical?
      # PHQ9_New = factor(PHQ9_New) # Ditto
    )
  
  if (infected == 1) {
    df_y$covid_grp <- relevel(df_y$covid_grp, ref = "mild")
  } else {
    df_y$covid_grp <- relevel(df_y$covid_grp, ref = "none")
  }
  
  # print(table(df_y$`vaccinecovidsequenceupd`))
  model <- lm(formula, data = df_y)
  
  # print(cor(cbind(model.matrix(model), model.response(model.frame(model)))))
  # print(data.frame(Variable = colnames(model.matrix(model)[, -1]), Correlation_with_Y = sapply(as.data.frame(model.matrix(model)[, -1]), function(xj) cor(model.response(model.frame(model)), xj))))
  coefs <- summary(model)$coefficients
  cat("\n\n======================\nModel for:", y, "\n")
  # print(nobs(model))
  # print(vif(model))
  # print(summary(model))
  
  ## Bayesian
  
  bf_full <- lmBF(formula = formula, data = as.data.frame(df_y), rscaleCont = 'ultrawide', progress= FALSE)
  
  terms_obj <- terms(model)
  term_labels <- attr(terms_obj, "term.labels")
  
  bf10_vec <- setNames(numeric(length(term_labels)), term_labels)
  
  for (term in term_labels) {
    reduced_formula <- reformulate(setdiff(term_labels, term), response = as.character(formula[[2]]))
    bf_reduced <- lmBF(reduced_formula, data = as.data.frame(df_y), rscaleCont = 'ultrawide', progress= FALSE)
    bf10_vec[term] <- bf_full@bayesFactor$bf - bf_reduced@bayesFactor$bf
    bf10_vec[term] <- exp(bf10_vec[term])
  }
  
  coef_terms <- attr(terms_obj, "factors")
  coef_map <- rownames(coef_terms)[apply(coef_terms, 1, function(x) any(x > 0))]
  
  coefs_df <- as.data.frame(coefs)
  coefs_df$BF10 <- NA_real_
  
  for (term in names(bf10_vec)) {
    rows <- grep(paste0("^", term), rownames(coefs_df))  # match factor contrasts
    coefs_df$BF10[rows] <- bf10_vec[term]
  }
  
  ## Bayesian

  set.seed(123)  # for reproducibility
  boot_results <- boot(data = df_y, statistic = boot_fn, R = 2000)
  coef_names <- names(coef(lm(formula, data = df_y)))

  ci_list <- lapply(seq_along(coef(model)), function(i) {
    ci <- try(boot.ci(boot_results, type = "perc", index = i), silent = TRUE)
    if (inherits(ci, "try-error") || is.null(ci$perc)) {
      return(c(NA, NA))
    } else {
      return(ci$perc[4:5])
    }
  })

  ci_mat <- do.call(rbind, ci_list)
  colnames(ci_mat) <- c("BootCI_lower", "BootCI_upper")
  coefs_df <- cbind(coefs_df, ci_mat)
  print(round(coefs_df, 2))
  
  if (any(grepl("^covid_grp", names(coef(model))))) {
    levels_covid <- levels(df_y$covid_grp)
    base_level <- levels_covid[1]
    other_levels <- levels_covid[-1]

    for (lvl in other_levels) {
      df_base <- df_y
      df_lvl <- df_y
      df_base$covid_grp <- factor(base_level, levels = levels_covid)
      df_lvl$covid_grp <- factor(lvl, levels = levels_covid)

      pred_base <- mean(predict(model, newdata = df_base))
      pred_lvl <- mean(predict(model, newdata = df_lvl))

      sd_resid <- sqrt(deviance(model) / df.residual(model))
      cohens_d <- (pred_lvl - pred_base) / sd_resid
      cat(sprintf("Adjusted Cohen's d (covid_grp: %s vs %s) = %.2f\n", base_level, lvl, cohens_d))
    }
  }
    
  if (any(grepl("^vaccinecovidsequenceupd", names(coef(model))))) {
    levels_vax <- levels(df_y$vaccinecovidsequenceupd)
    base_level <- levels_vax[1]
    other_levels <- levels_vax[-1]
    
    for (lvl in other_levels) {
      df_base <- df_y
      df_lvl <- df_y
      df_base$vaccinecovidsequenceupd <- factor(base_level, levels = levels_vax)
      df_lvl$vaccinecovidsequenceupd <- factor(lvl, levels = levels_vax)
      
      pred_base <- mean(predict(model, newdata = df_base))
      pred_lvl <- mean(predict(model, newdata = df_lvl))
      
      sd_resid <- sqrt(deviance(model) / df.residual(model))
      cohens_d <- (pred_lvl - pred_base) / sd_resid
      cat(sprintf("Adjusted Cohen's d (vaccinecovidsequenceupd: %s vs %s) = %.2f\n", base_level, lvl, cohens_d))
    }
  }

  # par(mfrow = c(2, 2))
  # plot(model)
  
  # benchmark_covariates <- names(coef(model))
  # benchmark_covariates <- benchmark_covariates[!grepl("^\\(Intercept\\)|^covid_grp", benchmark_covariates)]
  # grouped_benchmark_covariates <- c(
  #   list(
  #     vaccinecovidsequenceupd = benchmark_covariates[grepl("^vaccinecovidsequenceupd", benchmark_covariates)],
  #     region = benchmark_covariates[grepl("^region", benchmark_covariates)]
  #   ),
  #   setNames(as.list(setdiff(benchmark_covariates, grep("^(vaccinecovidsequenceupd|region)", benchmark_covariates, value = TRUE))),
  #            setdiff(benchmark_covariates, grep("^(vaccinecovidsequenceupd|region)", benchmark_covariates, value = TRUE)))
  # )
  
  # treatments <- grep("^covid_grp", names(coef(model)), value = TRUE)
  # treatments <- setdiff(treatments, "covid_grpnone")
  # 
  # for (treatment_var in treatments) {
  #   cat("### Treatment:", treatment_var, "\n")
  #   
  #   sense <- sensemakr(
  #     model,
  #     treatment = treatment_var,
  #     # benchmark_covariates = grouped_benchmark_covariates,
  #     benchmark_covariates = list(MVE = c("timesince_inf1", "age", "has_comorbidities1", "PHQ9_New", "GAD_New", "vaccinecovidsequenceupd1","vaccinecovidsequenceupd2")),
  #     kd = 1:2
  #   )
    
    # print(sense)
    # ovb_minimal_reporting(sense, format = "latex")
    # par(mfrow = c(1, 1))
    # plot(sense, main = paste("Sensitivity for", treatment_var, " : ", y))
  # }

}
