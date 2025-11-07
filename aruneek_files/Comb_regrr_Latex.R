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
library(ordinal)
library(gofcat)
library(brant)
library(rms)
library(car)
library(glue)
library(glmnet)
library(pROC)
library(brglm2)
library(detectseparation)
library(ggplot2)
library(splines)
library(tidyr)
library(marginaleffects)
library(effectsize)
source("cohd.r")
library(hdi)
library(olsrr)
library(DHARMa)

take_all = 0 # If set to 1, includes  <=1/2 year (15 mild, all twicevaxxed); ALWAYS set to 0
stratify = 0 # Only chooses mild patients for analysis for determining effect of vax
run_cog_models = 1 # To run only cog models
run_ord_models = 0 # ...
run_binlogit_models = 0 # ...

run_dharma_diagnostics <- function(model, n = 3000, use.u = TRUE) {
  # Simulate residuals
  residuals <- simulateResiduals(fittedModel = model, n = n, use.u = use.u)
  
  # Plots
  plotQQunif(residuals)   # Same as testUniformity()
  testQuantiles(residuals) # Same as plotResiduals()
  
  testDispersion(residuals)
  testZeroInflation(residuals)
  
  testOutliers(residuals)
}

boot_fn <- function(data, indices) {
  boot_sample <- data[indices, ]
  
  model <- try(lm(my_formula, data = boot_sample), silent = TRUE)
  if (inherits(model, "try-error")) {
    return(rep(NA, length(coef(lm(my_formula, data = data)))))
  }
  
  coef_full <- coef(model)
  coef_names <- names(coef(lm(my_formula, data = data)))
  
  out <- setNames(rep(NA, length(coef_names)), coef_names)
  out[names(coef_full)] <- coef_full
  
  return(out)
}

boot_fn_beta <- function(data, indices) {
  boot_sample <- data[indices, ]
  
  model <- try(betareg(my_formula, data = boot_sample), silent = TRUE)
  if (inherits(model, "try-error")) {
    return(rep(NA, length(coef(betareg(my_formula, data = data))) - 1))
  }
  
  coefs <- coef(model)
  coefs <- coefs[-length(coefs)]  # drop (phi)
  
  return(coefs)
}


if (run_cog_models == 1) {
  
  results_list <- list()

  for (infected_val in c(0, 1)) {
    infected <- infected_val
    
    df <- read_csv("../data_merged/over_1_year_ordregrr.csv", show_col_types = FALSE)
    
    cols_PCA <- c('ONEBACK_dPrime','ZEROBACK_dPrime','TWOBACK_dPrime','STROOP_rAEI_RT_New','MST_LDI_New')
    df_sub <- df[, cols_PCA]
    df_sub[df_sub == Inf | df_sub == -Inf] <- NA  # remove infinities
    complete_rows <- complete.cases(df_sub)
    pca <- prcomp(df_sub[complete_rows, ], scale. = TRUE)
    df$CognitiveCompositeScore2 <- NA
    df$CognitiveCompositeScore2[complete_rows] <- pca$x[, 1]
    print(pca$rotation[, 1])
    
    write.csv(df, "../data_merged/over_1_year_ordregrr.csv", row.names = FALSE)
    
    if (take_all == 1) {
      df <- read_csv("../data_merged/overall_ordregrr.csv", show_col_types = FALSE)
      # Remember PCA score is wrong
    }
    if (infected == 1) {
      df <- read_csv("../data_merged/over_1_year_infected_ordregrr.csv", show_col_types = FALSE) 
      dg <- read_csv("../data_merged/over_1_year_ordregrr.csv", col_select = c(participant, CognitiveCompositeScore2), show_col_types = FALSE)
      df <- left_join(df, dg[, c("participant", "CognitiveCompositeScore2")], by = "participant")
      rm(dg)
      
      if (take_all == 1) {
        df <- read_csv("../data_merged/overall_infected_ordregrr.csv", show_col_types = FALSE)
        # Remember PCA score is wrong
      }
      df <- df %>% filter(covid_grp != "none")
      df <- df[!(df$inf1_year < 2020 | (df$inf1_year == 2020 & df$inf1_month < 2)), ]
    }
    
    
    df$vaccinecovidsequenceupd[df$vaccinecovidsequenceupd == 2] <- 1
    df <- df[df$has_mentalhealthissues == 0, ]
    df$region[df$region == "suburban"] <- "rural"
    df$CognitiveCompositeScore <- -df$CognitiveCompositeScore
    df$MentalCompositeScore <- -df$MentalCompositeScore
    
    df$CognitiveCompositeScore[ is.na(df$MST_LDI_New) | is.na(df$STROOP_rAEI_err_New) ] <- NA
    print(sum(is.na(df$CognitiveCompositeScore)))
  
  
    # print(table(df$covid_grp, df$recoveryperspective))
    print(table(df$covid_grp, df$vaccinecovidsequenceupd))

    # response_vars <- c('ZEROBACK_dPrime', 'ONEBACK_dPrime' ,'ONEBACK_avgRT' ,'TWOBACK_dPrime' ,'TWOBACK_avgRT' ,'STROOP_avgRT' ,'STROOP_rAEI_RT_New' ,'STROOP_rAEI_err_New','MST_LDI_New', 'MST_REC' ,'MST_testing_avgRT' ,'CognitiveCompositeScore2' ,'MentalCompositeScore')
    # response_vars <- c('ONEBACK_dPrime', 'TWOBACK_dPrime' ,'STROOP_rAEI_RT_New' ,'MST_LDI_New' ,'CognitiveCompositeScore2' ,'MentalCompositeScore')
    response_vars <- c('MST_LDI_New')
    
    for (y in response_vars) {
      
      df_y <- df[!is.na(df[[y]]), ]
      cat("Rows dropped:", nrow(df) - nrow(df_y), "\n")
      if (stratify == 1) {
        df_y <- df_y[df_y$covid_grp == "mild", ]
      }
      
      formula_str <- paste0(y, " ~ covid_grp + gender + age**2 + age + GAD_New + PHQ9_New + has_comorbidities + education_upd + region")
      if (infected == 1) {
        formula_str <- paste0(y, " ~ covid_grp + timesince_inf1 + has_multiple_infections_new + vaccinecovidsequenceupd + gender + age**2 + age + GAD_New + PHQ9_New + has_comorbidities + education_upd + region")
      }
      if (y == "MentalCompositeScore") {
        formula_str <- sub("GAD_New \\+ PHQ9_New \\+", "", formula_str)
        formula_str <- sub("\\+ age\\**2", "", formula_str)
      }
      if (stratify == 1) {
        formula_str <- sub("covid_grp \\+", "", formula_str)
      }
      
      my_formula <- as.formula(formula_str)
      
      df_y <- df_y %>%
        mutate(
          covid_grp = factor(covid_grp),
          gender = factor(gender),
          region = relevel(factor(region), ref = "rural"),
          employment_status = relevel(factor(employment_status), ref = "Student"),
          education_upd = factor(education_upd),
          has_multiple_infections_new = factor(has_multiple_infections_new),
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
      
      df_subset <- df_y[, all.vars(my_formula)]
      na_table <- colSums(is.na(df_subset)) %>%
        sort(decreasing = TRUE) %>%
        .[. > 0] %>%
        as.data.frame()
      
      colnames(na_table) <- "Rows with NA"
      print(na_table)
      
      # print(table(df_y$`vaccinecovidsequenceupd`))
      withCallingHandlers({
        if (grepl("rAEI", y)) {
          df_y[[y]] <- df_y[[y]] / 100
        }
        model <- lm(my_formula, data = df_y)
        if (grepl("MST", y)) {
          library(betareg)
          df_y[[y]] <- (df_y[[y]] + 1) / 2
          model <- betareg(my_formula, data = df_y, type ="BC")
        }

      }, warning = function(w) {
        stop("A warning occurred: ", conditionMessage(w)) 
      })

      # print(cor(cbind(model.matrix(model), model.response(model.frame(model)))))
      # print(data.frame(Variable = colnames(model.matrix(model)[, -1]), Correlation_with_Y = sapply(as.data.frame(model.matrix(model)[, -1]), function(xj) cor(model.response(model.frame(model)), xj))))
      coefs <- summary(model)$coefficients
      
      cat("\n\n======================\nModel for:", y, "\n")
      cat("Adjusted R-squared is:", summary(model)$adj.r.squared, "\n")
      r2_diff <- summary(model)$r.squared - summary(model)$adj.r.squared
      shrinkage_factor <- 1 + (length(coef(model)) - 2) / (length(model$fitted.values) * log(1 - summary(model)$r.squared))
      cat("Difference between the absolute and adjusted R-squared is:", r2_diff, "\n")
      cat("Global Shrinkage Factor is:", shrinkage_factor, "\n")
      results_list <- c(results_list, list(list(
        r2_difference = r2_diff,
        shrinkage_factor = shrinkage_factor
      )))
      
      # print(vif(model))
      # print(summary(model))
      
      ## Lasso (Normal) ##
      # fit <- cv.glmnet(model.matrix(my_formula, df_y)[, -1], model.response(model.frame(my_formula, df_y)), alpha = 1)
      # coef_df_lasso <- as.data.frame(as.matrix(coef(fit, s = "lambda.min")))
      # names(coef_df_lasso) <- "Coefficient"
      # coef_df_lasso$Feature <- rownames(coef_df_lasso)
      # coef_df_lasso <- coef_df_lasso[coef_df_lasso$Coefficient != 0, c("Feature", "Coefficient")]
      # 
      # print(coef_df_lasso, row.names = FALSE)
      # coef_df_lasso_predictors <- coef_df_lasso[coef_df_lasso$Feature != "(Intercept)", ]
      # top_lasso_predictor <- coef_df_lasso_predictors[which.max(abs(coef_df_lasso_predictors$Coefficient)), ]
      # print(top_lasso_predictor, row.names = FALSE)
      
      ## Ridge (HDI)
      # best_lambda <- cv.glmnet(model.matrix(my_formula, df_y)[, -1], model.response(model.frame(my_formula, df_y)), alpha = 0)$lambda.min
      # print(glue("Best lambda is ", best_lambda))
      # ridge_result <- ridge.proj(model.matrix(my_formula, df_y)[, -1], model.response(model.frame(my_formula, df_y)), lambda = best_lambda, suppress.grouptesting = TRUE, multiplecorr.method = "BH")
      # ridge_df <- data.frame(
      #   Feature = names(ridge_result$pval),
      #   Coeff = ridge_result$bhat,
      #   p_value = ridge_result$pval
      # )
      # ridge_df <- ridge_df[order(ridge_df$p_value), ]  # sort by significance
      # print(ridge_df) # SAME AS OLS, WHAAT
      
      ## Bayesian
      
      # bf_full <- lmBF(formula = my_formula, data = as.data.frame(df_y), rscaleCont = 'ultrawide', progress= FALSE)
      # 
      # terms_obj <- terms(model)
      # term_labels <- attr(terms_obj, "term.labels")
      # 
      # bf10_vec <- setNames(numeric(length(term_labels)), term_labels)
      # 
      # for (term in term_labels) {
      #   reduced_formula <- reformulate(setdiff(term_labels, term), response = as.character(formula[[2]]))
      #   bf_reduced <- lmBF(reduced_formula, data = as.data.frame(df_y), rscaleCont = 'ultrawide', progress= FALSE)
      #   bf10_vec[term] <- bf_full@bayesFactor$bf - bf_reduced@bayesFactor$bf
      #   bf10_vec[term] <- exp(bf10_vec[term])
      # }
      # 
      # coef_terms <- attr(terms_obj, "factors")
      # coef_map <- rownames(coef_terms)[apply(coef_terms, 1, function(x) any(x > 0))]
      # 
        coefs_df <- as.data.frame(coefs)
      # coefs_df$BF10 <- NA_real_
      # 
      # for (term in names(bf10_vec)) {
      #   rows <- grep(paste0("^", term), rownames(coefs_df))  # match factor contrasts
      #   coefs_df$BF10[rows] <- bf10_vec[term]
      # }
      
      ## Bayesian
      
      set.seed(123)  # for reproducibility
      coef_names <- names(coef(lm(my_formula, data = df_y)))
      boot_results <- boot(data = df_y, statistic = boot_fn, R = 2000)
      if (grepl("MST", y)) {
        coef_names <- names(coef(betareg(my_formula, data = df_y)))
        coef_names <- coef_names[-length(coef_names)]
        boot_results <- boot(data = df_y, statistic = boot_fn_beta, R = 2000)
      }
      
      ci_list <- lapply(seq_along(coef(model)), function(i) {
        ci <- try(boot.ci(boot_results, type = "bca", index = i), silent = TRUE)
        if (inherits(ci, "try-error") || is.null(ci$bca)) {
          return(c(NA, NA))
        } else {
          return(ci$bca[4:5])
        }
      })
      if (grepl("MST", y)) {
        ci_list <- ci_list[-length(ci_list)]
      }
      
      ci_mat <- do.call(rbind, ci_list)
      colnames(ci_mat) <- c("BootCI_lower", "BootCI_upper")
      coefs_df <- cbind(coefs_df, ci_mat)
      print(nobs(model))
      print(round(coefs_df, 2))
      
      if (!grepl("MST", y)) {
        print(ols_step_best_subset(model, metric = "sbic"))
      }
      

      coefs_df$term <- rownames(coefs_df)
      coefs_df$y <- y
      coefs_df$infected <- infected_val
      
      if (y != 'MentalCompositeScore') {
        if (!exists("results_df_ols_c")) {
          results_df_ols_c <- coefs_df
        } else {
          results_df_ols_c <- rbind(results_df_ols_c, coefs_df)
        }
      } else {
        if (!exists("results_df_ols_m")) {
          results_df_ols_m <- coefs_df
        } else {
          results_df_ols_m <- rbind(results_df_ols_m, coefs_df)
        }
      }
  
      
      # if (any(grepl("^covid_grp", names(coef(model))))) {
      #   levels_covid <- levels(df_y$covid_grp)
      #   base_level <- levels_covid[1]
      #   other_levels <- levels_covid[-1]
      #   
      #   for (lvl in other_levels) {
      #     df_base <- df_y
      #     df_lvl <- df_y
      #     df_base$covid_grp <- factor(base_level, levels = levels_covid)
      #     df_lvl$covid_grp <- factor(lvl, levels = levels_covid)
      # 
      #     pred_base <- mean(predict(model, newdata = df_base))
      #     pred_lvl <- mean(predict(model, newdata = df_lvl))
      # 
      #     sd_resid <- sqrt(deviance(model) / df.residual(model))
      #     cohens_d <- (pred_lvl - pred_base) / sd_resid
      #     cat(sprintf("Adjusted Cohen's d (covid_grp: %s vs %s) = %.2f\n", base_level, lvl, cohens_d))
      #   }
      # }
      # 
      # if (any(grepl("^vaccinecovidsequenceupd", names(coef(model))))) {
      #   levels_vax <- levels(df_y$vaccinecovidsequenceupd)
      #   base_level <- levels_vax[1]
      #   other_levels <- levels_vax[-1]
      # 
      #   for (lvl in other_levels) {
      #     df_base <- df_y
      #     df_lvl <- df_y
      #     df_base$vaccinecovidsequenceupd <- factor(base_level, levels = levels_vax)
      #     df_lvl$vaccinecovidsequenceupd <- factor(lvl, levels = levels_vax)
      # 
      #     pred_base <- mean(predict(model, newdata = df_base))
      #     pred_lvl <- mean(predict(model, newdata = df_lvl))
      # 
      #     sd_resid <- sqrt(deviance(model) / df.residual(model))
      #     cohens_d <- (pred_lvl - pred_base) / sd_resid
      #     cat(sprintf("Adjusted Cohen's d (vaccinecovidsequenceupd: %s vs %s) = %.2f\n", base_level, lvl, cohens_d))
      #   }
      # }
        
      # print(compute_d_star(model, group_var = "covid_grp"))
      # if (infected == 1) {
      #   print(compute_d_star(model, group_var = "vaccinecovidsequenceupd"))
      # }

      # if (infected == 1) {
      #   meffects <- avg_comparisons(model, variables = c("covid_grp", "vaccinecovidsequenceupd"), newdata = "balanced")
      # }
      # else {
      #   meffects <- avg_comparisons(model, variables = "covid_grp", newdata = "balanced", comparison="differenceavg")  # , newdata = "" is empirical
      # }
      # print(meffects)
      
      if (!grepl("MST", y)) {
      
        print(setNames(omega_squared(model, partial = TRUE)$Omega2, omega_squared(model, partial = TRUE)$Parameter))
  
        if (infected == 1) {
          cairo_pdf(glue("GLM_Diagnostic_plots_{y}_Inf.pdf"), width = 18, height = 16, onefile = TRUE)
        } else {
          cairo_pdf(glue("GLM_Diagnostic_plots_{y}.pdf"), width = 18, height = 16, onefile = TRUE)
        }
        
        par(mfrow = c(2, 2))
        plot(model)
        
        mtext(paste("Linear Regression Diagnostics for", y),
              outer = TRUE, line = -2, cex = 1.2)
        
        while (dev.cur() > 1) dev.off() # Not sure why stray cairo pdf devices remain open
      }
      
      if (grepl("MST", y)) {
        
        if (infected == 1) {
          cairo_pdf(glue("BM_Diagnostic_plots_{y}_Inf.pdf"), width = 18, height = 16, onefile = TRUE)
        } else {
          cairo_pdf(glue("BM_Diagnostic_plots_{y}.pdf"), width = 18, height = 16, onefile = TRUE)
        }
        
        par(mfrow = c(3, 2))
        plot(model, which = 1:6)
        # run_dharma_diagnostics(model) # Won't run for Betareg
        
        mtext(paste("Beta Regression Diagnostics for Tranformed", y),
              outer = TRUE, line = -2, cex = 1.2)
        
        while (dev.cur() > 1) dev.off() # Not sure why stray cairo pdf devices remain open
        
      }
      
      
      # stop() # Aruneek
      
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
  }
}

plot_logistic_diag <- function(model,DV_name) {
  # Extract required components
  # pi_hat <- fitted(model)
  pi_hat <- predict(model, type = "response")
  y_true <- model$y
  X <- model.matrix(model)
  H <- hatvalues(model)
  
  # Standardized residuals
  r_j_std <- (y_true - pi_hat) / sqrt(pi_hat * (1 - pi_hat) * (1 - H))
  r_sq <- r_j_std^2
  
  # Deviance components
  eps <- .Machine$double.eps
  y_adj <- pmin(pmax(y_true, eps), 1 - eps)
  pi_adj <- pmin(pmax(pi_hat, eps), 1 - eps)
  
  deviance_components <- y_true * log(y_adj / pi_adj) +
    (1 - y_true) * log((1 - y_adj) / (1 - pi_adj))
  
  deviance_components <- pmax(deviance_components, 0)
  d_j <- sign(y_true - pi_hat) * sqrt(2 * deviance_components)
  
  # Influence approximations
  delta_beta_j <- (r_sq * H) / (1 - H)
  delta_X2_j <- r_sq
  delta_D_j <- d_j^2 + (r_sq * H)
  
  # Plotting
  par(mfrow = c(2, 2), mar = c(5, 5, 4, 2) + 0.1)
  
  plot(pi_hat, H, xlab = bquote("Estimated Probability (" ~ hat(pi)[j] ~ ")"), ylab = bquote("Leverage (" ~ h[j] ~ ")"), pch = 19, col = rgb(0, 0, 0, 0.5))
  
  plot(pi_hat, delta_X2_j, xlab = bquote("Estimated Probability (" ~ hat(pi)[j] ~ ")"),
       ylab = bquote("Change in Pearson chi-square (" ~ Delta * chi^(2)[j] ~ ")"), pch = 19, col = rgb(0, 0, 0, 0.5),
       ylim = c(0, max(3.9, max(delta_X2_j, na.rm = TRUE))))
  abline(h = 3.84, col = "red", lty = 2)
  
  plot(pi_hat, delta_D_j, xlab = bquote("Estimated Probability (" ~ hat(pi)[j] ~ ")"),
       ylab = bquote("Change in Deviance (" ~ Delta * D[j] ~ ")"), pch = 19, col = rgb(0, 0, 0, 0.5),
       ylim = c(0, max(3.9, max(delta_D_j, na.rm = TRUE))))
  abline(h = 3.84, col = "red", lty = 2)
  
  plot(pi_hat, delta_beta_j, xlab = bquote("Estimated Probability (" ~ hat(pi)[j] ~ ")"),
       ylab = bquote("Cook's distance (" ~ Delta * hat(beta)[j] ~ ")"), pch = 19, col = rgb(0, 0, 0, 0.5),
       ylim = c(0, max(1.05, max(delta_beta_j, na.rm = TRUE))))
  abline(h = 1, col = "red", lty = 2)
  
  mtext(paste("Logistic Regression Diagnostics for", DV_name),
        outer = TRUE, line = -2, cex = 1.2)
}


for (infected_val in c(0, 1)) {
  infected <- infected_val
  df <- read_csv("../data_merged/over_1_year_ordregrr.csv", show_col_types = FALSE)
  if (infected == 1) {
    df <- read_csv("../data_merged/over_1_year_infected_ordregrr.csv", show_col_types = FALSE) 
    df <- df %>% filter(covid_grp != "none")
    df <- df[!(df$inf1_year < 2020 | (df$inf1_year == 2020 & df$inf1_month < 2)), ]
  }
  
  df$age_z <- as.numeric(scale(df$age))
  df$vaccinecovidsequenceupd[df$vaccinecovidsequenceupd == 2] <- 1
  df$region[df$region == "suburban"] <- "rural"
  df <- df[df$has_mentalhealthissues == 0, ] # Useless, now; dropping before ...
  df$CognitiveCompositeScore <- -df$CognitiveCompositeScore
  df$MentalCompositeScore <- -df$MentalCompositeScore
  df$GAD_bin <- as.integer(df$GAD_New >= 3)
  df$PHQ9_bin <- as.integer(df$PHQ9_New >= 2)
  

  response_vars <- c("panas_pa_score", "panas_na_score", "GAD_New", "PHQ9_New", "GAD_bin", "PHQ9_bin")
  if (run_binlogit_models == 0) {
    response_vars <- setdiff(response_vars, c("GAD_bin", "PHQ9_bin"))
  }
  if (run_ord_models == 0) {
    response_vars <- setdiff(response_vars, c("panas_pa_score", "panas_na_score", "GAD_New", "PHQ9_New"))
  }

  if (exists("model")) rm(model)
  
  for (y in response_vars) {
    
    df_y <- df[!is.na(df[[y]]), ]
    # DO NOT USE employment_status: it is very unreliable in our data
    formula_str <- paste0(y, " ~ covid_grp + gender + age_z + region + education_upd + has_comorbidities")
    if (infected == 1) {
      formula_str <- paste0(y, " ~ covid_grp + timesince_inf1 + has_multiple_infections_new + vaccinecovidsequenceupd + gender + age_z + region + education_upd + has_comorbidities")
    }
    
    my_formula <- as.formula(formula_str)
    
    df_y[[y]] <- ordered(df_y[[y]])
    
    df_y <- df_y %>%
      mutate(
        covid_grp = factor(covid_grp),
        gender = factor(gender),
        region = relevel(factor(region), ref = "rural"),
        employment_status = factor(employment_status),
        education_upd = factor(education_upd),
        has_multiple_infections_new = factor(has_multiple_infections_new),
        vaccinecovidsequenceupd = factor(vaccinecovidsequenceupd),
        has_comorbidities = factor(has_comorbidities),
        has_mentalhealthissues = factor(has_mentalhealthissues)
      )
    
    if (infected == 1) {
      df_y$covid_grp <- relevel(df_y$covid_grp, ref = "mild")
    } else {
      df_y$covid_grp <- relevel(df_y$covid_grp, ref = "none")
    }
    
    if (y %in% c("panas_pa_score", "panas_na_score", "GAD_New", "PHQ9_New")) {
      # withCallingHandlers({
        model <- clm(my_formula, data = df_y, link = "logit")
        
        if (infected == 1) {
          n_plot_cols = 5
          cairo_pdf(glue("OLM_Diagnostic_plots_{y}_Inf.pdf"), width = 18, height = 16, onefile = TRUE)
        } else {
          n_plot_cols = 4
          cairo_pdf(glue("OLM_Diagnostic_plots_{y}.pdf"), width = 18, height = 16, onefile = TRUE)
        }
        
        par(oma = c(0, 0, 4, 0))

        par(mfrow=c(ceiling((length(all.vars(my_formula)) - 1) / 4), 4))
        plot.xmean.ordinaly(my_formula, data = df_y)
        mtext(glue("Ordinality and PO Assessment (Univariable) for {y}"),
              outer = TRUE, cex = 1.5, line = -1, font = 2)
        
        df_y_sub <- df_y[, all.vars(my_formula), drop = FALSE]
        dd <- datadist(df_y_sub)
        options(datadist = "dd")
        par(mfrow=c(ceiling((length(all.vars(my_formula)) - 1) / n_plot_cols), n_plot_cols), oma = c(0, 0, 4, 0))
        resid(lrm(my_formula, data = df_y_sub, x = TRUE, y = TRUE), 'partial' , pl=TRUE , label.curves= TRUE)
        mtext(glue("Partial Residual Plots from OLM for {y}"),
              outer = TRUE, cex = 1.5, line = -1, font = 2)
        
        par(mfrow=c(ceiling((length(all.vars(my_formula)) - 1) / n_plot_cols), n_plot_cols), oma = c(0, 0, 4, 0))
        resid(lrm(my_formula, data = df_y_sub, x = TRUE, y = TRUE), 'score.binary' , pl=TRUE)
        mtext(glue("Binary Logistic Score Residual Plots from OLM for {y}"),
              outer = TRUE, cex = 1.5, line = -1, font = 2)
        
        par(mfrow=c(ceiling((length(all.vars(my_formula)) - 1) / n_plot_cols), n_plot_cols), oma = c(0, 0, 4, 0))
        resid(lrm(my_formula, data = df_y_sub, x = TRUE, y = TRUE), 'score' , pl=TRUE)
        mtext(glue("Score Residual Plots from OLM for {y}"),
              outer = TRUE, cex = 1.5, line = -1, font = 2)
        
        while (dev.cur() > 1) dev.off() # Not sure why stray cairo pdf devices remain open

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

      # } , warning = function(w) {
      #   stop("A warning occurred: ", conditionMessage(w)) 
      # })
    }
    else if (y %in% c("GAD_bin", "PHQ9_bin")) {
      
      if (y == "GAD_bin" & infected == 0) {
        model_old <- glm(my_formula, data = df_y, family = binomial("logit"), method = "brglm_fit")
        df_ns <- 3
        predictor_vars <- names(model_old$model)[-1]
        continuous_vars_ns <- predictor_vars[sapply(df_y[predictor_vars], is.numeric)]
        formula_rhs <- sapply(predictor_vars, function(var) {
          if (var %in% continuous_vars_ns) {
            paste0("ns(", var, ", df = 3)")
          } else {
            var
          }
        })
        formula_rhs
        formula_ns <- as.formula(paste(y, "~", paste(formula_rhs, collapse = " + ")))
        model <- glm(formula_ns, data = df_y, family = binomial("logit"), method = "brglm_fit")
        # summary(model)
        print(anova(model_old, model, test = "Chisq"))
        AUC_ROC <- auc(roc(response = df_y[[y]], predictor = predict(model, type = "response"), quiet = TRUE))
      }
      else {
        model <- glm(my_formula, data = df_y, family = binomial("logit"), method = "brglm_fit")
      }
      
      if (infected == 1) {
        meffects <- avg_comparisons(model, variables = c("covid_grp", "vaccinecovidsequenceupd"), newdata = "balanced")
      } 
      else {
        meffects <- avg_comparisons(model, variables = "covid_grp", newdata = "balanced")  # , newdata = "" is empirical
      }
      set.seed(1234)
      h <- inferences(meffects, method = "boot", R = 2000, conf_type = "bca")
      print(h)
      
      # Get predicted log-odds (logits)
      df_y$logit <- predict(model, type = "link")
      continuous_vars <- sapply(df_y[predictor_vars], is.numeric)
      vars_to_plot <- names(continuous_vars[continuous_vars])
      # Plot each predictor vs. logit
      if (infected == 1) {
        cairo_pdf(glue("LM_Diagnostic_plots_{y}_Inf.pdf"), width = 8, height = 8, onefile = TRUE)
      } else {
        cairo_pdf(glue("LM_Diagnostic_plots_{y}.pdf"), width = 8, height = 8, onefile = TRUE)
      }
      
      par(mfrow = c(1, 2), oma = c(0, 0, 4, 0))
      for (var in vars_to_plot) {
        plot(df_y[[var]], df_y$logit,
             xlab = var,
             ylab = "Logit",
             pch = 20,
             col = rgb(0, 0, 0, 0.3))
        
        lines(lowess(df_y[[var]], df_y$logit), col = "black", lwd = 2)
      }
      
      mtext(glue("Linearity Evaluation Plots from LM for {y}"),
            outer = TRUE, cex = 1.5, line = -1, font = 2)
      
      plot_logistic_diag(model,y)
      
      while (dev.cur() > 1) dev.off()

    }
    # model <- polr(my_formula, data = df_y, method = "logistic") # Uncomment if using brant::brant(model)
    # model <- orm(my_formula, data = df_y, x = TRUE, y = TRUE)
    # print(Olinks(model))
    
    if (exists("model")) {
    
      cat("\n\n======================\nModel for:", y, "\n")
      print(nobs(model))
      # print(summary(model)) # Reproduced Python results!
      print(round(coef(summary(model)), 2))
      # print(round(confint(model, method = "profile"),2))
      if (y %in% c("GAD_bin", "PHQ9_bin")) {
        cat(sprintf("AUC (ROC) = %.2f\n", AUC_ROC))
      }
  
      coefs_df <- as.data.frame(coef(summary(model)))
      coefs_df$term <- rownames(coefs_df)
      coefs_df$y <- y
      coefs_df$infected <- infected_val
      
      # Get profile CIs
      confints <- try(confint(model, method = "profile"), silent = TRUE)
      
      if (!inherits(confints, "try-error")) {
        confints_df <- as.data.frame(confints)
        confints_df$term <- rownames(confints_df)
        coefs_df <- merge(coefs_df, confints_df, by = "term", all.x = TRUE)
        colnames(coefs_df)[colnames(coefs_df) == "2.5 %"] <- "CI_lower"
        colnames(coefs_df)[colnames(coefs_df) == "97.5 %"] <- "CI_upper"
      } else {
        coefs_df$CI_lower <- NA
        coefs_df$CI_upper <- NA
      }
      
      # Append to master results table
      if (!exists("results_df_ord")) {
        results_df_ord <- coefs_df
      } else {
        results_df_ord <- rbind(results_df_ord, coefs_df)
      }
    }
    
  }
}


# message1 <- glue("
# \\begin{{table*}}[h]
#     \\centering
#     \\renewcommand{{\\arraystretch}}{{1.3}}
#     \\setlength{{\\tabcolsep}}{{5pt}}
#     \\begin{{tabular}}{{lcccccccc}}
#         \\toprule
#         \\\\multirow{{2}}{{*}}{{Metrics}} & \\multicolumn{{2}}{{c}}{{Mild vs Healthy}} & \\multicolumn{{2}}{{c}}{{Mdrt+ vs Healthy}} & \\multicolumn{{2}}{{c}}{{Mdrt+ vs Mild}} & \\multicolumn{{2}}{{c}}{{\\makecell{{Vaccinated \\\\ vs \\\\ Unvaccinated}}}} \\\\
#         & $\\beta$ & $p$ & $\\beta$ & $p$ & $\\beta$ & $p$ & $\\beta$ & $p$ \\\\
#         \\midrule
#         \\textbf{{Cognitive:}} \\\\
#         Composite Score & -0.10 & 0.66 & \\textbf{{-1.34}} & \\textbf{{< 0.005}} & \\textbf{{-1.23}} & \\textbf{{<0.005}} & 0.57 & 0.08 \\\\
#         $\\mathit{{d'}} \\text{{(1-back)}}$ & -0.08 & 0.79 & \\textbf{{-1.30}} & \\textbf{{< 0.005}} & \\textbf{{-1.18}} & \\textbf{{0.01}} & 0.30 & 0.48 \\\\
#         $\\mathit{{d'}} \\text{{(2-back)}}$ & -0.07 & 0.79 & \\textbf{{-1.30}} & \\textbf{{< 0.005}} & \\textbf{{-1.23}} & \\textbf{{< 0.005}} & 0.35 & 0.27 \\\\
#         RT-IE\\% (Stroop) & -3.21 & 0.05 & -3.00 & 0.20 & 0.52 & 0.82 & -0.21 & 0.92 \\\\
#         LDI (MST) & 0.01 & 0.68 & -0.06 & 0.22 & -0.07 & 0.20 & \\textbf{{0.11}} & \\textbf{{0.03}} \\\\
#         \\midrule
#         \\textbf{{Mental Health:}} \\\\
#         Composite Score & 0.06 & 0.81 & -0.08 & 0.80 & -0.14 & 0.68 & -0.08 & 0.80 \\\\
#         GAD-2 (Scaled) & 0.22 & 0.45 & 0.66 & 0.10 & 0.38 & 0.39 & 0.12 & 0.78 \\\\
#         PHQ-2 (Scaled) & -0.08 & 0.78 & 0.36 & 0.34 & 0.46 & 0.26 & 0.11 & 0.79 \\\\
#         PANAS PA & -0.03 & 0.91 & 0.23 & 0.54 & 0.33 & 0.43 & -0.19 & 0.63 \\\\
#         PANAS NA & -0.42 & 0.15 & -0.57 & 0.14 & -0.07 & 0.86 & 0.26 & 0.53 \\\\
#         \\bottomrule
#     \\end{{tabular}}
#     \\caption{{Regression results comparing cognitive and mental health metrics across COVID-19 groups. Significant results ($p<0.05$) are boldfaced.}}
#     \\label{{GLM Results for Overall}}
# \\end{{table*}}
# ")

fmt_p <- function(p) {
  ifelse(p < 0.005, "< 0.005", sprintf("%.2f", round(p, 2)))
}

# Return beta and p-value for a variable-term-infected combo
get_entry <- function(df, var, term, infected, is_ord = FALSE) {
  p_col <- if (is_ord) "Pr(>|z|)" else "Pr(>|t|)"
  row <- df[df$y == var & df$term == term & df$infected == infected, ]
  if (nrow(row) == 0) return(c("NA", "NA", "NA", "NA"))
  
  beta <- sprintf("%.2f", round(row$Estimate, 2))
  pval <- fmt_p(row[[p_col]])
  if (is_ord) {
    CI_L <- sprintf("%.2f", round(row$CI_lower, 2))
    CI_U <- sprintf("%.2f", round(row$CI_upper, 2))
  } else {
    CI_L <- sprintf("%.2f", round(row$BootCI_lower, 2))
    CI_U <- sprintf("%.2f", round(row$BootCI_upper, 2))
  }
  
  # if (as.numeric(row[[p_col]]) < 0.05) beta <- glue("\\textbf{{{beta}}}")
  
  return(c(beta, pval,CI_L,CI_U))
}

latex_table <- glue("
\\begin{{table*}}[h]
    \\centering
    \\renewcommand{{\\arraystretch}}{{1.3}}
    \\setlength{{\\tabcolsep}}{{5pt}}
    \\begin{{tabular}}{{lcccccccc}}
        \\toprule
        \\multirow{{2}}{{*}}{{Metrics}} & \\multicolumn{{2}}{{c}}{{Mild vs Healthy}} & \\multicolumn{{2}}{{c}}{{Mdrt+ vs Healthy}} & \\multicolumn{{2}}{{c}}{{Mdrt+ vs Mild}} & \\multicolumn{{2}}{{c}}{{\\makecell{{Vaccinated \\\\ vs \\\\ Unvaccinated}}}} \\\\ \n
        & $\\beta$ & $p$ & $\\beta$ & $p$ & $\\beta$ & $p$ & $\\beta$ & $p$ \\\\ \n
        \\midrule
        \\textbf{{Cognitive:}} \\\\ \n
        Composite Score & {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmild', 0)[1]} & {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmild', 0)[2]} & {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 0)[1]} & {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 0)[2]} & {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 1)[1]} & {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 1)[2]} & {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'vaccinecovidsequenceupd1', 1)[1]} & {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'vaccinecovidsequenceupd1', 1)[2]} \\\\ \n
        $\\mathit{{d'}}$ (1-back) & {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmild', 0)[1]} & {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmild', 0)[2]} & {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 0)[1]} & {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 0)[2]} & {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 1)[1]} & {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 1)[2]} & {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'vaccinecovidsequenceupd1', 1)[1]} & {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'vaccinecovidsequenceupd1', 1)[2]} \\\\ \n 
        $\\mathit{{d'}}$ (2-back) & {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmild', 0)[1]} & {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmild', 0)[2]} & {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 0)[1]} & {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 0)[2]} & {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 1)[1]} & {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 1)[2]} & {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'vaccinecovidsequenceupd1', 1)[1]} & {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'vaccinecovidsequenceupd1', 1)[2]} \\\\ \n 
        RT-IE\\% (Stroop) & {get_entry(results_df_ols_c, 'STROOP_rAEI_RT', 'covid_grpmild', 0)[1]} & {get_entry(results_df_ols_c, 'STROOP_rAEI_RT', 'covid_grpmild', 0)[2]} & {get_entry(results_df_ols_c, 'STROOP_rAEI_RT', 'covid_grpmdrtplus', 0)[1]} & {get_entry(results_df_ols_c, 'STROOP_rAEI_RT', 'covid_grpmdrtplus', 0)[2]} & {get_entry(results_df_ols_c, 'STROOP_rAEI_RT', 'covid_grpmdrtplus', 1)[1]} & {get_entry(results_df_ols_c, 'STROOP_rAEI_RT', 'covid_grpmdrtplus', 1)[2]} & {get_entry(results_df_ols_c, 'STROOP_rAEI_RT', 'vaccinecovidsequenceupd1', 1)[1]} & {get_entry(results_df_ols_c, 'STROOP_rAEI_RT', 'vaccinecovidsequenceupd1', 1)[2]} \\\\ \n 
        LDI (MST) & {get_entry(results_df_ols_c, 'MST_LDI', 'covid_grpmild', 0)[1]} & {get_entry(results_df_ols_c, 'MST_LDI', 'covid_grpmild', 0)[2]} & {get_entry(results_df_ols_c, 'MST_LDI', 'covid_grpmdrtplus', 0)[1]} & {get_entry(results_df_ols_c, 'MST_LDI', 'covid_grpmdrtplus', 0)[2]} & {get_entry(results_df_ols_c, 'MST_LDI', 'covid_grpmdrtplus', 1)[1]} & {get_entry(results_df_ols_c, 'MST_LDI', 'covid_grpmdrtplus', 1)[2]} & {get_entry(results_df_ols_c, 'MST_LDI', 'vaccinecovidsequenceupd1', 1)[1]} & {get_entry(results_df_ols_c, 'MST_LDI', 'vaccinecovidsequenceupd1', 1)[2]} \\\\ \n 
        \\midrule \\textbf{{Mental Health:}} \\\\ \n 
        Composite Score & {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmild', 0)[1]} & {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmild', 0)[2]} & {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 0)[1]} & {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 0)[2]} & {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 1)[1]} & {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 1)[2]} & {get_entry(results_df_ols_m, 'MentalCompositeScore', 'vaccinecovidsequenceupd1', 1)[1]} & {get_entry(results_df_ols_m, 'MentalCompositeScore', 'vaccinecovidsequenceupd1', 1)[2]} \\\\ \n 
        GAD-2 (Scaled) & {get_entry(results_df_ord, 'GAD_New', 'covid_grpmild', 0, TRUE)[1]} & {get_entry(results_df_ord, 'GAD_New', 'covid_grpmild', 0, TRUE)[2]} & {get_entry(results_df_ord, 'GAD_New', 'covid_grpmdrtplus', 0, TRUE)[1]} & {get_entry(results_df_ord, 'GAD_New', 'covid_grpmdrtplus', 0, TRUE)[2]} & {get_entry(results_df_ord, 'GAD_New', 'covid_grpmdrtplus', 1, TRUE)[1]} & {get_entry(results_df_ord, 'GAD_New', 'covid_grpmdrtplus', 1, TRUE)[2]} & {get_entry(results_df_ord, 'GAD_New', 'vaccinecovidsequenceupd1', 1, TRUE)[1]} & {get_entry(results_df_ord, 'GAD_New', 'vaccinecovidsequenceupd1', 1, TRUE)[2]} \\\\ \n 
        PHQ-2 (Scaled) & {get_entry(results_df_ord, 'PHQ9_New', 'covid_grpmild', 0, TRUE)[1]} & {get_entry(results_df_ord, 'PHQ9_New', 'covid_grpmild', 0, TRUE)[2]} & {get_entry(results_df_ord, 'PHQ9_New', 'covid_grpmdrtplus', 0, TRUE)[1]} & {get_entry(results_df_ord, 'PHQ9_New', 'covid_grpmdrtplus', 0, TRUE)[2]} & {get_entry(results_df_ord, 'PHQ9_New', 'covid_grpmdrtplus', 1, TRUE)[1]} & {get_entry(results_df_ord, 'PHQ9_New', 'covid_grpmdrtplus', 1, TRUE)[2]} & {get_entry(results_df_ord, 'PHQ9_New', 'vaccinecovidsequenceupd1', 1, TRUE)[1]} & {get_entry(results_df_ord, 'PHQ9_New', 'vaccinecovidsequenceupd1', 1, TRUE)[2]} \\\\ \n 
        PANAS PA & {get_entry(results_df_ord, 'panas_pa_score', 'covid_grpmild', 0, TRUE)[1]} & {get_entry(results_df_ord, 'panas_pa_score', 'covid_grpmild', 0, TRUE)[2]} & {get_entry(results_df_ord, 'panas_pa_score', 'covid_grpmdrtplus', 0, TRUE)[1]} & {get_entry(results_df_ord, 'panas_pa_score', 'covid_grpmdrtplus', 0, TRUE)[2]} & {get_entry(results_df_ord, 'panas_pa_score', 'covid_grpmdrtplus', 1, TRUE)[1]} & {get_entry(results_df_ord, 'panas_pa_score', 'covid_grpmdrtplus', 1, TRUE)[2]} & {get_entry(results_df_ord, 'panas_pa_score', 'vaccinecovidsequenceupd1', 1, TRUE)[1]} & {get_entry(results_df_ord, 'panas_pa_score', 'vaccinecovidsequenceupd1', 1, TRUE)[2]} \\\\ \n 
        PANAS NA & {get_entry(results_df_ord, 'panas_na_score', 'covid_grpmild', 0, TRUE)[1]} & {get_entry(results_df_ord, 'panas_na_score', 'covid_grpmild', 0, TRUE)[2]} & {get_entry(results_df_ord, 'panas_na_score', 'covid_grpmdrtplus', 0, TRUE)[1]} & {get_entry(results_df_ord, 'panas_na_score', 'covid_grpmdrtplus', 0, TRUE)[2]} & {get_entry(results_df_ord, 'panas_na_score', 'covid_grpmdrtplus', 1, TRUE)[1]} & {get_entry(results_df_ord, 'panas_na_score', 'covid_grpmdrtplus', 1, TRUE)[2]} & {get_entry(results_df_ord, 'panas_na_score', 'vaccinecovidsequenceupd1', 1, TRUE)[1]} & {get_entry(results_df_ord, 'panas_na_score', 'vaccinecovidsequenceupd1', 1, TRUE)[2]} \\\\ \n
        \\bottomrule
    \\end{{tabular}}
    \\caption{{Regression results comparing cognitive and mental health metrics across COVID-19 groups. Significant results ($p<0.05$) are boldfaced.}}
    \\label{{GLM Results for Overall}}
\\end{{table*}}
")
print(latex_table)

latex_cognitive <- glue("
Patients who experienced COVID-19 of moderate and above severity (Mdrt+) demonstrated poorer global cognitive performance compared to both healthy controls ($\\beta = {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 0)[1]};\\ p = {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 0)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 0)[3]},\\ {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 0)[4]}];\\ d = ??$) and mildly infected patients ($\\beta = {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 1)[1]}; p  {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 1)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 1)[3]}, {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'covid_grpmdrtplus', 1)[4]}];\\ d = ??$), as shown in Fig.~\\ref{{fig:CogPerfOverall}}\\textbf{{A}}.

This decline was primarily driven by poor performance on the 1-back task (Mdrt+ vs Healthy: $\\beta = {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 0)[1]};\\ p = {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 0)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 0)[3]},\\ {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 0)[4]}];\\ d = ??$ and Mdrt+ vs Mild: $\\beta = {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 1)[1]};\\ p = {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 1)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 1)[3]},\\ {get_entry(results_df_ols_c, 'ONEBACK_dPrime', 'covid_grpmdrtplus', 1)[4]}];\\ d = ??$) and 2-back task (Mdrt+ vs Healthy: $\\beta = {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 0)[1]};\\ p = {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 0)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 0)[3]},\\ {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 0)[4]}];\\ d = ??$  and Mdrt+ vs Mild: $\\beta = {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 1)[1]};\\ p = {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 1)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 1)[3]},\\ {get_entry(results_df_ols_c, 'TWOBACK_dPrime', 'covid_grpmdrtplus', 1)[4]}];\\ d = ??$), as shown in Fig.~\\ref{{fig:CogPerfOverall}}\\textbf{{B}} and Fig.~\\ref{{fig:CogPerfOverall}}\\textbf{{C}} respectively.

The drop in performance was not due to a speed-accuracy tradeoff. For both the tasks, there were no significant differences between the average time taken by patients across the three groups.
")
print(latex_cognitive)

latex_mental <- glue("
Independent of their severity, patients who contracted COVID-19 did not show a statistically significant change in overall mental health when compared to healthy controls (Mdrt+ vs Healthy: $\\beta = {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 0)[1]};\\ p = {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 0)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 0)[3]},\\ {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 0)[4]}];\\ d = ??$; Mild vs Healthy: $\\beta = {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmild', 0)[1]};\\ p = {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmild', 0)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmild', 0)[3]},\\ {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmild', 0)[4]}];\\ d = ??$); there was no difference between the two infected groups either (Mdrt+ vs Mild: $\\beta = {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 1)[1]};\\ p = {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 1)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 1)[3]},\\ {get_entry(results_df_ols_m, 'MentalCompositeScore', 'covid_grpmdrtplus', 1)[4]}];\\ d = ??$). There were no significant differences in any of the questionnaires between any of the infected groups.
")
print(latex_mental)

latex_vax <- glue("
Vaccinated patients did not report a statistically significant change in global cognition compared to unvaccinated patients (Vaxxed vs None: $\\beta = {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'vaccinecovidsequenceupd1', 1)[1]};\\ p = {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'vaccinecovidsequenceupd1', 1)[2]};\\ 95\\%\\,\\text{{C.I.}} = [{get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'vaccinecovidsequenceupd1', 1)[3]},\\ {get_entry(results_df_ols_c, 'CognitiveCompositeScore', 'vaccinecovidsequenceupd1', 1)[4]}];\\ d = ??$). However, vaccinated patients outperformed unvaccinated counterparts in the MST Task (Vaxxed vs None: $\\beta = {get_entry(results_df_ols_c, 'MST_LDI', 'vaccinecovidsequenceupd1', 1)[1]};\\ p = {get_entry(results_df_ols_c, 'MST_LDI', 'vaccinecovidsequenceupd1', 1)[2]};\\ 95\\%\\,\\text{{C.I.} = [{get_entry(results_df_ols_c, 'MST_LDI', 'vaccinecovidsequenceupd1', 1)[3]},\\ {get_entry(results_df_ols_c, 'MST_LDI', 'vaccinecovidsequenceupd1', 1)[4]}];\\ d = ??$); this improvement was not due to a speed-accuracy tradeoff as there were no significant differences between the reaction time across the two groups.
")
print(latex_vax)