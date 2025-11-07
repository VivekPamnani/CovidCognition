# if (requireNamespace("rstudioapi", quietly = TRUE)) {
#   current_path <- rstudioapi::getActiveDocumentContext()$path
#   setwd(dirname(current_path))
#   message("Working directory set to: ", getwd())
# } else {
#   stop("Please run this in RStudio with rstudioapi installed.")
# }

compute_d_star <- function(model, group_var) {
  df <- model.frame(model)
  y <- model.response(df)
  X <- model.matrix(model)
  coefs <- coef(model)
  
  terms_info <- terms(model)
  term_labels <- attr(terms_info, "term.labels")
  
  df$group <- factor(df[[group_var]])
  group_levels <- levels(df$group)
  
  covariate_terms <- setdiff(term_labels, group_var)
  
  covariate_columns <- unlist(sapply(covariate_terms, function(term) {
    grep(paste0("^", term), colnames(X))
  }))
  
  if (length(covariate_columns) == 0) {
    y_star <- y
    w <- 0
  } else {
    X_covs <- X[, covariate_columns, drop = FALSE]
    beta_covs <- coefs[covariate_columns]
    y_star <- y - X_covs %*% beta_covs
    w <- ncol(X_covs)
  }
  
  df$y_star <- as.numeric(y_star)
  
  means <- tapply(df$y_star, df$group, mean)
  sse <- tapply(df$y_star, df$group, function(x) sum((x - mean(x))^2))
  ns <- table(df$group)
  
  pooled_var <- sum(sse) / (sum(ns) - 2 - w)
  pooled_sd <- sqrt(pooled_var)
  
  # Compute d* for all group contrasts
  combs <- combn(group_levels, 2)
  results <- vector("list", ncol(combs))
  
  for (i in seq_len(ncol(combs))) {
    g1 <- combs[1, i]
    g2 <- combs[2, i]
    d_star <- (means[g1] - means[g2]) / pooled_sd
    results[[i]] <- data.frame(
      contrast = paste(g1, "-", g2),
      d_star = d_star
    )
  }
  
  do.call(rbind, results)
}


# library(readr)
# df <- read_delim("student-por.csv", delim = ";") # Download from DOI : 10.24432/C5TG7T
# df <- df[, c("sex", "Fedu", "traveltime", "G3")]
# df$sex <- ifelse(df$sex == "M", 1, 0)
# model <- lm(G3 ~ sex + Fedu + traveltime, data = df)
# summary(model)
# 
# 0.3016013 is TRUTH
# print(compute_d_star(model, group_var = "sex"))
# 
# A different approach (Aruneek; need to think more ... )
# 
# cont_summary <- summary(contrast(emmeans(model, specs = "sex", cov.reduce = FALSE), method = "pairwise"))
# cont_summary$d <- cont_summary$estimate / sigma(model)
# print(cont_summary[, c("contrast", "d")])
#

