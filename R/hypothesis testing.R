# 05_hypothesis_cross_tabs.R

library(dplyr)

data <- fdata

# Remove accidental spaces around column names
names(data) <- trimws(names(data))

# --------------------------------------------------
# 1. Define the four hypotheses
# --------------------------------------------------

hypotheses <- list(
  
  H1 = list(
    exposure = "A2_Committee",
    outcome = "respondent-reported timely rollout"
  ),
  
  H2 = list(
    exposure = "F4. Functional cold box and vaccine carrier availability",
    outcome = "respondent-reported timely rollout"
  ),
  
  H3 = list(
    exposure = "B1_Trained Vaccinators",
    outcome = "respondent-reported effective deployment"
  ),
  
  H4 = list(
    exposure = "G3_CommunityEngagement",
    outcome = "Community Turnout"
  )
)

# Check that all selected variables exist
required_vars <- unique(unlist(
  lapply(hypotheses, unlist)
))

stopifnot(all(required_vars %in% names(data)))

# --------------------------------------------------
# 2. Function to test each hypothesis
# --------------------------------------------------

run_hypothesis <- function(data, exposure, outcome, hypothesis) {
  
  # Prepare the two variables
  x <- trimws(as.character(data[[exposure]]))
  y <- trimws(as.character(data[[outcome]]))
  
  # Exclude missing responses for this analysis
  keep <- !is.na(x) & x != "" &
    !is.na(y) & y != ""
  
  # Report the denominators
  cat("\n", hypothesis, "\n")
  cat("Exposure:", exposure, "\n")
  cat("Outcome:", outcome, "\n")
  cat("Exposure missing:", sum(is.na(x) | x == ""), "\n")
  cat("Outcome missing:", sum(is.na(y) | y == ""), "\n")
  cat("Analytic N:", sum(keep), "\n")
  
  if (sum(keep) == 0) {
    warning(paste(hypothesis, "has no complete records."))
    return(NULL)
  }
  
  # Create the contingency table
  tab <- table(factor(x[keep]), factor(y[keep]))
  
  print(tab)
  
  # Calculate percentages within each exposure group
  row_percent <- round(prop.table(tab, 1) * 100, 1)
  
  print(row_percent)
  
  # Save counts and percentages
  tab_output <- as.data.frame(tab)
  
  names(tab_output) <- c("Exposure", "Outcome", "n")
  
  tab_output$within_exposure_percent <- as.vector(row_percent)
  
  write.csv(
    tab_output,
    paste0("outputs/tables/", hypothesis, "_cross_tab.csv"),
    row.names = FALSE
  )
  
  # Check whether statistical testing is possible
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    warning(paste(hypothesis, "does not have enough categories for testing."))
    return(NULL)
  }
  
  # Run Pearson's chi-square initially
  chi <- suppressWarnings(
    chisq.test(tab, correct = FALSE)
  )
  
  # Select the appropriate statistical test
  if (nrow(tab) == 2 && ncol(tab) == 2 &&
      any(chi$expected < 5)) {
    
    test <- fisher.test(tab)
    method <- "Fisher's exact test"
    
  } else if (any(chi$expected < 5)) {
    
    test <- chisq.test(tab, simulate.p.value = TRUE, B = 10000)
    method <- "Monte Carlo chi-square test"
    
  } else {
    
    test <- chi
    method <- "Pearson's chi-square test"
  }
  
  # Calculate Cramer's V
  cramer_v <- sqrt(
    as.numeric(chi$statistic) /
      (sum(tab) * min(nrow(tab) - 1, ncol(tab) - 1))
  )
  
  # Calculate odds ratio where the table is 2 x 2
  OR <- NA_real_
  lower_CI <- NA_real_
  upper_CI <- NA_real_
  
  if (nrow(tab) == 2 && ncol(tab) == 2) {
    
    or_result <- fisher.test(tab)
    
    OR <- unname(or_result$estimate)
    lower_CI <- or_result$conf.int[1]
    upper_CI <- or_result$conf.int[2]
  }
  
  # Display test results
  cat("\nTest:", method, "\n")
  print(test)
  
  cat("\nCramer's V:", round(cramer_v, 3), "\n")
  
  if (!is.na(OR)) {
    cat("Crude OR:", round(OR, 3), "\n")
    cat("95% CI:", round(lower_CI, 3), "-",
        round(upper_CI, 3), "\n")
    cat("OR compares first versus second exposure category,")
    cat(" for first versus second outcome category.\n")
  }
  
  # Save the results
  result <- data.frame(
    Hypothesis = hypothesis,
    Exposure = exposure,
    Outcome = outcome,
    Analytic_N = sum(tab),
    Test = method,
    Statistic = if (is.null(test$statistic)) NA_real_
    else as.numeric(test$statistic),
    Degrees_of_freedom = if (is.null(test$parameter)) NA_real_
    else as.numeric(test$parameter),
    P_value = test$p.value,
    Cramers_V = cramer_v,
    Exposure_first_category = rownames(tab)[1],
    Exposure_second_category = rownames(tab)[2],
    Outcome_first_category = colnames(tab)[1],
    Outcome_second_category = colnames(tab)[2],
    Crude_OR = OR,
    Lower_95_CI = lower_CI,
    Upper_95_CI = upper_CI
  )
  
  return(result)
}

# --------------------------------------------------
# 3. Run H1-H4
# --------------------------------------------------

dir.create("outputs/tables",
           recursive = TRUE, showWarnings = FALSE)

results <- list()

for (h in names(hypotheses)) {
  
  results[[h]] <- run_hypothesis(
    data,
    hypotheses[[h]]$exposure,
    hypotheses[[h]]$outcome,
    h
  )
}

# Combine all hypothesis results
hypothesis_results <- bind_rows(results)

library(writexl)
# Save the consolidated results
write_xlsx(
  hypothesis_results,
  "outputs/tables/hypothesis_test_results.xlsx"
)

View(hypothesis_results)

message("Hypothesis testing completed.")