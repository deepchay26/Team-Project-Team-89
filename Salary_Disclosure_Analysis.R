options(stringsAsFactors = FALSE)

main <- function() {
  
  input <- "vacancies.csv"
  
  stopifnot(file.exists(input))
  
  dir.create("outputs", showWarnings = FALSE)
  
  log_file <- file("outputs/Rscript.log", open = "wt")
  
  sink(log_file, split = TRUE)
  
  on.exit({
    sink()
    close(log_file)
  }, add = TRUE)
  
  raw <- read.csv(
    input,
    fileEncoding = "UTF-8",
    na.strings = c("", "NA")
  )
  
  required <- c(
    "name",
    "tags",
    "link",
    "experience",
    "lower_salary",
    "upper_salary",
    "currency"
  )
  
  stopifnot(all(required %in% names(raw)))
  
  cat("DATASET INSPECTION\n")
  
  print(dim(raw))
  
  print(str(raw))
  
  print(colSums(is.na(raw)))
  
  cat("Exact duplicate rows:", sum(duplicated(raw)), "\n")
  
  data <- unique(raw)
  
  for (v in c("lower_salary", "upper_salary")) {
    
    original <- data[[v]]
    
    data[[v]] <- as.numeric(original)
    
    stopifnot(
      !any(!is.na(original) & is.na(data[[v]]))
    )
    
    stopifnot(
      all(
        is.na(data[[v]]) |
          (is.finite(data[[v]]) & data[[v]] > 0)
      )
    )
  }
  
  experience_map <- setNames(
    c(
      "No experience",
      "1-3 years",
      "3-6 years",
      "Over 6 years"
    ),
    c(
      "Требуемый опыт работы: не требуется",
      "Требуемый опыт работы: 1–3 года",
      "Требуемый опыт работы: 3–6 лет",
      "Требуемый опыт работы: более 6 лет"
    )
  )
  
  data$Experience <- unname(
    experience_map[trimws(data$experience)]
  )
  
  stopifnot(
    !any(!is.na(data$experience) & is.na(data$Experience))
  )
  
  data$SalaryDisclosure <- ifelse(
    !is.na(data$lower_salary) |
      !is.na(data$upper_salary),
    "Disclosed",
    "Not disclosed"
  )
  
  cat("\nEXPERIENCE DISTRIBUTION\n")
  
  print(table(data$Experience, useNA = "ifany"))
  
  groups <- c("1-3 years", "3-6 years")
  
  study <- data[data$Experience %in% groups, ]
  
  study$Experience <- factor(
    study$Experience,
    levels = groups
  )
  
  study$SalaryDisclosure <- factor(
    study$SalaryDisclosure,
    levels = c("Disclosed", "Not disclosed")
  )
  
  write.csv(
    study,
    "outputs/cleaned_vacancies.csv",
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  cat(
    "\nSample size:",
    nrow(study),
    "\nExcluded records:",
    nrow(raw) - nrow(study),
    "\n"
  )
  
  counts <- table(
    Experience = study$Experience,
    SalaryDisclosure = study$SalaryDisclosure
  )
  
  stopifnot(
    all(rowSums(counts) > 0),
    all(colSums(counts) > 0)
  )
  
  cat("\nCONTINGENCY TABLE\n")
  
  print(addmargins(counts))
  
  write.csv(
    as.data.frame.matrix(addmargins(counts)),
    "outputs/Table_1_Contingency.csv"
  )
  
  percentages <- prop.table(
    counts,
    margin = 1
  ) * 100
  
  summary_table <- data.frame(
    Experience = rownames(counts),
    Total = rowSums(counts),
    Disclosed = counts[, 1],
    NotDisclosed = counts[, 2],
    DisclosurePercent = round(percentages[, 1], 2),
    NonDisclosurePercent = round(percentages[, 2], 2),
    row.names = NULL
  )
  
  cat("\nDESCRIPTIVE STATISTICS\n")
  
  print(summary_table)
  
  write.csv(
    summary_table,
    "outputs/Descriptive_Statistics.csv",
    row.names = FALSE
  )
  
  png(
    "outputs/Figure_1_Salary_Disclosure.png",
    width = 2400,
    height = 1800,
    res = 300
  )
  
  par(mar = c(5, 5, 5, 2))
  
  positions <- barplot(
    t(percentages),
    col = c("#32658C", "#D9E2E9"),
    border = NA,
    ylim = c(0, 120),
    xlab = "Required work experience",
    ylab = "Percentage of vacancies (%)",
    main = "Salary disclosure by required experience",
    yaxt = "n",
    las = 1
  )
  
  axis(
    2,
    at = seq(0, 100, 20),
    las = 1
  )
  
  text(
    positions,
    percentages[, 1] / 2,
    sprintf("%.1f%%", percentages[, 1]),
    col = "white"
  )
  
  text(
    positions,
    percentages[, 1] + percentages[, 2] / 2,
    sprintf("%.1f%%", percentages[, 2]),
    col = "#202020"
  )
  
  legend(
    "top",
    legend = colnames(counts),
    fill = c("#32658C", "#D9E2E9"),
    bty = "n",
    horiz = TRUE,
    cex = 0.9
  )
  
  dev.off()
  
  expected <- outer(
    rowSums(counts),
    colSums(counts)
  ) / sum(counts)
  
  cat("\nEXPECTED FREQUENCIES\n")
  
  print(expected)
  
  stopifnot(all(expected >= 5))
  
  result <- prop.test(
    x = counts[, "Disclosed"],
    n = rowSums(counts),
    alternative = "two.sided",
    conf.level = 0.95,
    correct = TRUE
  )
  
  difference <- unname(
    diff(percentages[, 1])
  )
  
  decision <- if (result$p.value < 0.05) {
    "Reject H0"
  } else {
    "Fail to reject H0"
  }
  
  cat("\nHYPOTHESIS TEST\n")
  
  print(result)
  
  cat(
    "Difference (3-6 minus 1-3 years), percentage points:",
    difference,
    "\n"
  )
  
  cat("Decision:", decision, "\n")
  
  writeLines(
    c(
      capture.output(print(result)),
      paste(
        "Difference (3-6 minus 1-3 years), percentage points:",
        difference
      ),
      paste("Decision:", decision)
    ),
    "outputs/Hypothesis_Test.txt"
  )
  
  write.csv(
    data.frame(
      ChiSquare = unname(result$statistic),
      DegreesOfFreedom = unname(result$parameter),
      PValue = result$p.value,
      DifferencePercentagePoints = difference,
      CI_LowerPercentagePoints = -100 * result$conf.int[2],
      CI_UpperPercentagePoints = -100 * result$conf.int[1],
      Decision = decision
    ),
    "outputs/Hypothesis_Test.csv",
    row.names = FALSE
  )
  
  cat("\nSESSION INFORMATION\n")
  
  print(sessionInfo())
}

main()

