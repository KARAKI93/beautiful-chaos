app <- file.path(Sys.getenv("CURIO_PROJECT_ROOT"), "apps", "confidence-trap", "modules")
source(file.path(app, "bank.R"), local = TRUE, encoding = "UTF-8")
source(file.path(app, "confidence.R"), local = TRUE, encoding = "UTF-8")

testthat::test_that("each keyed option agrees with an independent calculation", {
  testthat::expect_length(unique(confidence_bank$id), 12L)
  labels <- vapply(seq_len(nrow(confidence_bank)), function(i) confidence_bank[i, confidence_bank$key[[i]]], character(1))
  numeric_label <- function(text) {
    if (grepl(" in ", text, fixed = TRUE)) {
      parts <- as.numeric(strsplit(text, " in ", fixed = TRUE)[[1L]])
      return(parts[[1L]] / parts[[2L]])
    }
    as.numeric(sub("[^0-9.].*$", "", text)) / if (endsWith(text, "%")) 100 else 1
  }
  model <- c(.15 * 80, 1 - dbinom(0, 3, .5), median(c(2, 5, 7, 9, 20)), dbinom(2, 4, .5),
    dhyper(2, 3, 2, 2), 1000 * .01, (10 * 12) / (10 * 10), weighted.mean(c(10, 20), c(3, 7)),
    1 / length(seq(2, 6, 2)), (0.20 - 0.10) * 100, (3 / 4) / 3, 1 - dbinom(0, 2, .5))
  testthat::expect_equal(unname(vapply(labels, numeric_label, numeric(1))), model)
})

testthat::test_that("the Brier score and calibration use the chosen answer's correctness", {
  bank <- confidence_bank
  answer <- data.frame(id = bank$id, choice = rep("a", 12L), percent = rep(70L, 12L))
  summary <- confidence_score(bank, answer)
  testthat::expect_equal(summary$accuracy, .5)
  testthat::expect_equal(summary$confidence, .7)
  testthat::expect_equal(summary$gap, .2)
  testthat::expect_equal(summary$brier, .29)
  testthat::expect_equal(summary$calibration, data.frame(forecast = .7, observed = .5, n = 12L))
  answer$choice <- bank$key
  answer$percent[] <- 100
  testthat::expect_equal(confidence_score(bank, answer)$brier, 0)
  answer$choice <- ifelse(bank$key == "a", "b", "a")
  testthat::expect_equal(confidence_score(bank, answer)$brier, 1)
  testthat::expect_error(confidence_score(bank, answer[-1, ]), "one valid choice")
  testthat::expect_error(confidence_score(bank, transform(answer, id = rep(bank$id[[1]], 12))), "one valid choice")
  testthat::expect_error(confidence_score(bank, transform(answer, percent = 101)), "one valid choice")
})
