root <- Sys.getenv("CURIO_PROJECT_ROOT")
paths <- c("packages/curioUI/R/ui.R", "packages/curioMind/R/lab.R",
  "apps/confidence-trap/modules/bank.R", "apps/confidence-trap/modules/confidence.R",
  "apps/reality-lab/modules/reality.R", "apps/stroop-challenge/modules/stroop.R")
for (path in paths) source(file.path(root, path), local = TRUE, encoding = "UTF-8")

testthat::test_that("the confidence runner validates a response and advances both feedback modes", {
  for (mode in c("delayed", "immediate")) {
    shiny::testServer(confidence_server, {
      session$setInputs(mode = mode, start = 1L)
      first <- confidence_bank$id[[attempt()$order[[1L]]]]
      session$setInputs(submit = list(trial = first, choice = "a", confidence = "25"))
      testthat::expect_match(output$problem$html, "Choose an answer and a confidence forecast", fixed = TRUE)
      for (i in seq_len(nrow(confidence_bank))) {
        item <- confidence_bank[attempt()$order[[i]], ]
        session$setInputs(submit = list(trial = item$id, choice = item$key, confidence = "100"))
        if (mode == "immediate") {
          testthat::expect_match(output$runner$html, "Correct answer", fixed = TRUE)
          session$setInputs(next_item = i)
        }
      }
      testthat::expect_null(attempt())
      testthat::expect_equal(report()$summary$value, 0)
      testthat::expect_equal(length(report()$rows), 12)
    })
  }
})

testthat::test_that("perception reveal is tied to the selected trial and resets on condition changes", {
  shiny::testServer(reality_server, {
    session$setInputs(condition = "circles-small")
    id <- round()$id
    testthat::expect_match(output$scene$html, "Commit and reveal", fixed = TRUE)
    session$setInputs(commit = list(trial = id, adjustment = "54"))
    testthat::expect_equal(report()$summary$value, 0)
    testthat::expect_match(output$scene$html, "Reference 54 units and your match 54 units", fixed = TRUE)
    session$setInputs(condition = "fins-25")
    testthat::expect_null(report())
    session$setInputs(commit = list(trial = id, adjustment = "150"))
    testthat::expect_null(report())
    session$setInputs(commit = list(trial = round()$id, adjustment = "135"))
    testthat::expect_equal(report()$summary$value, -15)
  })
})

testthat::test_that("the timing module issues practice and a report for the current run only", {
  shiny::testServer(stroop_server, {
    session$setInputs(mode = "arrows", prepare = 1L)
    testthat::expect_match(output$task$html, "Start practice", fixed = TRUE)
    trial <- plan()$trials
    submitted <- lapply(seq_len(nrow(trial)), function(i) list(
      id = trial$id[[i]], status = "response", choice = trial$target[[i]], rt = 300))
    session$setInputs(finish = list(run = "stale", trials = submitted))
    testthat::expect_null(report())
    session$setInputs(finish = list(run = plan()$id, trials = submitted))
    testthat::expect_equal(report()$summary$value, 100)
    testthat::expect_equal(length(report()$rows), 24)
  })
})
