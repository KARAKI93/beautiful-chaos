app <- file.path(Sys.getenv("CURIO_PROJECT_ROOT"), "apps", "stroop-challenge")
source(file.path(app, "modules", "stroop.R"), local = TRUE, encoding = "UTF-8")

testthat::test_that("each task has balanced conditions and target responses", {
  for (mode in names(stroop_tasks)) {
    plan <- stroop_plan(mode)
    trials <- plan$trials
    testthat::expect_equal(nrow(plan$practice), 4)
    testthat::expect_length(unique(trials$id), 24)
    testthat::expect_equal(unname(as.integer(table(trials$target, trials$target == trials$distractor))),
      rep(12 / length(plan$task$keys), 2 * length(plan$task$keys)))
  }
})

testthat::test_that("timing and accuracy have explicit, different denominators", {
  plan <- stroop_plan("colors", shuffle = FALSE)
  trials <- plan$trials
  match <- which(trials$target == trials$distractor)
  clash <- which(trials$target != trials$distractor)
  responses <- lapply(seq_len(nrow(trials)), function(i) {
    list(id = trials$id[[i]], status = "response", choice = trials$target[[i]], rt = if (i %in% match) 450 else 550)
  })
  responses[[match[[1]]]]$rt <- 115
  responses[[match[[2]]]] <- list(id = trials$id[[match[[2]]]], status = "timeout")
  responses[[clash[[1]]]] <- list(id = trials$id[[clash[[1]]]], status = "interrupted")
  responses[[clash[[2]]]]$choice <- trials$distractor[[clash[[2]]]]
  result <- stroop_score(plan, responses)
  testthat::expect_equal(result$summaries$eligible, c(11, 11))
  testthat::expect_equal(result$summaries$correct, c(10, 10))
  testthat::expect_equal(result$summaries$measured, c(10, 10))
  testthat::expect_equal(result$summaries$median, c(450, 550))
  testthat::expect_equal(result$accuracy, 20 / 22)
  testthat::expect_equal(result$gap, 100)
  testthat::expect_error(stroop_score(plan, rev(responses)), "Trial order")
  testthat::expect_error(stroop_score(plan, responses[-1L]), "every planned trial")
  responses[[match[[1]]]]$rt <- 4001
  testthat::expect_error(stroop_score(plan, responses), "timed response was invalid")
  responses <- lapply(trials$id, function(id) list(id = id, status = "timeout"))
  result <- stroop_score(plan, responses)
  testthat::expect_equal(result$accuracy, 0)
  testthat::expect_true(is.na(result$gap))
})
