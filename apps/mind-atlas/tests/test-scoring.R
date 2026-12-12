app_dir <- file.path(Sys.getenv("CURIO_PROJECT_ROOT"), "apps", "mind-atlas")
for (file in c("repository.R", "scoring.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}
forms <- mind_load_repository(file.path(app_dir, "data"))
official <- read.csv(file.path(app_dir, "tests", "fixtures", "ipip-official-keys.csv"),
  colClasses = "character")

testthat::test_that("English wording and both complete keys match the audited sources", {
  checksum <- function(name) {
    path <- file.path(app_dir, "data", name)
    digest::digest(readBin(path, "raw", n = file.info(path)$size), algo = "sha256", serialize = FALSE)
  }
  testthat::expect_equal(checksum("items_en.csv"),
    "6918c040f098f8b6f9c5a7a64d036f98c5f0a199990c6e1cc36b48b66b660094")
  testthat::expect_equal(checksum("forms.json"),
    "fdac87648a1d853a7bc5a7c25290806d788801f531e410e4440f4d8ef97dad8b")
  for (form in forms) {
    key <- official[official$form_id == form$id, ]
    testthat::expect_identical(form$key$item_id, key$item_id)
    testthat::expect_identical(form$key$dimension, key$dimension)
    testthat::expect_identical(form$key$reverse_keyed, key$reverse_keyed == "true")
    testthat::expect_length(unique(form$key$item_id), if (form$id == "mini-ipip-20") 20 else 50)
    testthat::expect_equal(unname(as.integer(table(form$key$dimension))), rep(form$per_scale, 5L))
    testthat::expect_identical(form$anchors, mind_anchors)
  }
  testthat::expect_identical(forms[["ipip-bffm-50"]]$key$item_id, mind_item_ids)
  ids <- sprintf("IPIP_BFFM_%03d", c(39, 29, 9, 19))
  long <- forms[["ipip-bffm-50"]]$key
  mini <- forms[["mini-ipip-20"]]$key
  testthat::expect_identical(long$reverse_keyed[match(ids, long$item_id)], c(TRUE, TRUE, FALSE, FALSE))
  testthat::expect_identical(mini$reverse_keyed[match(ids, mini$item_id)], c(FALSE, FALSE, TRUE, TRUE))
})

testthat::test_that("complete answers score with real attainable limits and correct polarity", {
  testthat::expect_equal(score_response(c(5, 5, 1), c(FALSE, TRUE, TRUE)), c(5, 1, 5))
  testthat::expect_equal(score_scale(c(1, 5), c(TRUE, FALSE)), 10)
  for (form in forms) {
    neutral <- score_assessment(form, replace(mind_blank(form), TRUE, 3))
    testthat::expect_equal(neutral$raw_sum, rep(3 * form$per_scale, 5L))
    testthat::expect_equal(neutral$scale_position, rep(50, 5L))
    testthat::expect_equal(neutral$minimum, rep(form$per_scale, 5L))
    testthat::expect_equal(neutral$maximum, rep(5 * form$per_scale, 5L))
    at_top <- stats::setNames(ifelse(form$key$reverse_keyed, 1, 5), form$key$item_id)
    testthat::expect_equal(score_assessment(form, at_top)$scale_position, rep(100, 5L))
    testthat::expect_equal(score_assessment(form, 6 - at_top)$scale_position, rep(0, 5L))
  }
  long <- forms[["ipip-bffm-50"]]
  mini <- forms[["mini-ipip-20"]]
  testthat::expect_equal(score_assessment(long, replace(mind_blank(long), TRUE, 5))$raw_sum,
    c(30, 34, 34, 18, 38))
  testthat::expect_equal(score_assessment(mini, replace(mind_blank(mini), TRUE, 5))$raw_sum,
    c(12, 12, 12, 12, 8))
  testthat::expect_equal(mind_labels[long$dimensions[4]], c(emotional_stability = "Emotional Stability"))
  testthat::expect_equal(mind_labels[mini$dimensions[4]], c(neuroticism = "Neuroticism"))
})

testthat::test_that("invalid item assignments and responses stop scoring", {
  form <- forms[["mini-ipip-20"]]
  answers <- replace(mind_blank(form), TRUE, 3)
  testthat::expect_error(score_assessment(form, answers[-1L]), "Unanswered items are 1")
  testthat::expect_error(score_assessment(form, c(answers, answers[1L])), "more than once")
  testthat::expect_error(score_assessment(form, c(answers, made_up = 3)), "outside this assessment")
  testthat::expect_error(score_assessment(form, replace(answers, 1L, 6)), "whole number")
  testthat::expect_error(score_assessment(form, replace(answers, 1L, 3.5)), "whole number")
  testthat::expect_error(score_assessment(form, replace(answers, 1L, NaN)), "whole number")
  testthat::expect_error(score_assessment(form, unname(answers)), "item ID")
  raw <- jsonlite::fromJSON(file.path(app_dir, "data", "forms.json"), simplifyVector = FALSE)$forms[[2L]]
  bank <- read.csv(file.path(app_dir, "data", "items_en.csv"))
  tampered <- raw
  tampered$items[[1L]]$reverse_keyed <- "false"
  testthat::expect_error(validate_assessment(tampered, bank), "Invalid item assignment")
  tampered <- raw
  tampered$items[[1L]]$item_id <- tampered$items[[2L]]$item_id
  testthat::expect_error(validate_assessment(tampered, bank), "Duplicate items")
  tampered <- raw
  tampered$items[[1L]]$item_id <- "NOT_IN_BANK"
  testthat::expect_error(validate_assessment(tampered, bank), "Invalid item assignment")
  tampered <- raw
  tampered$scale_labels[[4L]] <- "emotional_stability"
  testthat::expect_error(validate_assessment(tampered, bank), "Unexpected scales")
})
