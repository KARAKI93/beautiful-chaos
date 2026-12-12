root <- Sys.getenv("CURIO_PROJECT_ROOT")
app_dir <- file.path(root, "apps", "mind-atlas")
for (file in c("curioCore/R/export.R", "curioCore/R/device-request.R", "curioUI/R/ui.R")) {
  source(file.path(root, "packages", file), local = TRUE, encoding = "UTF-8")
}
for (module in c("repository", "scoring", "privacy", "reports", "library", "assessment", "results", "constellation")) {
  source(file.path(app_dir, "modules", paste0(module, ".R")), local = TRUE, encoding = "UTF-8")
}
forms <- mind_load_repository(file.path(app_dir, "data"))

testthat::test_that("the constellation grows only from completed instrument profiles", {
  make_profile <- function(form, day, response) {
    scores <- score_assessment(form, replace(mind_blank(form), TRUE, response))
    list(record = mind_new_report(form, scores, as.POSIXct(paste0("2026-12-", day, " 00:00:00"), tz = "UTC")),
      form = form, scales = scores)
  }
  mini <- make_profile(forms[["mini-ipip-20"]], 12, 3)
  long <- make_profile(forms[["ipip-bffm-50"]], 12, 5)
  testthat::expect_null(mind_constellation_rows(list()))
  profiles <- mind_latest_profile(list(), mini)
  testthat::expect_equal(mind_constellation_rows(profiles)$scale_position, rep(50, 5))
  profiles <- mind_latest_profile(profiles, long)
  points <- mind_constellation_rows(profiles)
  testthat::expect_equal(nrow(points), 10)
  testthat::expect_equal(points$raw_sum, c(rep(12, 5), 30, 34, 34, 18, 38))
  testthat::expect_true(all(c("Neuroticism", "Emotional Stability") %in% points$label))
  earlier <- make_profile(forms[["mini-ipip-20"]], 11, 1)
  testthat::expect_identical(mind_latest_profile(profiles, earlier), profiles)
})

testthat::test_that("the runner retains responses and rejects skipped or mismatched items", {
  assessment <- forms[["mini-ipip-20"]]
  completed <- NULL
  shiny::testServer(mind_runner_server, args = list(form = function() assessment,
    locale = function() "en", active = function() TRUE,
    on_finish = function(form, scales) completed <<- scales), {
    session$flushReact()
    send <- function(action, answer = NULL, to = NULL, item = assessment$key$item_id[[position()]]) {
      session$setInputs(event = list(form_id = assessment$id, item_id = item,
        action = action, answer = answer, position = to))
    }
    testthat::expect_match(output$question$html, "Neither Accurate Nor Inaccurate", fixed = TRUE)
    testthat::expect_match(output$question$html, "<legend", fixed = TRUE)
    testthat::expect_false(grepl("checked", output$question$html, fixed = TRUE))
    send("next")
    testthat::expect_identical(position(), 1L)
    testthat::expect_match(output$error$html, "Choose a response before continuing", fixed = TRUE)
    send("next", answer = 9)
    testthat::expect_match(output$error$html, "Choose a response from 1 to 5", fixed = TRUE)
    send("next", answer = 4, item = "forged")
    testthat::expect_equal(answered(), 0)
    send("next", answer = 4)
    testthat::expect_identical(position(), 2L)
    testthat::expect_false(grepl("checked", output$question$html, fixed = TRUE))
    send("previous")
    testthat::expect_identical(responses()[[1L]], 4L)
    testthat::expect_match(output$question$html, 'value="4" checked=', fixed = TRUE)
    send("jump", to = 20L)
    send("finish", answer = 3)
    testthat::expect_null(completed)
    testthat::expect_match(output$error$html, "Unanswered items are 2, 3", fixed = TRUE)
    send("clear")
    testthat::expect_identical(position(), 1L)
    testthat::expect_equal(answered(), 0)
    for (i in seq_len(nrow(assessment$key) - 1L)) send("next", answer = 3)
    send("finish", answer = 3)
    testthat::expect_equal(completed$raw_sum, rep(12, 5))
    testthat::expect_equal(completed$scale_position, rep(50, 5))
  })
})

testthat::test_that("results use the correct scale labels and honor the selected axes", {
  form <- forms[["ipip-bffm-50"]]
  scales <- score_assessment(form, replace(mind_blank(form), TRUE, 5))
  profile_data <- list(record = mind_new_report(form, scales), form = form, scales = scales)
  shiny::testServer(mind_results_server, args = list(profile = function() profile_data, locale = function() "en"), {
    testthat::expect_match(output$body$html, "Emotional Stability", fixed = TRUE)
    testthat::expect_false(grepl("Neuroticism /", output$body$html, fixed = TRUE))
    testthat::expect_match(output$body$html, "A percentile would measure rank", fixed = TRUE)
    testthat::expect_match(output$radar$html, "Emotional Stability 20", fixed = TRUE)
    testthat::expect_match(output$map$html, "Extraversion 50, Emotional Stability 20", fixed = TRUE)
    session$setInputs(x = "agreeableness", y = "agreeableness")
    testthat::expect_match(output$map$html, "Choose two different dimensions", fixed = TRUE)
    session$setInputs(y = "conscientiousness", trait = "intellect_imagination")
    testthat::expect_match(output$map$html, "Agreeableness 60, Conscientiousness 60", fixed = TRUE)
    testthat::expect_match(output$trait_detail$html, "Raw sum 38 of 50", fixed = TRUE)
  })
})

testthat::test_that("only scored summaries round trip and the request guard rejects remote origins", {
  form <- forms[["mini-ipip-20"]]
  scales <- score_assessment(form, replace(mind_blank(form), TRUE, 5))
  record <- mind_new_report(form, scales, as.POSIXct("2026-12-12 12:30:00", tz = "UTC"))
  restored <- mind_read_report(jsonlite::fromJSON(jsonlite::toJSON(record, auto_unbox = TRUE),
    simplifyVector = FALSE), forms)
  testthat::expect_identical(restored$scales, scales)
  testthat::expect_equal(restored$record$completed_at, "2026-12-12T12:30:00Z")
  testthat::expect_false(any(c("answers", "responses", "item_id") %in% names(record)))
  testthat::expect_equal(mind_summary_csv(restored)$scoring_key, rep(form$source_url, 5))
  testthat::expect_error(mind_read_report(utils::modifyList(record, list(instrument_version = "unknown")), forms),
    "different instrument version")
  testthat::expect_error(mind_read_report(utils::modifyList(record, list(completed_at = "not-a-date")), forms),
    "damaged data")
  testthat::expect_error(mind_read_report(utils::modifyList(record, list(totals = list(neuroticism = 21))), forms),
    "invalid totals")
  html <- tempfile(fileext = ".html")
  on.exit(unlink(html), add = TRUE)
  mind_print_report(restored, html)
  printed <- paste(readLines(html, encoding = "UTF-8"), collapse = "\n")
  testthat::expect_match(printed, "Neuroticism", fixed = TRUE)
  testthat::expect_match(printed, form$source_url, fixed = TRUE)
  testthat::expect_false(grepl("IPIP_BFFM_", printed, fixed = TRUE))

  local_request <- list(HTTP_HOST = "127.0.0.1:3871", REMOTE_ADDR = "127.0.0.1",
    HTTP_ORIGIN = "http://127.0.0.1:3871", HTTP_SEC_FETCH_SITE = "same-origin")
  testthat::expect_true(mind_local_request(local_request, web_r = FALSE))
  for (headers in list(list(HTTP_HOST = "example.org"), list(REMOTE_ADDR = "192.0.2.10"),
    list(HTTP_ORIGIN = "https://example.org"), list(HTTP_X_FORWARDED_FOR = "192.0.2.10"),
    list(HTTP_SEC_FETCH_SITE = "cross-site"))) {
    testthat::expect_false(mind_local_request(utils::modifyList(local_request, headers), web_r = FALSE))
  }
  testthat::expect_true(mind_local_request(list(HTTP_HOST = "example.org"), web_r = TRUE))
})
