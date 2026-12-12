mind_report_schema <- "mind-atlas-sum-1.0"
mind_position_note <- paste(
  "Scale position shows where your score falls between the attainable minimum (0) and maximum (100).",
  "A percentile would measure rank in a defined reference sample."
)
mind_interpretation_note <- paste(
  "This profile summarizes how you described yourself at this time.",
  "Context and how you read each statement can affect responses.",
  "Use the profile for personal reflection or education.",
  "Clinical, employment and other consequential decisions require evidence and evaluation matched to that purpose."
)

mind_new_report <- function(form, scales, completed_at = Sys.time()) {
  list(scoring_schema = mind_report_schema, instrument_id = form$id, instrument_name = form$name,
    instrument_version = form$version, language = form$language,
    completed_at = format(completed_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    totals = stats::setNames(as.list(scales$raw_sum), scales$dimension))
}

mind_read_report <- function(record, forms) {
  fields <- c("scoring_schema", "instrument_id", "instrument_name", "instrument_version", "language",
    "completed_at", "totals")
  if (!mind_fields(record, fields) || !identical(record$scoring_schema, mind_report_schema) ||
      !mind_text(record$instrument_id) || !record$instrument_id %in% names(forms)) {
    mind_error("This saved report uses an unsupported format.")
  }
  form <- forms[[record$instrument_id]]
  date <- record$completed_at
  if (!identical(record$instrument_name, form$name) ||
      !identical(record$instrument_version, form$version) || !identical(record$language, form$language)) {
    mind_error("This saved report belongs to a different instrument version or language.")
  }
  if (!mind_text(date) || !grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}Z$", date) ||
      is.na(as.POSIXct(date, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC", tryFormats = NULL)) ||
      !mind_fields(record$totals, form$dimensions)) {
    mind_error("This saved report has incomplete or damaged data.")
  }
  valid_total <- function(x) {
    is.numeric(x) && !is.complex(x) && length(x) == 1L && is.finite(x) && x == trunc(x) &&
      x >= form$per_scale && x <= 5 * form$per_scale
  }
  if (!all(vapply(record$totals, valid_total, logical(1)))) mind_error("This saved report has invalid totals.")
  totals <- vapply(record$totals[form$dimensions], as.numeric, numeric(1))
  list(record = record, form = form, scales = mind_scales(form, totals))
}

mind_summary_csv <- function(profile) {
  summary <- profile$scales
  for (field in setdiff(names(profile$record), "totals")) summary[[field]] <- profile$record[[field]]
  summary$scoring_key <- profile$form$source_url
  summary$scale_position_meaning <- mind_position_note
  summary
}

mind_print_report <- function(profile, path) {
  t <- htmltools::tags
  scales <- profile$scales
  columns <- c("Dimension", "Raw sum", "Attainable range", "Scale position (0–100)")
  rows <- lapply(seq_len(nrow(scales)), function(i) {
    c(scales$label[[i]], scales$raw_sum[[i]], paste(scales$minimum[[i]], "to", scales$maximum[[i]]),
      format(scales$scale_position[[i]], trim = TRUE, digits = 5L))
  })
  report <- t$html(lang = "en",
    t$head(t$meta(charset = "utf-8"), t$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      t$title("The Mind Atlas report"),
      t$style(htmltools::HTML("body{font:1rem/1.6 system-ui,sans-serif;max-width:46rem;margin:2rem auto;padding:0 1rem;color:#151923}table{border-collapse:collapse;width:100%}td,th{border:1px solid #737786;padding:.45rem;text-align:start}caption{text-align:start;font-weight:bold}a{color:#342d76}@media print{body{margin:0;max-width:none}tr{break-inside:avoid}}"))),
    t$body(t$main(t$h1("The Mind Atlas"), t$h2(profile$record$instrument_name),
      t$p("English · ", profile$record$instrument_version, " · ", profile$record$completed_at),
      curio_table("Scored responses", columns, rows), t$p(mind_position_note), t$p(mind_interpretation_note),
      t$p("Raw sums add forward-keyed responses and reversed responses within each dimension. Reversed responses use 6 minus the selected response."),
      t$p("Scoring schema ", profile$record$scoring_schema, " · ",
        t$a(href = profile$form$source_url, "Official IPIP scoring key")))))
  writeLines(c("<!doctype html>", enc2utf8(as.character(report))), path, useBytes = TRUE)
}
