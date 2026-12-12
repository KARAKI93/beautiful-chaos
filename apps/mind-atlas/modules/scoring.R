mind_answer <- function(x) {
  is.numeric(x) && !is.complex(x) && length(x) == 1L && is.finite(x) && x %in% 1:5
}

mind_blank <- function(form) {
  stats::setNames(rep(NA_integer_, nrow(form$key)), form$key$item_id)
}

validate_response_set <- function(responses, form) {
  if (is.null(responses)) responses <- list()
  if ((!is.numeric(responses) && !is.list(responses)) || is.object(responses) ||
      (length(responses) > 0L && (is.null(names(responses)) || anyNA(names(responses))))) {
    mind_error("Responses need an item ID and a value from 1 to 5.")
  }
  if (anyDuplicated(names(responses))) mind_error("The same item was answered more than once.")
  ids <- form$key$item_id
  if (!all(names(responses) %in% ids)) mind_error("A response has an item ID outside this assessment.")
  aligned <- mind_blank(form)
  for (item in names(responses)) {
    value <- responses[[item]]
    missing <- is.null(value) || (is.numeric(value) && length(value) == 1L && is.na(value) && !is.nan(value))
    if (missing) next
    if (!mind_answer(value)) {
      mind_error(sprintf("The response for item %d must be a whole number from 1 to 5.", match(item, ids)))
    }
    aligned[[item]] <- as.integer(value)
  }
  missing <- which(is.na(aligned))
  if (length(missing)) {
    mind_error(paste0("Answer the remaining items before scoring. Unanswered items are ",
      paste(missing, collapse = ", "), "."), ids[missing])
  }
  aligned
}

score_response <- function(response, reverse_keyed) {
  if (!length(response) || !is.numeric(response) || is.complex(response) || anyNA(response) ||
      !all(response %in% 1:5) || !is.logical(reverse_keyed) || anyNA(reverse_keyed) ||
      length(reverse_keyed) != length(response)) {
    mind_error("Scoring requires a 1–5 response and a scoring direction for every item.")
  }
  ifelse(reverse_keyed, 6 - response, response)
}

score_scale <- function(response, reverse_keyed) sum(score_response(response, reverse_keyed))

normalized_score <- function(raw_sum, minimum, maximum) {
  100 * (raw_sum - minimum) / (maximum - minimum)
}

mind_scales <- function(form, totals) {
  n <- form$per_scale
  data.frame(dimension = form$dimensions, label = unname(mind_labels[form$dimensions]),
    item_count = n, raw_sum = unname(totals), minimum = n, maximum = 5L * n,
    keyed_mean = unname(totals) / n, scale_position = normalized_score(unname(totals), n, 5L * n))
}

score_assessment <- function(form, responses) {
  response <- validate_response_set(responses, form)
  key <- form$key
  totals <- vapply(form$dimensions, function(dimension) {
    rows <- key$dimension == dimension
    score_scale(response[rows], key$reverse_keyed[rows])
  }, numeric(1))
  mind_scales(form, totals)
}
