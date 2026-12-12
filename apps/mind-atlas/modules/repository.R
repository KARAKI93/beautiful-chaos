mind_labels <- c(extraversion = "Extraversion", agreeableness = "Agreeableness",
  conscientiousness = "Conscientiousness", emotional_stability = "Emotional Stability",
  neuroticism = "Neuroticism", intellect_imagination = "Intellect/Imagination")

mind_anchors <- c("Very Inaccurate", "Moderately Inaccurate", "Neither Accurate Nor Inaccurate",
  "Moderately Accurate", "Very Accurate")

mind_item_source <- "https://www.ipip.ori.org/New_IPIP-50-item-scale.htm"
mind_key_sources <- c("ipip-bffm-50" = "https://www.ipip.ori.org/newBigFive5broadKey.htm",
  "mini-ipip-20" = "https://www.ipip.ori.org/MiniIPIPKey.htm")
mind_item_ids <- sprintf("IPIP_BFFM_%03d", 1:50)

mind_error <- function(message, missing = character()) {
  stop(structure(list(message = message, call = NULL, missing = missing),
    class = c("mind_input_error", "error", "condition")))
}

mind_text <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
}

mind_fields <- function(x, fields) {
  is.list(x) && length(x) == length(fields) && setequal(names(x), fields)
}

validate_assessment <- function(form, bank) {
  form_fields <- c("id", "name_en", "language", "source_url", "version", "response_options",
    "scale_labels", "scale_label_note", "items", "score_rule", "scoring_min_per_dimension",
    "scoring_max_per_dimension")
  if (!mind_fields(form, form_fields) || !mind_text(form$id) || !form$id %in% names(mind_key_sources)) {
    mind_error("Expected a supported IPIP form definition.")
  }
  mini <- form$id == "mini-ipip-20"
  per_scale <- if (mini) 4L else 10L
  dimensions <- c("extraversion", "agreeableness", "conscientiousness",
    if (mini) "neuroticism" else "emotional_stability", "intellect_imagination")
  if (!mind_text(form$name_en) || !mind_text(form$version) || !mind_text(form$scale_label_note) ||
      !mind_text(form$score_rule) || !identical(form$language, "en") ||
      !identical(form$source_url, unname(mind_key_sources[[form$id]])) ||
      !identical(unlist(form$scale_labels, use.names = FALSE), dimensions) ||
      !identical(names(form$response_options), as.character(1:5)) ||
      !identical(unlist(form$response_options, use.names = FALSE), mind_anchors) ||
      !is.numeric(form$scoring_min_per_dimension) || !isTRUE(form$scoring_min_per_dimension == per_scale) ||
      !is.numeric(form$scoring_max_per_dimension) || !isTRUE(form$scoring_max_per_dimension == 5 * per_scale)) {
    mind_error(paste("Unexpected scales, anchors, provenance or attainable limits for", form$id))
  }

  key <- form$items
  valid_item <- function(x) {
    mind_fields(x, c("item_id", "dimension", "reverse_keyed")) &&
      mind_text(x$item_id) && x$item_id %in% bank$item_id &&
      mind_text(x$dimension) && x$dimension %in% dimensions &&
      is.logical(x$reverse_keyed) && length(x$reverse_keyed) == 1L && !is.na(x$reverse_keyed)
  }
  if (!is.list(key) || !is.null(names(key)) || length(key) != 5L * per_scale ||
      !all(vapply(key, valid_item, logical(1)))) {
    mind_error(paste("Invalid item assignment in", form$id))
  }
  rows <- data.frame(item_id = vapply(key, "[[", character(1), "item_id"),
    dimension = vapply(key, "[[", character(1), "dimension"),
    reverse_keyed = vapply(key, "[[", logical(1), "reverse_keyed"))
  rows <- rows[order(rows$item_id), , drop = FALSE]
  rownames(rows) <- NULL
  if (anyDuplicated(rows$item_id) || (!mini && !identical(rows$item_id, mind_item_ids)) ||
      any(tabulate(match(rows$dimension, dimensions), nbins = 5L) != per_scale)) {
    mind_error(paste("Duplicate items or incorrect scale lengths in", form$id))
  }
  rows$item_text <- bank$item_text_en[match(rows$item_id, bank$item_id)]
  list(id = form$id, name = form$name_en, language = form$language, version = form$version,
    source_url = form$source_url, dimensions = dimensions, per_scale = per_scale,
    anchors = unlist(form$response_options, use.names = FALSE), key = rows)
}

mind_load_repository <- function(data_dir = "data") {
  bank <- utils::read.csv(file.path(data_dir, "items_en.csv"), colClasses = "character",
    fileEncoding = "UTF-8", na.strings = NULL, check.names = FALSE)
  if (!identical(names(bank), c("item_id", "item_text_en", "language", "source_url")) ||
      nrow(bank) != 50L || anyNA(bank) || anyDuplicated(bank$item_id) ||
      !setequal(bank$item_id, mind_item_ids) || any(!nzchar(trimws(bank$item_text_en))) ||
      anyDuplicated(bank$item_text_en) || any(bank$language != "en") ||
      any(bank$source_url != mind_item_source)) {
    mind_error("The canonical English item bank is invalid.")
  }
  config <- jsonlite::fromJSON(file.path(data_dir, "forms.json"), simplifyVector = FALSE)
  if (!mind_fields(config, c("schema_version", "notes", "forms")) ||
      !identical(config$schema_version, "1.0") || !is.list(config$forms) ||
      !is.null(names(config$forms)) || length(config$forms) != 2L) {
    mind_error("The form source must contain the two IPIP forms under schema 1.0.")
  }
  forms <- lapply(config$forms, validate_assessment, bank = bank)
  ids <- vapply(forms, "[[", character(1), "id")
  if (!setequal(ids, names(mind_key_sources))) mind_error("Expected one copy of each IPIP form.")
  stats::setNames(forms, ids)
}
