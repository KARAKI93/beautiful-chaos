stroop_tasks <- list(colors = list(label = "Color-word Stroop", keys = c("Red", "Blue", "Green", "Amber"), limit = 4000L),
  arrows = list(label = "Arrow flanker", keys = c("Left", "Right"), limit = 8000L))
stroop_minimum_rt <- 150L

stroop_plan <- function(mode, shuffle = TRUE) {
  if (length(mode) != 1L || !mode %in% names(stroop_tasks)) stop("Choose a supported task.", call. = FALSE)
  task <- stroop_tasks[[mode]]
  keys <- task$keys
  key_count <- length(keys)
  cycle <- function(target, step) keys[((match(target, keys) - 1L + step) %% key_count) + 1L]
  practice <- data.frame(id = paste0("p", 1:4), target = rep(keys, length.out = 4L), stringsAsFactors = FALSE)
  practice$distractor <- ifelse(c(TRUE, FALSE, FALSE, TRUE), practice$target, cycle(practice$target, 1L))
  trials <- expand.grid(target = keys, congruent = c(TRUE, FALSE), block = seq_len(12L / key_count),
    stringsAsFactors = FALSE)
  trials$distractor <- ifelse(trials$congruent, trials$target,
    cycle(trials$target, (trials$block - 1L) %% (key_count - 1L) + 1L))
  trials <- trials[, c("target", "distractor")]
  if (shuffle) trials <- trials[sample.int(nrow(trials)), ]
  trials$id <- paste0("t", seq_len(nrow(trials)))
  list(mode = mode, task = task, practice = practice, trials = trials)
}

stroop_score <- function(plan, responses) {
  trials <- plan$trials
  if (!is.list(responses) || length(responses) != nrow(trials)) stop("A completed run needs every planned trial.", call. = FALSE)
  scalar <- function(value, allowed) is.character(value) && length(value) == 1L && value %in% allowed
  rows <- lapply(seq_along(responses), function(i) {
    x <- responses[[i]]
    if (!is.list(x) || !identical(x$id, trials$id[[i]]) || !scalar(x$status, c("response", "timeout", "interrupted"))) {
      stop("Trial order or status was invalid.", call. = FALSE)
    }
    if (x$status == "response") {
      if (!scalar(x$choice, plan$task$keys) || !is.numeric(x$rt) || is.complex(x$rt) || length(x$rt) != 1L ||
          !is.finite(x$rt) || x$rt < 0 || x$rt > plan$task$limit) stop("A timed response was invalid.", call. = FALSE)
      return(data.frame(choice = x$choice, rt = x$rt,
        status = if (x$rt < stroop_minimum_rt) "Too early" else "Responded"))
    }
    if (!is.null(x$choice) || !is.null(x$rt)) stop("An unanswered trial contained a response.", call. = FALSE)
    data.frame(choice = NA_character_, rt = NA_real_,
      status = if (x$status == "timeout") "Timed out" else "Interrupted")
  })
  data <- cbind(trials, do.call(rbind, rows))
  data$condition <- ifelse(data$target == data$distractor, "Congruent", "Incongruent")
  data$eligible <- data$status %in% c("Responded", "Timed out")
  data$correct <- data$status == "Responded" & !is.na(data$choice) & data$choice == data$target
  summaries <- do.call(rbind, lapply(c("Congruent", "Incongruent"), function(condition) {
    item <- data[data$condition == condition, ]
    correct_rt <- item$rt[item$correct]
    tally <- sum(item$eligible)
    data.frame(condition = condition, planned = nrow(item), eligible = tally, correct = sum(item$correct),
      accuracy = if (tally) sum(item$correct) / tally else NA_real_, measured = length(correct_rt),
      median = if (length(correct_rt)) stats::median(correct_rt) else NA_real_)
  }))
  list(data = data, summaries = summaries,
    accuracy = if (any(data$eligible)) sum(data$correct) / sum(data$eligible) else NA_real_,
    gap = summaries$median[[2]] - summaries$median[[1]])
}

stroop_distribution <- function(data) {
  t <- htmltools::tags
  observed <- data[data$correct, ]
  if (!nrow(observed)) return(t$p(class = "lab-empty", "A response-time chart needs at least one correct, usable response."))
  maximum <- max(500, ceiling(max(observed$rt) / 500) * 500)
  ticks <- seq(0, maximum, length.out = 5L)
  x <- function(ms) 116 + 287 * ms / maximum
  t$figure(class = "lab-plot",
    lab_svg("svg", viewBox = "0 0 430 208", role = "img",
      `aria-label` = "Correct-response times by condition. Individual values are in the trial table.",
      lapply(c(61, 122), function(y) lab_svg("line", x1 = x(0), x2 = x(maximum), y1 = y, y2 = y, class = "lab-guide")),
      lab_svg("text", x = 8, y = 66, class = "lab-label", "Congruent"),
      lab_svg("text", x = 8, y = 127, class = "lab-label", "Incongruent"),
      lab_svg("line", x1 = x(0), x2 = x(maximum), y1 = 161, y2 = 161, class = "lab-axis"),
      lapply(ticks, function(ms) lab_svg("text", x = x(ms), y = 178, class = "lab-label",
        `text-anchor` = "middle", round(ms))),
      lab_svg("text", x = 260, y = 198, class = "lab-label", `text-anchor` = "middle", "Response time (ms)"),
      lapply(seq_len(nrow(observed)), function(i) lab_svg("circle", cx = x(observed$rt[[i]]),
        cy = (if (observed$condition[[i]] == "Congruent") 61 else 122) + (i %% 5L - 2L) * 6,
        r = 5, class = "lab-mark", t$title(paste(observed$id[[i]], round(observed$rt[[i]]), "ms"))))),
    t$figcaption("Each dot is a correct, usable trial. Vertical spacing separates overlapping dots within a condition."))
}

stroop_report <- function(plan, results) {
  data <- results$data
  summary <- results$summaries
  ms <- function(x) if (is.na(x)) "Unavailable" else sprintf("%.0f ms", x)
  percent <- function(x) if (is.na(x)) "Unavailable" else sprintf("%.1f%%", x * 100)
  chart <- htmltools::tagList(
    curio_table("Congruent and incongruent conditions",
      c("Condition", "Planned", "Accuracy denominator", "Correct", "Accuracy", "Timed correct trials", "Median response time"),
      lapply(seq_len(nrow(summary)), function(i) c(summary$condition[[i]], summary$planned[[i]],
        summary$eligible[[i]], summary$correct[[i]], percent(summary$accuracy[[i]]),
        summary$measured[[i]], ms(summary$median[[i]])))),
    stroop_distribution(data))
  gap <- if (is.finite(results$gap)) sprintf("%+.0f ms", results$gap) else "Unavailable"
  lab_result("stroop-challenge", paste(plan$task$label, "results"), plan$task$label, "Browser task 1.0",
    "Accuracy (%)", 100 * results$accuracy,
    c("Accuracy" = percent(results$accuracy), "Incongruent minus congruent median" = gap,
      "Flagged trials" = sprintf("%d early · %d interrupted · %d timed out",
        sum(data$status == "Too early"), sum(data$status == "Interrupted"), sum(data$status == "Timed out"))),
    c("Timing was measured in the browser. The chart and medians use correct responses of at least 150 ms within the response window.",
      "Accuracy includes timed-out trials as misses. Responses under 150 ms and interruptions are excluded. The scored run starts after practice.",
      "A short run describes this session. Input device, browser, presentation mode, interruptions, and practice can change the results."),
    "Timed trial details", c("Trial", "Condition", "Target", "Distractor", "Response", "Status", "Time"),
    lapply(seq_len(nrow(data)), function(i) {
      row <- data[i, ]
      c(row$id, row$condition, row$target, row$distractor, if (is.na(row$choice)) "—" else row$choice,
        if (row$status != "Responded") row$status else if (row$correct) "Correct" else "Incorrect", ms(row$rt))
    }), chart)
}

stroop_ui <- function(id) {
  ns <- shiny::NS(id)
  t <- htmltools::tags
  t$div(class = "lab-flow", shiny::uiOutput(ns("task")), lab_report_ui(ns("results")))
}

stroop_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    t <- htmltools::tags
    plan <- shiny::reactiveVal(NULL)
    report <- shiny::reactiveVal(NULL)
    error <- shiny::reactiveVal(NULL)
    run_number <- 0L
    lab_report_server("results", report)
    shiny::observeEvent(input$prepare, {
      selected <- shiny::req(input$mode)
      shiny::req(length(selected) == 1L, selected %in% names(stroop_tasks))
      run_number <<- run_number + 1L
      report(NULL)
      error(NULL)
      plan(c(stroop_plan(selected), list(id = as.character(run_number))))
    })
    shiny::observeEvent(input$cancel, {
      plan(NULL)
      error(NULL)
    })
    shiny::observeEvent(input$finish, {
      current <- shiny::req(plan())
      submitted <- input$finish
      if (!is.list(submitted) || !identical(current$id, submitted$run)) return()
      results <- tryCatch(stroop_score(current, submitted$trials), error = function(e) {
        error(conditionMessage(e))
        NULL
      })
      plan(NULL)
      if (!is.null(results)) report(stroop_report(current, results))
    })
    output$task <- shiny::renderUI({
      current <- plan()
      if (is.null(current)) return(lab_panel(
        t$h2("Choose a task"),
        t$p("In the color-word task, respond to the ink color. In the arrow task, respond to the direction of the center arrow."),
        t$p("Each task starts with four practice trials. The next 24 trials measure accuracy and response time. Use the buttons or the number keys shown on them."),
        shiny::selectInput(ns("mode"), "Task",
          c("Color-word Stroop" = "colors", "Arrow flanker · no color discrimination required" = "arrows"), selectize = FALSE),
        shiny::actionButton(ns("prepare"), "Prepare practice", class = "curio-button lab-primary"),
        if (!is.null(error())) curio_error(error()),
        lab_sources(c("Stroop’s interference experiments" = "https://www.yorku.ca/pclassic/Stroop/",
          "Eriksen and Eriksen’s flanker experiment" = "https://doi.org/10.3758/BF03203267",
          "Browser timing study" = "https://peerj.com/articles/9414/"))))
      config <- jsonlite::toJSON(list(run = current$id, mode = current$mode, keys = current$task$keys,
        limit = current$task$limit, practice = current$practice, trials = current$trials), auto_unbox = TRUE)
      lab_panel(t$h2(current$task$label),
        t$div(`data-stroop-task` = ns("finish"), `data-stroop-config` = config,
          t$p(class = "curio-help", role = "status", `data-stroop-status` = "", "Start when you are ready."),
          t$div(class = "stroop-display", `data-stroop-display` = "", `aria-hidden` = "true", "·"),
          t$p(class = "lab-visually-hidden", `aria-live` = "polite", `data-stroop-spoken` = ""),
          t$div(class = "lab-actions", `data-stroop-choices` = "",
            lapply(seq_along(current$task$keys), function(i) t$button(type = "button", class = "curio-button stroop-choice",
              `data-stroop-key` = current$task$keys[[i]], disabled = "disabled",
              sprintf("%d · %s", i, current$task$keys[[i]])))),
          t$div(class = "lab-actions",
            t$button(type = "button", class = "curio-button lab-primary", `data-stroop-next` = "", "Start practice"),
            shiny::actionButton(ns("cancel"), "End this run", class = "curio-button"))))
    })
  })
}
