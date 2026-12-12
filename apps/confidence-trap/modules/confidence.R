confidence_score <- function(bank, answers) {
  if (!is.data.frame(answers) || !all(c("id", "choice", "percent") %in% names(answers)) ||
      nrow(answers) != nrow(bank) || !setequal(answers$id, bank$id) || anyDuplicated(answers$id) ||
      !all(answers$choice %in% c("a", "b")) || !all(answers$percent %in% confidence_levels)) {
    stop("Every question needs one valid choice and confidence forecast.", call. = FALSE)
  }
  items <- bank[match(answers$id, bank$id), ]
  probability <- as.numeric(answers$percent) / 100
  correct <- answers$choice == items$key
  item <- transform(items, choice = answers$choice, confidence = probability, correct = correct)
  calibration <- do.call(rbind, lapply(sort(unique(probability)), function(p) {
    same <- probability == p
    data.frame(forecast = p, observed = mean(correct[same]), n = sum(same))
  }))
  list(accuracy = mean(correct), confidence = mean(probability), brier = mean((probability - correct)^2),
    gap = mean(probability - correct), item = item, calibration = calibration)
}

confidence_calibration <- function(points) {
  t <- htmltools::tags
  x <- function(p) 68 + 278 * p
  y <- function(p) 287 - 244 * p
  ticks <- c(0, .25, .5, .75, 1)
  t$figure(class = "lab-plot",
    lab_svg("svg", viewBox = "0 0 380 340", role = "img", `aria-label` = "Calibration of correctness forecasts",
      lab_svg("line", x1 = x(0), x2 = x(1), y1 = y(0), y2 = y(1), class = "lab-guide"),
      lab_svg("line", x1 = x(0), x2 = x(1), y1 = y(0), y2 = y(0), class = "lab-axis"),
      lab_svg("line", x1 = x(0), x2 = x(0), y1 = y(0), y2 = y(1), class = "lab-axis"),
      lapply(ticks, function(p) htmltools::tagList(
        lab_svg("text", x = x(p), y = 307, `text-anchor` = "middle", class = "lab-label", 100 * p),
        lab_svg("text", x = 60, y = y(p) + 4, `text-anchor` = "end", class = "lab-label", 100 * p))),
      lab_svg("text", x = 215, y = 326, `text-anchor` = "middle", class = "lab-label", "Reported confidence (%)"),
      lab_svg("text", x = 18, y = 165, transform = "rotate(-90 18 165)", `text-anchor` = "middle",
        class = "lab-label", "Correct answers (%)"),
      lapply(seq_len(nrow(points)), function(i) lab_svg("circle", cx = x(points$forecast[[i]]),
        cy = y(points$observed[[i]]), r = 6, class = "lab-mark",
        t$title(sprintf("%.0f%% confidence, %.0f%% correct, %d responses",
          100 * points$forecast[[i]], 100 * points$observed[[i]], points$n[[i]]))))),
    t$figcaption("The dotted line marks equal forecast and observed rates. Each point groups answers with the same stated confidence."),
    curio_table("Calibration by stated confidence", c("Forecast", "Correct answers", "Responses"),
      lapply(seq_len(nrow(points)), function(i) c(sprintf("%.0f%%", 100 * points$forecast[[i]]),
        sprintf("%.0f%%", 100 * points$observed[[i]]), points$n[[i]]))))
}

confidence_report <- function(score, mode) {
  item <- score$item
  label <- if (mode == "immediate") "Immediate feedback" else "End feedback"
  direction <- if (score$gap > 0) "above" else "below"
  difference <- if (abs(score$gap) < 1e-9) "Average confidence matched observed accuracy in this run." else
    sprintf("Average confidence was %.1f percentage points %s observed accuracy in this run.",
      100 * abs(score$gap), direction)
  lab_result("confidence-trap", "Your confidence and accuracy", label, confidence_version,
    "Brier score", score$brier, c("Correct" = sprintf("%d of %d (%.1f%%)", sum(item$correct), nrow(item), 100 * score$accuracy),
      "Average confidence" = sprintf("%.1f%%", 100 * score$confidence), "Brier score" = sprintf("%.3f", score$brier)),
    c(difference,
      "The Brier score averages (forecast probability minus the outcome) squared. Correctness is 1 for correct and 0 for incorrect. The score ranges from 0 to 1. Lower values indicate smaller probability errors.",
      "Twelve questions yield uncertain estimates, especially at confidence levels used only once or twice. Feedback mode, numeracy, and prior exposure can affect this session."),
    "Answer key and explanations", c("Question", "You chose", "Correct choice", "Confidence", "Outcome", "Why"),
    lapply(seq_len(nrow(item)), function(i) {
      row <- item[i, ]
      c(row$question, row[[row$choice]], row[[row$key]], sprintf("%.0f%%", row$confidence * 100),
        if (row$correct) "Correct" else "Incorrect", row$explanation)
    }), confidence_calibration(score$calibration))
}

confidence_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tags$div(class = "lab-flow", shiny::uiOutput(ns("runner")), lab_report_ui(ns("results")))
}

confidence_server <- function(id, bank = confidence_bank) {
  shiny::moduleServer(id, function(input, output, session) {
    t <- htmltools::tags
    ns <- session$ns
    attempt <- shiny::reactiveVal(NULL)
    report <- shiny::reactiveVal(NULL)
    problem <- shiny::reactiveVal(NULL)
    lab_report_server("results", report)
    shiny::observeEvent(input$start, {
      mode <- input$mode
      shiny::req(is.character(mode), length(mode) == 1L, mode %in% c("delayed", "immediate"))
      attempt(list(order = sample.int(nrow(bank)), mode = mode, i = 1L, feedback = FALSE, answers = NULL))
      report(NULL)
      problem(NULL)
    })
    advance <- function(run) {
      if (run$i == nrow(bank)) {
        report(confidence_report(confidence_score(bank, run$answers), run$mode))
        attempt(NULL)
      } else {
        run$i <- run$i + 1L
        run$feedback <- FALSE
        attempt(run)
      }
    }
    shiny::observeEvent(input$submit, {
      run <- shiny::req(attempt())
      answer <- input$submit
      item <- bank[run$order[[run$i]], ]
      if (run$feedback || !is.list(answer) || !identical(answer$trial, item$id)) return()
      if (length(answer$choice) != 1L || !answer$choice %in% c("a", "b") ||
          length(answer$confidence) != 1L || !answer$confidence %in% as.character(confidence_levels)) {
        problem("Choose an answer and a confidence forecast.")
        return()
      }
      problem(NULL)
      run$answers <- rbind(run$answers, data.frame(id = item$id, choice = answer$choice, percent = as.integer(answer$confidence)))
      if (run$mode == "immediate") {
        run$feedback <- TRUE
        attempt(run)
      } else advance(run)
    })
    shiny::observeEvent(input$next_item, {
      run <- shiny::req(attempt())
      if (run$feedback) advance(run)
    })
    output$problem <- shiny::renderUI(if (!is.null(problem())) curio_error(problem()))
    output$runner <- shiny::renderUI({
      run <- attempt()
      if (is.null(run)) return(lab_panel(
        t$h2(if (is.null(report())) "Make a forecast about your answer" else "Try another run"),
        t$p("Answer 12 short math and probability questions. For each one, estimate the chance that your choice is correct."),
        shiny::selectInput(ns("mode"), "Feedback timing", c("At the end" = "delayed", "After each answer" = "immediate"),
          selectize = FALSE),
        shiny::actionButton(ns("start"), if (is.null(report())) "Start experiment" else "Start another experiment",
          class = "curio-button lab-primary"),
        lab_sources(c("Binary probability scoring" = "https://repository.library.noaa.gov/view/noaa/13628/noaa_13628_DS1.pdf",
          "Proper scoring rules" = "https://doi.org/10.1198/016214506000001437"))))
      item <- bank[run$order[[run$i]], ]
      progress <- sprintf("Question %d of %d", run$i, nrow(bank))
      lab_panel(
        t$p(class = "curio-help", role = "status", progress),
        if (run$feedback) {
          selected <- tail(run$answers$choice, 1)
          htmltools::tagList(t$h2(tabindex = "-1", `data-lab-focus` = "", if (selected == item$key) "Correct" else "Incorrect"),
            t$p(item$question), t$p("Correct answer:", item[[item$key]]), t$p(item$explanation),
            shiny::actionButton(ns("next_item"), if (run$i == nrow(bank)) "See results" else "Next question",
              class = "curio-button lab-primary"))
        } else t$form(`data-lab-submit` = ns("submit"), `data-trial` = item$id,
          t$fieldset(class = "curio-fieldset", t$legend(tabindex = "-1", `data-lab-focus` = "", item$question),
            lapply(c("a", "b"), function(value) {
            option_id <- ns(paste0("choice-", value))
            t$div(class = "lab-radio", t$input(type = "radio", id = option_id, name = "choice", value = value, required = "required"),
              t$label(`for` = option_id, item[[value]]))
          })),
          t$label(`for` = ns("confidence"), "How likely is your chosen answer to be correct?"),
          t$select(id = ns("confidence"), class = "form-select", name = "confidence", required = "required",
            t$option(value = "", "Choose a probability"), lapply(confidence_levels, function(p) t$option(value = p, paste0(p, "%")))),
          shiny::uiOutput(ns("problem")),
          t$div(class = "lab-actions", t$button(type = "submit", class = "curio-button lab-primary", "Submit answer"))))
    })
  })
}
