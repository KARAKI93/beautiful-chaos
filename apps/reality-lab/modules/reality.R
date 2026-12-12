reality_conditions <- c(
  "Ebbinghaus · smaller circles around the reference" = "circles-small",
  "Ebbinghaus · larger circles around the reference" = "circles-large",
  "Müller–Lyer · 25° fins" = "fins-25",
  "Müller–Lyer · 55° fins" = "fins-55"
)

reality_design <- function(condition) {
  if (length(condition) != 1L || !condition %in% reality_conditions) stop("Unknown perception condition.", call. = FALSE)
  label <- names(reality_conditions)[match(condition, reality_conditions)]
  if (startsWith(condition, "circles")) {
    return(list(condition = condition, label = label, type = "circles", measure = "Diameter", actual = 54L,
      min = 24L, max = 86L, surrounds = if (condition == "circles-small") c(8, 17) else c(17, 8),
      source = "https://pmc.ncbi.nlm.nih.gov/articles/PMC9519898/",
      explanation = "The surrounding circles can change how large a center circle looks. The displayed measurements use the center circles’ diameters."))
  }
  list(condition = condition, label = label, type = "fins", measure = "Shaft length", actual = 150L,
    min = 75L, max = 225L, angle = if (condition == "fins-25") 25 else 55,
    source = "https://pubmed.ncbi.nlm.nih.gov/917731/",
    explanation = "The fins can shift how long the shaft appears. The measured shaft runs from one fin junction to the other.")
}

reality_measure <- function(design, choice) {
  if (!is.numeric(choice) || is.complex(choice) || length(choice) != 1L || !is.finite(choice) ||
      choice != trunc(choice) || choice < design$min || choice > design$max) {
    stop("Choose a whole adjustment within the slider range.", call. = FALSE)
  }
  error <- choice - design$actual
  list(actual = design$actual, chosen = choice, error = error, percent_error = 100 * error / design$actual)
}

reality_scene <- function(design, size, reveal) {
  t <- htmltools::tags
  line <- function(x1, y1, x2, y2, class) lab_svg("line", x1 = x1, y1 = y1, x2 = x2, y2 = y2, class = class)
  label <- function(x, y, text) lab_svg("text", x = x, y = y, class = "lab-label", `text-anchor` = "middle", text)
  if (design$type == "circles") {
    center <- c(115, 345)
    radii <- c(design$actual / 2, size / 2)
    angles <- seq(0, 5) * 2 * pi / 6
    layers <- htmltools::tagList(
      label(center[[1]], 29, "Reference"), label(center[[2]], 29, "Your circle"),
      lapply(seq_along(center), function(i) htmltools::tagList(
        lapply(angles, function(angle) lab_svg("circle", cx = center[[i]] + 64 * cos(angle),
          cy = 128 + 64 * sin(angle), r = design$surrounds[[i]], class = "reality-surround")),
        lab_svg("circle", cx = center[[i]], cy = 128, r = radii[[i]], class = "reality-target",
          `data-reality-variable` = if (i == 2L && !reveal) ""),
        if (reveal) htmltools::tagList(
          line(center[[i]] - radii[[i]], 128, center[[i]] + radii[[i]], 128, "reality-measure"),
          label(center[[i]], 235, paste(2 * radii[[i]], "units"))))))
  } else {
    cosine <- cos(design$angle * pi / 180) * 34
    sine <- sin(design$angle * pi / 180) * 34
    layers <- htmltools::tagList(
      label(68, 76, "Reference"), label(68, 171, "Your line"),
      lapply(seq_len(2L), function(i) {
        x <- 130
        y <- c(72, 167)[[i]]
        end <- x + c(design$actual, size)[[i]]
        dx <- if (i == 1L) cosine else -cosine
        points <- function(tip, slope) paste(paste(tip + slope, y - sine, sep = ","),
          paste(tip, y, sep = ","), paste(tip + slope, y + sine, sep = ","))
        htmltools::tagList(
          lab_svg("line", x1 = x, y1 = y, x2 = end, y2 = y, class = "reality-shaft",
            `data-reality-shaft` = if (i == 2L && !reveal) ""),
          lab_svg("polyline", points = points(x, dx), class = "reality-fin"),
          lab_svg("polyline", points = points(end, -dx), class = "reality-fin",
            `data-reality-fin` = if (i == 2L && !reveal) ""),
          if (reveal) htmltools::tagList(line(x, y + 17, end, y + 17, "reality-measure"),
            label((x + end) / 2, y + 36, paste(end - x, "units"))))
      }))
  }
  t$figure(class = "lab-plot reality-figure",
    lab_svg("svg", viewBox = "0 0 460 254", role = "img",
      `aria-label` = if (reveal) sprintf("Geometry revealed. Reference %d units and your match %d units.", design$actual, size)
        else if (design$type == "circles") "A reference circle and an adjustable circle with different surrounds."
        else "A reference shaft and an adjustable shaft with contrasting fins.",
      `data-reality-scene` = design$type, `data-ray-x` = if (design$type == "fins") cosine,
      `data-ray-y` = if (design$type == "fins") sine, layers),
    if (reveal) t$figcaption("Dashed marks show the geometric measurements in drawing units."))
}

reality_report <- function(design, result) {
  lab_result("reality-lab", "Your match compared with the geometry", design$label, "Geometry demonstration 1.0",
    "Adjustment error (units)", result$error,
    c("Reference" = paste(result$actual, "units"), "Your match" = paste(result$chosen, "units"),
      "Signed error" = sprintf("%+d units (%+.1f%%)", result$error, result$percent_error)),
    c(design$explanation, "Signed error is your match minus the measured reference. Repeated attempts, screen size, and stimulus geometry can change the result."),
    "One committed adjustment", c("Measure", "Reference", "Your match", "Signed error", "Percent of reference"),
    list(c(design$measure, result$actual, result$chosen, result$error, sprintf("%+.1f%%", result$percent_error))))
}

reality_ui <- function(id) {
  ns <- shiny::NS(id)
  t <- htmltools::tags
  t$div(class = "lab-flow",
    lab_panel(shiny::selectInput(ns("condition"), "Choose a demonstration and condition", reality_conditions,
      selectize = FALSE),
      shiny::actionButton(ns("again"), "Repeat this condition", class = "curio-button"),
      t$p(class = "curio-help", "Adjust the second shape until it looks like a match. Commit your estimate to reveal the measurements.")),
    shiny::uiOutput(ns("scene")), lab_report_ui(ns("results")))
}

reality_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    t <- htmltools::tags
    ns <- session$ns
    design <- shiny::reactive(reality_design(shiny::req(input$condition)))
    round <- shiny::reactiveVal(NULL)
    result <- shiny::reactiveVal(NULL)
    report <- shiny::reactiveVal(NULL)
    problem <- shiny::reactiveVal(NULL)
    lab_report_server("results", report)
    shiny::observeEvent(list(input$condition, input$again), {
      d <- design()
      offset <- sample(c(-16L, -11L, 12L, 18L), 1L)
      previous <- round()
      round(list(condition = d$condition, start = d$actual + offset,
        id = as.character(if (is.null(previous)) 1L else as.integer(previous$id) + 1L)))
      result(NULL)
      report(NULL)
      problem(NULL)
    })
    shiny::observeEvent(input$commit, {
      d <- design()
      r <- shiny::req(round())
      answer <- input$commit
      if (!is.null(result()) || !is.list(answer) || !identical(answer$trial, r$id) ||
          !identical(r$condition, d$condition)) return()
      value <- tryCatch(reality_measure(d, suppressWarnings(as.numeric(answer$adjustment))),
        error = function(error) { problem(conditionMessage(error)); NULL })
      if (is.null(value)) return()
      result(value)
      report(reality_report(d, value))
    })
    output$problem <- shiny::renderUI(if (!is.null(problem())) curio_error(problem()))
    output$scene <- shiny::renderUI({
      d <- design()
      r <- shiny::req(round())
      profile <- result()
      lab_panel(
        t$h2(d$label),
        if (is.null(profile)) t$form(`data-lab-submit` = ns("commit"), `data-trial` = r$id,
          reality_scene(d, r$start, FALSE),
          t$label(`for` = ns("adjustment"), paste("Adjust the", tolower(d$measure), "of your shape")),
          t$input(type = "range", id = ns("adjustment"), class = "curio-range", name = "adjustment",
            `data-reality-adjust` = "", min = d$min, max = d$max, value = r$start, step = 1),
          shiny::uiOutput(ns("problem")),
          t$div(class = "lab-actions", t$button(type = "submit", class = "curio-button lab-primary", "Commit and reveal")))
        else htmltools::tagList(reality_scene(d, profile$chosen, TRUE), t$p(d$explanation)),
        lab_sources(c("Research on this illusion" = d$source)))
    })
  })
}
