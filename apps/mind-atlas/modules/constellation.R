mind_latest_profile <- function(profiles, profile) {
  id <- profile$form$id
  previous <- profiles[[id]]
  if (is.null(previous) || profile$record$completed_at >= previous$record$completed_at) profiles[[id]] <- profile
  profiles
}

mind_constellation_rows <- function(profiles) {
  do.call(rbind, lapply(profiles, function(profile) {
    form <- profile$form
    transform(profile$scales, instrument = form$name, form_id = form$id,
      key = paste(form$id, dimension, sep = "/"))
  }))
}

mind_constellation_plot <- function(profiles, ns) {
  t <- htmltools::tags
  centers <- if (length(profiles) == 1L) 430 else c(220, 640)
  angle <- seq(0, 4) * 2 * pi / 5 - pi / 2
  tools <- c("zoom-in" = "Zoom in", "zoom-out" = "Zoom out", "left" = "Pan left", "right" = "Pan right",
    "up" = "Pan up", "down" = "Pan down", "reset" = "Reset view")
  edges <- function(x, y, to_x, to_y) mind_svg("line", x1 = x, y1 = y, x2 = to_x, y2 = to_y,
    class = "mind-network-edge")
  t$figure(class = "mind-figure mind-network", `data-mind-network` = ns("node"), lang = "en", dir = "ltr",
    t$div(class = "mind-network-tools", role = "group", `aria-label` = "Constellation view",
      lapply(names(tools), function(command) t$button(type = "button", class = "curio-button",
        `data-mind-view` = command, tools[[command]]))),
    mind_svg("svg", class = "mind-network-svg", viewBox = "0 0 860 510", role = "img",
      `aria-labelledby` = ns("network-title"),
      t$title(id = ns("network-title"), "Personality category linked to completed instruments and their measured dimensions."),
      lapply(centers, function(x) edges(430, 45, x, 290)),
      lapply(seq_along(profiles), function(i) {
        profile <- profiles[[i]]
        x <- centers[[i]]
        xs <- x + 142 * cos(angle)
        ys <- 294 + 142 * sin(angle)
        instrument <- if (profile$form$id == "mini-ipip-20") "Mini-IPIP" else "IPIP Factor Markers"
        htmltools::tagList(
          lapply(seq_along(xs), function(k) edges(x, 294, xs[[k]], ys[[k]])),
          mind_svg("rect", x = x - 71, y = 274, width = 142, height = 40, rx = 10, class = "mind-network-form"),
          mind_svg("text", x = x, y = 294, class = "mind-network-label", instrument),
          lapply(seq_along(xs), function(k) {
            dimension <- profile$scales[k, ]
            mind_svg("g", class = "mind-network-trait", `data-mind-node` = paste(profile$form$id, dimension$dimension, sep = "/"),
              t$title(paste(dimension$label, mind_format_position(dimension$scale_position), "of 100")),
              mind_svg("circle", cx = xs[[k]], cy = ys[[k]], r = 25),
              mind_svg("text", x = xs[[k]], y = ys[[k]], class = "mind-network-value", mind_format_position(dimension$scale_position)),
              mind_svg("text", x = xs[[k]], y = ys[[k]] + 45, class = "mind-network-label", dimension$label))
          }))
      }),
      mind_svg("rect", x = 378, y = 25, width = 104, height = 40, rx = 20, class = "mind-network-category"),
      mind_svg("text", x = 430, y = 45, class = "mind-network-label", "Personality")),
    t$figcaption("Lines group dimensions with their assessment and category. Estimating relationships among traits would require suitable sample data."))
}

mind_constellation_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

mind_constellation_server <- function(id, profiles, locale) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    t <- htmltools::tags
    rows <- shiny::reactive(mind_constellation_rows(profiles()))
    shiny::observeEvent(input$node, {
      if (mind_text(input$node) && input$node %in% rows()$key) shiny::updateSelectInput(session, "dimension", selected = input$node)
    })
    output$body <- shiny::renderUI({
      p <- profiles()
      language <- locale()
      t$section(class = "mind-screen",
        t$h2(tabindex = "-1", `data-mind-focus` = "", "The Chaos Constellation"),
        if (!length(p)) t$p(class = "mind-empty", role = "status",
          mind_tr(language, "Complete an assessment or open a saved report to start your constellation.",
            "أكمل مقياسًا أو افتح تقريرًا محفوظًا لبدء عرض الأبعاد.")) else {
          scores <- rows()
          labels <- stats::setNames(scores$key, paste(scores$label, scores$instrument, sep = " · "))
          htmltools::tagList(
            t$p(lang = "en", "The most recent completed or opened report from each English instrument appears here for this session."),
            mind_constellation_plot(p, ns),
            shiny::selectInput(ns("dimension"), mind_tr(language, "Explore a dimension", "استكشف بُعدًا"),
              choices = labels, selectize = FALSE),
            shiny::uiOutput(ns("detail")),
            t$details(class = "curio-details", t$summary("Read all scores"),
              curio_table("Scores by instrument", c("Dimension", "Assessment", "Raw sum", "Scale position (0–100)"),
                lapply(seq_len(nrow(scores)), function(i) c(scores$label[[i]], scores$instrument[[i]],
                  scores$raw_sum[[i]], mind_format_position(scores$scale_position[[i]]))))))
        })
    })
    output$detail <- shiny::renderUI({
      scores <- shiny::req(rows())
      candidate <- input$dimension
      selected <- if (mind_text(candidate) && candidate %in% scores$key) match(candidate, scores$key) else 1L
      row <- scores[selected, ]
      t$div(class = "mind-trait-detail", lang = "en", dir = "ltr",
        t$h3(row$label), t$p(paste(row$instrument, "·", row$raw_sum, "raw sum ·",
          mind_format_position(row$scale_position), "of 100 scale position")), t$p(mind_trait_notes[[row$dimension]]))
    })
  })
}
