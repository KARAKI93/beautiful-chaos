mind_trait_notes <- c(
  extraversion = "These items ask about starting conversations, joining in, and comfort around other people. Higher keyed scores indicate more self-reported social engagement.",
  agreeableness = "These items ask about attention to other people, sympathy, and consideration. Higher keyed scores indicate more of those tendencies in your answers.",
  conscientiousness = "These items ask about preparation, organization, and follow-through. Higher keyed scores indicate more self-reported order and dependability.",
  emotional_stability = "These items ask about feeling relaxed and experiencing changes in mood. Higher keyed scores indicate more self-reported emotional steadiness on the 50-item form.",
  neuroticism = "These four Mini-IPIP items are keyed toward mood changes and being readily upset. Higher keyed scores indicate more self-reported emotional reactivity on this form.",
  intellect_imagination = "These items ask about interests and habits around ideas and imagination. The 50-item form also includes vocabulary and reflection. Separate tasks are needed to assess ability."
)

mind_format_position <- function(x) format(round(x, 2), trim = TRUE, scientific = FALSE)

mind_svg <- function(name, ...) htmltools::tag(name, list(...))

mind_radar <- function(scales, active, ns) {
  t <- htmltools::tags
  theta <- -pi / 2 + seq(0, 4) * 2 * pi / 5
  at <- function(radius) cbind(180 + radius * cos(theta), 157 + radius * sin(theta))
  polygon <- function(x) paste(sprintf("%.2f,%.2f", x[, 1], x[, 2]), collapse = " ")
  outer <- at(111)
  labels <- at(134)
  points <- at(111 * scales$scale_position / 100)
  t$figure(class = "mind-figure", lang = "en", dir = "ltr",
    mind_svg("svg", viewBox = "0 0 360 310", class = "mind-svg mind-radar", role = "img",
      `aria-labelledby` = ns("radar-title"),
      t$title(id = ns("radar-title"), paste("Radar of five attainable scale positions.",
        paste(scales$label, mind_format_position(scales$scale_position), collapse = ". "))),
      lapply(c(.25, .50, .75, 1), function(tick) mind_svg("polygon", points = polygon(at(111 * tick)),
        class = if (tick == .50) "mind-svg-guide mind-svg-midpoint" else "mind-svg-guide")),
      lapply(seq_len(nrow(scales)), function(i) mind_svg("line", x1 = 180, y1 = 157,
        x2 = outer[i, 1], y2 = outer[i, 2], class = "mind-svg-guide")),
      mind_svg("polygon", points = polygon(points), class = "mind-svg-profile"),
      lapply(seq_len(nrow(scales)), function(i) {
        htmltools::tagList(
          mind_svg("text", x = labels[i, 1], y = labels[i, 2], class = "mind-svg-label", i),
          mind_svg("circle", cx = points[i, 1], cy = points[i, 2], r = 8,
            class = paste("mind-svg-dot", if (identical(scales$dimension[[i]], active)) "mind-svg-selected" else ""),
            `data-mind-radar` = ns("pick_trait"), `data-dimension` = scales$dimension[[i]],
            t$title(paste(scales$label[[i]], mind_format_position(scales$scale_position[[i]])))))
      })),
    t$figcaption("Rings mark scale positions 25, 50, 75, and 100. Choose a point or use the dimension menu."))
}

mind_map <- function(x, y, ns) {
  t <- htmltools::tags
  coords <- function(value) 52 + 2.60 * value
  ticks <- c(0, 25, 50, 75, 100)
  location <- sprintf("%s %s, %s %s", x$label, mind_format_position(x$scale_position),
    y$label, mind_format_position(y$scale_position))
  t$figure(class = "mind-figure", lang = "en", dir = "ltr",
    mind_svg("svg", viewBox = "0 0 360 348", class = "mind-svg mind-map", role = "img",
      `aria-labelledby` = ns("map-title"), t$title(id = ns("map-title"), paste("Two-trait position.", location)),
      mind_svg("rect", x = 52, y = 24, width = 260, height = 260, class = "mind-svg-map-base"),
      lapply(ticks, function(tick) {
        style <- if (tick == 50) "mind-svg-guide mind-svg-midpoint" else "mind-svg-guide"
        htmltools::tagList(
          mind_svg("line", x1 = coords(tick), x2 = coords(tick), y1 = 24, y2 = 284, class = style),
          mind_svg("line", x1 = 52, x2 = 312, y1 = 284 - 2.60 * tick, y2 = 284 - 2.60 * tick, class = style),
          mind_svg("text", x = coords(tick), y = 305, class = "mind-svg-label", tick),
          mind_svg("text", x = 32, y = 284 - 2.60 * tick, class = "mind-svg-label", tick))
      }),
      mind_svg("text", x = 182, y = 334, class = "mind-svg-label mind-svg-axis", x$label),
      mind_svg("text", x = 13, y = 154, transform = "rotate(-90 13 154)",
        class = "mind-svg-label mind-svg-axis", y$label),
      mind_svg("circle", cx = coords(x$scale_position), cy = 284 - 2.60 * y$scale_position, r = 8,
        class = "mind-svg-map-dot", t$title(location))),
    t$figcaption(paste0(location, ". Coordinates come from your responses. Dashed lines mark the attainable scale midpoints.")))
}

mind_continuums <- function(scales) {
  t <- htmltools::tags
  t$ol(class = "mind-continuums", lang = "en", dir = "ltr", role = "list", lapply(seq_len(nrow(scales)), function(i) {
    row <- scales[i, ]
    t$li(
      t$div(class = "mind-scale-name", t$span(paste0(i, ". ", row$label)),
        t$strong(paste(mind_format_position(row$scale_position), "/ 100"))),
      t$div(class = "mind-scale-track", `aria-hidden` = "true",
        t$span(style = sprintf("width:%.3f%%", row$scale_position))),
      t$p(class = "curio-help", sprintf("Raw sum %d · Attainable %d to %d · Keyed item mean %.2f",
        row$raw_sum, row$minimum, row$maximum, row$keyed_mean)))
  }))
}

mind_science <- function(form) {
  t <- htmltools::tags
  key_counts <- lapply(form$dimensions, function(id) {
    key <- form$key$reverse_keyed[form$key$dimension == id]
    c(mind_labels[[id]], sum(!key), sum(key))
  })
  t$details(class = "curio-details mind-science", lang = "en", dir = "ltr", t$summary("How was this calculated?"),
    t$p(paste(mind_citation(form), "Source version", form$version, ".")),
    t$p(paste(nrow(form$key), "items contribute to five scales.", form$per_scale, "items contribute to each scale.")),
    t$p("A forward-keyed answer contributes its selected value. A reverse-keyed answer contributes 6 minus that value. A response of 5 therefore contributes 1 on a reverse-keyed item."),
    t$p(if (form$per_scale == 4L) "A worked example with four keyed responses adds 4 + 3 + 2 + 5 to give 14. Rescaling 14 on the 4 to 20 range gives 62.5."
      else "A worked example with ten keyed responses of 3 gives a sum of 30. Rescaling 30 on the 10 to 50 range gives 50."),
    t$p(mind_position_note),
    t$p("The 50-item form scores Emotional Stability. The Mini-IPIP scores Neuroticism, with reversed direction on its four shared items. The two forms use different item sets. Interpret each with its own key and scale limits."),
    curio_table("Keyed item counts by scale", c("Dimension", "Forward keyed", "Reverse keyed"), key_counts),
    t$ul(t$li(t$a(href = form$source_url, "Official scoring key")),
      t$li(t$a(href = "https://www.ipip.ori.org/newScoringInstructions.htm", "IPIP scoring procedure")),
      t$li(t$a(href = "https://www.ipip.ori.org/InterpretingIndividualIPIPScaleScores.htm", "IPIP interpretation guidance")),
      t$li(t$a(href = "https://www.ipip.ori.org/newNorms.htm", "IPIP guidance on reference samples"))))
}

mind_results_ui <- function(id) shiny::uiOutput(shiny::NS(id, "body"))

mind_results_server <- function(id, profile, locale) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    t <- htmltools::tags
    pick <- function(candidate, allowed, default) {
      if (mind_text(candidate) && candidate %in% allowed) candidate else default
    }
    current_trait <- shiny::reactive({
      allowed <- shiny::req(profile())$form$dimensions
      pick(input$trait, allowed, allowed[[1]])
    })
    axes <- shiny::reactive({
      allowed <- shiny::req(profile())$form$dimensions
      c(x = pick(input$x, allowed, allowed[[1]]), y = pick(input$y, allowed, allowed[[4]]))
    })
    shiny::observeEvent(input$pick_trait, {
      allowed <- shiny::req(profile())$form$dimensions
      if (mind_text(input$pick_trait) && input$pick_trait %in% allowed) {
        shiny::updateSelectInput(session, "trait", selected = input$pick_trait)
      }
    })
    shiny::observeEvent(input$swap, {
      previous <- axes()
      shiny::updateSelectInput(session, "x", selected = previous[["y"]])
      shiny::updateSelectInput(session, "y", selected = previous[["x"]])
    })
    shiny::observeEvent(input$save, {
      p <- shiny::req(profile())
      session$sendCustomMessage("mind-atlas-save", list(report = p$record, feedback = ns("save-feedback")))
    })

    output$body <- shiny::renderUI({
      p <- shiny::req(profile())
      language <- locale()
      choice <- stats::setNames(p$form$dimensions, unname(mind_labels[p$form$dimensions]))
      t$section(class = "mind-screen mind-results", `aria-labelledby` = ns("title"),
        t$h2(id = ns("title"), tabindex = "-1", `data-mind-focus` = "",
          mind_tr(language, "Your profile", "ملفك الشخصي")),
        t$p(lang = "en", dir = "ltr", p$record$instrument_name, " · English · ", p$record$completed_at),
        t$p(class = "curio-help", lang = "en", mind_interpretation_note),
        t$div(class = "mind-results-grid",
          bslib::card(class = "mind-card", fill = FALSE, bslib::card_body(
            t$h3(mind_tr(language, "Profile radar", "مخطط الملف الشخصي")),
            shiny::uiOutput(ns("radar")),
            shiny::selectInput(ns("trait"), mind_tr(language, "Explore a dimension", "استكشف بُعدًا"),
              choices = choice, selectize = FALSE),
            shiny::uiOutput(ns("trait_detail")))),
          bslib::card(class = "mind-card", fill = FALSE, bslib::card_body(
            t$h3(title = mind_position_note, mind_tr(language, "Scale position (0–100)", "الموقع على المقياس (٠–١٠٠)")),
            t$p(class = "curio-help", lang = "en", mind_position_note),
            mind_continuums(p$scales)))),
        bslib::card(class = "mind-card mind-map-card", fill = FALSE, bslib::card_body(
          t$h3(mind_tr(language, "Two-trait map", "خريطة بُعدين")),
          t$div(class = "mind-map-controls",
            shiny::selectInput(ns("x"), mind_tr(language, "Horizontal axis", "المحور الأفقي"),
              choices = choice, selected = p$form$dimensions[[1]], selectize = FALSE),
            shiny::selectInput(ns("y"), mind_tr(language, "Vertical axis", "المحور الرأسي"),
              choices = choice, selected = p$form$dimensions[[4]], selectize = FALSE),
            shiny::actionButton(ns("swap"), mind_tr(language, "Swap axes", "بدّل المحورين"), class = "curio-button")),
          shiny::uiOutput(ns("map")))),
        mind_science(p$form),
        t$div(class = "mind-export-actions",
          shiny::downloadLink(ns("csv"), "Download CSV", class = "curio-button"),
          shiny::downloadLink(ns("json"), "Download JSON", class = "curio-button"),
          shiny::downloadLink(ns("html"), "Printable HTML report", class = "curio-button")),
        t$details(class = "curio-details",
          t$summary(mind_tr(language, "Save on this browser", "احفظ في هذا المتصفح")),
          t$p(lang = "en", "Choose Save this report to keep the five scores and form information on this browser. Browser storage is unencrypted. Anyone with access to this profile can view saved reports."),
          shiny::actionButton(ns("save"), mind_tr(language, "Save this report", "احفظ هذا التقرير"), class = "curio-button"),
          t$p(id = ns("save-feedback"), role = "status", class = "curio-help")))
    })
    output$radar <- shiny::renderUI(mind_radar(shiny::req(profile())$scales, current_trait(), ns))
    output$trait_detail <- shiny::renderUI({
      p <- shiny::req(profile())
      trait <- current_trait()
      row <- p$scales[p$scales$dimension == trait, ]
      t$div(class = "mind-trait-detail", lang = "en", dir = "ltr",
        t$h4(row$label), t$p(sprintf("Raw sum %d of %d · Scale position %s",
          row$raw_sum, row$maximum, mind_format_position(row$scale_position))),
        t$p(mind_trait_notes[[trait]]))
    })
    output$map <- shiny::renderUI({
      p <- shiny::req(profile())
      selected <- axes()
      if (selected[["x"]] == selected[["y"]]) {
        return(t$p(class = "mind-empty", role = "status", mind_tr(locale(), "Choose two different dimensions.",
          "اختر بُعدين مختلفين.")))
      }
      rows <- p$scales[match(selected, p$scales$dimension), ]
      mind_map(rows[1, ], rows[2, ], ns)
    })
    output$csv <- shiny::downloadHandler("mind-atlas-scores.csv", function(path) {
      curio_write_csv(mind_summary_csv(shiny::req(profile())), path)
    })
    output$json <- shiny::downloadHandler("mind-atlas-scores.json", function(path) {
      p <- shiny::req(profile())
      jsonlite::write_json(c(p$record, list(scales = p$scales, scoring_key = p$form$source_url,
        scale_position_meaning = mind_position_note)), path, auto_unbox = TRUE, pretty = TRUE)
    }, contentType = "application/json")
    output$html <- shiny::downloadHandler("mind-atlas-report.html", function(path) {
      mind_print_report(shiny::req(profile()), path)
    }, contentType = "text/html")
  })
}
