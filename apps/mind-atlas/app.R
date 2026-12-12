shared <- if (dir.exists("shared")) "shared" else "../../packages"
for (path in c("curioCore/R/export.R", "curioUI/R/ui.R")) {
  source(file.path(shared, path), local = TRUE, encoding = "UTF-8")
}
for (module in c("repository", "scoring", "privacy", "reports", "library", "assessment", "results")) {
  source(file.path("modules", paste0(module, ".R")), local = TRUE, encoding = "UTF-8")
}

atlas_forms <- mind_load_repository()
atlas_theme <- bslib::bs_theme(version = 5)

mind_history_ui <- function(locale) {
  t <- htmltools::tags
  t$section(class = "mind-screen", `data-mind-history` = "mind-open-saved",
    t$h2(tabindex = "-1", `data-mind-focus` = "", mind_tr(locale, "Saved reports", "التقارير المحفوظة")),
    t$p(lang = "en", "Reports saved here contain scale totals, the form version, language, and time. This browser profile stores them without encryption."),
    shiny::uiOutput("mind-history-error"),
    t$p(class = "curio-help", role = "status", `data-mind-history-status` = ""),
    t$ol(class = "mind-history-list", `data-mind-history-list` = ""),
    t$button(type = "button", class = "curio-button", `data-mind-history-delete` = "",
      mind_tr(locale, "Delete all saved reports", "احذف كل التقارير المحفوظة")))
}

atlas_ui <- function(request) {
  t <- htmltools::tags
  allowed <- mind_local_request(request)
  body <- if (allowed) htmltools::tagList(
    t$head(t$link(rel = "stylesheet", href = "mind-atlas.css"), t$script(src = "mind-atlas.js", defer = "defer")),
    t$div(id = "mind-root", class = "mind-root",
      t$div(class = "mind-toolbar",
        shiny::uiOutput("mind-navigation"),
        shiny::selectInput("mind-locale", "Interface / الواجهة",
          choices = c("English" = "en", "العربية · RTL" = "ar"), selectize = FALSE)),
      htmltools::tagAppendChild(shiny::uiOutput("mind-screen"), t$p(role = "status", "Loading assessments…")),
      t$noscript("Enable JavaScript to open the assessment on this device.")))
  else t$div(class = "curio-error", role = "alert",
    t$h2("On-device mode required"),
    t$p("Open the browser edition or run the app on this computer at a loopback address to answer privately."))
  curio_page("The Mind Atlas", "Personality", "Explore the patterns. Question the labels.",
    body, assets = file.path(shared, "curioUI/www"), theme = atlas_theme)
}

atlas_server <- function(input, output, session) {
  if (!mind_local_request(session$request)) return(invisible(NULL))
  t <- htmltools::tags
  screen <- shiny::reactiveVal("library")
  selected <- shiny::reactiveVal(NULL)
  report <- shiny::reactiveVal(NULL)
  history_error <- shiny::reactiveVal(NULL)
  locale <- shiny::reactive(if (identical(input[["mind-locale"]], "ar")) "ar" else "en")
  form <- shiny::reactive(atlas_forms[[shiny::req(selected())]])

  mind_library_server("catalog", atlas_forms, locale, function(id) {
    selected(id)
    screen("detail")
  })
  runner <- mind_runner_server("assessment", form, locale, function() screen() == "runner",
    function(form, scales) {
      report(list(record = mind_new_report(form, scales), form = form, scales = scales))
      screen("results")
    })
  mind_results_server("results", report, locale)

  shiny::observeEvent(input[["mind-library"]], screen("library"))
  shiny::observeEvent(input[["mind-start"]], {
    shiny::req(screen() == "detail", selected())
    screen("runner")
  })
  shiny::observeEvent(input[["mind-saved"]], {
    history_error(NULL)
    screen("history")
  })
  shiny::observeEvent(input[["mind-open-saved"]], {
    shiny::req(screen() == "history")
    tryCatch({
      report(mind_read_report(input[["mind-open-saved"]], atlas_forms))
      screen("results")
    }, mind_input_error = function(error) history_error(conditionMessage(error)))
  })
  output[["mind-history-error"]] <- shiny::renderUI({
    if (!is.null(history_error())) curio_error(history_error())
  })
  output[["mind-navigation"]] <- shiny::renderUI({
    language <- locale()
    t$nav(class = "mind-navigation", `aria-label` = mind_tr(language, "Mind Atlas", "أطلس العقل"),
      lang = language, dir = if (language == "ar") "rtl" else "ltr",
      shiny::actionButton("mind-library", mind_tr(language, "Assessments", "المقاييس"), class = "curio-button"),
      shiny::actionButton("mind-saved", mind_tr(language, "Saved reports", "التقارير المحفوظة"), class = "curio-button"))
  })
  output[["mind-screen"]] <- shiny::renderUI({
    language <- locale()
    t$div(lang = language, dir = if (language == "ar") "rtl" else "ltr",
      if (language == "ar") t$p(class = "curio-help", "اتجاه الواجهة من اليمين إلى اليسار. البنود وخيارات الإجابة باللغة الإنجليزية."),
      switch(screen(),
        library = mind_library_ui("catalog", language),
        detail = mind_instrument_ui(form(), language, runner$answered()),
        runner = mind_runner_ui("assessment"),
        results = mind_results_ui("results"),
        history = mind_history_ui(language)))
  })
}

shiny::shinyApp(atlas_ui, atlas_server, enableBookmarking = "disable")
