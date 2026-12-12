mind_tr <- function(locale, en, ar) if (identical(locale, "ar")) ar else en

mind_effort <- function(form) if (form$id == "mini-ipip-20") "About 3–5 minutes" else "About 7–10 minutes"

mind_citation <- function(form) {
  if (form$id == "mini-ipip-20") {
    return("Donnellan, Oswald, Baird and Lucas (2006), Psychological Assessment, 18, 192–203.")
  }
  "The IPIP inventory for the lexical markers described by Goldberg (1992), Psychological Assessment, 4, 26–42."
}

mind_library_ui <- function(id, locale) {
  ns <- shiny::NS(id)
  t <- htmltools::tags
  categories <- c("all", "personality", "thinking", "social", "creativity", "experimental")
  labels <- mind_tr(locale, c("All categories", "Personality", "Thinking", "Social", "Creativity", "Experimental"),
    c("كل الفئات", "الشخصية", "التفكير", "اجتماعي", "الإبداع", "تجريبي"))
  t$section(class = "mind-screen", `aria-labelledby` = ns("title"),
    t$h2(id = ns("title"), mind_tr(locale, "Explore assessments", "استكشف المقاييس")),
    t$div(class = "mind-filter",
      shiny::textInput(ns("search"), mind_tr(locale, "Search assessments", "ابحث عن مقياس")),
      shiny::selectInput(ns("category"), mind_tr(locale, "Category", "الفئة"),
        choices = stats::setNames(categories, labels), selected = "all", selectize = FALSE)),
    shiny::uiOutput(ns("cards")))
}

mind_library_server <- function(id, forms, locale, on_open) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    t <- htmltools::tags
    slugs <- c("mini-ipip-20", "ipip-bffm-50")
    for (slug in slugs) local({
      choice <- slug
      shiny::observeEvent(input[[choice]], on_open(choice))
    })
    output$cards <- shiny::renderUI({
      language <- locale()
      category <- input$category
      if (!mind_text(category)) category <- "all"
      query <- if (mind_text(input$search)) tolower(trimws(input$search)) else ""
      visible <- slugs[vapply(slugs, function(slug) {
        text <- paste(forms[[slug]]$name, slug, "personality English Big Five")
        category %in% c("all", "personality") && grepl(query, tolower(text), fixed = TRUE)
      }, logical(1))]
      if (!length(visible)) {
        return(t$p(class = "mind-empty", role = "status", mind_tr(language,
          "No assessments match. Try Personality or clear your search.",
          "لا توجد مقاييس مطابقة. اختر الشخصية أو امسح البحث.")))
      }
      t$div(class = "mind-card-grid", lapply(visible, function(slug) {
        form <- forms[[slug]]
        bslib::card(class = "mind-card", fill = FALSE, bslib::card_body(
          t$p(class = "mind-card-status", lang = "en", "Research-backed instrument"),
          t$h3(lang = "en", dir = "ltr", form$name),
          t$p(lang = "en", if (slug == "mini-ipip-20") "A brief self-report inventory of five personality dimensions."
            else "The original interleaved English sample of five lexical Big-Five scales."),
          t$ul(class = "mind-card-facts", lang = "en",
            t$li(sprintf("%d items", nrow(form$key))), t$li("English"),
            t$li(paste(mind_effort(form), "(estimate)"))),
          t$p(class = "curio-help", lang = "en",
            if (slug == "mini-ipip-20") "Donnellan et al. (2006) · International Personality Item Pool"
            else "Goldberg (1992) lexical markers · International Personality Item Pool"),
          shiny::actionButton(ns(slug), mind_tr(language, "View assessment", "عرض المقياس"),
            class = "curio-button", `aria-label` = paste(mind_tr(language, "View assessment", "عرض المقياس"), form$name))))
      }))
    })
  })
}

mind_instrument_ui <- function(form, locale, answered) {
  t <- htmltools::tags
  meaning <- if (form$id == "mini-ipip-20") {
    "Neuroticism summarizes the direction of reported emotional reactivity and mood variation."
  } else {
    "Emotional Stability summarizes the direction of reported emotional steadiness."
  }
  bslib::card(class = "mind-card mind-detail", fill = FALSE, bslib::card_body(
    t$p(class = "mind-card-status", lang = "en", "Research-backed instrument"),
    t$h2(lang = "en", dir = "ltr", tabindex = "-1", `data-mind-focus` = "", form$name),
    t$div(lang = "en", dir = "ltr",
      t$p(sprintf("%d items · English · %s (estimate)", nrow(form$key), mind_effort(form))),
      t$p(mind_citation(form), " ", t$a(href = form$source_url, "Official scoring key"), "."),
      t$p(paste("Version", form$version)),
      t$p("This adult self-report inventory describes tendencies across five scales. ", meaning),
      t$p("Describe how you generally are now. Choose how accurately each statement describes you."),
      t$details(class = "curio-details", t$summary("Response options"),
        t$ol(class = "mind-anchor-list", lapply(form$anchors, t$li))),
      t$details(class = "curio-details", t$summary("Privacy and storage"), mind_privacy_copy())),
    shiny::actionButton("mind-start", if (answered > 0L)
      mind_tr(locale, "Resume assessment", "متابعة المقياس") else mind_tr(locale, "Start assessment", "ابدأ المقياس"),
      class = "curio-button mind-primary")))
}
