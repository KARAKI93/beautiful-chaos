shared <- if (dir.exists("shared")) "shared" else "../../packages"
source(file.path(shared, "curioMind/R/setup.R"), local = TRUE, encoding = "UTF-8")

experiences <- data.frame(
  slug = c("mind-atlas", "stroop-challenge", "reality-lab", "confidence-trap", "decision-lab", "observers-laboratory"),
  title = c("The Mind Atlas", "Stroop Challenge", "Reality Is Lying to You", "The Confidence Trap",
    "Decision Lab", "The Observer’s Laboratory"),
  collection = c("Mind Atlas", "Cognitive Arcade", "Reality Lab", "Decision Lab", "Decision Lab", "Decision Lab"),
  duration = c("3–10 min", "2–4 min", "1–3 min", "4–6 min", "5–10 min", "3–5 min"),
  difficulty = c("Self-paced", "Timed", "Easy", "Moderate", "Self-paced", "Easy"),
  status = c("Research-backed assessment", "Research-based demonstration", "Research-based demonstration",
    "Exploratory experience", "Exploratory experience", "Research-based demonstration"),
  about = c(
    "Complete one or both English IPIP assessments, then build a Chaos Constellation from your scores.",
    "Compare responses to matching and conflicting cues. Choose the ink-color task or the arrow alternative.",
    "Adjust a circle and a line to match their references, then reveal the actual dimensions.",
    "Answer short probability and math questions and compare how often you were right with how sure you felt.",
    "Compare your own options against criteria that matter to you.",
    "Predict outcomes and compare simulated results with their exact probabilities."
  ),
  group = c("assessment", rep("short", 3L), "workshop", "short"),
  surprise = c(FALSE, TRUE, TRUE, TRUE, FALSE, TRUE)
)

hub_ui <- function(id) {
  ns <- shiny::NS(id)
  t <- htmltools::tags
  candidates <- vapply(experiences$slug[experiences$surprise], lab_href, character(1))
  htmltools::tagList(
    lab_panel(
      t$div(class = "lab-hub-intro",
        t$div(t$h2("Choose a question"),
          t$p("How accurate are your first impressions? Try a short experiment or spend longer with a personality assessment.")),
        t$button(type = "button", class = "curio-button lab-primary", `data-lab-surprise` = as.character(jsonlite::toJSON(candidates)),
          `data-lab-new-top` = if (identical(Sys.getenv("CURIO_DESK_URL"), "../../../")) "", "Surprise Me")),
      t$div(class = "lab-hub-filters",
        shiny::textInput(ns("query"), "Search experiences", placeholder = "e.g. perception or confidence"),
        shiny::selectInput(ns("collection"), "Collection",
          c("All active collections" = "all", unique(experiences$collection), "Living Atlas"), selectize = FALSE))),
    shiny::uiOutput(ns("catalog")),
    t$p(class = "curio-help", "Time estimates vary with pace. The Living Atlas archive below is optional. Mirror Room is on the research roadmap."))
}

hub_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    t <- htmltools::tags
    card <- function(entry) t$article(class = "lab-hub-card", `data-lab-experience` = entry$slug,
      t$p(class = "lab-status", entry$status),
      t$h3(entry$title), t$p(entry$about),
      t$p(class = "curio-help", paste(entry$collection, entry$duration, entry$difficulty, sep = " · ")),
      lab_link(entry$slug, paste("Open", entry$title), "curio-button"))
    output$catalog <- shiny::renderUI({
      collection <- if (length(input$collection) == 1L) input$collection else "all"
      query <- if (is.character(input$query) && length(input$query) == 1L) tolower(trimws(input$query)) else ""
      if (identical(collection, "Living Atlas")) return(lab_panel(
        t$h2("Living Atlas"), t$p("Open Saved results on this browser to browse scored summaries and compare comparable sessions."),
        t$button(type = "button", class = "curio-button", `data-lab-open-archive` = "", "Open your archive")))
      visible <- experiences[(collection == "all" | experiences$collection == collection) &
        grepl(query, tolower(paste(experiences$title, experiences$collection, experiences$about, experiences$status)), fixed = TRUE), ]
      if (!nrow(visible)) return(t$p(class = "lab-panel", role = "status", "Nothing matched. Try another search or collection."))
      groups <- c("short" = "Short experiments", "assessment" = "Personality assessments", "workshop" = "Decision workshop")
      htmltools::tagList(lapply(names(groups), function(group) {
        index <- which(visible$group == group)
        if (!length(index)) return(NULL)
        t$section(class = "lab-hub-section", t$h2(groups[[group]]),
          t$div(class = "lab-hub-grid", lapply(index, function(i) card(visible[i, ]))))
      }))
    })
  })
}

lab_app("The Mind Laboratory", "Psychology", "Explore personality, perception, attention, and decisions.",
  hub_ui("hub"), function(input, output, session) hub_server("hub"), shared, "all")
