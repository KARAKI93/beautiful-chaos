shared <- if (dir.exists("shared")) "shared" else "../../packages"
source(file.path(shared, "curioMind/R/setup.R"), local = TRUE, encoding = "UTF-8")
source("modules/stroop.R", local = TRUE, encoding = "UTF-8")

t <- htmltools::tags
lab_app("Stroop Challenge", "Cognitive Arcade", "A short task about interference and response time.",
  htmltools::tagList(t$head(t$link(rel = "stylesheet", href = "stroop.css"),
    t$script(src = "stroop.js", defer = "defer")), stroop_ui("stroop")),
  function(input, output, session) stroop_server("stroop"),
  shared, "stroop-challenge", c("confidence-trap" = "Compare confidence with accuracy"))
