shared <- if (dir.exists("shared")) "shared" else "../../packages"
source(file.path(shared, "curioMind/R/setup.R"), local = TRUE, encoding = "UTF-8")
source("modules/reality.R", local = TRUE, encoding = "UTF-8")

t <- htmltools::tags
lab_app("Reality Is Lying to You", "Reality Lab", "Match two shapes. Then let geometry have its say.",
  htmltools::tagList(t$head(t$link(rel = "stylesheet", href = "reality.css"),
    t$script(src = "reality.js", defer = "defer")), reality_ui("reality")),
  function(input, output, session) reality_server("reality"),
  shared, "reality-lab", c("observers-laboratory" = "Explore predictions in The Observer’s Laboratory"))
