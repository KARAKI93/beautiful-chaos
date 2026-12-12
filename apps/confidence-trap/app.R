shared <- if (dir.exists("shared")) "shared" else "../../packages"
source(file.path(shared, "curioMind/R/setup.R"), local = TRUE, encoding = "UTF-8")
source("modules/bank.R", local = TRUE, encoding = "UTF-8")
source("modules/confidence.R", local = TRUE, encoding = "UTF-8")

lab_app("The Confidence Trap", "Decision Lab", "How sure are you that you are right?",
  confidence_ui("confidence"), function(input, output, session) confidence_server("confidence"),
  shared, "confidence-trap", c("decision-lab" = "Explore trade-offs in Decision Lab"))
