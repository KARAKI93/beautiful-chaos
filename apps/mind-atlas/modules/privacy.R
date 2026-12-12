mind_local_request <- curio_device_request

mind_privacy_copy <- function() {
  htmltools::tagList(
    htmltools::tags$p("Answers stay in this assessment session. The browser edition runs the calculations on your device. Local Shiny runs them in the R process on this computer."),
    htmltools::tags$p("The app uses session memory by default. Downloads contain scored summaries. You can save a scored report on this browser after choosing to do so."),
    htmltools::tags$p("Browser storage is unencrypted. Anyone with access to this browser profile can view saved reports. Open Saved reports to delete them."))
}
