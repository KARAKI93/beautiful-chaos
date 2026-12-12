mind_web_r <- function() grepl("emscripten|wasm32", R.version$platform, ignore.case = TRUE)

mind_local_request <- function(request, web_r = mind_web_r()) {
  if (isTRUE(web_r)) return(TRUE)
  host <- request$HTTP_HOST
  if (!mind_text(host) || !grepl("^(localhost|127\\.0\\.0\\.1|\\[::1\\])(:[0-9]{1,5})?$", host,
    ignore.case = TRUE)) return(FALSE)
  peer <- request$REMOTE_ADDR
  if (!is.null(peer) && !isTRUE(peer %in% c("127.0.0.1", "::1", "::ffff:127.0.0.1"))) return(FALSE)
  proxy <- c("HTTP_FORWARDED", "HTTP_X_FORWARDED_FOR", "HTTP_X_REAL_IP", "HTTP_X_FORWARDED_HOST",
    "HTTP_X_FORWARDED_PROTO")
  if (any(vapply(proxy, function(header) mind_text(request[[header]]), logical(1)))) return(FALSE)
  origin <- request$HTTP_ORIGIN
  if (!is.null(origin) && !isTRUE(tolower(origin) %in% paste0(c("http://", "https://"), tolower(host)))) {
    return(FALSE)
  }
  !identical(request$HTTP_SEC_FETCH_SITE, "cross-site")
}

mind_privacy_copy <- function() {
  htmltools::tagList(
    htmltools::tags$p("Answers stay in this assessment session. The browser edition runs the calculations on your device. Local Shiny runs them in the R process on this computer."),
    htmltools::tags$p("The app uses session memory by default. Downloads contain scored summaries. You can save a scored report on this browser after choosing to do so."),
    htmltools::tags$p("Browser storage is unencrypted. Anyone with access to this browser profile can view saved reports. Open Saved reports to delete them."))
}
