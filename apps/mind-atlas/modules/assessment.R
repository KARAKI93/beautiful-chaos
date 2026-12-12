mind_runner_ui <- function(id) {
  ns <- shiny::NS(id)
  htmltools::tags$section(class = "mind-screen mind-runner",
    shiny::uiOutput(ns("progress")), shiny::uiOutput(ns("question")))
}

mind_runner_server <- function(id, form, locale, active, on_finish) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    t <- htmltools::tags
    drafts <- shiny::reactiveValues()
    cursors <- shiny::reactiveValues()
    problem <- shiny::reactiveVal(NULL)
    redraw <- shiny::reactiveVal(0L)
    position <- shiny::reactive({
      f <- shiny::req(form())
      if (is.null(cursors[[f$id]])) 1L else cursors[[f$id]]
    })
    responses <- shiny::reactive({
      f <- shiny::req(form())
      if (is.null(drafts[[f$id]])) mind_blank(f) else drafts[[f$id]]
    })
    answered <- shiny::reactive(sum(!is.na(responses())))
    shiny::observeEvent(form(), problem(NULL), ignoreNULL = TRUE)

    shiny::observeEvent(input$event, {
      shiny::req(active())
      f <- shiny::req(form())
      i <- position()
      n <- nrow(f$key)
      event <- input$event
      if (!is.list(event) || !identical(event$form_id, f$id) || !identical(event$item_id, f$key$item_id[[i]]) ||
          !mind_text(event$action) || !event$action %in% c("answer", "next", "previous", "finish", "jump", "first", "clear")) {
        return()
      }
      action <- event$action
      problem(NULL)
      if (action == "clear") {
        drafts[[f$id]] <- mind_blank(f)
        cursors[[f$id]] <- 1L
        redraw(redraw() + 1L)
        return()
      }
      if (!is.null(event$answer) && !mind_answer(event$answer)) {
        problem(mind_tr(locale(), "Choose a response from 1 to 5.", "اختر إجابة من ١ إلى ٥."))
        return()
      }
      values <- responses()
      if (!is.null(event$answer)) {
        values[[i]] <- as.integer(event$answer)
        drafts[[f$id]] <- values
      }
      if (action == "next") {
        if (is.na(values[[i]])) {
          problem(mind_tr(locale(), "Choose a response before continuing.", "اختر إجابة قبل المتابعة."))
        } else {
          cursors[[f$id]] <- min(n, i + 1L)
        }
      }
      if (action == "previous") cursors[[f$id]] <- max(1L, i - 1L)
      if (action == "first") cursors[[f$id]] <- 1L
      if (action == "jump") {
        to <- event$position
        if (is.numeric(to) && !is.complex(to) && length(to) == 1L && is.finite(to) &&
            to == trunc(to) && to >= 1L && to <= n) cursors[[f$id]] <- as.integer(to)
      }
      if (action == "finish" && i == n) {
        tryCatch(on_finish(f, score_assessment(f, values)), mind_input_error = function(error) {
          problem(conditionMessage(error))
        })
      }
    }, ignoreInit = TRUE)

    output$progress <- shiny::renderUI({
      shiny::req(active())
      f <- shiny::req(form())
      n <- nrow(f$key)
      count <- answered()
      language <- locale()
      t$div(class = "mind-progress",
        t$p(class = "mind-progress-item", mind_tr(language, sprintf("Item %d of %d", position(), n),
          sprintf("البند %d من %d", position(), n))),
        t$progress(max = n, value = count, `aria-label` = mind_tr(language, "Items answered", "البنود المجاب عنها")),
        t$p(class = "curio-help", role = "status",
          mind_tr(language, sprintf("%d of %d answered", count, n), sprintf("أُجيب عن %d من %d", count, n))))
    })
    output$error <- shiny::renderUI({
      message <- problem()
      if (!is.null(message)) t$p(class = "curio-error", role = "alert", message)
    })
    output$question <- shiny::renderUI({
      shiny::req(active())
      f <- shiny::req(form())
      i <- position()
      redraw()
      n <- nrow(f$key)
      item <- f$key[i, ]
      saved <- shiny::isolate(responses())[[i]]
      language <- locale()
      button <- function(action, label, disabled = FALSE, primary = FALSE) {
        t$button(id = ns(action), type = "button", class = paste("curio-button", if (primary) "mind-primary" else ""),
          disabled = if (disabled) "disabled", `data-mind-action` = action, label)
      }
      t$div(class = "card mind-card mind-question", t$div(class = "card-body",
        t$div(`data-mind-runner` = ns("event"), `data-form-id` = f$id, `data-item-id` = item$item_id,
          t$fieldset(class = "mind-likert", lang = "en", dir = "ltr",
            t$legend(id = ns("prompt"), tabindex = "-1", `data-mind-focus` = "", item$item_text),
            t$div(class = "mind-options", lapply(seq_along(f$anchors), function(value) {
              option <- ns(paste0("response-", value))
              t$label(class = "mind-option", `for` = option,
                t$input(id = option, type = "radio", name = ns("response"), value = value,
                  checked = if (isTRUE(saved == value)) "checked", `data-mind-response` = ""),
                t$span(class = "mind-option-number", `aria-hidden` = "true", value), t$span(f$anchors[[value]]))
            }))),
          shiny::uiOutput(ns("error")),
          t$div(class = "mind-run-actions",
            button("previous", mind_tr(language, "Previous", "السابق"), disabled = i == 1L),
            if (i < n) button("next", mind_tr(language, "Next", "التالي"), primary = TRUE)
            else button("finish", mind_tr(language, "See results", "عرض النتائج"), primary = TRUE)),
          t$details(class = "curio-details", t$summary(mind_tr(language, "Review items", "مراجعة البنود")),
            t$div(class = "mind-jump",
              t$label(`for` = ns("jump-to"), mind_tr(language, "Item number", "رقم البند")),
              t$select(id = ns("jump-to"), class = "form-select", `data-mind-jump` = "",
                lapply(seq_len(n), function(j) t$option(value = j, selected = if (j == i) "selected", j))),
              button("jump", mind_tr(language, "Go to item", "اذهب إلى البند")),
              button("first", mind_tr(language, "Review from item 1", "راجع من البند الأول")))),
          t$details(class = "curio-details", t$summary(mind_tr(language, "Session privacy", "خصوصية الجلسة")),
            t$p(mind_tr(language, "Clear this form’s responses from this session.",
              "امسح إجابات هذا المقياس من هذه الجلسة.")),
            button("clear", mind_tr(language, "Clear responses", "مسح الإجابات"))))))
    })
    list(answered = answered)
  })
}
