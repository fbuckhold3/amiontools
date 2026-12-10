# mod_duty_hour_confirm.R ─ Duty Hours: confirm/edit form (Phase 2)
#
# Promoted from imslu.ind.dash (2026-09) so both ind.dash and
# imslu.resident.digest can compose it. Only real change from the ind.dash
# original: `redcap_url`/`rdm_token` are now explicit server params (was
# implicit via ind.dash's `app_config` global) and the save call goes
# through `gmed::rc_save_instance()` instead of ind.dash's local
# `.rc_save()` (mod_self_eval.R keeps its own copy, untouched by this
# promotion — see redcap_write.R in gmed for why).
#
# Shows ONE day's entry form — either the oldest unconfirmed day in the
# queue (default), or whatever date `selected_date` currently holds (set
# by clicking a cell in mod_duty_hour_calendar). Confirm-as-shown or edit +
# add moonlighting/at-home hours + notes, Save & Next. Writes to RDM's
# duty_hour_log repeating instrument.
#
# Shared state (entries_r, amion_blocks_r, refresh, selected_date) is owned
# by the parent orchestrator and passed in directly — both this module and
# mod_duty_hour_calendar need the same underlying data and need to stay in
# sync (a save here should update the calendar's coloring; a calendar click
# should change what this form shows).
#
# Re-editing an already-confirmed day (via calendar click) pre-fills from
# the SAVED entry, not the Amion default — day_for_date() checks entries_r()
# first.

#' @importFrom shiny NS uiOutput moduleServer reactive req renderUI h4 h5 p tagList fluidRow column selectInput tags div numericInput textAreaInput actionButton HTML observeEvent showNotification
NULL

.dh_hhmm_to_colon <- function(x) {
  ifelse(is.na(x) | x == "", "", paste0(substr(x, 1, 2), ":", substr(x, 3, 4)))
}

#' @export
mod_duty_hour_confirm_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("body")),
    uiOutput(ns("batch"))
  )
}

#' Duty-hour confirm/edit form module server
#'
#' @param id Module id.
#' @param resident_id reactive() -> record_id.
#' @param entries_r,amion_blocks_r,refresh,selected_date Shared reactives
#'   owned by the parent orchestrator — see file header.
#' @param redcap_url REDCap API base URL.
#' @param rdm_token REDCap API token (test or prod — caller's choice).
#' @param queue_from Optional first date for the "oldest first" queue: a
#'   Date, or a reactive returning one. Days before it are left out of the
#'   queue but can still be opened from the calendar. `NULL` (default)
#'   queues every unconfirmed past day.
#' @param queue_through Optional last date for the queue (a Date or a
#'   reactive). `NULL` (default) runs through today.
#' @param skip_off_days Leave days that are entirely off in Amion (vacation,
#'   day off, jeopardy, weekend off) out of the queue, matching the
#'   "scheduled day" rule in \code{build_resident_activity()}. Default
#'   `FALSE`.
#' @export
mod_duty_hour_confirm_server <- function(id, resident_id, entries_r, amion_blocks_r,
                                         refresh, selected_date, redcap_url, rdm_token,
                                         queue_from = NULL, queue_through = NULL,
                                         skip_off_days = FALSE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    queue_dates <- reactive({
      db <- amion_blocks_r()
      if (nrow(db) == 0) return(as.Date(character()))
      covered <- entries_r()$dh_date
      .date_arg <- function(x) {
        v <- if (is.function(x)) x() else x
        if (is.null(v) || length(v) != 1 || is.na(v)) NULL else as.Date(v)
      }
      from    <- .date_arg(queue_from)
      through <- .date_arg(queue_through)
      if (is.null(through) || through > Sys.Date()) through <- Sys.Date()
      if (isTRUE(skip_off_days)) {
        off <- tapply(db$source %in% .DUTY_OFF_SOURCES, db$Date, all)
        db <- db[!db$Date %in% as.Date(names(off)[off]), , drop = FALSE]
      }
      dates <- unique(db$Date[db$Date <= through])
      if (!is.null(from)) dates <- dates[dates >= from]
      sort(setdiff(dates, covered))
    })

    day_for_date <- function(target_date) {
      ex <- entries_r()
      match_row <- ex[ex$dh_date == target_date, ]
      if (nrow(match_row) > 0) {
        m <- match_row[1, ]
        return(data.frame(
          Date = target_date, category = m$dh_category, Hours = m$dh_hours,
          start_hhmm = m$dh_start_time, end_hhmm = m$dh_end_time,
          moon = m$dh_moonlighting_hours, home = m$dh_home_hours,
          notes = m$dh_notes, is_saved = TRUE, stringsAsFactors = FALSE
        ))
      }
      db <- amion_blocks_r()
      rows <- db[db$Date == target_date, ]
      if (nrow(rows) == 0) return(NULL)
      data.frame(
        Date = target_date, category = rows$category[1],
        Hours = { h <- rows$Hours[!is.na(rows$Hours)]; if (length(h) == 0) NA_real_ else sum(h) },
        start_hhmm = { s <- rows$block_start[!is.na(rows$block_start)]; if (length(s) == 0) NA_character_ else s[which.min(to_int_time(s))] },
        end_hhmm   = { e <- rows$block_end[!is.na(rows$block_end)];   if (length(e) == 0) NA_character_ else e[which.max(to_int_time(e))] },
        moon = NA_real_, home = NA_real_, notes = NA_character_, is_saved = FALSE,
        stringsAsFactors = FALSE
      )
    }

    current_day <- reactive({
      target <- selected_date()
      if (is.null(target)) {
        qd <- queue_dates()
        if (length(qd) == 0) return(NULL)
        target <- qd[1]
      }
      day_for_date(target)
    })

    output$body <- renderUI({
      day <- current_day()
      n_remaining <- length(queue_dates())
      manual <- !is.null(selected_date())

      if (is.null(day)) {
        return(tagList(
          h5("Duty Hours — Confirm"),
          p(class = "text-success", "✓ All caught up! No pending days to confirm."),
          p(class = "text-muted small", "New days appear here as they pass — check back as your schedule continues.")
        ))
      }

      tagList(
        h4(format(day$Date, "%A, %B %d, %Y"), style = "margin-bottom: 2px;"),
        p(class = "text-muted small",
          if (manual) {
            if (isTRUE(day$is_saved)) "Editing a previously saved entry — changing anything and saving again updates it."
            else "This day isn't saved yet — fill in what actually happened and save it."
          } else {
            sprintf("%d day(s) need confirmation — showing the oldest first. Work through these regularly so your record stays accurate.", n_remaining)
          }),
        if (is.na(day$Hours))
          p(class = "small", style = "color:#b8860b;",
            "⚠ Amion doesn't have a default for this day — there's nothing to confirm, you'll need to enter what actually happened."),
        fluidRow(
          column(6, selectInput(ns("category"), "Category",
                                choices = names(DUTY_HOUR_CATEGORY_UI_CHOICES),
                                selected = if (day$category %in% names(DUTY_HOUR_CATEGORY_UI_CHOICES))
                                             day$category else "Elective")),
          # Native HTML5 time input, not shiny::textInput — Shiny's built-in
          # input bindings only bind input[type="text"/"number"/etc.], NOT
          # type="time" (confirmed against the installed shiny.js before
          # using this), so this wires it manually via onchange ->
          # Shiny.setInputValue(). Its .value is spec-guaranteed "HH:MM"
          # (24h, zero-padded) regardless of the browser's locale/display
          # format, matching .dh_hhmm_to_colon()'s output exactly.
          # onchange also fires a `time_edited` event (event-priority so it
          # re-triggers even on an identical value) which drives the
          # server-side hours recompute below. The event fires ONLY on a real
          # user edit — the init Shiny.setInputValue() at render is a
          # programmatic set that raises no change event, so pre-filled hours a
          # resident never touches are never clobbered.
          column(3, tags$div(class = "form-group",
                             tags$label("Start time"),
                             tags$input(type = "time", class = "form-control", id = ns("start_time"),
                                       value = .dh_hhmm_to_colon(day$start_hhmm),
                                       onchange = sprintf("Shiny.setInputValue('%s', this.value); Shiny.setInputValue('%s', Math.random(), {priority:'event'})", ns("start_time"), ns("time_edited"))))),
          column(3, tags$div(class = "form-group",
                             tags$label("End time"),
                             tags$input(type = "time", class = "form-control", id = ns("end_time"),
                                       value = .dh_hhmm_to_colon(day$end_hhmm),
                                       onchange = sprintf("Shiny.setInputValue('%s', this.value); Shiny.setInputValue('%s', Math.random(), {priority:'event'})", ns("end_time"), ns("time_edited")))))
        ),
        fluidRow(
          column(4, numericInput(ns("hours"), "Total hours (this rotation/category)",
                                 value = if (is.na(day$Hours)) NA else day$Hours, min = 0, max = 24, step = 0.5)),
          column(4, numericInput(ns("moonlighting"), "+ Moonlighting hours",
                                 value = if (is.na(day$moon)) NA else day$moon, min = 0, max = 24, step = 0.5)),
          column(4, numericInput(ns("home_hours"), "+ At-home chart-review hours",
                                 value = if (is.na(day$home)) NA else day$home, min = 0, max = 24, step = 0.5))
        ),
        p(class = "text-muted small", style = "margin-top: -8px;",
          "Total hours updates automatically when you change the start or end time above — ",
          "override it if you need to subtract a break. Moonlighting and at-home hours are separate (below)."),
        p(class = "text-muted small", style = "margin-top: -8px;",
          "Leave moonlighting/at-home blank if none — both are optional, and both add on top of your regular hours above, they don't replace them."),
        # The onchange handlers above keep input$start_time/end_time live
        # once edited, but a pre-filled value the resident never touches
        # (the common "confirm as shown" case) would otherwise never reach
        # the R side at all — no change event ever fires for it. This
        # initializes both on every render (re-runs each time current_day()
        # changes, since the whole form is rebuilt).
        tags$script(HTML(sprintf(
          "Shiny.setInputValue('%s', '%s'); Shiny.setInputValue('%s', '%s');",
          ns("start_time"), .dh_hhmm_to_colon(day$start_hhmm),
          ns("end_time"), .dh_hhmm_to_colon(day$end_hhmm)
        ))),
        textAreaInput(ns("notes"), "Notes (optional)", value = if (is.na(day$notes)) "" else day$notes, rows = 2),
        div(class = "d-flex gap-2 mt-2 align-items-center flex-wrap",
          actionButton(ns("prev_day"), HTML("&lsaquo; Prev day"),
                       class = "btn btn-outline-secondary btn-sm",
                       disabled = if (as.Date(day$Date, origin = "1970-01-01") <= .nav_lo()) NA else NULL),
          actionButton(ns("next_day"), HTML("Next day &rsaquo;"),
                       class = "btn btn-outline-secondary btn-sm",
                       disabled = if (as.Date(day$Date, origin = "1970-01-01") >= Sys.Date()) NA else NULL),
          actionButton(ns("save_next"), if (manual) "Save" else "Save & Next", class = "btn btn-primary"),
          if (!is.na(day$Hours))
            actionButton(ns("confirm_as_shown"), "Confirm as shown", class = "btn btn-outline-secondary"),
          if (manual)
            actionButton(ns("back_to_queue"), "Back to queue", class = "btn btn-outline-secondary"),
          tags$span(class = "text-muted small",
            if (!is.na(day$Hours))
              "\"Confirm as shown\" accepts the schedule above exactly as-is — use it when your day matched Amion's plan. Otherwise edit the fields first, then Save."
            else
              "Fill in what actually happened, then Save — there's no default to confirm here.")
        )
      )
    })

    # Upper bound of the queue / day navigation: queue_through (a Date or a
    # reactive returning one) when given, otherwise today, never past today.
    .queue_upper <- function() {
      v <- if (is.function(queue_through)) queue_through() else queue_through
      if (is.null(v) || length(v) != 1 || is.na(v)) Sys.Date() else min(as.Date(v), Sys.Date())
    }

    # Earliest day navigation / batch can reach: the first day Amion has a
    # block for this resident (nothing before it is confirmable).
    .nav_lo <- function() {
      db <- amion_blocks_r()
      if (nrow(db) > 0) min(db$Date, na.rm = TRUE) else Sys.Date()
    }

    # Build the duty_hour_log field list for one day's write. Shared by the
    # interactive save and the batch "confirm as shown" path so the two can't
    # drift. `category` is a DUTY_HOUR_CATEGORY_CODES *name* (e.g. "ICU");
    # anything unrecognized falls back to "Elective", matching the form.
    .dh_fields <- function(day_date, category, start_colon, end_colon,
                           hours_val, moon_val, home_val, notes, source_label) {
      cat_name <- if (!is.na(category) && category %in% names(DUTY_HOUR_CATEGORY_CODES))
                    category else "Elective"
      list(
        dh_date = as.character(as.Date(day_date, origin = "1970-01-01")),
        dh_category = unname(DUTY_HOUR_CATEGORY_CODES[cat_name]),
        dh_start_time = start_colon,
        dh_end_time = end_colon,
        dh_hours = hours_val,
        dh_moonlighting_hours = moon_val,
        dh_home_hours = home_val,
        dh_source = unname(DUTY_HOUR_SOURCE_CODES[source_label]),
        dh_notes = notes,
        dh_confirmed_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      )
    }

    .build_and_save <- function(day, category, start_colon, end_colon, hours_val, moon_val, home_val, notes) {
      entries <- entries_r()
      existing <- entries$redcap_repeat_instance[entries$dh_date == day$Date]
      instance <- if (length(existing) > 0) existing[1]
                  else max(c(0, entries$redcap_repeat_instance), na.rm = TRUE) + 1

      unchanged <- !is.na(day$Hours) &&
        identical(category, day$category) &&
        identical(start_colon, .dh_hhmm_to_colon(day$start_hhmm)) &&
        identical(end_colon, .dh_hhmm_to_colon(day$end_hhmm)) &&
        isTRUE(all.equal(hours_val, day$Hours)) &&
        isTRUE(all.equal(ifelse(is.na(moon_val), 0, moon_val), ifelse(is.na(day$moon), 0, day$moon))) &&
        isTRUE(all.equal(ifelse(is.na(home_val), 0, home_val), ifelse(is.na(day$home), 0, day$home)))
      source_label <- if (unchanged) "Resident confirmed" else "Resident entered"

      fields <- .dh_fields(day$Date, category, start_colon, end_colon,
                           hours_val, moon_val, home_val, notes, source_label)
      result <- gmed::rc_save_instance(resident_id(), "duty_hour_log", instance, fields,
                                       redcap_url = redcap_url, rdm_token = rdm_token)
      if (isTRUE(result$success)) {
        refresh(refresh() + 1)
        # Finishing a day advances to the next calendar day, so the resident can
        # work straight through (and step back/forward) instead of being dropped
        # back to the queue. Past the upper bound there's nothing left, so fall
        # back to the oldest-unconfirmed view (which shows "all caught up").
        nxt <- as.Date(day$Date, origin = "1970-01-01") + 1
        if (nxt <= .queue_upper()) selected_date(nxt) else selected_date(NULL)
        showNotification("Saved.", type = "message", duration = 2)
      } else {
        showNotification(paste("Save failed:", result$message), type = "error", duration = NULL)
      }
    }

    observeEvent(input$save_next, {
      day <- current_day()
      req(day)
      .build_and_save(
        day, input$category, input$start_time, input$end_time,
        suppressWarnings(as.numeric(input$hours)),
        suppressWarnings(as.numeric(input$moonlighting)),
        suppressWarnings(as.numeric(input$home_hours)),
        input$notes
      )
    })

    observeEvent(input$confirm_as_shown, {
      day <- current_day()
      req(day)
      req(!is.na(day$Hours))
      .build_and_save(
        day, day$category, .dh_hhmm_to_colon(day$start_hhmm), .dh_hhmm_to_colon(day$end_hhmm),
        day$Hours, day$moon, day$home, day$notes
      )
    })

    # Keep Total hours in step with the Start/End times (Issue 4a). Fires only
    # on a real user edit of either time (see the onchange note in the UI), so
    # it never overrides pre-filled hours on load — and the resident can still
    # type a different number afterward (e.g. to subtract a break). Hours come
    # from the exported duty_hour_duration() helper (handles overnight wrap),
    # fed the HHMM form it expects via .time_to_hhmm().
    observeEvent(input$time_edited, {
      s <- .time_to_hhmm(input$start_time)
      e <- .time_to_hhmm(input$end_time)
      req(length(s) == 1, length(e) == 1, !is.na(s), !is.na(e))
      hrs <- duty_hour_duration(s, e)
      req(!is.na(hrs))
      shiny::updateNumericInput(session, "hours", value = round(hrs, 2))
    })

    observeEvent(input$back_to_queue, {
      selected_date(NULL)
    })

    # Step one day back / forward, staying in the day view. Bounded by the
    # earliest Amion day and today.
    observeEvent(input$prev_day, {
      d <- current_day(); req(d)
      cur <- as.Date(d$Date, origin = "1970-01-01")
      if (cur > .nav_lo()) selected_date(cur - 1)
    })
    observeEvent(input$next_day, {
      d <- current_day(); req(d)
      cur <- as.Date(d$Date, origin = "1970-01-01")
      if (cur < Sys.Date()) selected_date(cur + 1)
    })

    # ── Batch confirm / batch edit: apply to a whole range at once ───────────
    # Two paths, both acting only on scheduled (non-off) days in a date range
    # and both leaving already-saved days alone:
    #   • batch confirm — accept every day exactly as Amion has it
    #     ("Resident confirmed").
    #   • batch edit (Issue 4b) — write the SAME custom category/times/hours to
    #     every day in range ("Resident entered"), for stretches that ran the
    #     same way but not how Amion planned them.
    # The date range defaults to the queue's own start (the gate's review
    # window) or, on the full Duty Hours page, the academic-year start (July 1)
    # — editable back to the earliest Amion day either way.
    batch_result      <- reactiveVal(NULL)
    batch_edit_result <- reactiveVal(NULL)

    # Scheduled (non-off) days in [from, to], never past today, with days the
    # resident has already saved dropped. Shared by both batch paths so their
    # day-selection rule can't drift (same "scheduled day" rule as
    # build_resident_activity()).
    .scheduled_days <- function(from, to) {
      db <- amion_blocks_r()
      if (nrow(db) == 0) return(as.Date(character()))
      from <- as.Date(from); to <- min(as.Date(to), Sys.Date())
      off       <- tapply(db$source %in% .DUTY_OFF_SOURCES, db$Date, all)
      off_dates <- as.Date(names(off)[off])
      days <- sort(unique(db$Date[db$Date >= from & db$Date <= to &
                                    !db$Date %in% off_dates]))
      covered <- as.Date(entries_r()$dh_date, origin = "1970-01-01")
      days[!days %in% covered]
    }

    output$batch <- renderUI({
      db <- amion_blocks_r()
      if (nrow(db) == 0) return(NULL)
      lo <- min(db$Date, na.rm = TRUE)
      qf <- if (is.function(queue_from)) queue_from() else queue_from
      base_from <- if (is.null(qf) || length(qf) != 1 || is.na(qf))
                     .att_academic_year_start(Sys.Date()) else as.Date(qf)
      def_from <- max(base_from, lo)
      def_to   <- .queue_upper()
      tagList(
        tags$details(
          class = "mt-4",
          style = "border:1px solid #e6e9ec; border-radius:6px; padding:10px 14px;",
          tags$summary(style = "cursor:pointer; font-weight:600;",
            "Confirm several days at once"),
          tags$p(class = "text-muted small", style = "margin-top:8px;",
            "Confirms every scheduled day in the range below exactly as Amion has it. ",
            "Days you've already saved, and days off, are left alone. ",
            tags$strong("Only use this for days that matched your Amion schedule"),
            " — edit individual days above if any were different."),
          shiny::dateRangeInput(ns("batch_range"), NULL,
                                start = def_from, end = def_to,
                                min = lo, max = Sys.Date(), weekstart = 1),
          actionButton(ns("batch_confirm"), "Confirm scheduled days as shown",
                       class = "btn btn-outline-primary btn-sm"),
          uiOutput(ns("batch_status"))
        ),
        tags$details(
          class = "mt-3",
          style = "border:1px solid #e6e9ec; border-radius:6px; padding:10px 14px;",
          tags$summary(style = "cursor:pointer; font-weight:600;",
            "Apply the same custom hours to several days"),
          tags$p(class = "text-muted small", style = "margin-top:8px;",
            "Use this when a stretch of days all ran the same way but ",
            tags$em("not"), " how Amion had them — e.g. you actually worked ",
            "07:00–19:00 in the ICU every day for a week. Enter it once below and ",
            "it's written to every scheduled day in the range (hours computed ",
            "from the times). ",
            tags$strong("Days you've already saved, and days off, are left alone.")),
          fluidRow(
            column(6, shiny::dateRangeInput(ns("batch_edit_range"), "Date range",
                                            start = def_from, end = def_to,
                                            min = lo, max = Sys.Date(), weekstart = 1)),
            column(6, selectInput(ns("batch_edit_category"), "Category",
                                  choices = names(DUTY_HOUR_CATEGORY_UI_CHOICES),
                                  selected = "Elective"))
          ),
          fluidRow(
            column(3, tags$div(class = "form-group",
                               tags$label("Start time"),
                               tags$input(type = "time", class = "form-control",
                                          id = ns("batch_edit_start"),
                                          onchange = sprintf("Shiny.setInputValue('%s', this.value)", ns("batch_edit_start"))))),
            column(3, tags$div(class = "form-group",
                               tags$label("End time"),
                               tags$input(type = "time", class = "form-control",
                                          id = ns("batch_edit_end"),
                                          onchange = sprintf("Shiny.setInputValue('%s', this.value)", ns("batch_edit_end"))))),
            column(3, numericInput(ns("batch_edit_moon"), "+ Moonlighting hours",
                                   value = NA, min = 0, max = 24, step = 0.5)),
            column(3, numericInput(ns("batch_edit_home"), "+ At-home hours",
                                   value = NA, min = 0, max = 24, step = 0.5))
          ),
          textAreaInput(ns("batch_edit_notes"), "Notes (optional)", value = "", rows = 2),
          actionButton(ns("batch_edit_apply"), "Apply to scheduled days in range",
                       class = "btn btn-outline-primary btn-sm"),
          uiOutput(ns("batch_edit_status"))
        )
      )
    })

    observeEvent(input$batch_confirm, {
      rng <- input$batch_range
      req(length(rng) == 2, !any(is.na(rng)))
      days <- .scheduled_days(rng[1], rng[2])

      if (length(days) == 0) {
        batch_result(list(ok = TRUE,
          text = "Nothing to confirm — every scheduled day in that range is already saved."))
        return()
      }

      next_inst <- max(c(0, entries_r()$redcap_repeat_instance), na.rm = TRUE)
      n_ok <- 0L; n_skip <- 0L
      shiny::withProgress(message = "Confirming duty hours…", value = 0, {
        for (i in seq_along(days)) {
          d <- as.Date(days[i], origin = "1970-01-01")
          shiny::incProgress(1 / length(days), detail = format(d, "%b %d"))
          day <- day_for_date(d)
          if (is.null(day) || is.na(day$Hours)) { n_skip <- n_skip + 1L; next }
          next_inst <- next_inst + 1
          fields <- .dh_fields(d, day$category,
                               .dh_hhmm_to_colon(day$start_hhmm),
                               .dh_hhmm_to_colon(day$end_hhmm),
                               day$Hours, NA, NA, NA_character_, "Resident confirmed")
          res <- gmed::rc_save_instance(resident_id(), "duty_hour_log", next_inst, fields,
                                        redcap_url = redcap_url, rdm_token = rdm_token)
          if (isTRUE(res$success)) n_ok <- n_ok + 1L
          else { n_skip <- n_skip + 1L; next_inst <- next_inst - 1 }
        }
      })

      refresh(refresh() + 1)
      batch_result(list(ok = n_ok > 0, text = sprintf(
        "Confirmed %d day%s%s.", n_ok, if (n_ok == 1) "" else "s",
        if (n_skip > 0) sprintf(" (%d skipped — no Amion schedule, or the save failed)", n_skip) else "")))
    })

    observeEvent(input$batch_edit_apply, {
      rng <- input$batch_edit_range
      req(length(rng) == 2, !any(is.na(rng)))
      start_colon <- input$batch_edit_start
      end_colon   <- input$batch_edit_end
      if (is.null(start_colon) || is.null(end_colon) ||
          !nzchar(start_colon) || !nzchar(end_colon)) {
        batch_edit_result(list(ok = FALSE,
          text = "Enter both a start time and an end time first."))
        return()
      }
      hrs <- duty_hour_duration(.time_to_hhmm(start_colon), .time_to_hhmm(end_colon))
      if (is.na(hrs)) {
        batch_edit_result(list(ok = FALSE, text = "Couldn't read those start/end times."))
        return()
      }
      category <- input$batch_edit_category
      moon  <- suppressWarnings(as.numeric(input$batch_edit_moon))
      home  <- suppressWarnings(as.numeric(input$batch_edit_home))
      notes <- input$batch_edit_notes
      notes <- if (is.null(notes) || !nzchar(trimws(notes))) NA_character_ else notes

      days <- .scheduled_days(rng[1], rng[2])
      if (length(days) == 0) {
        batch_edit_result(list(ok = TRUE,
          text = "Nothing to apply — every scheduled day in that range is already saved (or off)."))
        return()
      }

      next_inst <- max(c(0, entries_r()$redcap_repeat_instance), na.rm = TRUE)
      n_ok <- 0L; n_skip <- 0L
      shiny::withProgress(message = "Applying duty hours…", value = 0, {
        for (i in seq_along(days)) {
          d <- as.Date(days[i], origin = "1970-01-01")
          shiny::incProgress(1 / length(days), detail = format(d, "%b %d"))
          next_inst <- next_inst + 1
          fields <- .dh_fields(d, category, start_colon, end_colon, round(hrs, 2),
                               if (is.na(moon)) NA else moon,
                               if (is.na(home)) NA else home,
                               notes, "Resident entered")
          res <- gmed::rc_save_instance(resident_id(), "duty_hour_log", next_inst, fields,
                                        redcap_url = redcap_url, rdm_token = rdm_token)
          if (isTRUE(res$success)) n_ok <- n_ok + 1L
          else { n_skip <- n_skip + 1L; next_inst <- next_inst - 1 }
        }
      })

      refresh(refresh() + 1)
      batch_edit_result(list(ok = n_ok > 0, text = sprintf(
        "Applied %.1fh (%s, %s–%s) to %d day%s%s.",
        round(hrs, 2), category, start_colon, end_colon,
        n_ok, if (n_ok == 1) "" else "s",
        if (n_skip > 0) sprintf(" (%d skipped — already saved, off, or the save failed)", n_skip) else "")))
    })

    output$batch_status <- renderUI({
      r <- batch_result(); if (is.null(r)) return(NULL)
      tags$p(class = paste0("mt-2 small ", if (isTRUE(r$ok)) "text-success" else "text-danger"),
             r$text)
    })

    output$batch_edit_status <- renderUI({
      r <- batch_edit_result(); if (is.null(r)) return(NULL)
      tags$p(class = paste0("mt-2 small ", if (isTRUE(r$ok)) "text-success" else "text-danger"),
             r$text)
    })
  })
}
