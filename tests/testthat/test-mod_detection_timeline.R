testServer(
  mod_detection_timeline_server,
  args = list(),
  {
    ns <- session$ns
    expect_true(inherits(ns, "function"))
    expect_true(grepl(id, ns("")))
    session_summary <- suppressWarnings(output$session_summary)
    input_status <- suppressWarnings(output$input_status)
    export_status <- suppressWarnings(output$export_status)
    expect_equal(session_summary, "No data loaded")
    expect_match(input_status, "0 database\\(s\\) selected")
    expect_match(export_status, "0 grouped rows")
  }
)

test_that("detection timeline module UI exposes the new workflow controls", {
  ui <- mod_detection_timeline_ui(id = "test")
  html <- paste(as.character(ui), collapse = "\n")

  expect_s3_class(ui, "shiny.tag.list")
  expect_match(html, "Select SQLite database\\(s\\)")
  expect_match(html, "Select WAV root folder")
  expect_match(html, "Load existing groups")
  expect_match(html, "Call type")
  expect_match(html, 'id="test-call_type_filter"')
  expect_match(html, "Export RData")
  expect_match(html, "Export acre inputs")
  expect_match(html, "Export acre script")
  expect_match(html, "timeline_plot")
  expect_match(html, "selection_map")
  expect_match(html, "selected_spectrograms")
  expect_match(html, "Previous cluster")
  expect_match(html, "Next cluster")
  expect_match(html, 'btn-sm" id="test-prev_cluster"')
  expect_match(html, 'btn-sm" id="test-next_cluster"')
  expect_match(html, 'btn-sm" id="test-prev_session"')
  expect_match(html, 'btn-sm" id="test-next_session"')
  expect_match(html, "Auto group")
  expect_match(html, "Auto group all")
  expect_match(html, "Clear all groups")
  expect_lt(regexpr("action_notes", html)[[1]], regexpr("group_selected", html)[[1]])
  expect_lt(regexpr("next_group", html)[[1]], regexpr("auto_group", html)[[1]])

  fmls <- formals(mod_detection_timeline_ui)
  expect_true("id" %in% names(fmls))
})

test_that("server-created confirmation controls use the module session namespace", {
  server_code <- paste(deparse(body(mod_detection_timeline_server)), collapse = "\n")

  expect_match(server_code, 'session\\$ns\\("confirm_clear_session_groups"\\)')
  expect_false(grepl('actionButton\\(ns\\("confirm_clear_session_groups"', server_code))
})


test_that("startup does not query events for an unrendered timeline", {
  shiny::testServer(mod_detection_timeline_server, {
    expect_null(timeline_data())
    expect_warning(session$flushReact(), NA)
    expect_equal(output$session_summary, "No data loaded")
  })
})


test_that("optional inputs follow Load data and share the optional styling", {
  html <- paste(as.character(mod_detection_timeline_ui("test")), collapse = "\n")
  expect_lt(regexpr('id="test-load_data"', html)[1], regexpr('id="test-existing_groups"', html)[1])
  expect_lt(regexpr('id="test-existing_groups"', html)[1], regexpr('id="test-recorder_locations_input"', html)[1])
  expect_match(html, 'class="optional-input"')
})

test_that("bout and individual actions preserve children across sessions", {
  shiny::testServer(mod_detection_timeline_server, {
    dat <- data.frame(rec_id = letters[1:5], mic_id = letters[1:5],
      toa = as.POSIXct("2026-01-01", tz = "UTC") + 1:5, cluster_id = "01",
      session_id = c(1L, 1L, 1L, 2L, 2L), detection_id = 1:5, Duration = 2)
    timeline_data(dat)
    cluster_ids_data("01")
    sessions_data(data.frame(cluster_id = "01", session_id = 1:2,
      real_start = dat$toa[c(1, 4)], real_stop = dat$toa[c(3, 5)], n_detections = c(3, 2)))
    gm <- format_group_membership_rows(dat, group_id = 1L)
    gm$group_ID <- c(1L, 1L, 2L, 3L, 3L)
    group_membership(gm)
    session$setInputs(group_level = "Bout")
    action_selected_rec_ids(c("a", "c"))
    expect_equal(expanded_ids(), letters[1:3])
    session$setInputs(group_selected = 1)
    session$setInputs(next_session = 1)
    action_selected_rec_ids("e")
    session$setInputs(group_selected = 2)
    expect_equal(members()$bout_ID, c(1L, 1L, 1L, 2L, 2L))
    session$setInputs(group_level = "Individual")
    action_selected_rec_ids("d")
    session$setInputs(prev_session = 1)
    expect_equal(expanded_ids(), c("d", "e"))
    action_selected_rec_ids(c("d", "b"))
    session$setInputs(group_selected = 3)
    expect_equal(members()$individual_ID, rep(1L, 5))
    restored <- import_group_membership(export_grouped_detections(members(), dat), dat)
    expect_equal(restored$bout_focal, letters[1:5] %in% c("a", "c", "e"))
    expect_equal(restored$individual_focal, letters[1:5] %in% c("b", "d"))
    session$setInputs(confirm_clear_session_groups = 1)
    expect_true(all(is.na(members()$individual_ID)))
    expect_equal(members()$bout_ID, restored$bout_ID)
    session$setInputs(group_level = "Bout")
    action_selected_rec_ids("b")
    session$setInputs(ungroup_selected = 1)
    expect_equal(members()$bout_ID, c(NA, NA, NA, 2L, 2L))
    expect_identical(members()$group_ID, gm$group_ID)
  })
})
