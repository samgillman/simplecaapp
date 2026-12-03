source(file.path(repo_root, "R", "mod_in_vitro.R"))

test_that("a Fiji Step 4 export reproduces Fiji calls and denominators in the Shiny analysis bundle", {
  library(shiny)
  fixtures <- file.path(repo_root, "tests", "fixtures", "response-protocols")
  path <- file.path(fixtures, "fiji-step4-whole-trace.json")
  raw <- read.csv(file.path(fixtures, "golden-traces.csv"))
  # A quiet baseline followed by a noisy trace. The baseline-only rule would
  # accept the early rise under both primary windows.
  after <- raw$Time >= 5
  raw$Flat[after] <- rep(c(.2, -.2), length.out = sum(after))
  raw$Flat[raw$Time == 5.5] <- .2
  raw[-1] <- lapply(raw[-1], function(y) 100 * (1 + y))
  raw$InvalidF0 <- 0
  files <- data.frame(name = c("Field-A.csv", "Field-B.csv"), datapath = c("a", "b"))
  state <- build_processed_state(files, list(baseline_frames = c(1, 4)),
    read_fun = function(path) data.table::as.data.table(raw))
  state$group_meta$unit_id <- c("unit-a", "unit-b")
  rv <- do.call(reactiveValues, state[processed_state_fields])
  output_dir <- tempfile()
  dir.create(output_dir)
  on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)

  # testServer has no browser. Return the form values sent by the upload handler,
  # converting numeric-widget strings as the Shiny input bindings do.
  client <- MockShinySession$new()
  updates <- new.env(parent = emptyenv())
  client$sendInputMessage <- function(inputId, message) {
    if (!is.null(message$value)) updates[[inputId]] <- message$value
  }
  testServer(mod_in_vitro_server, args = list(rv = rv), session = client, {
    session$setInputs(import_protocol = list(name = basename(path), datapath = path))
    estimator <- "larger_of_baseline_sd_and_trace_noise"
    expect_identical(updates$sd_estimator, estimator)
    expect_true(updates$control)
    inputs <- as.list(updates)
    numeric_inputs <- c("start", "end", "baseline", "onset", "baseline_end", "floor", "noise", "frames",
      "duration_s", "min_baseline_samples", "noise_floor", "expected_interval_s",
      "control_start", "control_end", "control_onset", "control_baseline_end", "control_baseline")
    inputs[numeric_inputs] <- lapply(inputs[numeric_inputs], function(value) {
      if (identical(value, "NA")) NA_real_ else as.numeric(value)
    })
    do.call(session$setInputs, inputs)
    expect_null(protocol_error())
    session$setInputs(apply_protocol = 1)
    expect_true(applied_ready(), info = analysis_message())
    zip <- file.path(output_dir, "bundle.zip")
    write_analysis_bundle(zip)
    utils::unzip(zip, exdir = output_dir)

    # Reference values come from Fiji's independent Step 4 run, including the
    # half-second difference between the primary response windows in A and B.
    hash <- "5218dce55db2b031caf3a651083d8abe"
    manifest <- jsonlite::fromJSON(file.path(output_dir, "analysis_manifest.json"))
    expect_identical(manifest$engine_version, "2.1.0")
    expect_identical(manifest$noise_estimator, estimator)
    expect_identical(manifest$protocol_hash, hash)
    protocol <- responder_import_protocol(file.path(output_dir, "response_protocol.json"))
    expect_identical(responder_protocol_hash(protocol), hash)
    calls <- read.csv(file.path(output_dir, "calls.csv"))
    expect_equal(unique(calls$Protocol_hash), hash)
    expect_equal(unique(calls$SD_estimator), estimator)
    expect_equal(unique(calls$Applied_protocol_hash[calls$Field == "Field-A"]), "828c1cfe07248e17f63d121322dca87d")
    expect_equal(unique(calls$Applied_protocol_hash[calls$Field == "Field-B"]), "c1154f032eb432d5a76634a6117570a5")
    expect_setequal(calls$Field[calls$Role == "Stimulus" & calls$Cell == "Brief" & calls$Status == "Responded"], "Field-A")
    expect_true(all(calls$Status[calls$Cell == "InvalidF0"] == "Excluded"))
    expect_true(all(calls$Status[calls$Cell == "Missing" & calls$Role == "Stimulus"] == "Unscorable"))

    noisy <- calls[calls$Cell == "Flat", ]
    expect_equal(nrow(noisy), 4L)
    expect_equal(unique(noisy$Status), "Did not respond")
    expect_equal(unique(noisy$Noise_source), "Whole-trace noise")
    expect_equal(noisy$Threshold_increase, rep(1.25802781654461, 4), tolerance = 1e-10)
    expect_equal(noisy$Whole_trace_noise_samples, rep(30, 4))

    counts <- read.csv(file.path(output_dir, "counts.csv"))
    for (field in c("Field-A", "Field-B")) {
      rows <- counts[counts$Field == field, ]
      expect_equal(rows$Population, c("Cells in field", "Cells in field", "Ionomycin-positive cells"))
      expect_equal(rows$Stimulus, c("Capsaicin", "Ionomycin", "Capsaicin"))
      expect_equal(rows$Responded, if (field == "Field-A") c(2, 4, 2) else c(1, 4, 1))
      expect_equal(rows$Evaluable, c(4, 5, 3))
    }
  })
})
