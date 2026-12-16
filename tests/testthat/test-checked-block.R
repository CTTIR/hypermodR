spectral_fixture <- function() {
  d <- c(2L, 3L, 2L, 2L)
  list(
    values = array(seq_len(prod(d)), d),
    valid = array(TRUE, d),
    spatial = array(TRUE, d[c(1, 2, 4)]),
    band_valid = matrix(TRUE, 2, 2),
    quality = array(NA_integer_, d[c(1, 2, 4)]),
    frames = data.frame(
      frame_id = c("f1", "f2"),
      slot = c(1L, 46L),
      sequence_id = "s",
      acquisition_id = "a",
      time = c(0, 2),
      capture_tick = c("5000", "7000"),
      clock_id = "A",
      segment = 1L,
      timing_quality = "ordered"
    ),
    bands = data.frame(native_index = c(18, 41), wavelength = c(540, 670)),
    geometry = list(origin = c(3, 5), transform = diag(3)),
    quantity = list(
      domain = "reflectance",
      unit = "fraction",
      gain = 1,
      offset = 0,
      applied = TRUE
    ),
    provenance = list(
      source_sha256 = strrep("a", 64),
      interpretation = "v1",
      product = "stored"
    )
  )
}
test_that("a portable block retains original slot, chronology and validity", {
  b <- spectral_fixture()
  b$valid[1, 1, 1, 2] <- NA
  b$frames$vendor_id <- NA_character_
  x <- hm_from_hv_block(b)
  z <- hm_read_block(x, list(frame_id = c("f2", "f1"), bands = 1L))
  expect_identical(z$frames$slot, c(46L, 1L))
  expect_identical(z$frames$time, c(2, 0))
  expect_true(is.na(z$qc$valid[1, 1, 1, 1]))
  expect_identical(z$values[1, 1, 1, 1], as.numeric(b$values[1, 1, 1, 2]))
  expect_true(all(z$observations$source_sha256 == b$provenance$source_sha256))
  b$frames$slot <- 1L
  expect_error(hm_from_hv_block(b), "slots")
})

test_that("independent clocks and labelled windows preserve causality", {
  f <- data.frame(
    frame_id = paste0("f", 1:4),
    sequence_id = "session",
    acquisition_id = rep(c("a", "b"), each = 2),
    time = c(0, 1, 0, 1)
  )
  obs <- data.frame(
    observation_id = f$frame_id,
    image_id = f$frame_id,
    acquisition_id = f$acquisition_id,
    frame_id = f$frame_id
  )
  x <- hm_portable_sequence(
    rep(list(array(1:8, c(2, 2, 2))), 4),
    f,
    obs,
    data.frame(wavelength = c(600, 680)),
    list(origin = c(0, 0), transform = diag(3))
  )
  expect_length(x@provenance$timing_quality$reversed, 0)
  expect_length(x@provenance$timing_quality$duplicate, 0)
  t <- hm_task("y", "regression", "image", "image_id")
  expect_error(hm_split(x, t, "grouped", folds = 2L), "independent")
  obs$timestamp <- 1:4
  obs$label_end <- c(1, 5, 3, 4)
  z <- hm_split(obs, t, "temporal", cutoff = 3)
  expect_identical(z$train, 1L)
  obs$feature_end <- 2:5
  expect_error(hm_split(obs, t, "temporal", cutoff = 3), "future")
})

test_that("temporal reference catalogue enforces ordered sequence inputs", {
  expect_length(hm_models(backend = "python_temporal_cpu"), 7L)
  d <- data.frame(sequence_id = c("a", "a"), timestamp = c(1, 1))
  expect_error(.hm_temporal_input(matrix(1:4, 2), d), "ordered")
  d$timestamp <- 1:2
  d$feature_end <- c(1, 3)
  expect_error(.hm_temporal_input(matrix(1:4, 2), d), "Future")
})

test_that("a lazy reader preserves lineage, selection and close semantics", {
  b <- spectral_fixture()
  desc <- structure(list(
    frames = b$frames, bands = b$bands, shape = dim(b$values),
    source_sha256 = b$provenance$source_sha256, interpretation = "v1",
    quantity = b$quantity, backend = "memory"
  ), class = "hv_sequence")
  closed <- 0L
  api <- list(
    hv_validate = function(x) identical(x, desc),
    hv_source = function(path) desc,
    hv_open = function(x, resolver) {
      expect_identical(x$interpretation, desc$interpretation)
      x
    },
    hv_close = function(h) closed <<- closed + 1L,
    hv_read_block = function(h, slots, rows, cols, bands, budget_bytes, ...) {
      expect_identical(slots, b$frames$slot)
      expect_equal(rows, 1:2)
      expect_equal(cols, 1:3)
      expect_equal(bands, 1:2)
      expect_gt(budget_bytes, length(b$values))
      b
    }
  )
  local_mocked_bindings(
    .hm_require = function(package) invisible(TRUE),
    .hm_reader_api = function(package, symbol) api[[symbol]]
  )
  x <- hm_as_dataset(desc, list(values = "physical"))
  expect_identical(x@provenance$radiometric_unit, "fraction")
  z <- hm_read_block(x)
  expect_equal(as.vector(z$values), as.vector(b$values))
  expect_identical(z$frames$slot, c(1L, 46L))
  expect_identical(z$geometry$source_dimensions, c(2L, 3L))
  expect_equal(nchar(hm_cache_key(x)), 64L)
  expect_equal(closed, 2L)
  expect_error(hm_as_dataset(desc, list(space = "display")), "storage")
  x@provenance$hv_source$interpretation <- "changed"
  expect_error(.hm_hv_open(x), class = "hm_source_error")
  desc$backend <- "cuvis"
  expect_error(hm_as_dataset(desc), "resolver")
  f <- withr::local_tempfile()
  writeLines("portable", f)
  session <- structure(list(path = f), class = "cuvis_session")
  restored <- hm_as_dataset(session)
  expect_identical(restored@provenance$hv_resolver, f)
  expect_identical(restored@provenance$radiometric_unit, "native")
})

test_that("stored slot adapters verify source selection and frame flags", {
  f <- withr::local_tempfile()
  writeLines("session fixture", f)
  m <- structure(list(
    session_path = f, item_type = "all_frames", index = 4L
  ), class = "cuvis_measurement")
  profile <- list(rows = 4:5, cols = 8:10, bands = 1:2)
  a <- array(1:12, c(2, 3, 2))
  q <- matrix(c(24L, rep(0L, 5)), 2, 3)
  api <- list(
    cuvis_session = identity,
    cuvis_session_info = function(s) list(slots = 4L, frames = 3L),
    cuvis_get_cube = function(x, ...) a,
    cuvis_read_slot = function(session, slot, ...) {
      expect_identical(session, f)
      expect_identical(slot, 4L)
      list(
        status = "ok", values = a, wavelengths = c(540, 680),
        provenance = list(mode = "stored"), frame_flags = 2L, quality = q,
        after = list(capture_time = 5000)
      )
    }
  )
  local_mocked_bindings(
    .hm_require = function(package) invisible(TRUE),
    .hm_reader_api = function(package, symbol) api[[symbol]]
  )
  expect_error(hm_as_dataset(m, list(rows = NULL, cols = 8:10, bands = 1:2)),
               "bounded")
  z <- hm_as_dataset(m, profile)
  expect_identical(z@provenance$frame_flags, 2L)
  expect_identical(z@provenance$quality, q)
  expect_error(hm_pool(z), "eligible")
  expect_identical(z@provenance$spatial_masks[[1]], q == 0L)
  expect_equal(z@geometry$origin, c(7, 3))
  expect_identical(z@sources[[1]], a)
  api$cuvis_get_cube <- function(...) a + 1
  expect_error(hm_as_dataset(m, profile), class = "hm_source_error")
  m$item_type <- "no_gaps"
  expect_error(hm_as_dataset(m, profile), "slot")
  m$item_type <- "all_frames"
  profile$rows <- c(1L, 3L)
  expect_error(hm_as_dataset(m, profile), "Contiguous")
  profile$rows <- 1:2
  withr::local_options(hypermodR.block_bytes = 16L)
  expect_error(hm_as_dataset(m, profile), class = "hm_resource_error")
})

test_that("native scans verify the final short tile before binding", {
  f <- withr::local_tempfile()
  writeLines("native", f)
  values <- array(1:132, c(2, 33, 2))
  x <- list(
    cube = values, wavelengths = c(550, 690), metadata = list(),
    references = list(), timestamp = "unknown", path = f
  )
  p <- structure(list(
    contract = "tivita-layout-v1", height = 2, width = 33,
    bands = 2L, wavelengths = c(550, 690)
  ), class = "tivis_profile")
  local_mocked_bindings(
    .hm_require = function(package) invisible(TRUE),
    .hm_reader_api = function(package, symbol) {
      function(path, cols, profile, space) {
        expect_identical(space, "storage")
        list(data = values[, cols, , drop = FALSE])
      }
    }
  )
  z <- hm_from_tivis(x, p)
  expect_identical(z@sources[[1]], values)
  expect_identical(
    z@observations$source_sha256, digest::digest(file = f, algo = "sha256")
  )
  wrong <- data.frame(source_sha256 = strrep("d", 64))
  expect_error(hm_from_tivis(x, p, observations = wrong), "Conflicting")
  x$cube[2, 33, 1] <- 10L
  expect_error(hm_from_tivis(x, p), class = "hm_source_error")
  p$width <- 32
  expect_error(hm_from_tivis(x, p), class = "hm_source_error")
})

test_that("temporal requests keep group boundaries and reject stale state", {
  skip_if_not_installed("processx")
  obs <- data.frame(
    sequence_id = c("a", "a", "b", "b"), timestamp = c(10, 12, 9, 15)
  )
  features <- matrix(1:8, 4)
  task <- hm_task("y", "temporal", "sequence", "subject_id")
  spec <- hm_temporal_model("gru", task, list(epochs = 2L))
  params <- spec$parameters
  model <- spec$model_id
  run <- function(parameters = params) {
    .hm_fit_engine(model, features, 1:4, task, parameters,
                   list(observations = obs))
  }
  withr::local_options(hypermodR.temporal_python = tempfile())
  expect_error(run(), class = "hm_capability_error")
  withr::local_options(hypermodR.temporal_python = file.path(R.home(), "bin",
    if (.Platform$OS.type == "windows") "R.exe" else "R"
  ))
  failed <- FALSE
  wd_seen <- character()
  local_mocked_bindings(
    run = function(command, args, wd, timeout, error_on_status) {
      wd_seen <<- c(wd_seen, wd)
      expect_identical(args[1:2], c("-I", "-B"))
      expect_true(file.exists(args[3]))
      request <- jsonlite::read_json(args[4], simplifyVector = FALSE)
      expect_identical(request$family, "gru")
      expect_equal(unlist(request$groups[[2]]$elapsed), c(0, 6))
      if (failed) return(list(status = 1L))
      if (request$operation == "fit") {
        expect_equal(request$epochs, 2)
        out <- list(state = list(weight = 1), torch = "fixture", loss = .01)
      } else {
        expect_identical(request$version, "fixture")
        expect_equal(request$state$weight, 1)
        out <- list(values = c(3, 5, 6, 8))
      }
      jsonlite::write_json(out, args[5], auto_unbox = TRUE)
      list(status = 0L)
    },
    .package = "processx"
  )
  fit <- run()
  expect_false(fit$scientific_qualification)
  expect_equal(.hm_predict_temporal(fit, features, obs), c(3, 5, 6, 8))
  fit$temporal_state$weight <- 2
  expect_error(.hm_predict_temporal(fit, features, obs), "Changed")
  failed <- TRUE
  expect_error(run(), class = "hm_backend_error")
  expect_false(any(dir.exists(wd_seen)))
  params$epochs <- -1
  expect_error(run(), "optimizer")
  params$causal <- FALSE
  expect_error(run(), "Unsupported")
  expect_error(.hm_temporal_input(features, obs[1:2, ]), "bounded")
  obs$timing_quality <- "duplicate"
  expect_error(.hm_temporal_input(features, obs), "timing")
})

test_that("optional reader resolution rejects unavailable symbols", {
  expect_identical(.hm_reader_api("stats", "median"), stats::median)
  expect_error(
    .hm_reader_api("stats", "tivis_read_window"),
    class = "hm_dependency_error"
  )
})

test_that("a local block keeps its native origin and unknown bands", {
  b <- spectral_fixture()
  b$geometry$rows <- 6:7
  b$geometry$cols <- 4:6
  b$bands$wavelength[1L] <- NA_real_
  class(b) <- "hv_block"
  z <- hm_as_dataset(b)
  expect_equal(z@geometry$origin, c(0, 0))
  expect_equal(z@geometry$native_origin, c(3, 5))
  expect_equal(z@bands$availability, c("unavailable", "declared"))
  expect_true(.hm_plain(z))
  expect_error(hm_cache_key(z, list(e = new.env())), "live handles")
  z@provenance$reader <- new.env()
  expect_false(.hm_plain(z))
  expect_error(hm_cache_key(z), "live handles")
})

test_that("invalid spatial and observation evidence blocks model input", {
  b <- spectral_fixture()
  obs <- data.frame(frame_id = "f1")
  for (field in c("sequence_id", "acquisition_id", "source_sha256")) {
    obs[[field]] <- "foreign"
    expect_error(hm_from_hv_block(b, obs), "Conflicting")
    obs[[field]] <- NULL
  }
  obs$frame_id <- "f3"
  expect_error(hm_from_hv_block(b, obs), "Unknown observation")
  b$geometry$transform <- NULL
  expect_error(hm_from_hv_block(b), "regular spatial")
  b$valid <- NULL
  expect_error(hm_from_hv_block(b), "dimensions")
  expect_error(.hm_table(list()), "data.frame")
  expect_error(.hm_source(list(reader = "rds", dim = c(1, 0, 2))), "Source")
})

test_that("temporal windows enforce causal intervals before splitting", {
  d <- data.frame(subject_id = letters[1:4], timestamp = 1:4)
  d$observation_id <- letters[1:4]
  t <- hm_task("y", "regression", "image", "subject_id")
  split_at <- function(...) {
    hm_split(data.frame(d, ...), t, "temporal", cutoff = 3)
  }
  expect_error(split_at(prediction_at = 0:3), "mismatch")
  expect_error(split_at(label_end = NA_real_), "Invalid temporal")
  expect_error(split_at(feature_start = 1:4, feature_end = 0:3), "Invalid")
  expect_error(split_at(label_end = 1:4, label_available_at = 0:3), "Invalid")
  z <- split_at(prediction_at = 1:4, label_available_at = 2:5)
  expect_identical(z$train, 1L)
  expect_identical(z$test, 3:4)
})

test_that("pooling intersects support only for requested bands and frames", {
  b <- spectral_fixture()
  b$valid[1, 1, 1, 1] <- NA
  b$valid[2, 1, 1, 1] <- FALSE
  b$band_valid[2, 1] <- NA
  b$frames$frame_flags <- c(0L, 80L)
  b$valid[, , , 2] <- NA
  x <- hm_from_hv_block(b)
  expect_false(any(hm_read_block(x)$valid))
  expect_error(hm_pool(x), "eligible")
  z <- hm_pool(x, selection = list(bands = 1L))
  expect_equal(z$provenance$eligible_pixels, 4)
  expect_equal(as.vector(z$values), mean(3:6))
  expect_identical(z$provenance$frames$frame_flags, c(0L, 80L))
  expect_true(is.na(hm_read_block(x)$qc$valid[1, 1, 1, 1]))
})


native_fixture <- function(b) {
  b$provenance$policy <- "native"
  b$provenance$support <- list(scope = "native", calibrated = FALSE,
                               rule = "native-v1")
  b$frames$support_scope <- "native"
  b$quantity <- list(domain = "unknown", unit = "native", gain = NA_real_,
                     offset = NA_real_, applied = FALSE)
  f <- b$frames
  b$provenance$support_digest <- digest::digest(list(
    b$provenance$product, f$support_reason, f$frame_flags, f$slot, f$time,
    b$quality, b$valid, b$spatial, b$band_valid
  ), algo = "sha256", serializeVersion = 2L)
  b
}

test_that("conditional support cannot be relabelled as physical", {
  b <- spectral_fixture()
  b$provenance$policy <- "native"
  b$provenance$support <- list(scope = "native", calibrated = FALSE)
  b$frames$support_scope <- "native"
  expect_error(hm_from_hv_block(b), "native")
  b$frames$frame_flags <- 80L
  b$frames$support_reason <- "conditional"
  b <- native_fixture(b)
  changed <- b
  changed$valid[1, 1, 1, 1] <- FALSE
  expect_error(hm_from_hv_block(changed), "native")
  x <- hm_from_hv_block(b)
  expect_equal(hm_pool(x)$provenance$eligible_pixels, 12)
  skip_if_not_installed("hyperspectR")
  a <- hm_as_hsi_cube(x, "a", "f1")
  expect_identical(a$metadata$processing_mode, "native")
  expect_identical(a$metadata$frame_flags, 80L)
  expect_identical(a$metadata$hypermodR$product$support, b$provenance$support)
  b <- spectral_fixture()
  b$frames$frame_flags <- 0L
  b$quantity$unit <- "fraction"
  b$quantity$applied <- TRUE
  y <- hm_as_hsi_cube(hm_from_hv_block(b), "a", "f2")
  expect_identical(y$metadata$processing_mode, "reflectance")
  expect_identical(y$metadata$value_unit, "fraction")
  expect_true(y$metadata$scale_applied)
  expect_identical(y$metadata$encoding, "fraction")
  if ("hs_physical" %in% getNamespaceExports("hyperspectR")) {
    physical <- getExportedValue("hyperspectR", "hs_physical")
    expect_identical(physical(y)$data, y$data)
  }
})

test_that("lazy selection retains support scope and frame warnings", {
  b <- spectral_fixture()
  desc <- structure(list(
    frames = b$frames, bands = b$bands, shape = dim(b$values),
    source_sha256 = b$provenance$source_sha256, interpretation = "v1",
    quantity = b$quantity, backend = "memory"
  ), class = "hv_sequence")
  b$frames$support_scope <- "native"
  b$frames$support_reason <- c("unverified", "flagged")
  b$frames$frame_flags <- c(0L, 80L)
  b <- native_fixture(b)
  api <- list(
    hv_validate = function(x) TRUE, hv_open = function(x, resolver) x,
    hv_close = function(h) NULL,
    hv_read_block = function(h, policy, ...) {
      expect_identical(policy, "native")
      b
    }
  )
  local_mocked_bindings(
    .hm_require = function(package) invisible(TRUE),
    .hm_reader_api = function(package, symbol) api[[symbol]]
  )
  expect_error(
    hm_as_dataset(desc, list(policy = "native", values = "physical")),
    "native"
  )
  z <- hm_read_block(hm_as_dataset(desc, list(policy = "native")))
  expect_identical(z$frames$support_scope, b$frames$support_scope)
  expect_identical(z$frames$support_reason, b$frames$support_reason)
  expect_identical(z$frames$frame_flags, b$frames$frame_flags)
})

test_that("a static Cubert import cannot bypass strict model support", {
  skip_if_not_installed("hyperspectR")
  a <- hyperspectR::hsi_cube(
    array(1:4, c(1, 2, 2)), c(500, 600),
    metadata = list(source = "Cubert", frame_flags = 0L)
  )
  expect_error(hm_pool(hm_as_dataset(a)), "eligible")
  a$metadata$native_quality <- matrix(c(24L, 0L), 1)
  expect_equal(as.vector(hm_pool(hm_as_dataset(a))$values), c(2, 4))
  a$metadata$frame_flags <- 80L
  expect_error(hm_pool(hm_as_dataset(a)), "eligible")
})

test_that("a reprocessed Cubert measurement retains source warnings", {
  skip_if_not_installed("hyperspectR")
  a <- hyperspectR::hsi_cube(
    array(1:4, c(1, 2, 2)), c(500, 600),
    metadata = list(source = "Cubert", frame_flags = 0L, stored_flags = 2L,
                    native_quality = matrix(0L, 1, 2))
  )
  expect_error(hm_pool(hm_as_dataset(a)), "eligible")
})

test_that("original and processed quality jointly restrict static import", {
  skip_if_not_installed("hyperspectR")
  a <- hyperspectR::hsi_cube(
    array(1:6, c(1, 3, 2)), c(500, 600),
    metadata = list(source = "Cubert", frame_flags = 0L, stored_flags = 0L,
                    native_quality = matrix(c(0L, 24L, 0L), 1),
                    stored_quality = matrix(c(24L, 0L, 0L), 1))
  )
  expect_equal(as.vector(hm_pool(hm_as_dataset(a))$values), c(3, 6))
})

test_that("a derived grid keeps the selected original quality plane", {
  b <- spectral_fixture()
  b$stored_quality <- array(0L, dim(b$quality))
  b$stored_quality[1, 2, 2] <- 24L
  x <- hm_from_hv_block(b)
  z <- hm_read_block(x, list(frame_id = "f2", rows = 1L, cols = 2L))
  expect_identical(z$qc$stored_quality, array(24L, c(1, 1, 1)))
  expect_false(z$valid[1])
  skip_if_not_installed("hyperspectR")
  a <- hm_as_hsi_cube(x, "a", "f2")
  expect_identical(a$metadata$stored_quality, b$stored_quality[, , 2])
  b$stored_quality <- matrix(0L, 2, 3)
  expect_error(hm_from_hv_block(b), "quality")
})

test_that("reference uncertainty follows verified samples only", {
  b <- spectral_fixture()
  u <- array(seq_along(b$values) / 100, dim(b$values))
  b$uncertainty <- u
  b$provenance$calibration <- list(id = "test")
  b$frames$calibration_id <- "test"
  b$frames$frame_flags <- NA_integer_
  local_mocked_bindings(
    .hm_reference_validator = function() function(x) identical(x, b)
  )
  x <- hm_from_hv_block(b)
  z <- hm_read_block(x, list(frame_id = c("f2", "f1"), bands = 2L))
  expect_identical(z$qc$uncertainty, u[, , 2, 2:1, drop = FALSE])
  expect_true(all(is.na(z$frames$frame_flags)))
  if (requireNamespace("hyperspectR", quietly = TRUE)) {
    cube <- hm_as_hsi_cube(x, "a", "f2")
    expect_identical(
      cube$metadata$hypermodR$hv_qc$uncertainty,
      u[, , , 2, drop = FALSE]
    )
    expect_true(is.na(cube$metadata$frame_flags))
    ref <- b
    ref$provenance$backend <- "tivita"
    ref$provenance$policy <- "strict"
    ref$provenance$calibration <- list(
      contract = "reference-v1", reference_id = "test"
    )
    local_mocked_bindings(
      .hm_reference_validator = function() function(x) identical(x, ref)
    )
    cube <- hm_as_hsi_cube(hm_from_hv_block(ref), "a", "f2")
    expect_true(is.na(cube$metadata$hypermodR$frame_index$frame_flags))
    expect_null(cube$metadata$frame_flags)
    if ("hs_physical" %in% getNamespaceExports("hyperspectR")) {
      physical <- getExportedValue("hyperspectR", "hs_physical")
      expect_identical(physical(cube)$data, cube$data)
    }
    expect_identical(
      cube$metadata$hypermodR$hv_qc$uncertainty,
      u[, , , 2, drop = FALSE]
    )
  }
  a <- b
  a$uncertainty[1] <- 42
  expect_error(hm_from_hv_block(a), "calibration")
  a <- spectral_fixture()
  a$frames$calibration_id <- "partial"
  expect_error(hm_from_hv_block(a), "calibration")
  a <- spectral_fixture()
  a$provenance$calibration <- list()
  expect_error(hm_from_hv_block(a), "calibration")
  a <- spectral_fixture()
  a$uncertainty <- u
  expect_error(hm_from_hv_block(a), "calibration")
})

test_that("the observation receipt is verified before model conversion", {
  b <- spectral_fixture()
  b$provenance$observation_sha256 <- strrep("d", 64)
  local_mocked_bindings(
    .hm_require = function(package) invisible(TRUE),
    .hm_reader_api = function(package, symbol) {
      expect_identical(symbol, "hv_validate_block")
      function(x) identical(x, b)
    }
  )
  expect_s4_class(hm_from_hv_block(b), "HMSequence")
  a <- b
  a$values[1] <- 999
  expect_error(hm_from_hv_block(a), "receipt")
  a <- b
  a$bands$wavelength[1] <- 511
  expect_error(hm_from_hv_block(a), "receipt")
})
