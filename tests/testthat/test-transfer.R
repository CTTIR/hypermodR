transfer_fixture <- function() {
  obs <- data.frame(
    observation_id = letters[1:9],
    subject_id = paste0("s", c(1, 1, 2, 1, 2, 3, 3, 4, 5)),
    y = c("a", "a", "a", "b", "b", "a", "b", "a", "b")
  )
  d <- hm_dataset(matrix(c(0, 0, 2, 10, 12, 1, 12, 3, 6)), obs,
                  data.frame(wavelength = 700))
  z <- hm_dataset(matrix(c(5, 6, 11, -6)),
                  data.frame(observation_id = letters[10:13],
                             subject_id = rep("s6", 4)),
                  data.frame(wavelength = 700))
  task <- hm_task("y", "classification", "spectrum", "subject_id")
  list(data = d, task = task, calibration = letters[6:9], test = z)
}

test_that("component means, maxima, ties and withheld rows agree by hand", {
  d <- transfer_fixture()
  fit <- hm_transfer_fit(d$data, d$task, d$calibration, alpha = .25)
  expect_equal(as.numeric(fit$centres), c(1, 11))
  expect_equal(as.numeric(fit$root), 1)
  expect_equal(sort(unname(fit$scores)), c(1, 4, 25))
  expect_equal(fit$threshold, 25)
  pred <- hm_predict(fit, d$test)
  expect_s3_class(pred, "hm_prediction")
  expect_identical(pred$observation_id, letters[10:13])
  expect_identical(pred$values, c("a", "a", "b", "a"))
  expect_identical(pred$retained_label, c("a", NA, "b", NA))
  expect_identical(pred$decision, c("single", "multiple", "single", "empty"))
  expect_identical(pred$abstain, c(FALSE, TRUE, FALSE, TRUE))
  expect_equal(unname(pred$distance), cbind(c(16, 25, 100, 49),
                                            c(36, 25, 0, 289)))
  expect_identical(pred$set, pred$distance <= 25)
  expect_identical(colnames(pred$set), c("a", "b"))
  expect_identical(rownames(pred$set), pred$observation_id)
  expect_null(pred$probabilities)
  few <- hm_transfer_fit(d$data, d$task, d$calibration, alpha = .1)
  expect_identical(few$threshold, Inf)
  expect_true(all(hm_predict(few, d$test)$abstain))
})

test_that("source roles follow connected components and explicit aliases", {
  d <- transfer_fixture()
  fit <- hm_transfer_fit(d$data, d$task, d$calibration)
  expect_error(hm_transfer_fit(d$data, d$task, letters[7:9]),
               class = "hm_split_error")
  link <- data.frame(field = "subject_id", left = "s1", right = "s3")
  expect_error(hm_transfer_fit(d$data, d$task, d$calibration, aliases = link),
               class = "hm_split_error")
  link$right <- "s6"
  expect_error(hm_predict(fit, d$test, aliases = link),
               class = "hm_split_error")
  d$test@observations$subject_id <- "s4"
  expect_error(hm_predict(fit, d$test), class = "hm_split_error")
  d$data@observations$y[7] <- "c"
  expect_error(hm_transfer_fit(d$data, d$task, d$calibration),
               class = "hm_error")
})

test_that("distance fitting is isolated from calibration and target changes", {
  d <- transfer_fixture()
  fit <- hm_transfer_fit(d$data, d$task, d$calibration, alpha = .25)
  d$data@sources[[1]][8, 1] <- 70
  altered <- hm_transfer_fit(d$data, d$task, d$calibration, alpha = .25)
  expect_identical(fit$centres, altered$centres)
  expect_identical(fit$root, altered$root)
  expect_gt(altered$threshold, fit$threshold)
  before <- hm_predict(fit, d$test)
  d$test@observations$y <- "concealed"
  d$test@sources[[1]][4, 1] <- 800
  after <- hm_predict(fit, d$test)
  expect_identical(before$distance[1:3, ], after$distance[1:3, ])
  single <- hm_spectra(d$test, list(observation_id = "j"))
  expect_equal(hm_predict(fit, single)$distance,
               before$distance[1, , drop = FALSE])
  fit$threshold <- 2
  expect_error(hm_predict(fit, d$test), class = "hm_integrity_error")
})

test_that("transfer rejects incompatible spectra, units and controls", {
  d <- transfer_fixture()
  fit <- hm_transfer_fit(d$data, d$task, d$calibration)
  for (bad in list(0, -1, NA_real_, Inf, .1 + 1, matrix(.5), c(.1, .2))) {
    expect_error(hm_transfer_fit(d$data, d$task, d$calibration, alpha = bad),
                 class = "hm_error")
    expect_error(hm_transfer_fit(d$data, d$task, d$calibration,
                                 shrinkage = bad), class = "hm_error")
  }
  for (bad in list(NULL, "absent", letters[1:9], c("g", "g"), TRUE)) {
    expect_error(hm_transfer_fit(d$data, d$task, bad), class = "hm_error")
  }
  expect_error(hm_transfer_fit(d$data, d$task, d$calibration, snv = TRUE),
               class = "hm_error")
  z <- d$test
  z@bands$wavelength <- 701
  expect_error(hm_predict(fit, z), class = "hm_band_mismatch")
  z <- d$test
  z@provenance$radiometric_unit <- "reflectance"
  expect_error(hm_predict(fit, z), class = "hm_radiometric_mismatch")
  z <- d$test
  z@sources[[1]][1, 1] <- Inf
  expect_error(hm_predict(fit, z), class = "hm_error")
  z <- d$test
  z@bands$valid <- NA
  expect_error(hm_predict(fit, z), class = "hm_error")
  z <- d$test
  z@observations$acquisition_id <- "new"
  expect_error(hm_predict(fit, z), class = "hm_split_error")
})

test_that("row SNV is invariant to positive gain and additive offset", {
  d <- hm_example()
  task <- hm_task("class", "classification", "spectrum", "subject_id")
  all_ids <- d@observations$observation_id
  tr <- hm_spectra(d, list(observation_id = all_ids[1:80]))
  ids <- tr$observations$observation_id[49:80]
  fit <- hm_transfer_fit(tr, task, ids, alpha = .2, snv = TRUE)
  z <- hm_spectra(d, list(observation_id = all_ids[81:96]))
  initial <- hm_predict(fit, z)
  z$values <- z$values * seq_len(16) + 1
  changed <- hm_predict(fit, z)
  expect_equal(changed$distance, initial$distance, tolerance = 1e-10)
  expect_identical(changed$set, initial$set)
  expect_s3_class(hm_evaluate(initial, z$observations), "hm_evaluation")
})

test_that("retention, set inclusion and risk use distinct denominators", {
  d <- transfer_fixture()
  fit <- hm_transfer_fit(d$data, d$task, d$calibration, alpha = .25)
  d$test@observations$subject_id <- c("s6", "s6", "s7", "s8")
  d$test@observations$y <- c("a", "b", "a", "b")
  ref <- d$test@observations
  link <- data.frame(field = "subject_id", left = "s7", right = "s8")
  p <- hm_predict(fit, d$test, aliases = link)
  a <- hm_transfer_report(p, ref)
  expect_equal(a$overall$component_inclusion, .5)
  expect_equal(a$overall$set_inclusion, .5)
  expect_equal(a$overall$retention, .5)
  expect_equal(a$overall$risk, .5)
  expect_equal(a$overall$mean_size, 1)
  expect_equal(a$overall$empty, 1)
  expect_equal(a$components$risk, c(0, 1))
  expect_equal(a$components$all_included, c(TRUE, FALSE))
  few <- hm_transfer_fit(d$data, d$task, d$calibration, alpha = .1)
  unavailable <- hm_transfer_report(hm_predict(few, d$test), ref)
  expect_equal(unavailable$overall$retained, 0)
  expect_true(is.na(unavailable$overall$risk))
  expect_error(hm_transfer_report(p, ref[4:1, ]), class = "hm_integrity_error")
  ref$subject_id[1] <- "other"
  expect_error(hm_transfer_report(p, ref), class = "hm_integrity_error")
  p$set[1, 1] <- FALSE
  expect_error(hm_transfer_report(p, d$test@observations),
               class = "hm_integrity_error")
})

test_that("a source clock or identity keeps reused measurements together", {
  d <- transfer_fixture()
  obs <- d$data@observations
  obs$source_id <- obs$observation_id
  obs$source_id[6] <- obs$source_id[1]
  d$data@observations <- obs
  expect_error(hm_transfer_fit(d$data, d$task, d$calibration),
               class = "hm_split_error")
  obs$window_start <- c(1:5, 2:5)
  obs$window_end <- obs$window_start + 1
  d$data@observations <- obs
  expect_error(hm_transfer_fit(d$data, d$task, d$calibration),
               class = "hm_split_error")
  d$data@observations$window_start[1] <- -Inf
  expect_error(hm_transfer_fit(d$data, d$task, d$calibration),
               class = "hm_split_error")
})
