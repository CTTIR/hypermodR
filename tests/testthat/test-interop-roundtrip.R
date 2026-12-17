test_that(
  "unsupported classes fail explicitly",
  {
    expect_error(
      hm_as_dataset(list()),
      class = "hm_unsupported_error"
    )
  }
)
test_that(
  "hyperspectR roundtrip retains asymmetric cube and full mask",
  {
    skip_if_not_installed("hyperspectR")
    v <- array(
      seq_len(30),
      c(2, 5, 3)
    )
    v[1, 1, 1] <- NA_real_
    mask <- matrix(
      c(TRUE, FALSE, FALSE, rep(TRUE, 7)),
      2, 5
    )
    x <- suppressWarnings(
      hyperspectR::hsi_cube(
        v, c(700, 500, 600),
        c(7, 5, 6),
        list(note = "native"),
        mask
      )
    )
    d <- hm_as_dataset(x)
    y <- hm_as_hsi_cube(d, "image")
    expect_identical(y$data, x$data)
    expect_identical(y$mask, mask)
    expect_identical(y$wavelengths, x$wavelengths)
    expect_identical(y$fwhm, x$fwhm)
    expect_identical(y$metadata$note, "native")
    expect_identical(y$metadata$hypermodR$sorted_to_native, 1:3)
  }
)
test_that(
  "native unsorted bands retain inverse map and mask on reimport",
  {
    skip_if_not_installed("hyperspectR")
    v <- array(
      seq_len(30),
      c(2, 5, 3)
    )
    d <- hm_dataset(
      v, data.frame(
        observation_id = "o", image_id = "i",
        acquisition_id = "a"
      ),
      data.frame(wavelength = c(700, 500, 600)),
      list(
        origin = c(0, 0),
        transform = diag(3)
      )
    )
    y <- suppressWarnings(hm_as_hsi_cube(d, "a"))
    expect_equal(
      y$data, v[, , c(2, 3, 1),
        drop = FALSE
      ]
    )
    expect_identical(y$metadata$hypermodR$sorted_to_native, c(2L, 3L, 1L))
    expect_identical(y$metadata$hypermodR$inverse_sort, c(3L, 1L, 2L))
    back <- hm_as_dataset(y)
    expect_identical(back@bands$native_index, c(2L, 3L, 1L))
  }
)
test_that(
  "unknown mask pixels export as invalid and the native mask is restored",
  {
    skip_if_not_installed("hyperspectR")
    mask <- matrix(
      c(TRUE, FALSE, NA, rep(TRUE, 7)),
      2, 5
    )
    d <- hm_dataset(
      array(as.numeric(seq_len(30)), c(2, 5, 3)),
      .hm_image_observations(),
      data.frame(wavelength = c(500, 600, 700)),
      .hm_native_geometry(),
      list(spatial_masks = list(mask))
    )
    y <- hm_as_hsi_cube(d, "image")
    expect_identical(y$mask, mask & !is.na(mask))
    expect_identical(hm_as_dataset(y)@provenance$spatial_masks, list(mask))
  }
)

test_that("unsupported sample cells and nominal centres stay distinct", {
  skip_if_not_installed("hyperspectR")
  d <- c(3L, 4L, 3L)
  support <- array(TRUE, d)
  support[1:2, 1, 1] <- c(FALSE, NA)
  b <- c(2L, 4L, 6L)
  x <- hyperspectR::hsi_cube(
    array(seq_len(prod(d)), d), c(505, 515, 525),
    metadata = list(
      wavelengths_known = FALSE, wavelength_evidence = "nominal",
      selection = list(bands = b), sample_valid = support
    )
  )
  y <- hm_as_dataset(x)
  expect_identical(y@bands$native_index, b)
  expect_identical(y@bands$nominal_nm, x$wavelengths)
  expect_true(all(is.na(y@bands$wavelength)))
  expect_true(all(y@bands$availability == "unavailable"))
  expect_equal(sum(hm_read_block(y)$valid), 10)
  expect_equal(sum(hm_read_block(y, list(bands = 2L))$valid), 12)
  expect_equal(hm_pool(y)$values[1], mean(3:12))
  expect_error(hm_as_hsi_cube(y, "image"), "explicit wavelengths")
  x$metadata$sample_valid <- support[, , 1]
  expect_error(hm_read_block(hm_as_dataset(x)), "support")
})
