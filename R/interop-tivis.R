#' Import an explicitly profiled TIVITA measurement list
#' @param x Unclassed tivis_measurement result.
#' @param profile Explicit hm_tivita_profile for synthetic fixtures or a
#'   tivis_profile for a complete native scan verified against its source.
#' @param observations Explicit source/group identity.
#' @param assets Asset inventory with role and registration_id columns.
#' @param registration_id Expected registration identity.
#' @param mask Optional logical y,x validity mask; NA remains unknown.
#' @return HMDataset; no device calibration is inferred.
#' @examples
#' # A list with the structure returned by tivis.r::tivis_measurement()
#' measurement <- list(
#'   cube = array(runif(30), c(2, 5, 3)), wavelengths = NULL,
#'   metadata = list(), references = character(),
#'   timestamp = as.POSIXct("2020-01-01", tz = "UTC"),
#'   path = "synthetic_SpecCube.dat"
#' )
#' data <- hm_from_tivis(measurement, hm_tivita_profile(c(500, 600, 700)))
#' data@bands
#'
#' if (requireNamespace("tivis.r", quietly = TRUE)) {
#'   example <- tivis.r::tivis_measurement(tivis.r::tivis_example_file())
#'   dim(hm_from_tivis(example, hm_tivita_profile())@sources[[1]])
#' }
#' @export
hm_from_tivis <- function(
  x, profile, observations = .hm_image_observations(), assets = data.frame(),
  registration_id = NULL, mask = NULL
) {
  if (!is.list(x) ||
    !is.null(class(x)) &&
      !identical(
        class(x),
        "list"
      ) ||
    !all(
      c(
        "cube", "wavelengths", "metadata", "references", "timestamp",
        "path"
      ) %in%
        names(x)
    )) {
    .hm_abort("Expected an unclassed tivis measurement list.")
  }
  source_key <- NULL
  if (inherits(profile, "tivis_profile")) {
    .hm_require("tivis.r")
    if (
      !is.character(x$path) ||
        length(x$path) != 1L ||
        !file.exists(x$path) ||
        !identical(profile$contract, "tivita-layout-v1") ||
        !identical(
          dim(x$cube),
          as.integer(c(profile$height, profile$width, profile$bands))
        )
    ) {
      .hm_abort(
        "Provide a complete native TIVITA scan with its source profile.",
        "hm_source_error"
      )
    }
    read <- .hm_reader_api("tivis.r", "tivis_read_window")
    for (first in seq.int(1L, profile$width, by = 32L)) {
      cols <- first:min(first + 31L, profile$width)
      z <- read(x$path, cols = cols, profile = profile, space = "storage")
      if (
        !identical(as.vector(z$data), as.vector(x$cube[, cols, , drop = FALSE]))
      ) {
        .hm_abort(
          "Native TIVITA values do not match source profile.",
          "hm_source_error"
        )
      }
    }
    source_key <- digest::digest(file = x$path, algo = "sha256")
    if (
      !is.null(observations$source_sha256) &&
        any(observations$source_sha256 != source_key)
    ) {
      .hm_abort("Conflicting TIVITA source digest.", "hm_source_error")
    }
    observations$source_sha256 <- source_key
  }
  if (
    is.null(source_key) &&
      (!is.list(profile) ||
         !identical(profile$id, "tivita-synthetic-yxb-v1") ||
         !identical(profile$layout, "y,x,band"))
  ) {
    .hm_abort(
      "Unqualified TIVITA device/export profile.",
      "hm_unsupported_error"
    )
  }
  d <- dim(x$cube)
  if (!is.numeric(x$cube) ||
        length(d) !=
          3L) {
    .hm_abort("Expected y,x,band cube.")
  }
  wl <- profile$wavelengths
  if (is.null(wl) || all(is.na(wl))) {
    wl <- rep(NA_real_, d[3])
  }
  if (length(wl) !=
        d[3]) {
    .hm_abort("Profile wavelength count disagrees with cube.")
  }
  roles <- c(
    "SpecCube", "RGB", "DICOM", "parameter_display", "quantitative_export",
    "segmentation", "mask", "metadata", "sidecar", "unknown"
  )
  if (!is.data.frame(assets)) {
    .hm_abort("assets must be a data frame.")
  }
  if (nrow(assets)) {
    if (!all(
      c("role", "registration_id") %in%
        names(assets)
    ) ||
      any(!assets$role %in% roles)) {
      .hm_abort("Unknown asset role or missing registration.")
    }
    if (is.null(registration_id) ||
          anyNA(assets$registration_id) ||
          any(assets$registration_id != registration_id)) {
      .hm_abort("Asset registration mismatch.", "hm_source_error")
    }
  }
  b <- data.frame(
    wavelength = wl, availability = ifelse(
      is.na(wl),
      "unavailable", "declared"
    )
  )
  evidence <- if (is.list(profile$evidence)) profile$evidence$wavelengths
  if (!is.null(evidence)) b$wavelength_evidence <- evidence
  if (identical(evidence, "nominal") || identical(evidence, "unavailable")) {
    if (identical(evidence, "nominal")) b$nominal_nm <- b$wavelength
    b$wavelength <- NA_real_
    b$availability <- "unavailable"
  }
  out <- hm_dataset(
    x$cube, observations, b, .hm_native_geometry(), list(
      adapter = "tivis.r", profile = profile, radiometric_unit = "unknown",
      timestamp = list(
        value = as.character(x$timestamp),
        timezone = "unknown", reader_assumption = "UTC",
        evidence = "filename assumption only"
      ),
      metadata = x$metadata, references = x$references,
      spatial_masks = list(mask)
    )
  )
  out@assets <- assets
  methods::validObject(out)
  out
}
