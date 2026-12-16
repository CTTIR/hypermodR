spectral_fixture <- function() {
  d <- c(2L,3L,2L,2L)
  list(values = array(seq_len(prod(d)), d), valid = array(TRUE,d),
       spatial = array(TRUE,d[c(1,2,4)]), band_valid = matrix(TRUE,2,2),
       quality = array(NA_integer_,d[c(1,2,4)]),
       frames = data.frame(frame_id = c("f1","f2"), slot = c(1L,46L),
         sequence_id = "s", acquisition_id = "a", time = c(0,2),
         capture_tick = c("5000","7000"), clock_id = "A", segment = 1L,
         timing_quality = "ordered"),
       bands = data.frame(native_index = c(18,41), wavelength = c(540,670)),
       geometry = list(origin = c(3,5), transform = diag(3)),
       quantity = list(domain = "reflectance", unit = "fraction", gain = 1,
                       offset = 0, applied = TRUE),
       provenance = list(source_sha256 = strrep("a",64), interpretation = "v1",
                        product = "stored"))
}
test_that("a portable block retains original slot, chronology and validity", {
  b <- spectral_fixture()
  b$valid[1,1,1,2] <- NA
  b$frames$vendor_id <- NA_character_
  x <- hm_from_hv_block(b)
  z <- hm_read_block(x,list(frame_id=c("f2","f1"),bands=1L))
  expect_identical(z$frames$slot,c(46L,1L))
  expect_identical(z$frames$time,c(2,0))
  expect_true(is.na(z$qc$valid[1,1,1,1]))
  expect_identical(z$values[1,1,1,1],as.numeric(b$values[1,1,1,2]))
  expect_true(all(z$observations$source_sha256==b$provenance$source_sha256))
  b$frames$slot <- 1L
  expect_error(hm_from_hv_block(b),"slots")
})

test_that("independent clocks and labelled windows preserve causality", {
  f <- data.frame(frame_id=paste0("f",1:4),sequence_id="session",
                  acquisition_id=rep(c("a","b"),each=2),time=c(0,1,0,1))
  obs <- data.frame(observation_id=f$frame_id,image_id=f$frame_id,
                    acquisition_id=f$acquisition_id,frame_id=f$frame_id)
  x <- hm_portable_sequence(rep(list(array(1:8,c(2,2,2))),4),f,obs,
                data.frame(wavelength=c(600,680)), list(origin=c(0,0),transform=diag(3)))
  expect_length(x@provenance$timing_quality$reversed,0)
  expect_length(x@provenance$timing_quality$duplicate,0)
  t <- hm_task("y","regression","image","image_id")
  expect_error(hm_split(x,t,"grouped",folds=2L),"independent")
  obs$timestamp <- 1:4
  obs$label_end <- c(1,5,3,4)
  z <- hm_split(obs,t,"temporal",cutoff=3)
  expect_identical(z$train,1L)
  obs$feature_end <- 2:5
  expect_error(hm_split(obs,t,"temporal",cutoff=3),"future")
})

test_that("temporal reference catalogue enforces ordered sequence inputs", {
  expect_length(hm_models(backend="python_temporal_cpu"),7L)
  d <- data.frame(sequence_id=c("a","a"),timestamp=c(1,1))
  expect_error(.hm_temporal_input(matrix(1:4,2),d),"ordered")
  d$timestamp <- 1:2
  d$feature_end <- c(1,3)
  expect_error(.hm_temporal_input(matrix(1:4,2),d),"Future")
})
