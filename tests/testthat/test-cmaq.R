test_that("cmaq_species returns CMAQ v5.4 cb6r5_ae7 gas and aerosol species", {
  sp <- cmaq_species("cb6r5_ae7")
  expect_type(sp, "list")
  expect_true(all(c("NO", "NO2", "CO", "SO2", "NH3", "FORM", "BENZ", "CH4") %in% sp$gas))
  expect_true(all(c("PEC", "POC", "PNCOM", "PSO4", "PNO3", "PMOTHR", "PMC") %in% sp$aero))
  expect_length(intersect(sp$gas, sp$aero), 0L)
  expect_error(cmaq_species("unknown_mech"), "Unknown CMAQ mechanism")
})

test_that("cmaq_create writes valid NetCDF-3 I/O API metadata and TFLAG", {
  gd <- tempfile(fileext = ".txt")
  ncf <- tempfile(fileext = ".nc")
  on.exit(unlink(c(gd, ncf)), add = TRUE)
  writeLines(c(
    "' '",
    "'LAM_20S46W'",
    "  2  -26.848  -13.848  -46.340  -46.340  -20.2511463",
    "' '",
    "'SE_TEST'",
    "'LAM_20S46W'  -591000.0  -600000.0  3000.0  3000.0  5  4  1",
    "' '"
  ), gd)

  cmaq_create(
    griddesc = gd,
    file = ncf,
    sdate = "2023-12-31",
    stime = 230000L,
    tstep = 10000L,
    nsteps = 3L,
    variables = "cb6r5_ae7"
  )
  expect_true(file.exists(ncf))

  nc <- ncdf4::nc_open(ncf)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  expect_equal(nc$format, "NC_FORMAT_CLASSIC")
  expect_equal(nc$dim[["COL"]]$len, 5L)
  expect_equal(nc$dim[["ROW"]]$len, 4L)
  expect_equal(nc$dim[["LAY"]]$len, 1L)
  expect_equal(nc$dim[["TSTEP"]]$len, 3L)
  expect_equal(nc$dim[["DATE-TIME"]]$len, 2L)

  sp <- cmaq_species("cb6r5_ae7")
  expect_equal(nc$dim[["VAR"]]$len, length(sp$gas) + length(sp$aero))
  expect_equal(ncdf4::ncatt_get(nc, 0, "FTYPE")$value, 1L)
  expect_equal(ncdf4::ncatt_get(nc, 0, "GDTYP")$value, 2L)
  expect_equal(ncdf4::ncatt_get(nc, 0, "NCOLS")$value, 5L)
  expect_equal(ncdf4::ncatt_get(nc, 0, "NROWS")$value, 4L)
  expect_equal(ncdf4::ncatt_get(nc, 0, "SDATE")$value, 2023365L)
  expect_equal(ncdf4::ncatt_get(nc, 0, "STIME")$value, 230000L)
  expect_equal(ncdf4::ncatt_get(nc, 0, "TSTEP")$value, 10000L)
  expect_equal(ncdf4::ncatt_get(nc, 0, "XORIG")$value, -591000)
  expect_equal(ncdf4::ncatt_get(nc, 0, "YORIG")$value, -600000)
  expect_equal(ncdf4::ncatt_get(nc, 0, "XCELL")$value, 3000)
  expect_equal(trimws(ncdf4::ncatt_get(nc, 0, "GDNAM")$value), "SE_TEST")
  expect_equal(trimws(ncdf4::ncatt_get(nc, "CO", "units")$value), "moles/s")
  expect_equal(trimws(ncdf4::ncatt_get(nc, "PEC", "units")$value), "g/s")

  # Check midnight + year rollover in TFLAG
  tflag <- ncdf4::ncvar_get(nc, "TFLAG")
  expect_equal(as.integer(tflag[1L, 1L, ]), c(2023365L, 2024001L, 2024001L))
  expect_equal(as.integer(tflag[2L, 1L, ]), c(230000L, 0L, 10000L))
})

test_that("cmaq_speciate works with named vector, data.frame, and CSV", {
  pm <- matrix(c(10, 20, 30, 40), nrow = 2)
  out_vec <- cmaq_speciate(pm, split = c(PEC = 0.2, POC = 0.5, PMOTHR = 0.3))
  expect_equal(out_vec$PEC + out_vec$POC + out_vec$PMOTHR, pm)

  expect_warning(
    cmaq_speciate(pm, split = c(PEC = 0.2, POC = 0.5)),
    "sum to 0.7"
  )
  out_norm <- cmaq_speciate(pm, split = c(PEC = 1, POC = 4), normalize = TRUE)
  expect_equal(out_norm$PEC + out_norm$POC, pm)
  expect_equal(out_norm$PEC, pm * 0.2)

  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  writeLines(c(
    "source,species,factor,mw",
    "VOC,FORM,0.2,30.03",
    "VOC,ETH,0.8,28.05",
    "PM25,PEC,0.25,1",
    "PM25,POC,0.75,1"
  ), csv)

  out_voc <- cmaq_speciate(pm, split = csv, source = "VOC")
  expect_equal(out_voc$FORM, pm * 0.2 / 30.03)
  expect_equal(out_voc$ETH, pm * 0.8 / 28.05)

  out_pm <- cmaq_speciate(pm, split = csv, source = "PM25")
  expect_equal(out_pm$PEC + out_pm$POC, pm)
  expect_error(cmaq_speciate(pm, split = csv), "multiple sources")
})

test_that("cmaq_put and to_cmaq write, expand in time, accumulate, and preserve mass", {
  gd <- tempfile(fileext = ".txt")
  ncf <- tempfile(fileext = ".nc")
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(c(gd, ncf, csv)), add = TRUE)
  writeLines(c(
    "' '",
    "'LATLON'",
    "  1  0.0  0.0  0.0  0.0  0.0",
    "' '",
    "'SMALL'",
    "'LATLON'  -47.0  -24.0  0.5  0.5  3  2  1",
    "' '"
  ), gd)
  writeLines(c(
    "source,species,factor,mw",
    "NOx,NO,0.9,30.01",
    "NOx,NO2,0.1,46.01"
  ), csv)

  cmaq_create(
    griddesc = gd,
    file = ncf,
    sdate = 2023001L,
    stime = 0L,
    tstep = 10000L,
    nsteps = 2L,
    variables = c("CO", "NO", "NO2", "PEC", "POC")
  )

  profile <- c(0.25, 0.75)
  mat <- matrix(1:6, nrow = 3, ncol = 2)

  # Direct write with scalar mw and temporal profile
  to_cmaq(
    x = mat, file = ncf, name = "CO",
    profile = profile, k = 1 / 3600, mw = 28.01
  )
  # Speciated write via CSV
  to_cmaq(
    x = mat, file = ncf, split = csv, source = "NOx",
    profile = profile, k = 1 / 3600
  )
  # Accumulate into NO
  to_cmaq(
    x = mat, file = ncf, name = "NO",
    profile = profile, k = 1 / 3600, mw = 30.01, add = TRUE
  )
  # Write from sf object (with reversed row order to verify col/row sorting)
  geom <- sf::st_make_grid(
    sf::st_sfc(crs = "+proj=longlat +R=6370000 +no_defs"),
    cellsize = c(0.5, 0.5), offset = c(-47.0, -24.0), n = c(3, 2)
  )
  g_sf <- sf::st_sf(
    id = 1:6,
    col = rep(1:3, times = 2),
    row = rep(1:2, each = 3),
    PM25 = as.numeric(mat),
    geometry = geom
  )[6:1, ]
  to_cmaq(
    x = g_sf, file = ncf,
    split = c(PEC = 0.4, POC = 0.6),
    source = "PM25", profile = profile, k = 1 / 3600
  )

  nc <- ncdf4::nc_open(ncf)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  co <- ncdf4::ncvar_get(nc, "CO", collapse_degen = FALSE)
  no <- ncdf4::ncvar_get(nc, "NO", collapse_degen = FALSE)
  pec <- ncdf4::ncvar_get(nc, "PEC", collapse_degen = FALSE)
  poc <- ncdf4::ncvar_get(nc, "POC", collapse_degen = FALSE)

  expect_equal(co[, , 1L, 1L], mat * 0.25 / (3600 * 28.01), tolerance = 1e-6)
  expect_equal(co[, , 1L, 2L], mat * 0.75 / (3600 * 28.01), tolerance = 1e-6)
  expect_equal(no[, , 1L, 1L], mat * (0.9 + 1.0) * 0.25 / (3600 * 30.01), tolerance = 1e-6)
  expect_equal(sum(pec + poc), sum(mat) / 3600, tolerance = 1e-6)
  expect_equal(pec[, , 1L, 1L], mat * 0.4 * 0.25 / 3600, tolerance = 1e-6)

  # Negative / NA check in cmaq_put
  bad <- mat
  bad[1, 1] <- NA
  bad[2, 1] <- -5
  expect_warning(
    cmaq_put(ncf, "CO", bad, k = profile, check = TRUE),
    "NA values"
  )
})
