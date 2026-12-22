#' Built-in CMAQ emission species lists
#'
#' @description Returns the emitted gas and aerosol surrogate variable names
#' for supported CMAQ chemical mechanisms. The default `"cb6r5_ae7"` matches
#' CMAQ v5.4 `CMAQ_Control_DESID_cb6r5_ae7_aq.nml` (note that `BENZ` maps to
#' `BENZENE` and `CH4` maps to `ECH4` inside CMAQ DESID).
#'
#' @param mech Character mechanism identifier. Currently `"cb6r5_ae7"` is
#' supported.
#' @return A list with character vectors `gas` (units `moles/s`) and `aero`
#' (units `g/s`).
#' @export
#' @examples
#' sp <- cmaq_species("cb6r5_ae7")
#' names(sp)
#' length(sp$gas)
#' length(sp$aero)
cmaq_species <- function(mech = "cb6r5_ae7") {
  mechs <- list(
    cb6r5_ae7 = list(
      gas = c(
        "NO2", "NO", "HONO", "SO2", "NH3", "AACD", "ALD2", "FORM",
        "MEOH", "FACD", "CO", "ALDX", "ETHA", "ETOH", "KET", "PAR",
        "ACET", "PRPA", "ETHY", "ETH", "OLE", "IOLE", "ISOP", "APIN",
        "TERP", "BENZ", "TOL", "XYLMN", "NAPH", "CH4", "CL2", "HCL",
        "SESQ", "SOAALK", "ACROLEIN", "ALD2_PRIMARY", "FORM_PRIMARY",
        "BUTADIENE13", "SULF", "DMS"
      ),
      aero = c(
        "PSO4", "PNH4", "PNO3", "PCL", "PNA", "PEC", "PMOTHR", "PFE",
        "PAL", "PSI", "PTI", "PCA", "PMG", "PK", "PMN", "PH2O",
        "POC", "PNCOM", "PMC"
      )
    )
  )
  key <- tolower(mech)
  if (!key %in% names(mechs)) {
    stop(
      "Unknown CMAQ mechanism '", mech, "'. Supported mechanisms: ",
      paste(names(mechs), collapse = ", ")
    )
  }
  mechs[[key]]
}

cmaq_pad <- function(x, width) {
  x <- as.character(x)
  ifelse(
    nchar(x) >= width,
    substr(x, 1L, width),
    sprintf(paste0("%-", width, "s"), x)
  )
}

cmaq_parse_griddesc <- function(file, grid_name = NULL, earth_radius = 6370000) {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    stop("'griddesc' must be a single path to a GRIDDESC file")
  }
  if (!file.exists(file)) {
    stop("GRIDDESC file not found: ", file)
  }
  if (length(earth_radius) != 1L || !is.numeric(earth_radius) ||
      is.na(earth_radius) || !is.finite(earth_radius) || earth_radius <= 0) {
    stop("'earth_radius' must be a positive finite number in metres")
  }

  raw <- readLines(file, warn = FALSE)
  strip_comment <- function(line) {
    in_q <- FALSE
    q_ch <- ""
    chars <- strsplit(line, "", fixed = TRUE)[[1]]
    for (i in seq_along(chars)) {
      ch <- chars[i]
      if (in_q) {
        if (ch == q_ch) in_q <- FALSE
      } else if (ch == "'" || ch == "\"") {
        in_q <- TRUE
        q_ch <- ch
      } else if (ch == "!") {
        return(trimws(substr(line, 1L, i - 1L)))
      }
    }
    trimws(line)
  }
  lines <- vapply(raw, strip_comment, character(1), USE.NAMES = FALSE)
  lines <- lines[nzchar(lines)]

  is_sep <- function(line) grepl("^['\"]\\s*['\"]$", line)
  unquote <- function(line) {
    m <- regexpr("^(['\"])(.*?)\\1", line, perl = TRUE)
    if (m < 1L) return(NULL)
    txt <- regmatches(line, m)
    list(
      name = trimws(substr(txt, 2L, nchar(txt) - 1L)),
      rest = trimws(substr(line, attr(m, "match.length") + 1L, nchar(line)))
    )
  }

  seps <- which(vapply(lines, is_sep, logical(1)))
  if (length(seps) >= 2L && seps[1] == 1L) {
    coord_lines <- if (seps[2] > seps[1] + 1L) {
      lines[(seps[1] + 1L):(seps[2] - 1L)]
    } else character(0)
    grid_end <- if (length(seps) >= 3L) seps[3] - 1L else length(lines)
    grid_lines <- if (grid_end >= seps[2] + 1L) {
      lines[(seps[2] + 1L):grid_end]
    } else character(0)
  } else if (length(seps) >= 1L) {
    coord_lines <- if (seps[1] > 1L) lines[1L:(seps[1] - 1L)] else character(0)
    grid_end <- if (length(seps) >= 2L) seps[2] - 1L else length(lines)
    grid_lines <- if (grid_end >= seps[1] + 1L) {
      lines[(seps[1] + 1L):grid_end]
    } else character(0)
  } else {
    stop("Invalid GRIDDESC format: missing section separator lines (' ')")
  }

  if (length(coord_lines) < 2L || length(coord_lines) %% 2L != 0L) {
    stop("Invalid GRIDDESC coordinate section in: ", file)
  }
  coords <- list()
  for (i in seq(1L, length(coord_lines), by = 2L)) {
    nm <- unquote(coord_lines[i])
    if (is.null(nm) || !nzchar(nm$name)) {
      stop("Invalid coordinate name in GRIDDESC: ", coord_lines[i])
    }
    vals <- suppressWarnings(as.numeric(strsplit(coord_lines[i + 1L], "[[:space:],]+")[[1]]))
    if (length(vals) != 6L || any(!is.finite(vals))) {
      stop("Invalid coordinate parameters for '", nm$name, "': ", coord_lines[i + 1L])
    }
    coords[[nm$name]] <- list(
      gdtyp = as.integer(vals[1]),
      p_alp = vals[2],
      p_bet = vals[3],
      p_gam = vals[4],
      xcent = vals[5],
      ycent = vals[6]
    )
  }

  if (length(grid_lines) < 2L || length(grid_lines) %% 2L != 0L) {
    stop("Invalid GRIDDESC grid section in: ", file)
  }
  grids <- list()
  for (i in seq(1L, length(grid_lines), by = 2L)) {
    gn <- unquote(grid_lines[i])
    if (is.null(gn) || !nzchar(gn$name)) {
      stop("Invalid grid name in GRIDDESC: ", grid_lines[i])
    }
    cn <- unquote(grid_lines[i + 1L])
    if (is.null(cn) || !nzchar(cn$name)) {
      stop("Invalid grid definition for '", gn$name, "': ", grid_lines[i + 1L])
    }
    vals <- suppressWarnings(as.numeric(strsplit(cn$rest, "[[:space:],]+")[[1]]))
    if (length(vals) != 7L || any(!is.finite(vals))) {
      stop("Invalid grid parameters for '", gn$name, "': ", grid_lines[i + 1L])
    }
    grids[[gn$name]] <- list(
      coord_name = cn$name,
      xorig = vals[1],
      yorig = vals[2],
      xcell = vals[3],
      ycell = vals[4],
      ncol = as.integer(vals[5]),
      nrow = as.integer(vals[6]),
      nthik = as.integer(vals[7])
    )
  }

  avail <- names(grids)
  if (is.null(grid_name)) {
    if (length(avail) != 1L) {
      stop(
        "GRIDDESC contains multiple grids (", paste(avail, collapse = ", "),
        "); please specify 'grid_name'"
      )
    }
    grid_name <- avail[1]
  } else if (!is.character(grid_name) || length(grid_name) != 1L ||
             !(grid_name %in% avail)) {
    stop(
      "Grid '", grid_name, "' not found in GRIDDESC. Available grids: ",
      paste(avail, collapse = ", ")
    )
  }

  gdef <- grids[[grid_name]]
  cdef <- coords[[gdef$coord_name]]
  if (is.null(cdef)) {
    stop(
      "Coordinate system '", gdef$coord_name, "' referenced by grid '",
      grid_name, "' is not defined in GRIDDESC"
    )
  }
  if (gdef$ncol < 1L || gdef$nrow < 1L || gdef$xcell <= 0 || gdef$ycell <= 0) {
    stop("I/O API grid dimensions and cell sizes must be positive")
  }
  if (!(cdef$gdtyp %in% c(1L, 2L))) {
    stop(
      "Unsupported I/O API GDTYP: ", cdef$gdtyp,
      "; supported types are 1 (lat-lon) and 2 (Lambert conformal)"
    )
  }
  if (cdef$gdtyp == 2L && abs(cdef$xcent - cdef$p_gam) > 1e-4) {
    stop("Lambert grids with XCENT different from P_GAM are not supported")
  }
  c(list(grid_name = grid_name, earth_radius = earth_radius), gdef, cdef)
}

cmaq_parse_sdate <- function(sdate, stime = 0L) {
  stime <- as.integer(stime)
  hh <- stime %/% 10000L
  mm <- (stime %/% 100L) %% 100L
  ss <- stime %% 100L
  if (hh < 0L || hh > 23L || mm < 0L || mm > 59L || ss < 0L || ss > 59L) {
    stop("Invalid 'stime' (expected HHMMSS): ", stime)
  }

  if (inherits(sdate, "POSIXt")) {
    start_posix <- as.POSIXct(format(sdate, tz = "UTC", "%Y-%m-%d %H:%M:%S"), tz = "UTC")
  } else if (inherits(sdate, "Date")) {
    start_posix <- as.POSIXct(
      sprintf("%s %02d:%02d:%02d", format(sdate, "%Y-%m-%d"), hh, mm, ss),
      tz = "UTC"
    )
  } else if (is.character(sdate) && length(sdate) == 1L) {
    d <- as.Date(sdate)
    if (is.na(d)) stop("Invalid 'sdate' string: ", sdate)
    start_posix <- as.POSIXct(
      sprintf("%s %02d:%02d:%02d", format(d, "%Y-%m-%d"), hh, mm, ss),
      tz = "UTC"
    )
  } else if (is.numeric(sdate) && length(sdate) == 1L && is.finite(sdate)) {
    sd <- as.integer(sdate)
    yr <- sd %/% 1000L
    doy <- sd %% 1000L
    if (yr < 1000L || doy < 1L || doy > 366L) {
      stop("Invalid 'sdate' integer (expected YYYYDDD): ", sdate)
    }
    d <- as.Date(doy - 1L, origin = sprintf("%04d-01-01", yr))
    if (as.integer(format(d, "%Y")) != yr) {
      stop("Day-of-year out of range for year ", yr, ": ", doy)
    }
    start_posix <- as.POSIXct(
      sprintf("%s %02d:%02d:%02d", format(d, "%Y-%m-%d"), hh, mm, ss),
      tz = "UTC"
    )
  } else {
    stop("'sdate' must be YYYYDDD integer, 'YYYY-MM-DD' string, Date, or POSIXt")
  }

  sdate_int <- as.integer(format(start_posix, "%Y%j"))
  stime_int <- as.integer(format(start_posix, "%H%M%S"))
  list(sdate = sdate_int, stime = stime_int, start_posix = start_posix)
}

cmaq_hhmmss_to_sec <- function(tstep) {
  tstep <- as.integer(tstep)
  if (length(tstep) != 1L || is.na(tstep) || tstep < 0L) {
    stop("'tstep' must be a non-negative HHMMSS integer")
  }
  hh <- tstep %/% 10000L
  mm <- (tstep %/% 100L) %% 100L
  ss <- tstep %% 100L
  if (mm > 59L || ss > 59L) {
    stop("Invalid 'tstep' (expected HHMMSS): ", tstep)
  }
  hh * 3600 + mm * 60 + ss
}

#' Create a CMAQ I/O API gridded emission file
#'
#' @description Creates a zero-initialized CMAQ I/O API NetCDF gridded
#' emission file from a `GRIDDESC` file, analogous to [wrf_create()].
#' Gas-phase species are given units `"moles/s"` and aerosol species `"g/s"`.
#'
#' @param griddesc Character path to a CMAQ I/O API `GRIDDESC` file.
#' @param file Output NetCDF file path.
#' @param grid_name Character grid name in `griddesc`. If `NULL` and the file
#' defines a single grid, that grid is selected automatically.
#' @param sdate Start date as `YYYYDDD` integer (e.g. `2023001L`), `"YYYY-MM-DD"`
#' character string, `Date`, or `POSIXt`.
#' @param stime Start time as `HHMMSS` integer (default `0L`, i.e. 00:00:00 UTC).
#' Ignored if `sdate` is `POSIXt`.
#' @param tstep Time step as `HHMMSS` integer (default `10000L`, i.e. 1 hour).
#' Use `0L` for a time-independent file.
#' @param nsteps Integer number of time steps (default `24L`). Forced to `1L`
#' when `tstep == 0L`.
#' @param nlays Integer number of vertical emission layers (default `1L`).
#' @param variables Either a mechanism name supported by [cmaq_species()]
#' (default `"cb6r5_ae7"`), or a character vector of emission variable names
#' (at most 16 characters each).
#' @param aero_vars Optional character vector naming which variables in
#' `variables` are aerosols (units `"g/s"`). When `variables` is a mechanism
#' name, this is filled automatically from [cmaq_species()].
#' @param vgtyp Integer I/O API vertical grid type (default `-9999L`).
#' @param vgtop Numeric vertical grid top in Pa (default `5000`).
#' @param vglvls Optional numeric vector of length `nlays + 1`. Defaults to
#' `seq(1, 0.9975, length.out = nlays + 1)` when `nlays >= 1`.
#' @param filedesc Character description stored in global attribute `FILEDESC`.
#' @param earth_radius Numeric spherical Earth radius in metres (default
#' `6370000`, matching WRF/MCIP). Recorded in `FILEDESC`.
#' @param force_v4 Logical; default `FALSE` creates NetCDF-3 classic format as
#' expected by standard I/O API builds.
#' @param compression Integer compression level (1-9) or `NA` (default).
#' Only valid when `force_v4 = TRUE`.
#' @param overwrite Logical; overwrite an existing file (default `TRUE`).
#' @param verbose Logical; print NetCDF metadata summary.
#' @return Invisibly returns the output file path.
#' @importFrom ncdf4 nc_create nc_close ncdim_def ncvar_def ncvar_put ncatt_put
#' @export
#' @seealso [cmaq_species()], [cmaq_put()], [cmaq_speciate()], [to_cmaq()]
cmaq_create <- function(griddesc,
                        file,
                        grid_name = NULL,
                        sdate = format(Sys.Date(), "%Y-%m-%d"),
                        stime = 0L,
                        tstep = 10000L,
                        nsteps = 24L,
                        nlays = 1L,
                        variables = "cb6r5_ae7",
                        aero_vars = NULL,
                        vgtyp = -9999L,
                        vgtop = 5000,
                        vglvls = NULL,
                        filedesc = "Anthropogenic emissions generated by R package eixport",
                        earth_radius = 6370000,
                        force_v4 = FALSE,
                        compression = NA,
                        overwrite = TRUE,
                        verbose = FALSE) {
  gd <- cmaq_parse_griddesc(griddesc, grid_name = grid_name, earth_radius = earth_radius)
  tinfo <- cmaq_parse_sdate(sdate, stime = stime)
  tstep <- as.integer(tstep)
  dt_sec <- cmaq_hhmmss_to_sec(tstep)
  nsteps <- if (tstep == 0L) 1L else as.integer(nsteps)
  nlays <- as.integer(nlays)
  if (is.na(nsteps) || nsteps < 1L) stop("'nsteps' must be a positive integer")
  if (is.na(nlays) || nlays < 1L) stop("'nlays' must be a positive integer")

  if (!overwrite && file.exists(file)) {
    if (verbose) cat("using existing file:", file, "\n")
    return(invisible(file))
  }

  # Resolve emission species list and aerosol/gas units
  if (length(variables) == 1L && !is.na(variables) &&
      tolower(variables) == "cb6r5_ae7") {
    sp <- cmaq_species(variables)
    vars <- c(sp$gas, sp$aero)
    if (is.null(aero_vars)) aero_vars <- sp$aero
  } else {
    if (!is.character(variables) || length(variables) < 1L || anyNA(variables)) {
      stop("'variables' must be a non-empty character vector or 'cb6r5_ae7'")
    }
    vars <- variables
    if (is.null(aero_vars)) aero_vars <- character(0)
  }
  if (anyDuplicated(vars)) {
    stop("Duplicate variable names in 'variables': ",
         paste(unique(vars[duplicated(vars)]), collapse = ", "))
  }
  if (any(nchar(vars) > 16L) || any(!nzchar(vars))) {
    stop("I/O API variable names must be 1 to 16 characters long")
  }
  nvars <- length(vars)

  if (is.null(vglvls)) {
    vglvls <- seq(1, 0.9975, length.out = nlays + 1L)
  } else if (!is.numeric(vglvls) || length(vglvls) != (nlays + 1L)) {
    stop("'vglvls' must be a numeric vector of length nlays + 1")
  }

  # Build TFLAG(DATE-TIME, VAR, TSTEP) for ncdf4 (reversed from ncdump)
  t_seq <- tinfo$start_posix + (seq_len(nsteps) - 1L) * dt_sec
  t_dates <- as.integer(format(t_seq, "%Y%j"))
  t_times <- as.integer(format(t_seq, "%H%M%S"))
  tflag_arr <- array(0L, dim = c(2L, nvars, nsteps))
  for (it in seq_len(nsteps)) {
    tflag_arr[1L, , it] <- t_dates[it]
    tflag_arr[2L, , it] <- t_times[it]
  }

  # Define dimensions (I/O API 3.2 order in NetCDF: TSTEP, LAY, ROW, COL)
  # ncdf4 reverses dimension order when defining variables: COL, ROW, LAY, TSTEP
  dim_tstep <- ncdf4::ncdim_def("TSTEP", units = "", vals = seq_len(nsteps),
                                unlim = TRUE, create_dimvar = FALSE)
  dim_dt <- ncdf4::ncdim_def("DATE-TIME", units = "", vals = 1:2,
                             create_dimvar = FALSE)
  dim_lay <- ncdf4::ncdim_def("LAY", units = "", vals = seq_len(nlays),
                              create_dimvar = FALSE)
  dim_var <- ncdf4::ncdim_def("VAR", units = "", vals = seq_len(nvars),
                              create_dimvar = FALSE)
  dim_row <- ncdf4::ncdim_def("ROW", units = "", vals = seq_len(gd$nrow),
                              create_dimvar = FALSE)
  dim_col <- ncdf4::ncdim_def("COL", units = "", vals = seq_len(gd$ncol),
                              create_dimvar = FALSE)

  tflag_def <- ncdf4::ncvar_def(
    name = "TFLAG",
    units = "<YYYYDDD,HHMMSS>",
    dim = list(dim_dt, dim_var, dim_tstep),
    longname = cmaq_pad("TFLAG", 16L),
    prec = "integer",
    compression = compression
  )

  var_defs <- vector("list", nvars + 1L)
  names(var_defs) <- c("TFLAG", vars)
  var_defs[["TFLAG"]] <- tflag_def
  for (v in vars) {
    u <- if (v %in% aero_vars) "g/s" else "moles/s"
    var_defs[[v]] <- ncdf4::ncvar_def(
      name = v,
      units = cmaq_pad(u, 16L),
      dim = list(dim_col, dim_row, dim_lay, dim_tstep),
      longname = cmaq_pad(v, 16L),
      prec = "float",
      compression = compression
    )
  }

  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  nc <- ncdf4::nc_create(filename = file, vars = var_defs, force_v4 = force_v4)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  now_utc <- as.POSIXct(Sys.time(), tz = "UTC")
  cdate <- as.integer(format(now_utc, "%Y%j"))
  ctime <- as.integer(format(now_utc, "%H%M%S"))
  var_list <- paste0(vapply(vars, cmaq_pad, character(1), width = 16L), collapse = "")
  fdesc_full <- paste0(
    filedesc,
    " | EARTH RADIUS ASSUMED: ",
    sprintf("%.3f m", gd$earth_radius)
  )

  # Global I/O API attributes with exact storage types
  ncdf4::ncatt_put(nc, 0, "IOAPI_VERSION", cmaq_pad("ioapi-3.2 (eixport)", 80L), prec = "text")
  ncdf4::ncatt_put(nc, 0, "EXEC_ID", cmaq_pad("eixport::cmaq_create", 80L), prec = "text")
  ncdf4::ncatt_put(nc, 0, "FTYPE", 1L, prec = "int")
  ncdf4::ncatt_put(nc, 0, "CDATE", cdate, prec = "int")
  ncdf4::ncatt_put(nc, 0, "CTIME", ctime, prec = "int")
  ncdf4::ncatt_put(nc, 0, "WDATE", cdate, prec = "int")
  ncdf4::ncatt_put(nc, 0, "WTIME", ctime, prec = "int")
  ncdf4::ncatt_put(nc, 0, "SDATE", tinfo$sdate, prec = "int")
  ncdf4::ncatt_put(nc, 0, "STIME", tinfo$stime, prec = "int")
  ncdf4::ncatt_put(nc, 0, "TSTEP", tstep, prec = "int")
  ncdf4::ncatt_put(nc, 0, "NTHIK", as.integer(gd$nthik), prec = "int")
  ncdf4::ncatt_put(nc, 0, "NCOLS", as.integer(gd$ncol), prec = "int")
  ncdf4::ncatt_put(nc, 0, "NROWS", as.integer(gd$nrow), prec = "int")
  ncdf4::ncatt_put(nc, 0, "NLAYS", nlays, prec = "int")
  ncdf4::ncatt_put(nc, 0, "NVARS", nvars, prec = "int")
  ncdf4::ncatt_put(nc, 0, "GDTYP", as.integer(gd$gdtyp), prec = "int")
  ncdf4::ncatt_put(nc, 0, "P_ALP", as.double(gd$p_alp), prec = "double")
  ncdf4::ncatt_put(nc, 0, "P_BET", as.double(gd$p_bet), prec = "double")
  ncdf4::ncatt_put(nc, 0, "P_GAM", as.double(gd$p_gam), prec = "double")
  ncdf4::ncatt_put(nc, 0, "XCENT", as.double(gd$xcent), prec = "double")
  ncdf4::ncatt_put(nc, 0, "YCENT", as.double(gd$ycent), prec = "double")
  ncdf4::ncatt_put(nc, 0, "XORIG", as.double(gd$xorig), prec = "double")
  ncdf4::ncatt_put(nc, 0, "YORIG", as.double(gd$yorig), prec = "double")
  ncdf4::ncatt_put(nc, 0, "XCELL", as.double(gd$xcell), prec = "double")
  ncdf4::ncatt_put(nc, 0, "YCELL", as.double(gd$ycell), prec = "double")
  ncdf4::ncatt_put(nc, 0, "VGTYP", as.integer(vgtyp), prec = "int")
  ncdf4::ncatt_put(nc, 0, "VGTOP", as.numeric(vgtop), prec = "float")
  ncdf4::ncatt_put(nc, 0, "VGLVLS", as.numeric(vglvls), prec = "float")
  ncdf4::ncatt_put(nc, 0, "GDNAM", cmaq_pad(gd$grid_name, 16L), prec = "text")
  ncdf4::ncatt_put(nc, 0, "UPNAM", cmaq_pad("EIXPORT", 16L), prec = "text")
  ncdf4::ncatt_put(nc, 0, "VAR-LIST", var_list, prec = "text")
  ncdf4::ncatt_put(nc, 0, "FILEDESC", fdesc_full, prec = "text")
  ncdf4::ncatt_put(
    nc, 0, "HISTORY",
    paste0("Created on ", format(now_utc, "%Y-%m-%d %H:%M:%S UTC"),
           " by eixport v", utils::packageVersion("eixport")),
    prec = "text"
  )

  # TFLAG metadata and values
  ncdf4::ncatt_put(
    nc, "TFLAG", "var_desc",
    cmaq_pad("Timestep-valid flags:  (1) YYYYDDD or (2) HHMMSS", 80L),
    prec = "text"
  )
  ncdf4::ncvar_put(
    nc, "TFLAG", tflag_arr,
    start = c(1L, 1L, 1L),
    count = c(2L, nvars, nsteps)
  )

  # Initialize emission variables to zero
  zero_slice <- array(0, dim = c(gd$ncol, gd$nrow, nlays, nsteps))
  for (v in vars) {
    ncdf4::ncatt_put(
      nc, v, "var_desc",
      cmaq_pad(paste("Model species", v), 80L),
      prec = "text"
    )
    ncdf4::ncvar_put(
      nc, v, zero_slice,
      start = c(1L, 1L, 1L, 1L),
      count = c(gd$ncol, gd$nrow, nlays, nsteps)
    )
  }

  if (verbose) print(nc)
  cat("output CMAQ file:", file, "\n")
  invisible(file)
}

#' Write a variable into a CMAQ I/O API emission file
#'
#' @description Writes numeric emission values for a single variable into an
#' existing CMAQ I/O API NetCDF file created by [cmaq_create()], analogous to
#' [wrf_put()].
#'
#' @param file Character path to an existing CMAQ I/O API NetCDF file.
#' @param name Character variable name to write.
#' @param values Numeric vector (length `NCOLS * NROWS`, column-fastest from
#' south to north), 2D matrix `[NCOLS, NROWS]`, 3D array `[NCOLS, NROWS, NLAYS]`,
#' or 4D array `[NCOLS, NROWS, NLAYS, TSTEP]`.
#' @param k Optional numeric scalar or vector of length `TSTEP` multiplying
#' `values` across time steps (for example an hourly diurnal profile).
#' @param lay Integer target layer when `values` is a vector or 2D matrix
#' (default `1L`).
#' @param add Logical; if `TRUE`, add to the existing values in the file instead
#' of overwriting (default `FALSE`).
#' @param check Logical; if `TRUE`, replace `NA` and negative values with `0`
#' and emit warnings (default `FALSE`).
#' @param verbose Logical; print progress information.
#' @return Invisibly returns `file`.
#' @importFrom ncdf4 nc_open nc_close ncvar_get ncvar_put ncatt_put
#' @export
#' @seealso [cmaq_create()], [to_cmaq()]
cmaq_put <- function(file,
                     name,
                     values,
                     k = NULL,
                     lay = 1L,
                     add = FALSE,
                     check = FALSE,
                     verbose = FALSE) {
  if (!file.exists(file)) stop("CMAQ file not found: ", file)
  if (!is.character(name) || length(name) != 1L) {
    stop("'name' must be a single variable name")
  }
  lay <- as.integer(lay)

  if (check) {
    na_idx <- is.na(values)
    n_na <- sum(na_idx)
    if (n_na > 0L) {
      values[na_idx] <- 0
      warning(n_na, " NA values found and replaced by zeros")
    }
    neg_idx <- values < 0
    n_neg <- sum(neg_idx)
    if (n_neg > 0L) {
      values[neg_idx] <- 0
      warning(n_neg, " negative values found and replaced by zeros")
    }
  }

  nc <- ncdf4::nc_open(file, write = TRUE)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  if (!(name %in% names(nc$var))) {
    stop("Variable '", name, "' not found in ", file)
  }
  ncol <- nc$dim[["COL"]]$len
  nrow <- nc$dim[["ROW"]]$len
  nlay <- nc$dim[["LAY"]]$len
  ntstep <- nc$dim[["TSTEP"]]$len
  if (lay < 1L || lay > nlay) {
    stop("'lay' must be between 1 and ", nlay)
  }

  arr <- array(0, dim = c(ncol, nrow, nlay, ntstep))
  d <- dim(values)
  if (is.null(d)) {
    if (length(values) != ncol * nrow) {
      stop("Vector 'values' must have length NCOLS * NROWS = ", ncol * nrow,
           ", got ", length(values))
    }
    mat <- matrix(as.numeric(values), nrow = ncol, ncol = nrow)
    if (is.null(k)) {
      if (ntstep != 1L) {
        stop("File has ", ntstep, " time steps; supply 'k' or a 4D array")
      }
      arr[, , lay, 1L] <- mat
    } else if (length(k) == 1L) {
      if (ntstep != 1L) {
        stop("File has ", ntstep, " time steps; supply a profile 'k' of length ", ntstep)
      }
      arr[, , lay, 1L] <- mat * k
    } else if (length(k) == ntstep) {
      for (it in seq_len(ntstep)) arr[, , lay, it] <- mat * k[it]
    } else {
      stop("Length of 'k' (", length(k), ") must be 1 or TSTEP (", ntstep, ")")
    }
  } else if (length(d) == 2L) {
    if (!identical(as.integer(d), c(ncol, nrow))) {
      stop("Matrix 'values' must have dimensions c(", ncol, ", ", nrow,
           "), got c(", d[1], ", ", d[2], ")")
    }
    mat <- as.matrix(values)
    if (is.null(k)) {
      if (ntstep != 1L) {
        stop("File has ", ntstep, " time steps; supply 'k' or a 4D array")
      }
      arr[, , lay, 1L] <- mat
    } else if (length(k) == 1L) {
      if (ntstep != 1L) {
        stop("File has ", ntstep, " time steps; supply a profile 'k' of length ", ntstep)
      }
      arr[, , lay, 1L] <- mat * k
    } else if (length(k) == ntstep) {
      for (it in seq_len(ntstep)) arr[, , lay, it] <- mat * k[it]
    } else {
      stop("Length of 'k' (", length(k), ") must be 1 or TSTEP (", ntstep, ")")
    }
  } else if (length(d) == 3L) {
    if (!identical(as.integer(d), c(ncol, nrow, nlay))) {
      stop("3D array 'values' must have dimensions c(", ncol, ", ", nrow, ", ",
           nlay, "), got c(", paste(d, collapse = ", "), ")")
    }
    if (is.null(k)) {
      if (ntstep != 1L) {
        stop("File has ", ntstep, " time steps; supply 'k' or a 4D array")
      }
      arr[, , , 1L] <- values
    } else if (length(k) == 1L) {
      if (ntstep != 1L) {
        stop("File has ", ntstep, " time steps; supply a profile 'k' of length ", ntstep)
      }
      arr[, , , 1L] <- values * k
    } else if (length(k) == ntstep) {
      for (it in seq_len(ntstep)) arr[, , , it] <- values * k[it]
    } else {
      stop("Length of 'k' (", length(k), ") must be 1 or TSTEP (", ntstep, ")")
    }
  } else if (length(d) == 4L) {
    if (!identical(as.integer(d), c(ncol, nrow, nlay, ntstep))) {
      stop("4D array 'values' must have dimensions c(", ncol, ", ", nrow, ", ",
           nlay, ", ", ntstep, "), got c(", paste(d, collapse = ", "), ")")
    }
    arr <- values
    if (!is.null(k)) {
      if (length(k) == 1L) {
        arr <- arr * k
      } else if (length(k) == ntstep) {
        for (it in seq_len(ntstep)) arr[, , , it] <- arr[, , , it] * k[it]
      } else {
        stop("Length of 'k' (", length(k), ") must be 1 or TSTEP (", ntstep, ")")
      }
    }
  } else {
    stop("'values' must be a vector, 2D matrix, 3D array, or 4D array")
  }

  if (add) {
    existing <- ncdf4::ncvar_get(nc, name, collapse_degen = FALSE)
    arr <- existing + arr
  }
  if (verbose) cat("writing", name, "to", file, "\n")
  ncdf4::ncvar_put(
    nc, name, arr,
    start = c(1L, 1L, 1L, 1L),
    count = c(ncol, nrow, nlay, ntstep)
  )
  invisible(file)
}

cmaq_read_split <- function(split, source = NULL, mw = NULL,
                            normalize = FALSE, warn_sum = TRUE) {
  if (is.character(split) && length(split) == 1L) {
    if (!file.exists(split)) stop("Split CSV file not found: ", split)
    tbl <- utils::read.csv(split, stringsAsFactors = FALSE, check.names = FALSE)
  } else if (is.data.frame(split)) {
    tbl <- as.data.frame(split, stringsAsFactors = FALSE)
  } else if (is.numeric(split) && !is.null(names(split)) &&
             all(nzchar(names(split)))) {
    tbl <- data.frame(
      species = names(split),
      factor = as.numeric(split),
      stringsAsFactors = FALSE
    )
  } else {
    stop(
      "'split' must be a CSV file path, a data.frame, or a named numeric vector"
    )
  }

  nms <- tolower(trimws(names(tbl)))
  names(tbl) <- nms

  sp_col <- intersect(c("species", "target", "cmaq_species"), nms)
  fac_col <- intersect(c("factor", "weight", "fraction", "split"), nms)
  src_col <- intersect(c("source", "pollutant", "bulk"), nms)
  mw_col <- intersect(c("mw", "molecular_weight"), nms)

  if (length(sp_col) < 1L || length(fac_col) < 1L) {
    stop(
      "Split table must contain a species column ('species'/'target'/'cmaq_species') ",
      "and a factor column ('factor'/'weight'/'fraction'/'split')"
    )
  }
  if (length(src_col) >= 1L && !is.null(source)) {
    keep <- trimws(as.character(tbl[[src_col[1]]])) == source
    if (!any(keep)) {
      stop("Source '", source, "' not found in split table column '", src_col[1], "'")
    }
    tbl <- tbl[keep, , drop = FALSE]
  } else if (length(src_col) >= 1L && is.null(source)) {
    uniq_src <- unique(trimws(as.character(tbl[[src_col[1]]])))
    if (length(uniq_src) > 1L) {
      stop(
        "Split table contains multiple sources (", paste(uniq_src, collapse = ", "),
        "); please specify 'source'"
      )
    }
  }

  species <- trimws(as.character(tbl[[sp_col[1]]]))
  factors <- as.numeric(tbl[[fac_col[1]]])
  if (any(!nzchar(species)) || anyNA(species) || any(!is.finite(factors))) {
    stop("Invalid species names or non-finite factors in split table")
  }
  if (any(factors < 0)) {
    warning("Negative split factors found in split table")
  }

  # Optional molecular weight (g/mol) conversion from g -> mol
  mw_vec <- rep(1, length(species))
  if (length(mw_col) >= 1L) {
    mw_raw <- as.numeric(tbl[[mw_col[1]]])
    if (any(!is.finite(mw_raw) | mw_raw <= 0)) {
      stop("Molecular weights in column '", mw_col[1], "' must be positive finite numbers")
    }
    mw_vec <- mw_raw
  } else if (!is.null(mw)) {
    if (length(mw) == 1L && is.numeric(mw) && is.null(names(mw))) {
      if (!is.finite(mw) || mw <= 0) stop("'mw' must be positive")
      mw_vec <- rep(as.numeric(mw), length(species))
    } else if (is.numeric(mw) && !is.null(names(mw))) {
      matched <- mw[species]
      if (anyNA(matched) || any(!is.finite(matched) | matched <= 0)) {
        stop("Missing or invalid 'mw' entries for species: ",
             paste(species[is.na(matched)], collapse = ", "))
      }
      mw_vec <- as.numeric(matched)
    } else {
      stop("'mw' must be a positive scalar or a named numeric vector matching species")
    }
  }

  # Aggregate duplicate target species if normalized later
  fac_sum <- sum(factors)
  if (normalize) {
    if (fac_sum == 0) stop("Cannot normalize split factors summing to 0")
    factors <- factors / fac_sum
  } else if (warn_sum && abs(fac_sum - 1) > 1e-3) {
    warning(
      "Split factors sum to ", signif(fac_sum, 6),
      " (expected 1.0; set normalize = TRUE or warn_sum = FALSE if intentional)"
    )
  }

  out <- data.frame(
    species = species,
    factor = factors,
    mw = mw_vec,
    eff_factor = factors / mw_vec,
    stringsAsFactors = FALSE
  )
  # Combine duplicate target species by summing effective factors
  if (anyDuplicated(out$species)) {
    agg <- stats::aggregate(eff_factor ~ species, data = out, FUN = sum)
    out <- agg
  } else {
    out <- out[, c("species", "eff_factor"), drop = FALSE]
  }
  out
}

#' Split bulk emissions into CMAQ mechanism species
#'
#' @description Splits a numeric emission object (vector, matrix, or array)
#' into CMAQ mechanism species using a reproducible split table supplied as a
#' CSV file path, a `data.frame`, or a named numeric vector.
#'
#' @param x Numeric vector, matrix, or array of bulk emissions (for example
#' total VOC/NMHC or PM2.5).
#' @param split One of:
#'   - A path to a CSV file with columns `species` and `factor` (and optionally
#'     `source` and `mw`).
#'   - A `data.frame` with the same columns.
#'   - A named numeric vector such as `c(NO = 0.9, NO2 = 0.1)`.
#' @param source Optional character pollutant name used to filter a multi-source
#' split table (column `source`, `pollutant`, or `bulk`).
#' @param mw Optional molecular weight(s) in `g/mol` to convert mass emissions
#' (`g`) to moles (`mol`): a positive scalar or a named numeric vector keyed by
#' target species name. Ignored if the split table has an `mw` column.
#' @param normalize Logical; if `TRUE`, rescale split factors so they sum to `1`
#' before applying `mw` (default `FALSE`).
#' @param warn_sum Logical; warn when split factors do not sum to `1`
#' (default `TRUE`).
#' @return A named list of numeric objects with the same shape as `x`, one per
#' target CMAQ species.
#' @export
#' @examples
#' voc <- matrix(c(10, 20, 30, 40), nrow = 2)
#' sp <- cmaq_speciate(
#'   voc,
#'   split = c(FORM = 0.1, ALD2 = 0.2, ETH = 0.3, PAR = 0.4),
#'   mw = c(FORM = 30.03, ALD2 = 44.05, ETH = 28.05, PAR = 14.03)
#' )
#' names(sp)
cmaq_speciate <- function(x,
                          split,
                          source = NULL,
                          mw = NULL,
                          normalize = FALSE,
                          warn_sum = TRUE) {
  if (!is.numeric(x)) stop("'x' must be numeric")
  tbl <- cmaq_read_split(
    split = split,
    source = source,
    mw = mw,
    normalize = normalize,
    warn_sum = warn_sum
  )
  out <- vector("list", nrow(tbl))
  names(out) <- tbl$species
  for (i in seq_len(nrow(tbl))) {
    out[[i]] <- x * tbl$eff_factor[i]
  }
  out
}

#' Speciate, expand in time, and write emissions to a CMAQ I/O API file
#'
#' @description Combines spatial gridded emissions, optional chemical
#' speciation (via CSV file, `data.frame`, or named numeric vector), optional
#' temporal profile expansion, and unit conversion `k`, writing directly to a
#' CMAQ I/O API file created by [cmaq_create()]. Analogous to [to_wrf()].
#'
#' @param x Numeric vector (length `NCOLS * NROWS`, column-fastest south to
#' north), 2D matrix `[NCOLS, NROWS]`, 3D/4D array, or an `sf` grid object
#' (such as returned by `vein::make_grid(griddesc)`).
#' @param file Character path to an existing CMAQ I/O API NetCDF file.
#' @param name Character target variable name in `file` when `split` is `NULL`.
#' @param split Optional chemical split passed to [cmaq_speciate()] (CSV path,
#' `data.frame`, or named numeric vector).
#' @param source Optional pollutant column name when `x` is an `sf` object,
#' and/or source key when `split` contains multiple sources.
#' @param profile Optional numeric temporal profile vector of length `TSTEP`
#' (or scalar multiplier).
#' @param k Numeric unit-conversion scalar applied after speciation (for
#' example `1 / 3600` to convert `g/h -> g/s`, or `1 / (3600 * mw)` when not
#' using `mw` in `split`). Default `1`.
#' @param mw Optional molecular weight(s) in `g/mol` passed to [cmaq_speciate()]
#' (when `split` is supplied) or dividing `x` directly (when `split` is `NULL`).
#' @param normalize Logical; passed to [cmaq_speciate()].
#' @param warn_sum Logical; passed to [cmaq_speciate()].
#' @param lay Integer target vertical layer (default `1L`).
#' @param add Logical; if `TRUE`, accumulate into existing values in `file`
#' (default `FALSE`).
#' @param check Logical; if `TRUE`, replace `NA` and negative values with `0`.
#' @param verbose Logical; print progress information.
#' @return Invisibly returns a named character vector of species written.
#' @importFrom ncdf4 nc_open nc_close
#' @importFrom sf st_drop_geometry
#' @export
#' @seealso [cmaq_create()], [cmaq_put()], [cmaq_speciate()]
to_cmaq <- function(x,
                    file,
                    name = NULL,
                    split = NULL,
                    source = NULL,
                    profile = NULL,
                    k = 1,
                    mw = NULL,
                    normalize = FALSE,
                    warn_sum = TRUE,
                    lay = 1L,
                    add = FALSE,
                    check = FALSE,
                    verbose = FALSE) {
  if (!file.exists(file)) stop("CMAQ file not found: ", file)
  if (length(k) != 1L || !is.numeric(k) || !is.finite(k)) {
    stop("'k' must be a single finite number")
  }

  # Read target file dimensions and available variables
  nc <- ncdf4::nc_open(file, write = FALSE)
  ncol <- nc$dim[["COL"]]$len
  nrow <- nc$dim[["ROW"]]$len
  file_vars <- setdiff(names(nc$var), "TFLAG")
  ncdf4::nc_close(nc)

  # Extract numeric array from sf object if needed
  if (inherits(x, "sf")) {
    df <- sf::st_drop_geometry(x)
    if (base::nrow(df) != ncol * nrow) {
      stop(
        "'sf' grid has ", base::nrow(df), " rows, expected NCOLS * NROWS = ",
        ncol * nrow
      )
    }
    if (all(c("col", "row") %in% names(df))) {
      ord <- order(df$row, df$col)
      df <- df[ord, , drop = FALSE]
    }
    col_pick <- source
    if (is.null(col_pick)) {
      cand <- setdiff(names(df), c("id", "col", "row"))
      num_cand <- cand[vapply(df[cand], is.numeric, logical(1))]
      if (length(num_cand) == 1L) {
        col_pick <- num_cand[1]
      } else {
        stop(
          "Please specify 'source' column in 'sf' object. Numeric candidates: ",
          paste(num_cand, collapse = ", ")
        )
      }
    } else if (!(col_pick %in% names(df))) {
      stop("Column '", col_pick, "' not found in 'sf' object")
    }
    x <- as.numeric(df[[col_pick]])
  }

  if (!is.numeric(x)) stop("'x' must be numeric or an 'sf' object")

  if (!is.null(split)) {
    pieces <- cmaq_speciate(
      x = x,
      split = split,
      source = source,
      mw = mw,
      normalize = normalize,
      warn_sum = warn_sum
    )
    missing_vars <- setdiff(names(pieces), file_vars)
    if (length(missing_vars) > 0L) {
      stop(
        "Target CMAQ species not present in ", file, ": ",
        paste(missing_vars, collapse = ", ")
      )
    }
  } else {
    if (is.null(name) || !is.character(name) || length(name) != 1L) {
      stop("Provide either 'split' or a single target variable 'name'")
    }
    if (!(name %in% file_vars)) {
      stop("Variable '", name, "' not present in ", file)
    }
    val <- x
    if (!is.null(mw)) {
      if (length(mw) != 1L || !is.numeric(mw) || !is.finite(mw) || mw <= 0) {
        stop("'mw' must be a single positive finite number when 'split' is NULL")
      }
      val <- val / mw
    }
    pieces <- list(val)
    names(pieces) <- name
  }

  mult <- if (is.null(profile)) k else profile * k
  for (sp_name in names(pieces)) {
    cmaq_put(
      file = file,
      name = sp_name,
      values = pieces[[sp_name]],
      k = mult,
      lay = lay,
      add = add,
      check = check,
      verbose = verbose
    )
  }
  invisible(names(pieces))
}
