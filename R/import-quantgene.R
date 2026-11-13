# QuantGene 9600 native FQD importer ---------------------------------------

# Read the data records only; never instantiate serialized .NET classes.
.quantgeneRecords <- function(bytes) {
  con <- rawConnection(bytes)
  on.exit(close(con))
  objects <- new.env(parent = emptyenv())
  schemas <- new.env(parent = emptyenv())
  abort <- function() stop("Invalid or unsupported QuantGene FQD data", call. = FALSE)
  take <- function(n) {
    if (!is.finite(n) || n < 0 || n > length(bytes)) abort()
    z <- readBin(con, "raw", n)
    if (length(z) != n) abort()
    z
  }
  byte <- function() as.integer(take(1L))
  integer32 <- function() readBin(take(4L), "integer", 1L, size = 4L, endian = "little")
  count <- function() {
    n <- integer32()
    if (is.na(n) || n < 0 || n > length(bytes)) abort()
    n
  }
  string <- function() {
    n <- 0
    for (shift in seq(0, 28, 7)) {
      b <- byte()
      n <- n + (b %% 128) * 2^shift
      if (b < 128) {
        value <- rawToChar(take(n))
        Encoding(value) <- "UTF-8"
        return(value)
      }
    }
    abort()
  }
  primitive <- function(type, n = 1L) {
    if (type == 18L) return(string())
    sizes <- c(`1` = 1, `2` = 1, `3` = 2, `6` = 8, `7` = 2,
               `8` = 4, `9` = 8, `10` = 1, `11` = 4, `12` = 8,
               `13` = 8, `14` = 2, `15` = 4, `16` = 8)
    size <- sizes[as.character(type)]
    if (is.na(size)) abort()
    z <- take(n * size)
    if (type %in% c(6L, 11L)) {
      return(readBin(z, "numeric", n, size = size, endian = "little"))
    }
    # Date/time and Int64 values are retained as bytes (not used as coordinates).
    if (size == 8L) return(z)
    readBin(z, "integer", n, size = size, signed = !type %in% c(1, 2, 3, 14),
            endian = "little")
  }
  extra <- function(type) {
    if (type %in% c(0L, 7L)) return(byte())
    if (type == 3L) return(string())
    if (type == 4L) return(list(string(), integer32()))
    NULL
  }
  values <- function(schema) {
    z <- lapply(seq_along(schema$types), function(i) {
      if (schema$types[i] == 0L) primitive(schema$extra[[i]]) else record()
    })
    names(z) <- schema$names
    z
  }
  record <- function() {
    type <- byte()
    if (type == 12L) {
      integer32(); string()
      return(record())
    }
    if (type %in% c(4L, 5L)) {
      id <- as.character(integer32())
      string() # Serialized class name, never loaded or instantiated.
      n <- count()
      memberNames <- replicate(n, string())
      types <- as.integer(take(n))
      schema <- list(names = memberNames, types = types, extra = lapply(types, extra))
      if (type == 5L) integer32()
      schemas[[id]] <- schema
      z <- values(schema)
    } else if (type == 1L) {
      id <- as.character(integer32())
      schema <- schemas[[as.character(integer32())]]
      if (is.null(schema)) abort()
      z <- values(schema)
    } else if (type == 6L) {
      id <- as.character(integer32())
      z <- string()
    } else if (type == 9L) {
      return(structure(integer32(), class = "quantgeneReference"))
    } else if (type == 10L) {
      return(NULL)
    } else if (type == 8L) {
      return(primitive(byte()))
    } else if (type %in% c(13L, 14L)) {
      return(structure(if (type == 13L) byte() else count(), class = "quantgeneNulls"))
    } else if (type %in% c(7L, 15L, 16L, 17L)) {
      id <- as.character(integer32())
      if (type == 7L) {
        arrayType <- byte()
        rank <- count()
        if (rank < 1L || rank > 3L || arrayType > 2L) abort()
        dims <- replicate(rank, count())
        binaryType <- byte()
        elementType <- extra(binaryType)
      } else {
        dims <- count()
        binaryType <- if (type == 15L) 0L else 2L
        elementType <- if (type == 15L) byte() else NULL
      }
      n <- prod(dims)
      if (n > length(bytes)) abort()
      if (binaryType == 0L) {
        z <- primitive(elementType, n)
      } else {
        z <- vector("list", n)
        i <- 1L
        while (i <= n) {
          v <- record()
          if (inherits(v, "quantgeneNulls")) {
            if (v < 1L || i + v - 1L > n) abort()
            i <- i + as.integer(v)
          } else {
            z[i] <- list(v)
            i <- i + 1L
          }
        }
      }
      if (length(dims) > 1L) z <- list(dims = dims, values = z)
    } else abort()
    assign(id, z, envir = objects)
    z
  }
  if (!identical(take(17L), as.raw(c(0, 1, 0, 0, 0, 255, 255, 255, 255,
                                     1, 0, 0, 0, 0, 0, 0, 0)))) abort()
  ended <- FALSE
  while (seek(con) < length(bytes)) {
    pos <- seek(con)
    if (byte() == 11L) {
      ended <- TRUE
      break
    }
    seek(con, pos)
    record()
  }
  if (!ended) abort()
  resolve <- function(x) {
    if (!inherits(x, "quantgeneReference")) return(x)
    id <- as.character(as.integer(x))
    if (!exists(id, objects, inherits = FALSE)) abort()
    objects[[id]]
  }
  list(root = objects[["1"]], resolve = resolve)
}

.rdmlImportQuantgene <- function(fileName, showProgress = TRUE) {
  bytes <- readBin(fileName, "raw", n = file.info(fileName)$size)
  if (length(bytes) < 28L || !identical(bytes[1:10], charToRaw("pcrfqd0001"))) {
    stop("Unsupported QuantGene FQD header", call. = FALSE)
  }
  parsed <- tryCatch(
    .quantgeneRecords(memDecompress(bytes[-(1:10)], type = "gzip")),
    error = function(e) stop("Cannot read QuantGene FQD: ", conditionMessage(e), call. = FALSE)
  )
  d <- parsed$resolve
  root <- parsed$root
  items <- function(x) {
    x <- d(x)
    lapply(seq_len(x[["Items.Count"]]), function(i) d(x[[paste0("Items[", i - 1L, "]")]]))
  }
  raw <- items(root$RawData)
  if (!length(raw)) stop("QuantGene FQD contains no fluorescence measurements", call. = FALSE)
  stages <- unique(vapply(raw, function(x) x$StageIndex, integer(1)))
  if (length(stages) != 1L || !is.null(d(d(root$Analysis)$MeltData))) {
    stop("QuantGene FQD with multiple acquisition stages or melting data is not supported", call. = FALSE)
  }
  dyes <- items(root$Dyes)
  detectors <- items(root$Detectors)
  results <- items(d(d(root$Analysis)$Result)$CtWcResults)
  rows <- list()
  for (well in items(d(root$Plate)$Wells)) {
    for (task in items(well$Tasks)) {
      for (assay in items(task$AssayTasks)) {
        channel <- assay$ChannelIndex
        detector <- detectors[[match(d(task$DetectorName), vapply(detectors, function(x) d(x$Name), ""))]]
        definition <- items(detector$Assays)
        dyeNames <- vapply(definition, function(x) d(x$DyeName), "")
        dye <- dyeNames[vapply(dyeNames, function(name) {
          any(vapply(dyes, function(x) d(x$Name) == name && x$Channel == channel + 1L, logical(1)))
        }, logical(1))]
        if (length(dye) != 1L) stop("Cannot resolve QuantGene assay dye", call. = FALSE)
        cq <- Filter(function(x) x$WellIndex == well$WellIndex && x$ChannelIndex == channel, results)
        sample <- d(well$SampleId)
        if (is.null(sample) || !nzchar(sample)) sample <- paste0("well_", well$WellIndex + 1L)
        rows[[length(rows) + 1L]] <- data.frame(
          expId = "exp1", runId = "raw_data", reactId = well$WellIndex + 1L,
          sample = sample, sampleType = "unkn", target = d(task$DetectorName),
          targetDyeId = dye, cq = if (length(cq) && cq[[1L]]$Ct > 0) cq[[1L]]$Ct else NA_real_,
          channel = channel, wellIndex = well$WellIndex,
          taskType = assay$TaskType, omit = well$Omit,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  description <- data.table::rbindlist(rows)
  if (!nrow(description)) stop("QuantGene FQD contains no assigned assays", call. = FALSE)
  description$fdataName <- paste(description$reactId, description$target, description$channel, sep = "_")
  makeSeries <- function(field, runId) {
    fdata <- data.frame(cyc = vapply(raw, function(x) x$CycleIndex + 1L, integer(1)))
    for (i in seq_len(nrow(description))) {
      fdata[[description$fdataName[i]]] <- vapply(raw, function(x) {
        a <- d(x[[field]])
        if (length(a$dims) != 2L || description$channel[i] >= a$dims[1L] ||
            description$wellIndex[i] >= a$dims[2L]) {
          stop("Invalid QuantGene fluorescence dimensions", call. = FALSE)
        }
        a$values[description$channel[i] * a$dims[2L] + description$wellIndex[i] + 1L]
      }, numeric(1))
    }
    desc <- data.table::copy(description)
    desc$runId <- runId
    newRDMLImportSeries("adp", fdata, desc)
  }
  series <- list(makeSeries("RawIntensities", "raw_data"),
                 makeSeries("Intensities", "calibrated_data"))
  processed <- d(d(root$Analysis)$CtData)
  if (!is.null(processed)) {
    keys <- d(processed$Intensities)
    plate <- d(d(root$Plate)$PlateType)
    indices <- match(description$channel * plate$ColumnCount * plate$RowCount +
                       description$wellIndex, keys)
    if (anyNA(indices)) stop("QuantGene processed curve mapping is incomplete", call. = FALSE)
    fdata <- data.frame(cyc = series[[1L]]$fdata$cyc)
    for (i in seq_len(nrow(description))) {
      curve <- d(processed[[paste0("Intensities.", indices[i] - 1L)]])
      if (length(curve) != nrow(fdata)) {
        stop("QuantGene processed curve length mismatch", call. = FALSE)
      }
      fdata[[description$fdataName[i]]] <- curve
    }
    desc <- data.table::copy(description)
    desc$runId <- "processed_data"
    series[[length(series) + 1L]] <- newRDMLImportSeries("adp", fdata, desc)
  }
  newRDMLImportData(
    series = series,
    publisher = "QuantGene 9600", serialNumber = d(d(root$RunInfo)$SerialNo),
    format = "quantgene-9600"
  )
}
