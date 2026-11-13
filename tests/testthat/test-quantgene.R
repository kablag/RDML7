test_that("QuantGene native files are detected separately from text exports", {
  expect_identical(detectRDMLFormat("run.fqd", "read"), "quantgene-9600")
  expect_identical(detectRDMLFormat("run.txt", "read"), "fqd")
})

test_that("QuantGene preserves curves and assigned reactions", {
  file <- system.file("extdata", "quantgene", "20241217_203720.fqd", package = "RDML7")
  expect_true(nzchar(file))
  parsed <- .rdmlImportQuantgene(file)
  expect_identical(parsed$serialNumber, "666190318")
  expect_length(parsed$series, 3L)
  for (series in parsed$series) {
    expect_equal(dim(series$fdata), c(30L, 25L))
    expect_equal(series$fdata$cyc, seq_len(30L))
    expect_false(anyNA(as.matrix(series$fdata)))
    expect_identical(names(series$fdata)[-1L], series$description$fdataName)
  }
  x <- readRDML(file, showProgress = FALSE)
  table <- asTable(x, namePattern = "{runId}_{reactId}_{target}")
  expect_equal(nrow(table), 72L)
  expect_equal(sort(unique(as.integer(table$reactId))),
               sort(unique(parsed$series[[1]]$description$reactId)))
  expect_equal(nrow(validateRDML(x)), 0L)
})

test_that("QuantGene fluorescence and Cq match the native records", {
  parsed <- .rdmlImportQuantgene(system.file(
    "extdata", "quantgene", "20241217_203720.fqd", package = "RDML7"
  ))
  desc <- parsed$series[[1]]$description
  expect_equal(desc$reactId[1], 15L)
  expect_identical(desc$sample[1], "36.2")
  expect_identical(desc$target[1], "677F")
  expect_identical(desc$targetDyeId[1], "FAM")
  expect_equal(desc$cq[1], 14.074251622726047)
  expect_equal(parsed$series[[1]]$fdata[[2]][1], 1477.05)
  expect_equal(parsed$series[[2]]$fdata[[2]][1], 1477.05)
  expect_equal(parsed$series[[3]]$fdata[[2]][1], 0.0001)
  file <- tempfile(fileext = ".xml")
  on.exit(unlink(file))
  x <- buildRDMLImport(parsed)
  writeRDML(x, file)
  restored <- readRDML(file, showProgress = FALSE)
  expect_equal(nrow(validateRDML(restored)), 0L)
  request <- asTable(x, namePattern = "{runId}_{reactId}_{target}")
  expect_identical(request$position[1], "B03")
  expect_equal(getFData(restored, request = request), getFData(x, request = request))
})

test_that("QuantGene malformed data fails clearly", {
  file <- tempfile(fileext = ".fqd")
  on.exit(unlink(file))
  writeBin(charToRaw("not an FQD file"), file)
  expect_error(readRDML(file), "QuantGene FQD header")
  expect_error(.quantgeneRecords(raw(17L)), "Invalid or unsupported")
  bytes <- readBin(system.file(
    "extdata", "quantgene", "20241217_203720.fqd", package = "RDML7"
  ), "raw", 100000L)
  payload <- memDecompress(bytes[-(1:10)], "gzip")
  expect_error(.quantgeneRecords(head(payload, -1L)), "Invalid or unsupported")
})

test_that("QuantGene serialized strings retain UTF-8 sample names", {
  header <- as.raw(c(0, 1, 0, 0, 0, 255, 255, 255, 255, 1, 0, 0, 0, 0, 0, 0, 0))
  value <- enc2utf8("\u041e\u0431\u0440\u0430\u0437\u0435\u0446")
  record <- c(as.raw(c(6, 1, 0, 0, 0, nchar(value, type = "bytes"))), charToRaw(value))
  expect_identical(.quantgeneRecords(c(header, record, as.raw(11)))$root, value)
})
