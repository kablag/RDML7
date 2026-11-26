test_that("registerRDMLFormat has the minimal public API", {
  expect_identical(
    names(formals(registerRDMLFormat)),
    c(
      "name",
      "extensions",
      "reader",
      "writer"
    )
  )
})


test_that("listRDMLFormats exposes only dispatch information", {
  expect_identical(
    names(listRDMLFormats()),
    c(
      "format",
      "extensions",
      "read",
      "write"
    )
  )
})


test_that("the first registered reader is the default for an extension", {
  namesToRemove <- c(
    "test-first-default",
    "test-second-default"
  )

  on.exit(
    for (name in namesToRemove) {
      try(
        unregisterRDMLFormat(name),
        silent = TRUE
      )
    },
    add = TRUE
  )

  registerRDMLFormat(
    "test-first-default",
    extensions = "defaultqpcr",
    reader = function(fileName, ...) rdmlType()
  )

  registerRDMLFormat(
    "test-second-default",
    extensions = "defaultqpcr",
    reader = function(fileName, ...) rdmlType()
  )

  expect_identical(
    detectRDMLFormat("x.defaultqpcr", "read"),
    "test-first-default"
  )

  expect_identical(
    .rdmlResolveFormat(
      "x.defaultqpcr",
      format = "test-second-default",
      operation = "read"
    )$name,
    "test-second-default"
  )
})


test_that("read and write defaults are operation-specific", {
  namesToRemove <- c(
    "test-reader-default",
    "test-writer-default"
  )

  on.exit(
    for (name in namesToRemove) {
      try(
        unregisterRDMLFormat(name),
        silent = TRUE
      )
    },
    add = TRUE
  )

  registerRDMLFormat(
    "test-reader-default",
    extensions = "opqpcr",
    reader = function(fileName, ...) rdmlType()
  )

  registerRDMLFormat(
    "test-writer-default",
    extensions = "opqpcr",
    writer = function(x, fileName, ...) invisible(fileName)
  )

  expect_identical(
    detectRDMLFormat("x.opqpcr", "read"),
    "test-reader-default"
  )

  expect_identical(
    detectRDMLFormat("x.opqpcr", "write"),
    "test-writer-default"
  )
})


test_that("built-in overlapping extensions have stable defaults", {
  expect_identical(
    detectRDMLFormat("x.csv", "read"),
    "csv"
  )

  expect_identical(
    detectRDMLFormat("x.txt", "read"),
    "fqd"
  )

  expect_identical(
    detectRDMLFormat("x.tsv", "read"),
    "rdes"
  )

  expect_identical(
    detectRDMLFormat("x.csv", "write"),
    "rdes"
  )

  expect_identical(
    detectRDMLFormat("x.txt", "write"),
    "rdes"
  )

  expect_identical(
    detectRDMLFormat("x.qstd", "read"),
    "innova-qstd"
  )

  expect_identical(
    detectRDMLFormat("x.pcrd", "read"),
    "biorad-pcrd"
  )
})


test_that("Bio-Rad PCRD imports encrypted amplification data", {
  fileName <- system.file(
    "extdata", "CFX96_5-Target Linearity.pcrd", package = "RDML7"
  )
  expect_true(nzchar(fileName))

  x <- readRDML(fileName, showProgress = FALSE)
  table <- asTable(x)
  fluorescence <- getFData(x)

  expect_s7_class(x, rdmlType)
  expect_equal(nrow(table), 280L)
  expect_equal(
    sort(unique(table$targetDyeId)),
    sort(c("FAM", "HEX", "Texas Red", "Cy5", "Quasar 705"))
  )
  expect_true(all(table$sampleType == "std"))
  expect_true(all(table$adp))
  expect_false(any(table$mdp))
  expect_equal(dim(fluorescence), c(50L, 281L))
  expect_equal(fluorescence$cyc, seq_len(50L))
  expect_equal(nrow(validateRDML(x)), 0L)
})


test_that("Innova QSTD imports plate assignments, curves, and run metadata", {
  fileName <- system.file("extdata", "innova.qstd", package = "RDML7")
  expect_true(nzchar(fileName))

  x <- readRDML(fileName, showProgress = FALSE)
  table <- asTable(x)

  expect_s7_class(x, rdmlType)
  expect_equal(nrow(table), 160L)
  expect_equal(sort(unique(table$targetDyeId)), c("FAM", "HEX"))
  expect_true(all(table$position %in% sprintf(
    "%s%02d",
    rep(LETTERS[1:8], each = 10),
    rep(2:11, times = 8)
  )))
  expect_true(all(table$adp))
  expect_false(any(table$mdp))
  expect_equal(nrow(getFData(x)), 40L)
  expect_equal(ncol(getFData(x)), 161L)
  expect_equal(nrow(validateRDML(x)), 0L)

  experiment <- x$experiment[["innova"]]
  run <- experiment$run[["2026-09-14 17:24:03"]]
  expect_match(experiment$description, "О357")
  expect_match(run$instrument, "IRTP 96-X5")
  expect_identical(run$dataCollectionSoftware$name, "PCR Analyzer96")
  expect_identical(run$dataCollectionSoftware$version, "1.1.1")
  expect_identical(as.character(run$runDate), "2026-09-14 17:24:03")
  expect_length(run$experimenter, 1L)
})


test_that("Innova QSTD reads the sample name only from its well record field", {
  sourceFile <- system.file("extdata", "innova.qstd", package = "RDML7")
  bytes <- readBin(sourceFile, what = "raw", n = file.size(sourceFile))
  strings <- .qstdStrings(bytes, to = 60000L)
  well <- strings[strings$value == "A2", ][1L, ]
  sampleOffset <- well$offset + 8L + 2L * well$size

  # Leave the sample field empty and put a string-like value after it.
  bytes[sampleOffset + seq_len(14L)] <- as.raw(
    c(0, 0, 0, 0, 3, 0, 0, 0, 66, 0, 65, 0, 68, 0)
  )
  testFile <- tempfile(fileext = ".qstd")
  on.exit(unlink(testFile), add = TRUE)
  writeBin(bytes, testFile)

  table <- asTable(readRDML(testFile, showProgress = FALSE))
  expect_identical(unique(table$sample[table$position == "A02"]), "Well A2")
  expect_identical(unique(table$sample[table$position == "A03"]), "\u0413\u0426-365")
})


test_that("Innova QSTD imports an unaligned amplification data block", {
  sourceFile <- system.file("extdata", "innova.qstd", package = "RDML7")
  bytes <- readBin(sourceFile, what = "raw", n = file.size(sourceFile))
  strings <- .qstdStrings(bytes, to = 60000L)
  wells <- strings[grepl("^[A-Z]+[1-9][0-9]*$", strings$value), , drop = FALSE]
  wells <- wells[!duplicated(wells$value), , drop = FALSE]
  curve <- .qstdFindCurveOffset(
    bytes,
    from = max(wells$offset),
    wellCount = nrow(wells),
    configuredDyes = 5L
  )

  expect_false(is.null(curve))
  split <- curve$offset
  shifted <- c(
    bytes[seq_len(split)],
    as.raw(c(0L, 0L)),
    bytes[seq.int(split + 1L, length(bytes))]
  )
  testFile <- tempfile(fileext = ".qstd")
  on.exit(unlink(testFile), add = TRUE)
  writeBin(shifted, testFile)

  x <- readRDML(testFile, showProgress = FALSE)

  expect_s7_class(x, rdmlType)
  expect_equal(nrow(asTable(x)), 160L)
  expect_equal(nrow(getFData(x)), 40L)
})


test_that("DTprime ignores service sections after optical measurements", {
  sourceFile <- system.file("extdata", "cd53_efficiency.r96", package = "RDML7")
  testFile <- tempfile(fileext = ".r96")
  on.exit(unlink(testFile), add = TRUE)

  contents <- readBin(sourceFile, what = "raw", n = file.info(sourceFile)$size)
  footer <- charToRaw("\r\n$HASH: $ DEADBEEF\r\n")
  writeBin(c(contents, footer), testFile)

  x <- readRDML(testFile, showProgress = FALSE)

  expect_s7_class(x, rdmlType)
  expect_gt(length(x$experiment), 0L)
})


test_that("files without an extension require explicit format", {
  expect_error(
    detectRDMLFormat("no-extension", "read"),
    "without an extension"
  )
})


test_that("unknown extensions fail clearly", {
  expect_error(
    detectRDMLFormat("x.unknownqpcr", "read"),
    "No registered read format"
  )
})


test_that("duplicate format names are rejected", {
  name <- "test-duplicate-name"

  on.exit(
    try(
      unregisterRDMLFormat(name),
      silent = TRUE
    ),
    add = TRUE
  )

  registerRDMLFormat(
    name,
    extensions = "dupqpcr",
    reader = function(fileName, ...) rdmlType()
  )

  expect_error(
    registerRDMLFormat(
      name,
      extensions = "dup2qpcr",
      reader = function(fileName, ...) rdmlType()
    ),
    "already registered"
  )
})


test_that("a format must provide a reader or writer", {
  expect_error(
    registerRDMLFormat(
      "test-empty-format",
      extensions = "emptyqpcr"
    ),
    "at least one"
  )
})
