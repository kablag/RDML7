# RDML7

[![Published in Bioinformatics](https://img.shields.io/badge/published%20in-Bioinformatics-ff69b4.svg?style=flat)](https://doi.org/10.1093/bioinformatics/btx528)

`RDML7` is an R package for reading, manipulating, validating, converting, and
writing quantitative PCR data. The current implementation uses S7 value
objects, a camelCase functional API, and an extensible file-format registry.

The original RDML package is described in:

> Stefan Rödiger, Michał Burdukiewicz, Andrej-Nikolai Spiess, Konstantin
> Blagodatskikh. *Enabling reproducible real-time quantitative PCR research:
> the RDML package*. Bioinformatics. https://doi.org/10.1093/bioinformatics/btx528

## Installation

```r
install.packages("remotes")
remotes::install_github("kablag/RDML7")
```

## Basic workflow

```r
library(RDML7)

x <- readRDML("experiment.rdml")

summary(x)
validateRDML(x)

metadata <- asTable(x)

amp <- getFData(
  x,
  dpType = "adp",
  longTable = TRUE
)

writeRDML(
  x,
  "experiment-copy.rdml"
)
```

RDML uses value semantics:

```r
x <- setFData(
  x,
  fdata,
  description,
  fdataType = "adp"
)
```

## Formats

```r
listRDMLFormats()
```

Additional readers/writers can be registered with `registerRDMLFormat()` or
loaded from module files with `loadRDMLModule()`.

QuantGene 9600 native `.fqd` files are detected automatically:

```r
x <- readRDML("experiment.fqd")
```

The `quantgene-9600` reader imports assigned wells, sample and target names,
dyes, Cq values, raw and calibrated fluorescence, and saved processed curves
as separate runs. Support covers the single-stage amplification format in
the supplied files (schemas 4 and 5). Multiple acquisition stages and melting
data are rejected explicitly. Vendor task codes are retained in the parser
description; sample types default to unknown. Analysis settings, thermal
protocols, reports and vendor-specific results are not converted to RDML.

## RDES

RDES import and export are supported:

```r
x <- readRDML(
  "run_amplification.tsv",
  format = "rdes"
)

x <- readRDML(
  "run_amplification.tsv",
  format = "rdes",
  companionFile = "run_melting.tsv"
)

writeRDML(
  x,
  "run.tsv",
  format = "rdes",
  rdesType = "both"
)
```

See `vignette("RDES", package = "RDML")`.

## Legacy compatibility

Older names such as `AsTable()`, `GetFData()`, `SetFData()` and `MergeRDMLs()`,
remain available for dependent packages. New code should use
the camelCase API.
