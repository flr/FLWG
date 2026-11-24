# FLWG

## Overview
FLWG contains helper methods to convert FLR objects to `flextable` tables for working group reports. Iterations are summarised as `median (MAD)`, and FLQuantPoint objects as lowq, median and uppq.

## Installation
To install this package from source, start R in the package directory and enter:

```
  install.packages(".", repos=NULL, type="source")
```

or directly from the github repository by using:

```
  remotes::install_github("flr/FLWG")
```

## Usage
```
  library(FLWG)
  library(FLCore)

  data(ple4)
  as_flextable(stock.n(ple4)[1])
  as_flextable(FLQuants(SSB=ssb(ple4), R=rec(ple4)))
```

## Documentation
- Help pages: `?as_flextable`, `?table_numbers`

## License
Released under the [EUPL-1.2](https://joinup.ec.europa.eu/collection/eupl/eupl-text-eupl-12).

## Contact
You are welcome to:

- Submit suggestions and bug-reports at: <https://github.com/flr/FLWG/issues>
- Compose a friendly e-mail to: <iago.mosqueira@wur.nl>
- Authors: Ernesto Jardim, Colin Millar and Iago Mosqueira
- Maintainer: Iago Mosqueira (WMR) <iago.mosqueira@wur.nl>
