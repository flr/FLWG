# as_flextable.R - Convert FLR objects to flextable tables
# FLWG/R/as_flextable.R

# Authors: Ernesto JARDIM <ernesto.jardim@ipma.pt>
#          Colin MILLAR <colin.millar@ices.dk>
#          Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

#' Convert FLR objects to flextable tables
#'
#' Generic extended from [flextable::as_flextable()] to FLR objects.
#'
#' @param x An `FLQuant`, `FLQuantPoint` or `FLQuants` object.
#' @param ... Further arguments passed to the method.
#'
#' @return A `flextable` object.
#'
#' @name as_flextable
#' @aliases as_flextable-methods
#' @import FLCore
#' @import flextable
#' @importFrom methods is setGeneric setMethod
#' @export

setGeneric("as_flextable", function(x, ...) standardGeneric("as_flextable"),
  useAsDefault=flextable::as_flextable)

#' @describeIn as_flextable Single age quants give one value column labelled
#'   with the age. Multiple ages give one column per age. Objects with
#'   iterations show the median and MAD of each cell as `median (MAD)`.
#' @param formatter Function taking a numeric vector and returning a character
#'   vector of formatted values. Defaults to [table_numbers()].
#' @exportMethod as_flextable
#' @examples
#' \dontrun{
#' as_flextable(FLQuant(rlnorm(50, 7, .3),
#'   dimnames=list(age=1, year=2000:2004, iter=1:10)))
#' }

setMethod("as_flextable", signature(x="FLQuant"),
  function(x, formatter=table_numbers) {

    # CHECK single unit, season and area
    if(any(dim(x)[3:5] != 1))
      stop("FLQuant must have a single unit, season and area")

    # FORMAT number
    fmt <- formatter

    if(dim(x)[6] > 1) {
      # SHOW median (MAD) per year and age for iters
      s <- .median_mad(x)
      m <- t(matrix(paste0(fmt(as.vector(s[1, , , , , ])), " (",
        fmt(as.vector(s[2, , , , , ])), ")"), nrow=dim(x)[1]))
      colnames(m) <- dimnames(x)$age
      ft <- data.frame(year=dimnames(x)$year, m,
        stringsAsFactors=FALSE, check.names=FALSE)
    }
    else if(dim(x)[1] == 1) {
      # SHOW single age as one value column labelled with the age
      ft <- data.frame(year=dimnames(x)$year, fmt(x[drop=TRUE]),
        stringsAsFactors=FALSE, check.names=FALSE)
      names(ft)[2] <- dimnames(x)$age
    }
    else {
      # CONVERT to year~age data.frame
      df <- as.data.frame(t(x[drop=TRUE]), row.names=FALSE)
      df[] <- lapply(df, fmt)

      # ADD year column
      ft <- cbind(year=dimnames(x)$year, df)
    }

    # CREATE flextable
    autofit(flextable(ft))
})

#' @describeIn as_flextable Shows the requested summary columns (lowq, median,
#'   uppq) by year for an `FLQuantPoint` with a single quant (age).
#' @param columns Names of the columns to show.
#' @exportMethod as_flextable
#' @examples
#' \dontrun{
#' as_flextable(FLQuantPoint(FLQuant(rlnorm(50, 7, .3),
#'   dimnames=list(age=1, year=2000:2004, iter=1:10))))
#' }
setMethod("as_flextable", signature(x="FLQuantPoint"),
  function(x, columns=c('lowq', 'median', 'uppq'), formatter=table_numbers) {

    # CHECK length(quant) = 1
    if(dim(x)[1] > 1)
      stop("FLQuantPoint must have a single quant (age)")

    # CONVERT to year~age data.frame
    df <- as.data.frame(x[drop=TRUE], row.names=FALSE)[, columns]

    # FORMAT number
    df[] <- lapply(df, formatter)

    # ADD year column
    ft <- cbind(year=dimnames(x)$year, df)

    # CREATE flextable
    autofit(flextable(ft))
})

#' @describeIn as_flextable Each named element becomes a group of columns
#'   headed by its name, joined by year. Elements with iterations show
#'   `median (MAD)`. If any element is an `FLQuantPoint`, a second header row
#'   shows the summary column names (lowq, median, uppq).
#' @exportMethod as_flextable
#' @examples
#' \dontrun{
#' as_flextable(FLQuants(SSB=FLQuant(rlnorm(5, 7, .3),
#'   dimnames=list(age=1, year=2000:2004, iter=1:10))))
#' }
setMethod("as_flextable", signature(x="FLQuants"),
  function(x) {

    # CHECK single quant (age) for all objects
    if(!all(vapply(x, function(e) dim(e)[1] == 1, logical(1))))
      stop("FLQuants objects must have a single quant (age)")

    # KEEP lowq, median and uppq for FLQuantPoint objects, SHOW median (MAD) for iters
    pts <- any(vapply(x, is, logical(1), "FLQuantPoint"))

    # CONVERT each object with its own method, keep value columns labelled
    parts <- lapply(seq_along(x), function(i) {
      nm <- names(x)[i]
      el <- x[[i]]
      if(!is(el, "FLQuantPoint") && dim(el)[6] > 1) {
        # COMPUTE median (MAD) across iterations per year
        s <- .median_mad(el)
        dat <- data.frame(year=dimnames(el)$year,
          value=paste0(table_numbers(as.vector(s[1, , , , , ])), " (",
            table_numbers(as.vector(s[2, , , , , ])), ")"),
          stringsAsFactors=FALSE)
      }
      else
        dat <- as_flextable(el)$body$dataset
      vals <- dat[setdiff(names(dat), "year")]
      second <- if(is(el, "FLQuantPoint")) names(vals) else rep("", ncol(vals))
      keys <- paste(nm, seq_along(vals), sep="_")
      names(vals) <- keys
      list(df=cbind(dat["year"], vals),
        map=data.frame(keys=keys, top=nm, second=second, stringsAsFactors=FALSE))
    })

    # JOIN objects by year
    df <- Reduce(function(a, b) merge(a, b, by="year", all=TRUE),
      lapply(parts, `[[`, "df"))
    map <- do.call(rbind, lapply(parts, `[[`, "map"))

    # SET single header row with object names when no FLQuantPoint
    if(!pts) {
      names(df) <- c("year", map$top)
      return(autofit(flextable(df)))
    }

    # SET two header rows, object names then iter (lowq, median, uppq)
    ft <- flextable(df)
    ft <- set_header_df(ft, key="keys",
      mapping=data.frame(keys=names(df), top=c("", map$top),
        second=c("year", map$second), stringsAsFactors=FALSE))
    ft <- merge_h(ft, part="header", i=1)
    ft <- align(ft, align="center", part="header")
    autofit(ft)
})
