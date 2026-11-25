# ices.R - ICES advice tables for catch options and interim year
# FLWG/R/ices.R

# Authors: Ernesto JARDIM <ernesto.jardim@ipma.pt>
#          Colin MILLAR <colin.millar@ices.dk>
#          Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

#' @importFrom utils globalVariables
NULL

globalVariables(c(".SD", "basis", "catch", "label", "SSB", "ssbchange", "tacchange", "advicechange"))

# Label of each scenario: user labels replace or add to the defaults, matched by name
catch_options_label <- function(basis, labels=NULL, sy, iy) {
  lab <- c(advice="MSY approach", Fmsy="F~MSY~",
    lFmsy="F = F~MSY lower~", uFmsy="F = F~MSY upper~", F0="F = 0",
    Fpa="F~pa~", Flim="F~lim~", Bpa=paste0("SSB (", sy, ") = B~pa~"),
    Blim=paste0("SSB(", sy, ")=B~lim~"),
    MSYBtrigger=paste0("SSB(", sy, ") = MSY B~trigger~"),
    lastF=paste0("F~", iy, "~"), rotac="Roll-over TAC")
  if(!is.null(labels))
    lab[names(labels)] <- labels
  out <- unname(lab[basis])
  out[is.na(out)] <- basis[is.na(out)]
  out
}

#' Catch options data for ICES advice tables
#'
#' Computes, for each scenario, the catch, landings, discards, F, SSB and
#' percentage changes in the advice and TAC, as numeric values, with a label
#' for each scenario. Pass the output to [flex_catch_options()] to build the
#' flextable.
#'
#' The years are fixed offsets from the final year of the `advice` run: the
#' final year (`sy`) is `maxyear` and the year before (`fy`) is `sy - 1`. The
#' SSB change is relative to SSB in `fy` of the `advice` run.
#'
#' @param runs Named list of projected `FLStock` objects, one row per run, in
#'   the order of `runs`. It must include an `advice` run.
#' @param advice Advice value for the catch in the advice year.
#' @param tac TAC value for the catch in the advice year. Defaults to `advice`.
#' @param ages Youngest and oldest ages used for total and landings F.
#' @param discards.ages Youngest and oldest ages used for discards F.
#' @param labels Optional named character vector of labels, matched by name to
#'   `runs`. Names not in the default labels add a label; others replace the
#'   default. Runs without a label keep their name.
#'
#' @return A `data.table` with one row per run, with columns `basis` (run name),
#'   `label`, and the numeric values. The attribute `meta` holds the years,
#'   ages, advice and TAC used.
#'
#' @import data.table
#' @export
#' @examples
#' \dontrun{
#' catch_options(runs, advice=3675, ages=2:6, discards.ages=1:3,
#'   labels=c(extra="Scenario X"))
#' }
catch_options <- function(runs, advice, tac=advice, ages, discards.ages,
  labels=NULL) {

  if(is.null(names(runs)) || anyDuplicated(names(runs)) ||
      !"advice" %in% names(runs))
    stop("runs must be a uniquely named list that includes an 'advice' run")

  sy <- dims(runs$advice)$maxyear
  fy <- ac(sy - 1)
  iy <- ac(sy - 2)
  sy <- ac(sy)

  tabs <- lapply(runs, function(x) {
    model.frame(FLQuants(
      c(metrics(window(x, start=fy, end=fy),
        list(catch=catch, landings=landings, discards=discards, F=fbar,
        Fwanted=function(z) Fwanted(z, ages),
        Funwanted=function(z) Funwanted(z, discards.ages))),
      metrics(window(x, start=sy, end=sy),
        list(SSB=ssb)))), drop=TRUE)
  })

  tab <- rbindlist(tabs, idcol="basis")
  tab[, label := catch_options_label(basis, labels, sy, iy)]
  setcolorder(tab, c("basis", "label"))

  # ADD SSB change, 100 - (old / new) * 100
  ssbfy <- c(ssb(runs$advice)[, fy])
  tab[, ssbchange:=(SSB - ssbfy) / ssbfy * 100]

  # ADD TAC change
  tab[, tacchange:=(catch - c(tac)) / c(tac) * 100]

  # ADD advice change
  tab[, advicechange:=(catch - c(advice)) / c(advice) * 100]

  # FIX zeroes
  num <- c("catch", "landings", "discards", "F", "Fwanted", "Funwanted",
    "SSB", "ssbchange", "tacchange", "advicechange")
  tab[, (num) := lapply(.SD, function(x)
    ifelse(abs(x) < 0.0001, 0, x)), .SDcols=num]

  setattr(tab, "meta", list(fy=fy, sy=sy, ages=ages,
    discards.ages=discards.ages, advice=advice, tac=tac))

  return(tab[])
}

# Formatted character table of the catch options, with headers filled from meta
catch_options_text <- function(tab) {

  meta <- attr(tab, "meta")
  if(is.null(meta))
    stop("x must be the output of catch_options()")

  fy <- meta$fy
  sy <- meta$sy
  ag <- paste(range(meta$ages), collapse="-")
  dag <- paste(range(meta$discards.ages), collapse="-")

  whole <- function(x) format(round(x), scientific=FALSE, trim=TRUE)
  pct <- function(x) {
    x <- round(x, 2)
    x[x == 0] <- 0
    sprintf("%.2f", x)
  }

  out <- data.frame(Basis=tab$label,
    catch=whole(tab$catch), landings=whole(tab$landings),
    discards=whole(tab$discards),
    F_total=table_numbers(tab$F), F_landings=table_numbers(tab$Fwanted),
    F_discards=table_numbers(tab$Funwanted),
    SSB=whole(tab$SSB), ssbchange=pct(tab$ssbchange),
    tacchange=pct(tab$tacchange), advicechange=pct(tab$advicechange),
    stringsAsFactors=FALSE)

  names(out) <- c("Basis",
    paste0("Total catch (", fy, ")"),
    paste0("Projected landings (", fy, ")"),
    paste0("Projected discards (", fy, ")"),
    paste0("F~total~ (ages ", ag, ") (", fy, ")"),
    paste0("F~projected\\ landings~ (ages ", ag, ") (", fy, ")"),
    paste0("F~projected\\ discards~ (ages ", dag, ") (", fy, ")"),
    paste0("SSB (", sy, ")"), "% SSB change", "% TAC change", "% advice change")

  return(out)
}

#' ICES format for catch options flextables
#'
#' Sections, footnotes and widths of the ICES advice sheet table. Footnotes are
#' project specific, so they are empty by default: pass them as a list of
#' arguments for [flextable::footnote()], one list per footnote.
#'
#' @param footnotes List of arguments for [flextable::footnote()].
#'
#' @return A list with elements `sections`, `footnotes` and `formatting`.
#'
#' @export
#' @examples
#' format_catch_options()
format_catch_options <- function(footnotes=list()) {
  list(
    sections=c("ICES advice basis"=1, "Other scenarios"=2),
    footnotes=footnotes,
    formatting=list(widths=(c(3, rep(2, 10)) / 23) * 21, md_cols="Basis",
      md_header_cols=5:7, valign="bottom"))
}

#' Flextable of catch options
#'
#' Builds the flextable of the output of [catch_options()], with the number
#' formatting, section rows, footnotes, markdown columns and widths given by
#' `format`.
#'
#' @param x Output of [catch_options()].
#' @param format List from [format_catch_options()], or a list with the
#'   same elements.
#'
#' @return A `flextable` object.
#'
#' @import flextable
#' @importFrom ftExtra colformat_md
#' @export
#' @examples
#' \dontrun{
#' flex_catch_options(catch_options(runs, advice=3675, ages=2:6,
#'   discards.ages=1:3), format_catch_options())
#' }
flex_catch_options <- function(x, format) {

  x <- catch_options_text(x)

  # ADD rows for sections, before the given rows of the table
  sections <- sort(format$sections)
  idx <- seq_len(nrow(x))
  for(k in rev(seq_along(sections)))
    idx <- append(idx, NA, after=sections[k] - 1)
  x <- x[idx, , drop=FALSE]
  rownames(x) <- NULL
  sec <- which(is.na(idx))
  x[sec, 1] <- names(sections)

  ft <- flextable(x)

  # SPLIT footnotes by cell and ADD them left to right
  notes <- list()
  for(fn in format$footnotes) {
    n <- length(fn$j)
    if(n > 1 && length(fn$ref_symbols) == n && length(fn$value) == n) {
      for(k in seq_len(n))
        notes[[length(notes) + 1]] <- list(i=fn$i, j=fn$j[k], part=fn$part,
          ref_symbols=fn$ref_symbols[k],
          value=structure(fn$value[k], class="paragraph"))
    }
    else
      notes[[length(notes) + 1]] <- fn
  }
  notes <- notes[order(vapply(notes, function(fn) min(fn$j), numeric(1)))]
  for(fn in notes)
    ft <- do.call(footnote, c(list(ft), fn))

  # MERGE section rows
  for(s in sec)
    ft <- merge_h(ft, i=s, part="body")

  # SET vertical alignment, markdown columns and widths
  f <- format$formatting
  md_cols <- f$md_cols
  md_header_cols <- f$md_header_cols
  ft <- valign(ft, valign=f$valign, part="header")
  ft <- colformat_md(ft, j=!!md_cols)
  ft <- colformat_md(ft, j=!!md_header_cols, part="header")
  ft <- width(ft, seq_len(ncol(x)), f$widths, unit="cm")

  return(ft)
}

#' Interim year table
#'
#' Table of F, SSB, recruitment and catch for the assessment and interim years
#' of a run.
#'
#' @param run An `FLStock` run object.
#' @param fy Final year of the run. Defaults to `dims(run)$maxyear`.
#' @param ages Youngest and oldest ages of the F label.
#' @param recruit.age Age of the recruitment label.
#' @param notes Character vector with one note per row, in the order of the
#'   table rows (F, SSB ay, SSB iy, R, catch, landings, discards). The tokens
#'   `{ay}` and `{iy}` are replaced by the years of the table. Defaults to empty
#'   notes.
#'
#' @return A `data.table` with columns `Variable`, `Value` and `Notes`.
#'
#' @import data.table
#' @export
#' @examples
#' \dontrun{
#' interim_table(run)
#' }
interim_table <- function(run, fy=dims(run)$maxyear, ages=2:6, recruit.age=0,
  notes=NULL) {

  ay <- ac(fy - 2)
  iy <- ac(fy - 1)

  tabs <- FLQuants(stats::setNames(list(
    fbar(run)[, ay],
    ssb(run)[, ay],
    ssb(run)[, iy],
    rec(run)[, ay],
    catch(run)[, ay],
    landings(run)[, ay],
    discards(run)[, ay]),
    c(paste0("F~ages\\ ", paste(range(ages), collapse="-"), "~ (", ay, ")"),
      paste0("Spawning-stock biomass (SSB; ", ay, ")"),
      paste0("SSB (", iy, ")"),
      paste0("R~age\\ ", recruit.age, "~ (", ay, ", ", iy, ")"),
      paste0("Total catch (", ay, ")"),
      paste0("Projected landings (", ay, ")"),
      paste0("Projected discards (", ay, ")"))))

  tab <- lapply(tabs, c)
  val <- unlist(tab)

  # ROUND first row with icesRound, others with round and a space as big mark
  val <- c(icesAdvice::icesRound(val[1]),
    format(round(val[-1]), big.mark=" ", scientific=FALSE, trim=TRUE))

  # ADD notes, with years filled in
  if(is.null(notes))
    notes <- rep("", length(val))
  if(length(notes) != length(val))
    stop("notes must have one entry per row (", length(val), ")")
  notes <- gsub("{ay}", ay, notes, fixed=TRUE)
  notes <- gsub("{iy}", iy, notes, fixed=TRUE)

  tab <- data.table(Variable=names(tab), Value=val, Notes=notes)

  return(tab)
}
