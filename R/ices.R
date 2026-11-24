# ices.R - ICES advice tables for catch options and interim year
# FLWG/R/ices.R

# Authors: Ernesto JARDIM <ernesto.jardim@ipma.pt>
#          Colin MILLAR <colin.millar@ices.dk>
#          Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

#' @importFrom utils globalVariables
NULL

globalVariables(c("SSB", "ssbchange", "tacchange", "advicechange"))

#' Catch options table as data.table or flextable
#'
#' Computes the catch options table for a set of projections, with the basis
#' of each scenario as rows and catch, landings, discards, F, SSB and the
#' percentage changes as columns. As a flextable, it adds section rows,
#' footnotes and column widths for the ICES advice sheet.
#'
#' @param runs Named list of projected `FLStock` objects, one per row of the
#'   table, named as in `rows` of the function body.
#' @param advice Advice value for the catch in the advice year.
#' @param tac TAC value for the catch in the advice year. Defaults to `advice`.
#' @param ages Youngest and oldest ages used for total and landings F.
#' @param discards.ages Youngest and oldest ages used for discards F.
#' @param output Either `"data.table"` for the table or `"flextable"` for the
#'   flextable.
#' @param sections Named vector with the rows of the table before which each
#'   section label is inserted. Only used when `output="flextable"`.
#' @param footnotes List of arguments passed to [flextable::footnote()], one
#'   list per footnote. Only used when `output="flextable"`.
#' @param formatting List with `widths` (cm per column), `md_cols` (body columns
#'   with markdown), `md_header_cols` (header columns with markdown) and
#'   `valign` (header vertical alignment). Only used when `output="flextable"`.
#'
#' @return A `data.table` if `output="data.table"`, a `flextable` otherwise.
#'
#' @import data.table
#' @importFrom flextable flextable footnote as_paragraph as_sub merge_h valign width
#' @importFrom ftExtra colformat_md
#' @export
#' @examples
#' \dontrun{
#' catchOptionsTable(futs, advice=3675, ages=2:6, discards.ages=1:3)
#' catchOptionsTable(futs, advice=3675, ages=2:6, discards.ages=1:3,
#'   output="flextable")
#' }
catchOptionsTable <- function(runs, advice, tac=advice, ages, discards.ages,
  output=c("data.table", "flextable"),
  sections=c("ICES advice basis"=1, "Other scenarios"=2),
  footnotes=list(
    list(i=1, j=c(2, 4, 5, 9, 11), part="header",
      ref_symbols=c("*", "**", "^", "^^", "##"),
      value=as_paragraph(c(
        "Differences between the total catch and the sum of projected landings and discards result from rounding.",
        "Including BMS landings, assuming average estimated discard rate by age 2020-2022.",
        "SSB 2026 relative to SSB 2025.",
        "Total catch in 2024 relative to the advice value 2024 and TAC (both 3675 tonnes).",
        "Bpa and MSY Btrigger cannot be achieved in 2025, even with zero catches."))),
    list(i=1, j=10, part="header", ref_symbols="#",
      value=as_paragraph("F", as_sub("projected landings"), " and F",
        as_sub("projected discards"), " do not add up to F", as_sub("total"),
        " as they are calculated using different ages."))),
  formatting=list(widths=(c(3, rep(2, 10)) / 23) * 21, md_cols="Basis",
    md_header_cols=5:7, valign="bottom")) {

  output <- match.arg(output)

  sy <- dims(runs[[1]])$maxyear
  fy <- ac(sy - 1)
  iy <- ac(sy - 2)
  sy <- ac(sy)

  # SET catch options table rows
  rows <- c(
    advice = "MSY approach",
    Fmsy = "F~MSY~",
    lFmsy = "F = F~MSY lower~",
#    lFmsyadvice = "F = F~MSY lower~ advice",
    uFmsy = "F = F~MSY upper~",
    F0 = "F = 0",
    Fpa = "F~pa~",
#    F05noAR = "F~p.05~ without AR",
    Flim = "F~lim~",
    Bpa = paste0("SSB (", sy, ") = B~pa~"),
    Blim = paste0("SSB(", sy, ")=B~lim~"),
    MSYBtrigger = paste0("SSB(", sy, ") = MSY B~trigger~"),
    lastF = paste0("F~", iy, "~"),
    rotac = "Roll-over TAC")

  tabs <- lapply(runs[names(rows)], function(x) {
    model.frame(FLQuants(
      c(metrics(window(x, start=fy, end=fy),
        list(catch=catch, wanted=landings, unwanted=discards, F=fbar,
        Fwanted=function(z) Fwanted(z, ages),
        Funwanted=function(z) Funwanted(z, discards.ages))),
      metrics(window(x, start=sy, end=sy),
        list(SSB=ssb)))), drop=TRUE)
    }
  )

  # COMBINE as single table
  tab <- rbindlist(tabs, idcol="basis")

  # ADD SSB change, 100 - (old / new) * 100
  ssbfy <- c(ssb(runs[[1]])[, ac(fy)])
  tab[, ssbchange:=(SSB - ssbfy) / ssbfy * 100]

  # ADD TAC change
  tab[, tacchange:=(catch - c(tac)) / c(tac) * 100]

  # ADD advice change
  tab[, advicechange:=(catch - c(advice)) / c(advice) * 100]

  # FIX zeroes
  tab[, (2:11) := lapply(.SD, function(x)
    ifelse(abs(x) < 0.0001, 0, x)), .SDcols=2:11]

  tab$basis <- rows

  # ROUND values and format F
  tab[, c('catch', 'wanted', 'unwanted', 'SSB') := lapply(.SD, round,
    digits=0), .SDcols = c('catch', 'wanted', 'unwanted', 'SSB')]
  tab[, c('ssbchange', 'tacchange', 'advicechange') := lapply(.SD, round,
    digits=2), .SDcols = c('ssbchange', 'tacchange', 'advicechange')]
  tab[, c('F', 'Fwanted', 'Funwanted') := lapply(.SD, table_numbers),
      .SDcols = c('F', 'Fwanted', 'Funwanted')]

  cnms <- c("Basis", "Total catch (FY)", "Projected landings (FY)",
    "Projected discards (FY)", "F~total~ (ages AGES) (FY)",
    "F~projected\\ landings~ (ages AGES) (FY)",
    "F~projected\\ discards~ (ages DISC) (FY)", "SSB (SY)", "% SSB change",
    "% TAC change", "% advice change")

  cnms <- gsub("FY", fy, cnms)
  cnms <- gsub("SY", sy, cnms)
  cnms <- gsub("AGES", paste0(ages[1], "-", ages[2]), cnms)
  cnms <- gsub("DISC", paste0(discards.ages[1], "-", discards.ages[2]), cnms)

  setnames(tab, cnms)

  if(output == "data.table")
    return(tab)

  # ADD rows for sections, before the given rows of the table
  x <- as.data.frame(tab)
  sections <- sections[order(sections)]
  idx <- seq_len(nrow(x))
  for(k in rev(seq_along(sections)))
    idx <- append(idx, NA, after=sections[k] - 1)
  x <- x[idx, , drop=FALSE]
  rownames(x) <- NULL
  sec <- which(is.na(idx))
  x[sec, 1] <- names(sections)

  # CONVERT to flextable
  ft <- flextable(x)

  # ADD footnotes
  for(fn in footnotes)
    ft <- do.call(footnote, c(list(ft), fn))

  # MERGE section rows
  for(s in sec)
    ft <- merge_h(ft, i=s, part="body")

  # SET vertical alignment and markdown columns
  md_cols <- formatting$md_cols
  md_header_cols <- formatting$md_header_cols
  ft <- valign(ft, valign=formatting$valign, part="header")
  ft <- colformat_md(ft, j=!!md_cols)
  ft <- colformat_md(ft, j=!!md_header_cols, part="header")

  # SET column widths
  ft <- width(ft, seq_len(ncol(x)), formatting$widths, unit="cm")

  return(ft)
}

#' Interim year table
#'
#' Table of F, SSB, recruitment and catch for the assessment and interim years
#' of a run.
#'
#' @param run An `FLStock` run object.
#' @param fy Final year of the run. Defaults to `dims(run)$maxyear`.
#'
#' @return A `data.frame` with columns `Variable` and `Value`.
#'
#' @export
#' @examples
#' \dontrun{
#' interimTable(run)
#' }
interimTable <- function(run, fy=dims(run)$maxyear) {

  ay <- ac(fy - 2)
  iy <- ac(fy - 1)

  tabs <- FLQuants(
  `F~ages\\ 2-6~ (ay)`=fbar(run)[, ay],
  `SSB (iy)`=ssb(run)[, iy],
  `R~age\\ 0~ (ay, iy)`=rec(run)[, ay],
  `Total catch (ay)`=catch(run)[, ay],
  `Projected landings (ay)`=landings(run)[, ay],
  `Projected discards (ay)`=discards(run)[, ay])

  names(tabs) <- gsub("iy", iy, names(tabs))
  names(tabs) <- gsub("ay", ay, names(tabs))

  tab <- lapply(tabs, c)
  tab <- data.frame(Variable=names(tab), Value=unlist(tab), row.names=NULL)

  # ROUND first row with icesRound
  tab[1, "Value"] <- icesAdvice::icesRound(as.numeric(tab[1, "Value"]))

  # ROUND others
  tab[2:6, "Value"] <- round(as.numeric(tab[2:6, "Value"]))

  return(tab)
}
