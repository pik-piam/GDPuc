skip_if_not_installed("zoo")

# Known implausible values. Each entry exempts one check ("level", "change" or "shift"), with year being the later
# year of a change or shift.
plausibilityExceptions <- rbind(
  # Crises in the raw WDI data
  data.frame(check = "level", iso3c = "AZE", year = 1992:1994, reason = "manat introduction, hyperinflation"),
  data.frame(check = "change", iso3c = "AZE", year = 1992:1993, reason = "manat introduction, hyperinflation"),
  data.frame(check = "level", iso3c = "IRQ", year = 1996, reason = "sanctions"),
  data.frame(check = "change", iso3c = "BGR", year = 1991, reason = "lev devaluation"),
  data.frame(check = "change", iso3c = "BIH", year = 1994, reason = "war"),
  data.frame(check = "change", iso3c = "COD", year = 2000:2001, reason = "war, hyperinflation"),
  data.frame(check = "change", iso3c = "NGA", year = 1999, reason = "naira exchange rate unification"),
  data.frame(check = "change", iso3c = "SDN", year = 1992, reason = "dinar devaluation"),
  data.frame(check = "change", iso3c = "SRB", year = 2000, reason = "dinar devaluation"),
  # Known fill problems
  data.frame(check = "level", iso3c = "EST", year = 1990:1991, reason = "linear: MER before kroon extrapolated"),
  data.frame(check = "change", iso3c = "EST", year = 1992, reason = "linear: MER before kroon extrapolated"),
  data.frame(check = "level", iso3c = "LTU", year = 1990:1992, reason = "linear: MER before litas extrapolated"),
  data.frame(check = "change", iso3c = "LTU", year = 1991:1993, reason = "linear: MER before litas extrapolated"),
  data.frame(check = "level", iso3c = "LVA", year = 1990:1991, reason = "linear: MER before lats extrapolated"),
  data.frame(check = "change", iso3c = "LVA", year = 1992, reason = "linear: MER before lats extrapolated"),
  data.frame(check = "level", iso3c = "IRQ", year = 1991:1994, reason = "with_USA: PPP across hyperinflation, #57"),
  data.frame(check = "change", iso3c = "IRQ", year = 1991:1995, reason = "with_USA: PPP across hyperinflation, #57"),
  data.frame(check = "shift", iso3c = "VEN", year = 2015, reason = "with_USA: 2010 to 2015 shift 0.29, not judged"),
  data.frame(check = "shift", iso3c = "SYR", year = 2021, reason = "with_USA: 2010 to 2021 shift 0.30, not judged"),
  data.frame(check = "level", iso3c = "CUB", year = 2024:2025, reason = "linear MER of 1 CUP/USD after 2021 reform"),
  data.frame(check = "change", iso3c = "CUB", year = 2021, reason = "linear MER of 1 CUP/USD after 2021 reform"),
  data.frame(check = "shift", iso3c = "CUB", year = 2021, reason = "linear MER of 1 CUP/USD after 2021 reform")
)

# The price level (PPP / MER) is unitless and stable across currencies and inflation: in the raw WDI data 99.9 % of
# values lie within 0.11 to 2.06 and change by less than 1.8x a year. Filled values that break this
# (VEN MER to PPP factor of 1,120 or a negative SYR deflator after the WDI update in #54) fail here.
findImplausible <- function(replaceNAs) {
  pppCol <- "PPP conversion factor, GDP (LCU per international $)"
  merCol <- "MER (LCU per US$)"
  years <- 1990:max(wb_wdi$year)
  gdp <- tidyr::expand_grid("iso3c" = unique(wb_wdi$iso3c), "year" = years)

  filled <- adapt_source(gdp, wb_wdi, NULL, replaceNAs, TRUE)
  filled <- filled[!is.na(filled$iso3c) & filled$year %in% years, ]
  filled <- filled[order(filled$iso3c, filled$year), ]
  priceLevel <- filled[[pppCol]] / filled[[merCol]]

  violations <- function(check, isBad, value, year = filled$year, iso3c = filled$iso3c) {
    isBad <- !is.na(isBad) & isBad
    data.frame("check" = rep(check, sum(isBad)), "iso3c" = iso3c[isBad], "year" = year[isBad], "value" = value[isBad])
  }

  out <- lapply(c(pppCol, merCol, "GDP deflator"), function(col) {
    violations("positive", filled[[col]] <= 0 | is.infinite(filled[[col]]), filled[[col]])
  })

  out$level <- violations("level", priceLevel < 0.1 | priceLevel > 3, priceLevel)

  isNextYear <- filled$iso3c == dplyr::lag(filled$iso3c) & filled$year == dplyr::lag(filled$year) + 1
  change <- priceLevel / dplyr::if_else(isNextYear, dplyr::lag(priceLevel), NA)
  out$change <- violations("change", change < 1 / 2.5 | change > 2.5, change)

  # A base-year shift between two years, relative to the US one, equals the change of the price level
  baseYears <- c(2005, 2010, 2015, 2017, 2021)
  for (pair in utils::combn(baseYears, 2, simplify = FALSE)) {
    isFrom <- filled$year == pair[1]
    isTo <- filled$year == pair[2]
    stopifnot(identical(filled$iso3c[isFrom], filled$iso3c[isTo]))
    shift <- priceLevel[isTo] / priceLevel[isFrom]
    isBad <- shift < 1 / 3 | shift > 3
    out[[toString(pair)]] <- violations("shift", isBad, shift, rep(pair[2], sum(isTo)), filled$iso3c[isTo])
  }

  out <- do.call(rbind, unname(out))
  out <- dplyr::anti_join(out, plausibilityExceptions, by = c("check", "iso3c", "year"))
  out[!duplicated(out[c("check", "iso3c", "year")]), ]
}

expectPlausible <- function(replaceNAs) {
  bad <- findImplausible(replaceNAs)
  expect(
    nrow(bad) == 0,
    paste0(
      "Implausible conversion factors with replace_NAs = ", toString(replaceNAs), ":\n",
      paste(utils::capture.output(print(bad, row.names = FALSE, digits = 3)), collapse = "\n")
    )
  )
}

test_that("filled conversion factors are plausible", {
  expectPlausible("linear")
  expectPlausible("with_USA")
  expectPlausible(c("linear", "with_USA"))
})
