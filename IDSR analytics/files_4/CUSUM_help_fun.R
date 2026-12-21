# =============================================================================
# CUSUM_help_fun.R
# Aberration-detection helpers for daily infectious disease surveillance counts
# (diarrhoea, cholera, measles, ILI, ...).
#
# Implements:
#   * EARS C1 / C2 / C3 (CDC Early Aberration Reporting System)
#   * A true standardised (Gaussian) CUSUM with reference value k and
#     decision interval h
#   * Data preparation: date parsing, de-duplication, gap filling
#   * Alert rules: combine detectors, require n consecutive signal days
#
# All detectors return NA (not 0) during the warm-up period, so that
# "no baseline yet" is never mistaken for "no signal".
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})


# -----------------------------------------------------------------------------
# 1. Data preparation
# -----------------------------------------------------------------------------

#' Monday of an ISO week
#'
#' ISO week 1 is the week containing the first Thursday of the year, which is
#' also the week containing 4 January. So the Monday of ISO week 1 is the
#' Monday on or before 4 January, and week w starts 7*(w-1) days later.
iso_week_start <- function(year, week) {
  jan4 <- as.Date(sprintf("%d-01-04", year))
  mon1 <- jan4 - (as.integer(format(jan4, "%u")) - 1L)
  out <- mon1 + (week - 1L) * 7L
  out[is.na(year) | is.na(week) | week < 1 | week > 53] <- as.Date(NA)
  out
}


#' Parse an aggregate reporting-period label into the date the period starts
#'
#' Handles the shapes DHIS2 and similar systems export:
#'   weekly    "W1 2026", "W01 2026", "2026W1", "2026-W01", "Week 1 2026"
#'   monthly   "January 2026", "Jan 2026", "2026-01", "202601"
#'   quarterly "Q1 2026", "2026Q1"
#'   yearly    "2026"
#' Anything else returns NA, so the caller can fall through to date formats.
parse_period_label <- function(x) {
  chr <- trimws(as.character(x))
  out <- rep(as.Date(NA), length(chr))

  take <- function(pat, fn) {
    todo <- is.na(out) & !is.na(chr)
    if (!any(todo)) return(invisible(NULL))
    m <- regmatches(chr[todo], regexec(pat, chr[todo], ignore.case = TRUE))
    hit <- lengths(m) > 0
    if (!any(hit)) return(invisible(NULL))
    idx <- which(todo)[hit]
    parts <- do.call(rbind, lapply(m[hit],
                                   function(v) suppressWarnings(as.numeric(v[-1]))))
    out[idx] <<- fn(parts)
    invisible(NULL)
  }

  # weekly - week first, then year first
  take("^W(ee)?k?\\.?[[:space:]]*([0-9]{1,2})[[:space:]/_-]+([0-9]{4})$",
       function(p) iso_week_start(p[, 3], p[, 2]))
  take("^([0-9]{4})[[:space:]/_-]*W(ee)?k?\\.?[[:space:]]*([0-9]{1,2})$",
       function(p) iso_week_start(p[, 1], p[, 3]))

  # quarterly
  take("^Q([1-4])[[:space:]/_-]+([0-9]{4})$",
       function(p) as.Date(sprintf("%d-%02d-01", p[, 2], (p[, 1] - 1) * 3 + 1)))
  take("^([0-9]{4})[[:space:]/_-]*Q([1-4])$",
       function(p) as.Date(sprintf("%d-%02d-01", p[, 1], (p[, 2] - 1) * 3 + 1)))

  # monthly, named month either way round
  months_full <- tolower(month.name); months_abb <- tolower(month.abb)
  month_num <- function(nm) {
    nm <- tolower(trimws(nm))
    i <- match(nm, months_full)
    i[is.na(i)] <- match(substr(nm[is.na(i)], 1, 3), months_abb)
    i
  }
  todo <- is.na(out) & !is.na(chr)
  if (any(todo)) {
    m <- regmatches(chr[todo], regexec("^([A-Za-z]{3,9})[[:space:]/_-]+([0-9]{4})$", chr[todo]))
    hit <- lengths(m) > 0
    if (any(hit)) {
      idx <- which(todo)[hit]
      mn <- month_num(sapply(m[hit], `[`, 2))
      yr <- as.numeric(sapply(m[hit], `[`, 3))
      out[idx] <- as.Date(ifelse(is.na(mn), NA,
                                 sprintf("%d-%02d-01", yr, mn)))
    }
  }

  # numeric month: 2026-01 / 2026/01 / 202601
  take("^([0-9]{4})[-/]([0-9]{1,2})$", function(p) {
    ok <- p[, 2] >= 1 & p[, 2] <= 12
    d <- rep(as.Date(NA), nrow(p))
    d[ok] <- as.Date(sprintf("%d-%02d-01", p[ok, 1], p[ok, 2]))
    d
  })
  take("^([0-9]{4})(0[1-9]|1[0-2])$",
       function(p) as.Date(sprintf("%d-%02d-01", p[, 1], p[, 2])))

  out
}


#' Parse a vector of dates from any of the forms surveillance files arrive in
#'
#' Returns a Date vector, NA where the value could not be parsed. Never errors
#' on individual bad values - the caller counts and reports them, because a
#' handful of "N/A" or mistyped onset dates is a data quality finding to be
#' documented, not a reason to reject the whole file.
parse_date_vector <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) return(as.Date(x))

  if (is.numeric(x)) {                       # Excel serial numbers
    out <- rep(as.Date(NA), length(x))
    # 20000-60000 spans 1954-2064. A wider window starts swallowing year
    # columns (2025) and other small integers.
    ok <- !is.na(x) & x >= 20000 & x <= 60000
    out[ok] <- as.Date(x[ok], origin = "1899-12-30")
    return(out)
  }

  chr <- trimws(as.character(x))
  chr[chr %in% c("", "NA", "N/A", "n/a", "NULL", "-", "unknown", "Unknown")] <- NA

  # --- reporting periods, before the plain date formats ------------------
  # DHIS2 and most aggregate reporting systems export a period label rather
  # than a date: "W1 2026", "2026W01", "January 2026", "Q1 2026". Each is
  # mapped to the first day of the period it names.
  out <- rep(as.Date(NA), length(chr))
  todo <- !is.na(chr)
  if (any(todo)) out[todo] <- parse_period_label(chr[todo])

  # Two-digit years ("06-Nov-25", "06/11/25") have to be told apart from
  # four-digit ones BEFORE a format is tried. as.Date() with %Y happily reads
  # "25" as the year 0025, and with %y it silently ignores the last two digits
  # of "2025" - so either format applied blindly gives a wrong date rather
  # than an error. Line lists exported from Excel are full of the "dd-Mon-yy"
  # shape.
  two_digit <- !is.na(chr) & is.na(out) &
    grepl("[-/ .][0-9]{2}$", chr) & !grepl("^[0-9]{4}", chr)
  if (any(two_digit)) {
    for (f in c("%d-%b-%y", "%d %b %y", "%d/%b/%y", "%d/%m/%y",
                "%d-%m-%y", "%m/%d/%y")) {
      todo <- two_digit & is.na(out)
      if (!any(todo)) break
      out[todo] <- suppressWarnings(as.Date(chr[todo], format = f))
    }
  }

  fmts <- c("%Y-%m-%d", "%d/%m/%Y", "%m/%d/%Y", "%d-%m-%Y",
            "%d-%b-%Y", "%d %b %Y", "%Y/%m/%d")
  for (f in fmts) {
    todo <- is.na(out) & !is.na(chr) & !two_digit
    if (!any(todo)) break
    out[todo] <- suppressWarnings(as.Date(chr[todo], format = f))
  }

  # a year below 1900 is a parsing artefact, never a surveillance date
  yr <- suppressWarnings(as.integer(format(out, "%Y")))
  out[!is.na(yr) & yr < 1900L] <- as.Date(NA)

  # Excel serials stored as text
  todo <- is.na(out) & !is.na(chr) & grepl("^[0-9]{5}$", chr)
  if (any(todo)) {
    num <- as.numeric(chr[todo])
    conv <- rep(as.Date(NA), length(num))
    good <- num >= 20000 & num <= 60000
    conv[good] <- as.Date(num[good], origin = "1899-12-30")
    out[todo] <- conv
  }

  out
}


# --- automatic column detection ----------------------------------------------
# The app should read an ordinary surveillance export without being told which
# column is which. These helpers score every column and rank the candidates;
# the user can always override the guess in the sidebar.

DATE_NAME_HINT  <- paste0("onset|date|dt_|day|reported|notif|admiss|specimen|",
                          "visit|period|epiweek|epi_week|yearweek")
# Onset is the epidemiological default, so it outranks other date columns.
ONSET_NAME_HINT <- "onset|rash|symptom"
COUNT_NAME_HINT <- paste0("case|count|number|total|positive|suspect|confirm|",
                          "probable|death|admission|attendance|consult|",
                          "episode|patient|freq|n_")
GROUP_NAME_HINT <- paste0("district|location|region|zone|area|facility|site|",
                          "village|council|province|state|county|ward|",
                          "catchment|^ta$|traditional|organisationunit|",
                          "organizationunit|orgunit|org_unit|admin")
# numeric columns that are emphatically not daily counts
NOT_COUNT_HINT  <- paste0("serial|^id$|_id$|^id_|\\bid\\b|age|year|^week|",
                          "epi.?week|lat|lon|long|population|denominator|",
                          "dose|phone|^no$|^s/n$|rate|percent|%")

#' Proportion of non-blank values in a column that read as a plausible date
date_score <- function(x) {
  if (inherits(x, c("Date", "POSIXct", "POSIXt"))) return(1)
  if (is.logical(x)) return(0)
  n <- sum(!is.na(x) & nzchar(trimws(as.character(x))))
  if (n == 0) return(0)
  p <- parse_date_vector(x)
  sum(!is.na(p)) / n
}

#' Rank date columns, best first
detect_date_columns <- function(df, min_score = 0.6) {
  sc <- vapply(df, date_score, numeric(1))
  nm <- names(df)
  bonus <- ifelse(grepl(DATE_NAME_HINT, nm, ignore.case = TRUE), 0.25, 0) +
           ifelse(grepl(ONSET_NAME_HINT, nm, ignore.case = TRUE), 1.0, 0)
  keep <- sc >= min_score
  if (!any(keep)) return(character(0))
  nm[keep][order(-(sc + bonus)[keep])]
}

#' Coerce a column to numeric if it plausibly is one, else return NULL
as_count <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  if (is.logical(x) || inherits(x, c("Date", "POSIXct", "POSIXt"))) return(NULL)
  chr <- trimws(as.character(x))
  chr[chr %in% c("", "NA", "N/A", "n/a", "-", "NULL")] <- NA
  chr <- gsub(",", "", chr, fixed = TRUE)      # thousands separators
  n <- sum(!is.na(chr))
  if (n == 0) return(NULL)
  v <- suppressWarnings(as.numeric(chr))
  if (sum(!is.na(v)) / n < 0.9) return(NULL)
  v
}

#' Rank columns that look like daily counts, best first
detect_count_columns <- function(df) {
  nm <- names(df)
  out <- character(0); score <- numeric(0)

  for (i in seq_along(df)) {
    v <- as_count(df[[i]])
    if (is.null(v)) next
    vv <- v[!is.na(v)]
    if (!length(vv)) next
    if (any(vv < 0)) next                                   # counts are >= 0
    if (grepl(NOT_COUNT_HINT, nm[i], ignore.case = TRUE)) next
    if (grepl("^\\.\\.\\.[0-9]+$", nm[i])) next            # readxl placeholder name
    if (grepl(DATE_NAME_HINT, nm[i], ignore.case = TRUE)) next  # a date, not a count
    if (date_score(df[[i]]) >= 0.3) next                        # reads as dates
    if (length(unique(vv)) == length(vv) && length(vv) > 20 &&
        all(diff(vv) > 0)) next                             # a row index
    mostly_int <- mean(abs(vv - round(vv)) < 1e-8) > 0.95
    if (!mostly_int) next
    if (max(vv) > 1e7) next

    s <- 1
    if (grepl(COUNT_NAME_HINT, nm[i], ignore.case = TRUE)) s <- s + 2
    if (max(vv) < 1e4) s <- s + 0.5                          # daily-count scale
    out <- c(out, nm[i]); score <- c(score, s)
  }
  if (!length(out)) return(character(0))
  out[order(-score)]
}

#' Rank columns that look like a geography / grouping variable, best first
detect_group_columns <- function(df, max_levels = 300) {
  nm <- names(df); out <- character(0); score <- numeric(0)
  n <- nrow(df)
  for (i in seq_along(df)) {
    x <- df[[i]]
    if (is.numeric(x) || inherits(x, c("Date", "POSIXct", "POSIXt"))) next
    v <- trimws(as.character(x)); v <- v[!is.na(v) & nzchar(v)]
    if (!length(v)) next
    k <- length(unique(tolower(v)))
    if (k < 2 || k > min(max_levels, max(2, n / 2))) next
    s <- 1
    if (grepl(GROUP_NAME_HINT, nm[i], ignore.case = TRUE)) s <- s + 3
    if (k <= 60) s <- s + 0.5
    out <- c(out, nm[i]); score <- c(score, s)
  }
  if (!length(out)) return(character(0))
  out[order(-score)]
}

#' Guess whether a file is a line list or already aggregated to daily counts
#' A named count column is the giveaway; without one, each row is a case.
guess_input_type <- function(df, count_cols = detect_count_columns(df)) {
  named <- count_cols[grepl(COUNT_NAME_HINT, count_cols, ignore.case = TRUE)]
  if (length(named)) "daily" else "linelist"
}

#' Everything the app needs to know about an unfamiliar file, in one call
profile_file <- function(df) {
  dates  <- detect_date_columns(df)
  counts <- detect_count_columns(df)
  groups <- detect_group_columns(df)
  counts <- setdiff(counts, dates)
  groups <- setdiff(groups, c(dates, counts))
  type   <- guess_input_type(df, counts)
  named  <- counts[grepl(COUNT_NAME_HINT, counts, ignore.case = TRUE)]
  # Default to columns that are clearly case counts. Columns like
  # "cRDT positive" usually overlap the case columns, so they are offered but
  # not selected - adding them would double count.
  case_like <- named[grepl("case|suspect|confirm|probable", named, ignore.case = TRUE)]
  if (length(case_like)) named <- case_like
  grain <- if (length(dates))
    detect_grain(parse_date_vector(df[[dates[1]]])) else "day"

  list(
    date_cols  = dates,
    count_cols = counts,
    group_cols = groups,
    input_type = type,
    grain      = grain,
    # default selection: the named count columns, so a file with
    # "Confirmed case" and "Suspected cases" starts on the total of both
    default_counts = if (type == "daily") named else character(0),
    date_col   = if (length(dates)) dates[1] else NULL,
    group_col  = if (length(groups)) groups[1] else NULL
  )
}


#' Native reporting grain of a parsed date column
#'
#' An aggregate export carries one row per reporting period, not per day, and
#' the spacing gives it away: weekly returns sit exactly 7 days apart. Getting
#' this right matters - analysing weekly returns by day would put a whole
#' week's cases on a Monday and six zeros after it, and every reported week
#' would look like a spike.
detect_grain <- function(dates, min_frac = 0.6) {
  u <- sort(unique(dates[!is.na(dates)]))
  if (length(u) < 4) return("day")
  d <- as.numeric(diff(u))
  tab <- sort(table(d), decreasing = TRUE)
  m <- as.numeric(names(tab)[1])
  if (tab[[1]] / length(d) < min_frac) return("day")
  if (m == 7) return("week")
  if (m >= 28 && m <= 31) return("month")
  if (m >= 89 && m <= 92) return("quarter")
  "day"
}


#' Find a grouping level that is really the total of the others
#'
#' Routine exports carry the parent alongside its children - a national row
#' beside the zones, a district beside its facilities. Summing everything then
#' counts every case twice. This compares each level with the sum of the rest,
#' period by period, and returns the name of any level that behaves as a total.
#'
#' @return the level name, or NULL
detect_aggregate_level <- function(data, date_col, group_col,
                                   count_cols = character(0),
                                   tol = 0.02, min_frac = 0.9) {

  if (!all(c(date_col, group_col) %in% names(data))) return(NULL)

  key <- trimws(as.character(data[[group_col]]))
  key[is.na(key) | !nzchar(key)] <- "(not recorded)"
  levs <- unique(key)
  if (length(levs) < 3) return(NULL)

  per <- parse_date_vector(data[[date_col]])
  if (all(is.na(per))) return(NULL)

  w <- if (length(intersect(count_cols, names(data)))) {
    cc <- intersect(count_cols, names(data))
    m <- vapply(cc, function(k) {
      v <- as_count(data[[k]]); if (is.null(v)) rep(0, nrow(data)) else
        replace(v, is.na(v), 0)
    }, numeric(nrow(data)))
    if (is.matrix(m)) rowSums(m) else as.numeric(m)
  } else rep(1, nrow(data))

  ok <- !is.na(per)
  tot <- tapply(w[ok], list(as.character(per[ok]), key[ok]), sum)
  tot[is.na(tot)] <- 0
  if (nrow(tot) < 3 || ncol(tot) < 3) return(NULL)

  grand <- rowSums(tot)
  best <- NULL; best_frac <- 0
  for (L in colnames(tot)) {
    v <- tot[, L]
    rest <- grand - v
    hit <- abs(v - rest) <= tol * pmax(v, 1)
    frac <- mean(hit)
    if (frac >= min_frac && frac > best_frac && sum(v) >= sum(rest) * 0.9) {
      best <- L; best_frac <- frac
    }
  }
  best
}


#' Aggregate any surveillance table to one row per day
#'
#' Handles both shapes with the same code path:
#'   * line list  - count_cols empty, each row contributes 1 case
#'   * aggregated - count_cols given, the row contributes the sum of those
#'                  columns (this is where the case definition is set: pick
#'                  "Suspected" alone, or "Suspected" + "Confirmed", and say
#'                  which you used)
#' Multiple rows per date (e.g. one per district) are summed.
#'
#' @return list(daily = tibble(date, daily_cases), quality = list(...))
aggregate_daily <- function(data, date_col, count_cols = character(0),
                            date_min = as.Date("1990-01-01"),
                            date_max = Sys.Date(),
                            window = NULL) {

  stopifnot(is.data.frame(data))
  if (!date_col %in% names(data))
    stop("Date column '", date_col, "' not found in the file.")

  keep <- rowSums(!is.na(data)) > 0        # Excel padding rows
  d <- data[keep, , drop = FALSE]
  n_in <- nrow(d)

  dates <- parse_date_vector(d[[date_col]])
  n_unparsed <- sum(is.na(dates))
  bad_examples <- unique(as.character(d[[date_col]][is.na(dates)]))
  bad_examples <- head(bad_examples[!is.na(bad_examples)], 5)

  # A whole-year export carries every period of the year, including ones that
  # have not happened yet. Those rows arrive as zeros and would drag the
  # baseline down and misreport how current the data are, so they come out -
  # counted separately, because they are an export artefact rather than a
  # data quality problem.
  fut <- !is.na(dates) & dates > date_max
  n_fut <- sum(fut)
  dates[fut] <- NA

  oor <- !is.na(dates) & dates < date_min
  # `window` comes from plausible_window(): isolated dates far outside the
  # bulk of the file (a typo such as 2006 for 2026) that would otherwise
  # stretch the series across years of zeros
  if (!is.null(window))
    oor <- oor | (!is.na(dates) & (dates < window[1] | dates > window[2]))
  n_out <- sum(oor)
  dates[oor] <- NA

  count_cols <- intersect(count_cols, names(d))
  if (length(count_cols)) {
    mat <- vapply(count_cols, function(cc) {
      v <- as_count(d[[cc]])
      if (is.null(v)) stop("Column '", cc, "' does not contain numeric counts.")
      v[is.na(v)] <- 0
      v
    }, numeric(nrow(d)))
    w <- if (is.matrix(mat)) rowSums(mat) else as.numeric(mat)
  } else {
    w <- rep(1, nrow(d))                   # line list: one row, one case
  }

  ok <- !is.na(dates)
  if (!any(ok))
    stop("No usable dates in '", date_col, "'. Check the column selection.")

  daily <- tibble(date = dates[ok], w = w[ok]) %>%
    group_by(date) %>%
    summarise(daily_cases = sum(w), .groups = "drop") %>%
    arrange(date)

  list(
    daily = daily,
    quality = list(
      rows_in         = n_in,
      cases_counted   = sum(w[ok]),
      unusable_date   = n_unparsed,
      out_of_range    = n_out,
      future_periods  = n_fut,
      bad_examples    = bad_examples,
      count_cols      = count_cols,
      first_case      = min(daily$date),
      last_case       = max(daily$date),
      days_with_cases = nrow(daily)
    )
  )
}


#' Prepare a daily surveillance series for aberration detection
#'
#' @param data       data.frame with a date column and a count column
#' @param date_col   name of the date column
#' @param count_col  name of the count column
#' @param fill_gaps  if TRUE, insert missing calendar days
#' @param fill_value 0 (missing day = genuinely zero cases) or NA
#'                   (missing day = no report received). Choose deliberately:
#'                   in most African IDSR settings a missing day is a
#'                   *reporting* gap, not a true zero.
#' @return tibble with columns `date`, `daily_cases`, `imputed`
prepare_series <- function(data,
                           date_col   = "date",
                           count_col  = "daily_cases",
                           fill_gaps  = TRUE,
                           fill_value = 0,
                           grain      = "day") {

  stopifnot(is.data.frame(data))
  if (!date_col %in% names(data))
    stop("Date column '", date_col, "' not found in the uploaded file.")
  if (!count_col %in% names(data))
    stop("Count column '", count_col, "' not found in the uploaded file.")

  d <- data[, c(date_col, count_col)]
  names(d) <- c("date", "daily_cases")

  # --- date parsing -----------------------------------------------------
  d$date <- parse_date_vector(d$date)
  if (all(is.na(d$date)))
    stop("Could not parse any value in the date column. Use ISO dates ",
         "(YYYY-MM-DD), and check you have selected the right column.")

  # --- counts -----------------------------------------------------------
  d$daily_cases <- suppressWarnings(as.numeric(d$daily_cases))
  if (all(is.na(d$daily_cases)))
    stop("The count column contains no numeric values.")
  if (any(d$daily_cases < 0, na.rm = TRUE))
    stop("The count column contains negative values.")

  d <- d[!is.na(d$date), , drop = FALSE]
  if (nrow(d) == 0) stop("No rows with a valid date.")

  # --- collapse duplicate dates (aggregate rather than silently drop) ----
  d <- d %>%
    group_by(date) %>%
    summarise(daily_cases = if (all(is.na(daily_cases))) NA_real_
              else sum(daily_cases, na.rm = TRUE),
              .groups = "drop") %>%
    arrange(date)

  d$imputed <- FALSE

  # --- fill calendar gaps ----------------------------------------------
  if (isTRUE(fill_gaps)) {
    # fill at the grain the file reports on: a weekly return has no missing
    # Tuesdays to fill in, only missing weeks
    step <- switch(grain, week = "week", month = "month",
                   quarter = "3 months", "day")
    full <- tibble(date = seq(min(d$date), max(d$date), by = step))
    d <- full %>%
      left_join(d, by = "date") %>%
      mutate(imputed = is.na(imputed))
    if (!is.na(fill_value)) {
      d$daily_cases[is.na(d$daily_cases)] <- fill_value
    }
  }

  d
}


# -----------------------------------------------------------------------------
# 2. Rolling baseline
# -----------------------------------------------------------------------------

#' Rolling baseline mean and SD ending `lag` days before each observation
#'
#' @param x       numeric vector of counts
#' @param window  baseline length in days (EARS uses 7)
#' @param lag     days between the baseline and the day being tested.
#'                lag = 1 -> baseline is days i-window .. i-1        (C1)
#'                lag = 3 -> baseline is days i-window-2 .. i-3      (C2,
#'                           i.e. a 2-day guardband so that the start of an
#'                           outbreak does not inflate its own baseline)
baseline_stats <- function(x, window = 7, lag = 1) {
  n  <- length(x)
  mu <- rep(NA_real_, n)
  sd <- rep(NA_real_, n)

  for (i in seq_len(n)) {
    hi <- i - lag
    lo <- hi - window + 1
    if (lo < 1 || hi < 1) next
    b <- x[lo:hi]
    if (sum(!is.na(b)) < 2) next     # need >= 2 points for an SD
    mu[i] <- mean(b, na.rm = TRUE)
    sd[i] <- stats::sd(b, na.rm = TRUE)
  }
  list(mean = mu, sd = sd)
}


#' Standardised deviate of each day from its rolling baseline (EARS C1 / C2)
#'
#' @param min_sd  floor applied to the baseline SD. Low-count series routinely
#'                produce SD = 0 (e.g. seven consecutive zeros), which makes the
#'                statistic explode or become undefined. A floor is the standard
#'                fix and is preferable to silently returning 0.
ears_stat <- function(x, window = 7, lag = 1, min_sd = 0.5) {
  bs <- baseline_stats(x, window = window, lag = lag)
  s  <- pmax(bs$sd, min_sd)
  list(stat     = (x - bs$mean) / s,
       expected = bs$mean,
       sd       = s)
}


#' EARS C3: 3-day accumulation of the (non-negative) C2 statistic
#'
#' Uses the current day and the two preceding days, which is the published
#' definition. Terms are floored at zero so that quiet days do not cancel out a
#' genuine rise.
ears_c3 <- function(c2, span = 3) {
  n <- length(c2)
  z <- pmax(c2, 0)
  out <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    if (i < span) next
    w <- z[(i - span + 1):i]
    if (any(is.na(w))) next
    out[i] <- sum(w)
  }
  out
}


# -----------------------------------------------------------------------------
# 3. True CUSUM
# -----------------------------------------------------------------------------

#' Standardised (Gaussian) upper-sided CUSUM
#'
#' S_i = max(0, S_{i-1} + z_i - k), signal when S_i > h.
#'
#' @param k      reference value in SD units — the size of shift you want to
#'               detect quickly. k = 0.5 detects a 1-SD shift efficiently.
#'               (The original code used k = 3, which only accumulates evidence
#'               once a day is already 3 SD above baseline; that discards the
#'               main advantage of a CUSUM over a simple threshold.)
#' @param h      decision interval. Larger h = fewer false alarms, slower
#'               detection. h between 3 and 5 is conventional.
#' @param reset  reset the accumulator to 0 after a signal, so one outbreak does
#'               not keep the chart alarming for weeks afterwards.
cusum_gauss <- function(x, window = 7, lag = 1, k = 0.5, h = 3,
                        min_sd = 0.5, reset = TRUE) {

  z <- ears_stat(x, window = window, lag = lag, min_sd = min_sd)$stat
  n <- length(x)
  S <- rep(NA_real_, n)
  prev <- 0

  for (i in seq_len(n)) {
    if (is.na(z[i])) { S[i] <- NA_real_; next }
    S[i] <- max(0, prev + z[i] - k)
    prev <- if (isTRUE(reset) && S[i] > h) 0 else S[i]
  }
  S
}


# -----------------------------------------------------------------------------
# 4. Alert rules
# -----------------------------------------------------------------------------

#' Require `n_consec` consecutive signal days before declaring an alert
run_rule <- function(flag, n_consec = 1) {
  f <- ifelse(is.na(flag), 0, flag)
  if (n_consec <= 1) return(as.integer(flag))
  out <- integer(length(f))
  run <- 0
  for (i in seq_along(f)) {
    run <- if (f[i] == 1) run + 1 else 0
    out[i] <- as.integer(run >= n_consec)
  }
  ifelse(is.na(flag), NA_integer_, out)
}


#' Combine several detector flags into one alert
#' @param rule "any" (most sensitive), "all" (most specific), or "majority"
combine_flags <- function(flag_list, rule = c("any", "all", "majority")) {
  rule <- match.arg(rule)
  m <- do.call(cbind, flag_list)
  if (is.null(m)) return(NULL)
  n_ok <- rowSums(!is.na(m))
  n_hi <- rowSums(m == 1, na.rm = TRUE)
  out <- rep(NA_integer_, nrow(m))
  ok <- n_ok > 0
  out[ok] <- switch(rule,
    any      = as.integer(n_hi[ok] >= 1),
    all      = as.integer(n_hi[ok] == n_ok[ok]),
    majority = as.integer(n_hi[ok] > n_ok[ok] / 2)
  )
  out
}


# -----------------------------------------------------------------------------
# 5. Main entry point
# -----------------------------------------------------------------------------

#' Run the full detection pipeline on a prepared daily series
#'
#' @param data       tibble from prepare_series() (needs date, daily_cases)
#' @param baseline   baseline window length in days
#' @param guardband  days excluded between baseline and test day, for C2/CUSUM
#' @param c1_thresh  signal threshold for C1 and C2 (SD units)
#' @param c3_thresh  signal threshold for C3
#' @param k, h       CUSUM reference value and decision interval
#' @param min_sd     SD floor for low-count series
#' @param methods    which detectors to include in the combined alert
#' @param rule       how to combine them ("any" / "all" / "majority")
#' @param n_consec   consecutive signal days required to raise an alert
#'
#' @return the input tibble with detector statistics, per-method signals,
#'         a combined `alert` column, and a case-scale `threshold` column for
#'         plotting (expected count + c1_thresh * SD).
cusum_fun <- function(data,
                      baseline   = 7,
                      guardband  = 2,
                      c1_thresh  = 3,
                      c3_thresh  = 2,
                      k          = 0.5,
                      h          = 3,
                      min_sd     = 0.5,
                      reset      = TRUE,
                      methods    = c("C2", "CUSUM"),
                      rule       = "any",
                      n_consec   = 1,
                      # seasonal baseline (Farrington)
                      unit         = "day",
                      far_years    = 3,
                      far_window   = 3,
                      far_alpha    = 0.05,
                      far_reweight = TRUE,
                      far_trend    = TRUE) {

  if (!all(c("date", "daily_cases") %in% names(data)))
    stop("cusum_fun() expects columns 'date' and 'daily_cases'.")

  x <- data$daily_cases

  rolling_wanted <- any(c("C1", "C2", "C3", "CUSUM") %in% methods)
  need <- baseline + guardband + 1
  if (rolling_wanted && sum(!is.na(x)) < need)
    stop("Need at least ", need, " periods of data for a baseline of ",
         baseline, " with a ", guardband, "-period guardband.")

  c1 <- ears_stat(x, window = baseline, lag = 1,             min_sd = min_sd)
  c2 <- ears_stat(x, window = baseline, lag = guardband + 1, min_sd = min_sd)

  out <- data %>%
    mutate(
      c1_value = c1$stat,
      c2_value = c2$stat,
      c3_value = ears_c3(c2$stat, span = 3),
      cusum_value = cusum_gauss(x, window = baseline, lag = guardband + 1,
                                k = k, h = h, min_sd = min_sd, reset = reset),

      c1_signal    = as.integer(c1_value    > c1_thresh),
      c2_signal    = as.integer(c2_value    > c1_thresh),
      c3_signal    = as.integer(c3_value    > c3_thresh),
      cusum_signal = as.integer(cusum_value > h),

      # Expected count and upper threshold on the ORIGINAL case scale.
      # This is what an epidemiologist reads off the epidemic curve:
      # "we expected ~4 cases today, anything above 11 is aberrant".
      expected  = c2$expected,
      threshold = c2$expected + c1_thresh * c2$sd
    )

  # --- seasonal baseline: only computed when actually selected, because it
  #     fits one GLM per period and is much slower than the rolling detectors
  if ("Farrington" %in% methods) {
    fr <- farrington(out$date, x, unit = unit, n_years = far_years,
                     window = far_window, alpha = far_alpha,
                     reweight = far_reweight, allow_trend = far_trend)
    out$far_expected  <- fr$expected
    out$far_threshold <- fr$threshold
    out$far_value     <- fr$score
    out$far_signal    <- fr$signal
  } else {
    out$far_expected  <- NA_real_
    out$far_threshold <- NA_real_
    out$far_value     <- NA_real_
    out$far_signal    <- NA_integer_
  }

  sel <- list(C1         = out$c1_signal,
              C2         = out$c2_signal,
              C3         = out$c3_signal,
              CUSUM      = out$cusum_signal,
              Farrington = out$far_signal)
  sel <- sel[intersect(methods, names(sel))]
  if (length(sel) == 0) sel <- list(C2 = out$c2_signal)

  out$signal <- combine_flags(sel, rule = rule)
  out$alert  <- run_rule(out$signal, n_consec = n_consec)

  out
}


# -----------------------------------------------------------------------------
# 6. Alert episodes
# -----------------------------------------------------------------------------

#' Collapse consecutive alert days into episodes
#'
#' Surveillance officers act on episodes, not on individual flagged days.
#' @return tibble: episode, start, end, duration_days, total_cases, peak_cases,
#'         peak_date, expected_cases, excess_cases
alert_episodes <- function(res) {
  a <- ifelse(is.na(res$alert), 0, res$alert)
  if (sum(a) == 0)
    return(tibble(episode = integer(0), start = as.Date(character(0)),
                  end = as.Date(character(0)), duration = integer(0),
                  total_cases = numeric(0), peak_cases = numeric(0),
                  peak_date = as.Date(character(0)),
                  expected_cases = numeric(0), excess_cases = numeric(0)))

  grp <- cumsum(c(1, diff(a)) == 1) * a
  res %>%
    mutate(.grp = grp) %>%
    filter(.grp > 0) %>%
    group_by(episode = .grp) %>%
    summarise(
      start          = min(date),
      end            = max(date),
      # counted in periods, so a two-week episode reads as 2 and not as 8 days
      duration       = dplyr::n(),
      total_cases    = sum(daily_cases, na.rm = TRUE),
      peak_cases     = if (all(is.na(daily_cases))) NA_real_
                       else max(daily_cases, na.rm = TRUE),
      peak_date      = if (all(is.na(daily_cases))) min(date)
                       else date[which.max(daily_cases)],
      expected_cases = round(sum(expected, na.rm = TRUE), 1),
      excess_cases   = round(sum(daily_cases, na.rm = TRUE) -
                               sum(expected, na.rm = TRUE), 1),
      .groups = "drop"
    ) %>%
    mutate(episode = row_number())
}


# -----------------------------------------------------------------------------
# 7. Scan every district at once
# -----------------------------------------------------------------------------

#' Run the detectors separately for each level of a grouping column
#'
#' A national total hides a local outbreak: cases spread thinly across many
#' districts look like background, the same number in one district does not.
#' This runs the same configuration district by district and returns one row
#' each, so the daily question "where do I need to look today" has an answer.
#'
#' Districts with too little data for a baseline are returned with NA rather
#' than dropped - "not assessable" is different from "no signal".
#'
#' @param ... passed through to cusum_fun()
scan_groups <- function(data, date_col, group_col, count_cols = character(0),
                        fill_value = 0, unit = "day", grain = "day",
                        window = NULL, ...) {

  if (!group_col %in% names(data))
    stop("Grouping column '", group_col, "' not found.")

  key <- trimws(as.character(data[[group_col]]))
  key[is.na(key) | !nzchar(key)] <- "(not recorded)"
  # collapse case-only differences, keeping the most common spelling as label
  lab <- tapply(key, tolower(key), function(v) names(sort(table(v), decreasing = TRUE))[1])
  key <- unname(lab[tolower(key)])

  levels_ <- sort(unique(key))
  rows <- lapply(levels_, function(g) {
    sub <- data[key == g, , drop = FALSE]
    res <- tryCatch({
      agg <- aggregate_daily(sub, date_col = date_col, count_cols = count_cols,
                             window = window)
      ser <- prepare_series(agg$daily, fill_gaps = TRUE, fill_value = fill_value,
                            grain = grain)
      ser <- to_period(ser, unit, source_grain = grain)
      cusum_fun(ser, unit = unit, ...)
    }, error = function(e) NULL)

    if (is.null(res)) {
      return(tibble(group = g, cases = NA_real_, days = NA_integer_,
                    days_flagged = NA_integer_, episodes = NA_integer_,
                    last_alert = as.Date(NA), alert_now = NA_integer_,
                    note = "too little history for a baseline"))
    }

    ep <- alert_episodes(res)
    tibble(
      group        = g,
      cases        = sum(res$daily_cases, na.rm = TRUE),
      days         = nrow(res),
      days_flagged = sum(res$alert == 1, na.rm = TRUE),
      episodes     = nrow(ep),
      last_alert   = if (nrow(ep)) max(ep$end) else as.Date(NA),
      alert_now    = as.integer(isTRUE(tail(res$alert, 1) == 1)),
      note         = NA_character_
    )
  })

  bind_rows(rows) %>% arrange(desc(alert_now), desc(days_flagged), desc(cases))
}


# null-coalescing helper, used by the app for optional inputs
`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a


# -----------------------------------------------------------------------------
# 8. Seasonal baseline (Farrington)
# -----------------------------------------------------------------------------
# C1/C2/C3 and the CUSUM all compare today with the last week or two. That is
# the right question for cholera, and the wrong one for a seasonal disease:
# in an ILI or SARI season the count rises week on week for months, and a
# rolling one-week baseline simply follows it up, alarming at the start of
# every season and going quiet during the peak.
#
# The Farrington approach asks a different question - is this period high for
# THIS TIME OF YEAR - by building the baseline from the same calendar window in
# previous years, fitting a quasi-Poisson model with an optional linear trend,
# and downweighting past periods that were themselves outbreaks so that last
# season's epidemic does not become this season's definition of normal.
#
# References: Farrington et al. (1996) JRSS-A 159:547; Noufaily et al. (2013)
# Statistics in Medicine 32:1206.

#' Aggregate a daily series to a coarser period
#'
#' Sentinel ILI/SARI surveillance is reported by epidemiological week, and
#' weekly counts also remove the day-of-week attendance pattern that daily
#' clinic data always carries. Weeks start on Monday (ISO).
#'
#' @return tibble(date = period start, daily_cases, imputed, n_days, complete)
to_period <- function(series, unit = c("day", "week"), source_grain = "day") {
  unit <- match.arg(unit)

  # the file already reports one row per week - there is nothing to roll up,
  # and every row is a complete period by construction
  if (identical(source_grain, "week"))
    return(series %>% mutate(n_days = 7L, complete = TRUE))

  if (unit == "day") {
    return(series %>% mutate(n_days = 1L, complete = TRUE))
  }
  series %>%
    mutate(.p = as.Date(cut(date, breaks = "week"))) %>%   # cut() starts Monday
    group_by(date = .p) %>%
    summarise(
      daily_cases = if (all(is.na(daily_cases))) NA_real_
                    else sum(daily_cases, na.rm = TRUE),
      imputed     = all(imputed),
      n_days      = dplyr::n(),
      .groups     = "drop"
    ) %>%
    arrange(date) %>%
    # a part-week at either end under-counts; flag it rather than drop it
    mutate(complete = n_days == 7L)
}

period_length_days <- function(unit) if (unit == "week") 7L else 1L


#' Indices of the baseline periods for one target period
#'
#' The same calendar window in each of the previous `n_years` years:
#' anniversary +/- `window` periods. Never includes the target period or
#' anything after it.
seasonal_baseline_idx <- function(dates, i, period_days, n_years, window) {
  d0 <- dates[i]
  idx <- integer(0)
  for (b in seq_len(n_years)) {
    anniv <- d0 - round(b * 365.25)
    idx <- c(idx, which(dates >= anniv - window * period_days &
                        dates <= anniv + window * period_days))
  }
  sort(unique(idx[idx < i]))
}


#' Fit the Farrington model to one baseline set and predict the target
#'
#' @return list(expected, threshold, phi, trend_used, n_base) or NULL
farrington_one <- function(t_base, y_base, t0, alpha = 0.05,
                           reweight = TRUE, allow_trend = TRUE,
                           n_years_avail = 0, min_baseline = 10) {

  ok <- !is.na(y_base) & !is.na(t_base)
  y <- y_base[ok]; tt <- t_base[ok]
  if (length(y) < min_baseline) return(NULL)
  if (all(y == 0)) return(list(expected = 0, threshold = 0.5, phi = 1,
                               trend_used = FALSE, n_base = length(y)))

  d <- data.frame(y = y, t = tt, .wt = 1)

  # glm() looks up `weights` in `data` first and then in the formula's
  # environment - never in the calling function's locals. Keeping the weights
  # as a column of `d` is the only reliable way to pass them from inside a
  # wrapper like this one.
  fit <- function(fm) {
    suppressWarnings(tryCatch(
      stats::glm(fm, family = stats::quasipoisson(link = "log"),
                 data = d, weights = .wt),
      error = function(e) NULL))
  }

  # --- trend only if it is supported: Farrington's rule is at least three
  #     years of history and a significant coefficient
  m <- NULL; trend_used <- FALSE; fm_used <- stats::as.formula(y ~ 1)
  if (allow_trend && n_years_avail >= 3 && length(unique(tt)) > 2) {
    mt <- fit(stats::as.formula(y ~ t))
    if (!is.null(mt)) {
      cf <- tryCatch(stats::coef(summary(mt)), error = function(e) NULL)
      if (!is.null(cf) && "t" %in% rownames(cf) && ncol(cf) >= 4 &&
          !is.na(cf["t", 4]) && cf["t", 4] < 0.05) {
        m <- mt; trend_used <- TRUE; fm_used <- stats::as.formula(y ~ t)
      }
    }
  }
  if (is.null(m)) m <- fit(fm_used)
  if (is.null(m)) return(NULL)

  disp <- function(mod) {
    r <- stats::residuals(mod, type = "pearson")
    dfres <- stats::df.residual(mod)
    if (is.na(dfres) || dfres < 1) return(1)
    max(1, sum(r^2, na.rm = TRUE) / dfres)
  }
  phi <- disp(m)

  # --- downweight past outbreaks so they do not become the new normal
  if (isTRUE(reweight)) {
    mu <- stats::fitted(m)
    mu[mu <= 0] <- 1e-8
    anscombe <- (3 / 2) * (y^(2 / 3) - mu^(2 / 3)) / (mu^(1 / 6))
    hv <- tryCatch(stats::hatvalues(m), error = function(e) rep(0, length(y)))
    hv[!is.finite(hv) | hv >= 0.999] <- 0.999
    s <- anscombe / sqrt(phi * (1 - hv))
    gam <- ifelse(is.finite(s) & s > 1, 1 / s^2, 1)
    if (sum(gam) > 0) {
      d$.wt <- gam * length(gam) / sum(gam)
      m2 <- fit(fm_used)
      if (!is.null(m2)) { m <- m2; phi <- disp(m) }
    }
  }

  pr <- tryCatch(
    stats::predict(m, newdata = data.frame(t = t0), type = "response",
                   se.fit = TRUE),
    error = function(e) NULL)
  if (is.null(pr) || !is.finite(pr$fit)) return(NULL)

  mu0 <- max(as.numeric(pr$fit), 1e-8)
  se  <- as.numeric(pr$se.fit); if (!is.finite(se)) se <- 0

  # Farrington's upper prediction bound, via the 2/3 power transformation that
  # makes a Poisson count approximately normal:
  #   U = mu * (1 + (2/3) z sqrt(V) / mu)^(3/2),  V = phi*mu + Var(mu_hat)
  V <- phi * mu0 + se^2
  z <- stats::qnorm(1 - alpha)
  U <- mu0 * (1 + (2 / 3) * z * sqrt(V) / mu0)^(3 / 2)
  if (!is.finite(U)) U <- NA_real_

  list(expected = mu0, threshold = U, phi = phi,
       trend_used = trend_used, n_base = length(y))
}


#' Farrington detector across a whole series
#'
#' @return tibble(expected, threshold, score, signal) - one row per period.
#'         `score` is the exceedance ratio (observed - expected) /
#'         (threshold - expected): it crosses 1 exactly when the count crosses
#'         the threshold, which makes it comparable across periods.
#'         Periods without enough history return NA throughout - not
#'         assessable, which is different from no signal.
farrington <- function(dates, counts, unit = "week", n_years = 3, window = 3,
                       alpha = 0.05, reweight = TRUE, allow_trend = TRUE,
                       min_baseline = 10) {

  n <- length(counts)
  pd <- period_length_days(unit)
  tnum <- as.numeric(dates)

  expected <- rep(NA_real_, n); threshold <- rep(NA_real_, n)
  score    <- rep(NA_real_, n)

  # nothing can be assessed until a full year of history exists
  first <- which(dates >= min(dates) + 365)
  if (!length(first)) {
    return(tibble(expected = expected, threshold = threshold,
                  score = score, signal = rep(NA_integer_, n)))
  }

  for (i in first) {
    idx <- seasonal_baseline_idx(dates, i, pd, n_years, window)
    if (length(idx) < min_baseline) next
    yrs <- length(unique(round(as.numeric(dates[i] - dates[idx]) / 365.25)))
    f <- farrington_one(tnum[idx], counts[idx], tnum[i], alpha = alpha,
                        reweight = reweight, allow_trend = allow_trend,
                        n_years_avail = yrs, min_baseline = min_baseline)
    if (is.null(f)) next
    expected[i]  <- f$expected
    threshold[i] <- f$threshold
    gap <- f$threshold - f$expected
    score[i] <- if (is.finite(gap) && gap > 1e-8)
      (counts[i] - f$expected) / gap else NA_real_
  }

  tibble(expected = expected, threshold = threshold, score = score,
         signal = as.integer(counts > threshold))
}


#' How many complete years of history a series holds - and therefore whether a
#' seasonal baseline is usable at all
years_of_history <- function(dates) {
  if (!length(dates)) return(0)
  as.numeric(max(dates) - min(dates)) / 365.25
}


#' Seasonal profile: mean count by week of year, one row per calendar year
#'
#' The quickest way to answer "does this disease actually have a season here",
#' which is the question that decides whether a seasonal baseline is the right
#' tool at all.
seasonal_profile <- function(series) {
  series %>%
    filter(!is.na(daily_cases)) %>%
    mutate(year = as.integer(format(date, "%Y")),
           woy  = as.integer(format(date, "%V"))) %>%
    group_by(year, woy) %>%
    summarise(cases = sum(daily_cases, na.rm = TRUE), .groups = "drop")
}


# -----------------------------------------------------------------------------
# 9. Line list analysis - person, place and time
# -----------------------------------------------------------------------------
# Everything the "Line list analysis" page calculates lives here; the app only
# chooses columns and draws. The design rule throughout: never drop a case
# silently. A value that cannot be read becomes "(not recorded)" and is counted
# and reported, so a table total always agrees with the number of rows analysed.

LL_MISSING <- "(not recorded)"


# --- cleaning ----------------------------------------------------------------

#' Capitalise the first letter of each word, only for labels typed in one case
.cap_words <- function(x) gsub("(^|[ /(-])([a-z])", "\\1\\U\\2", x, perl = TRUE)

#' Tidy a categorical column: trim, squeeze spaces, merge case variants
#'
#' "kapeni", "Kapeni" and " KAPENI " are one traditional authority. The spelling
#' kept is the mixed-case one if any exists, else the most common. Labels typed
#' entirely in lower case (or in upper case, longer than four letters) are put
#' in capitals-per-word; short upper-case labels such as DHO or QECH are left.
#' Blanks and "NA" become LL_MISSING.
tidy_labels <- function(x, missing_label = LL_MISSING) {
  v <- trimws(gsub("[[:space:]]+", " ", as.character(x)))
  v[v %in% c("", "NA", "N/A", "n/a", "NULL", "-", "--")] <- NA
  out <- rep(missing_label, length(v))
  ok <- !is.na(v)
  if (!any(ok)) return(out)

  tab <- as.data.frame(table(v[ok]), stringsAsFactors = FALSE)
  names(tab) <- c("v", "n")
  tab$key    <- tolower(tab$v)
  tab$proper <- grepl("[a-z]", tab$v) & grepl("[A-Z]", tab$v)
  tab <- tab[order(tab$key, !tab$proper, -tab$n, tab$v), ]
  pick <- tab[!duplicated(tab$key), ]
  lab <- pick$v
  lower <- !grepl("[A-Z]", lab)
  upper <- !grepl("[a-z]", lab) & nchar(lab) > 4 & !grepl("[0-9]", lab)
  lab[lower] <- .cap_words(lab[lower])
  lab[upper] <- .cap_words(tolower(lab[upper]))
  out[ok] <- lab[match(tolower(v[ok]), pick$key)]
  out
}

#' Sex: M / F / male / Famale ... -> Male / Female / Other / (not recorded)
clean_sex <- function(x, missing_label = LL_MISSING) {
  v <- tolower(trimws(as.character(x)))
  out <- rep("Other", length(v))
  out[grepl("^m", v)] <- "Male"
  out[grepl("^f", v)] <- "Female"
  out[is.na(v) | v %in% c("", "na", "n/a", "null", "-", "unknown", "u")] <- missing_label
  out
}

#' Outcome: D / Dead / Died ... -> Dead; Alive / recovered ... -> Alive
clean_outcome <- function(x, missing_label = LL_MISSING) {
  v <- tolower(trimws(as.character(x)))
  out <- rep("Other", length(v))
  out[grepl("^(d$|dead|died|death|deceas)", v)] <- "Dead"
  out[grepl("^(a$|alive|surviv|recover|discharg)", v)] <- "Alive"
  out[is.na(v) | v %in% c("", "na", "n/a", "null", "-", "unknown")] <- missing_label
  out
}

#' What was changed? One row per original spelling that was recoded
#'
#' @param merged_only keep only labels that absorbed two or more spellings
#'        (the useful case for place names, where merely tidying the case of a
#'        label that appears in one spelling is not worth reporting)
recode_log <- function(raw, cleaned, merged_only = FALSE) {
  r <- trimws(as.character(raw))
  r[is.na(r) | !nzchar(r)] <- LL_MISSING
  cl <- as.character(cleaned)
  d <- dplyr::count(tibble(original = r, cleaned = cl), original, cleaned,
                    name = "n")
  d <- d[d$original != d$cleaned, , drop = FALSE]
  if (merged_only && nrow(d)) {
    k <- dplyr::count(dplyr::distinct(tibble(original = r, cleaned = cl)),
                      cleaned, name = "spellings")
    d <- dplyr::left_join(d, k, by = "cleaned")
    d <- d[d$spellings >= 2, c("original", "cleaned", "n"), drop = FALSE]
  }
  d[order(-d$n, d$original), , drop = FALSE]
}

#' One sentence describing a recode log, for the cleaning notes
recode_note <- function(label, rl, what = "recoded") {
  if (is.null(rl) || !nrow(rl)) return(NULL)
  ex <- utils::head(sprintf("'%s' -> '%s'", rl$original, rl$cleaned), 4)
  sprintf("%s: %s row(s) %s (%s%s).", label, format(sum(rl$n), big.mark = ","),
          what, paste(ex, collapse = ", "),
          if (nrow(rl) > 4) ", ..." else "")
}


# --- age ---------------------------------------------------------------------

#' Read ages written as numbers or as text with units, into years
#'
#' Paediatric cholera line lists routinely hold "6 Months", "9months" or "7M"
#' in an age column that is otherwise years. R reads the whole column as text
#' when that happens, so a plain as.numeric() loses every age in the column.
#' Months, weeks and days are converted to fractions of a year.
#'
#' @return numeric vector (years) with attributes n_converted (taken from
#'         months/weeks/days), n_unreadable and n_implausible (outside
#'         0 to max_age; set to NA)
parse_age_years <- function(x, max_age = 120) {
  n_conv <- 0L; n_unread <- 0L
  if (is.numeric(x)) {
    v <- as.numeric(x)
  } else {
    chr <- tolower(trimws(as.character(x)))
    chr[chr %in% c("", "na", "n/a", "null", "-", "unknown")] <- NA
    v <- rep(NA_real_, length(chr))

    plain <- !is.na(chr) & grepl("^[0-9]+([.,][0-9]+)?$", chr)
    v[plain] <- as.numeric(sub(",", ".", chr[plain]))

    todo <- which(!is.na(chr) & !plain)
    if (length(todo)) {
      m <- regmatches(chr[todo], regexec(
        "^([0-9]+([.,][0-9]+)?)[[:space:]]*([a-z]+)\\.?$", chr[todo]))
      for (j in seq_along(todo)) {
        if (length(m[[j]]) == 0) next
        num  <- as.numeric(sub(",", ".", m[[j]][2]))
        unit <- m[[j]][4]
        f <- if (grepl("^(m|mo|mos|mth|mths|mnth|mnths|month|months)$", unit)) 1 / 12
        else if (grepl("^(w|wk|wks|week|weeks)$", unit)) 1 / 52.18
        else if (grepl("^(d|day|days)$", unit)) 1 / 365.25
        else if (grepl("^(y|yr|yrs|year|years)$", unit)) 1
        else NA_real_
        if (is.na(f)) next
        v[todo[j]] <- num * f
        if (f != 1) n_conv <- n_conv + 1L
      }
    }
    n_unread <- sum(!is.na(chr) & is.na(v))
  }
  bad <- !is.na(v) & (v < 0 | v > max_age)
  n_imp <- sum(bad)
  v[bad] <- NA_real_
  attr(v, "n_converted")   <- n_conv
  attr(v, "n_unreadable")  <- n_unread
  attr(v, "n_implausible") <- n_imp
  v
}

#' Lower bounds for an age-band scheme
#' @param scheme "5yr", "10yr", "u5_5_14_15", "u5_5_14_15_59" or "custom"
#' @param top    age at which the open-ended top band starts (5yr / 10yr)
#' @param custom comma-separated lower bounds, e.g. "5, 15, 60"
age_breaks_from_scheme <- function(scheme = "5yr", top = 60, custom = "") {
  scheme <- match.arg(scheme, c("5yr", "10yr", "u5_5_14_15",
                                "u5_5_14_15_59", "custom"))
  top <- suppressWarnings(as.numeric(top))
  if (scheme %in% c("5yr", "10yr")) {
    step <- if (scheme == "5yr") 5 else 10
    if (is.na(top) || top < 2 * step)
      stop("The open-ended age band must start at ", 2 * step, " or more.")
    return(sort(unique(c(seq(0, top - step, by = step), top))))
  }
  if (scheme == "u5_5_14_15")     return(c(0, 5, 15))
  if (scheme == "u5_5_14_15_59")  return(c(0, 5, 15, 60))
  v <- suppressWarnings(as.numeric(strsplit(trimws(custom), "[,; ]+")[[1]]))
  if (!length(v) || any(is.na(v)) || !any(v > 0))
    stop("Custom age bands: enter the lower bound of each band after the ",
         "first, separated by commas - for example 5, 15, 60.")
  sort(unique(c(0, floor(v[v > 0]))))
}

#' Labels for a set of lower bounds: 0-4, 5-9, ... 60+
age_group_labels <- function(breaks) {
  lo <- breaks
  hi <- c(breaks[-1] - 1, NA)
  ifelse(is.na(hi), paste0(lo, "+"),
         ifelse(lo == hi, as.character(lo), paste0(lo, "-", hi)))
}

#' Cut ages (years) into bands. Empty bands are kept as levels so that a
#' chart shows the gap instead of closing it up.
make_age_groups <- function(age, breaks = c(seq(0, 55, 5), 60)) {
  breaks <- sort(unique(floor(as.numeric(breaks))))
  if (breaks[1] > 0) breaks <- c(0, breaks)
  lab <- age_group_labels(breaks)
  idx <- findInterval(age, breaks)
  idx[!is.na(idx) & idx < 1] <- NA
  factor(lab[idx], levels = lab)
}

#' Repair age-group labels that Excel turned into dates
#'
#' Typing "5-9" into a spreadsheet cell makes it 9 May; the CSV then carries
#' "09-May". The month and day swap back: 09-May -> 5-9, 14-Oct -> 10-14,
#' 14-Nov -> 11-14. Leading zeros and dashes are standardised too.
repair_age_group_label <- function(x) {
  if (inherits(x, c("Date", "POSIXct", "POSIXt"))) {
    d <- as.Date(x)
    x <- ifelse(is.na(d), NA,
                paste0(as.integer(format(d, "%m")), "-", as.integer(format(d, "%d"))))
  }
  v <- trimws(as.character(x))
  v[v %in% c("", "NA", "N/A", "n/a")] <- NA
  v <- gsub("\u2013|\u2014", "-", v)
  mn <- function(m) match(tolower(substr(m, 1, 3)), tolower(month.abb))

  a <- !is.na(v) & grepl("^[0-9]{1,2}-[A-Za-z]{3}$", v)       # 09-May
  if (any(a)) v[a] <- paste0(mn(sub("^[0-9]{1,2}-", "", v[a])), "-",
                             as.integer(sub("-.*$", "", v[a])))
  b <- !is.na(v) & grepl("^[A-Za-z]{3}-[0-9]{1,2}$", v)       # May-09
  if (any(b)) v[b] <- paste0(mn(sub("-.*$", "", v[b])), "-",
                             as.integer(sub("^[A-Za-z]{3}-", "", v[b])))
  r <- !is.na(v) & grepl("^[0-9]+ ?- ?[0-9]+$", v)            # 05-09 -> 5-9
  if (any(r)) v[r] <- paste0(as.integer(sub(" ?-.*$", "", v[r])), "-",
                             as.integer(sub("^.*- ?", "", v[r])))
  v
}

#' Order age-group labels by their lower bound
order_age_groups <- function(labels) {
  u <- unique(labels[!is.na(labels)])
  lo <- suppressWarnings(as.numeric(sub("^[^0-9]*([0-9]+).*$", "\\1", u)))
  lo[grepl("^(<|under|u)", tolower(u))] <- -1
  u[order(lo, u, na.last = TRUE)]
}

#' Does the recorded age fall inside the recorded age group?
#' @return logical, NA where either value cannot be assessed
age_group_mismatch <- function(age, group) {
  g <- gsub("[[:space:]]", "", gsub("\u2013|\u2014", "-", as.character(group)))
  lo <- hi <- rep(NA_real_, length(g))
  rng <- !is.na(g) & grepl("^[0-9]+-[0-9]+$", g)
  lo[rng] <- as.numeric(sub("-.*$", "", g[rng]))
  hi[rng] <- as.numeric(sub("^.*-", "", g[rng])) + 1
  opn <- !is.na(g) & grepl("^[0-9]+\\+$", g)
  lo[opn] <- as.numeric(sub("\\+", "", g[opn])); hi[opn] <- Inf
  und <- !is.na(g) & grepl("^(<|under)[0-9]+$", tolower(g))
  lo[und] <- 0; hi[und] <- as.numeric(sub("^(<|under)", "", tolower(g[und])))
  out <- age < lo | age >= hi
  out[is.na(age) | is.na(lo)] <- NA
  out
}


# --- time --------------------------------------------------------------------

#' Window of plausible dates: the 1st to 99th percentile, widened by `slack`
#'
#' An isolated typo - 2006 for 2026, 2036 for 2026 - stretches a series across
#' years of zeros and ruins both the chart and the baseline. A date is treated
#' as implausible only if it lies more than `slack_days` beyond where 98% of
#' the file sits, so a genuine long outbreak is untouched. Needs `min_n` dated
#' rows to judge; returns NULL (no restriction) otherwise or when slack is 0.
plausible_window <- function(dates, slack_days = 90, max_date = Sys.Date(),
                             min_n = 20) {
  slack_days <- suppressWarnings(as.numeric(slack_days))
  if (is.na(slack_days) || slack_days <= 0) return(NULL)
  d <- dates[!is.na(dates) & dates <= max_date]
  if (length(d) < min_n) return(NULL)
  q <- as.numeric(stats::quantile(as.numeric(d), c(0.01, 0.99), type = 1))
  as.Date(c(q[1] - slack_days, q[2] + slack_days), origin = "1970-01-01")
}

#' First day of the period a date falls in
period_start <- function(date, unit = c("day", "week", "month")) {
  unit <- match.arg(unit)
  switch(unit,
    day   = date,
    week  = date - (as.integer(format(date, "%u")) - 1L),   # Monday
    month = as.Date(format(date, "%Y-%m-01")))
}

period_label <- function(date, unit = c("day", "week", "month")) {
  unit <- match.arg(unit)
  switch(unit,
    day   = format(date, "%Y-%m-%d"),
    week  = sprintf("%s-W%s (from %s)", format(date, "%G"), format(date, "%V"),
                    format(date, "%d %b")),
    month = format(date, "%b %Y"))
}

period_width_days <- function(unit) switch(unit, week = 7, month = 30.4, 1)


# --- tabulation --------------------------------------------------------------

#' Order the levels of a categorical variable, optionally keeping the top N
#'
#' Frequency order, "All other (k)" next to last, "(not recorded)" always last.
#' With `levels` the order is fixed (age groups, sex) and nothing is lumped.
#' @return factor
lump_levels <- function(x, top_n = Inf, levels = NULL,
                        missing_label = LL_MISSING, other_label = "All other") {
  v <- as.character(x)
  v[is.na(v)] <- missing_label

  if (!is.null(levels)) {
    lv <- c(setdiff(levels, missing_label),
            setdiff(unique(v), c(levels, missing_label)),
            if (missing_label %in% v) missing_label)
    return(factor(v, levels = unique(lv)))
  }

  real <- v[v != missing_label]
  tab <- table(real)
  tab <- tab[order(-as.integer(tab), names(tab))]
  lv <- names(tab)
  if (is.finite(top_n) && length(lv) > top_n) {
    keep <- lv[seq_len(top_n)]
    k <- length(lv) - top_n
    other <- sprintf("%s (%d)", other_label, k)
    v[v != missing_label & !v %in% keep] <- other
    lv <- c(keep, other)
  }
  factor(v, levels = c(lv, if (missing_label %in% v) missing_label))
}

#' Frequency table: n, percent, cumulative percent
freq_table <- function(x, levels = NULL, top_n = Inf, include_missing = TRUE,
                       missing_label = LL_MISSING) {
  f <- lump_levels(x, top_n = top_n, levels = levels,
                   missing_label = missing_label)
  if (!include_missing) f <- f[f != missing_label]
  f <- droplevels_keep(f, keep = levels)
  tab <- dplyr::count(tibble(level = f), level, .drop = FALSE, name = "n")
  tab$pct <- if (sum(tab$n) > 0) 100 * tab$n / sum(tab$n) else NA_real_
  tab$cum_pct <- cumsum(tab$pct)
  tab
}

# drop empty levels except those the caller asked to keep (fixed-order bands)
droplevels_keep <- function(f, keep = NULL) {
  used <- union(unique(as.character(f)), keep)
  f <- factor(as.character(f), levels = intersect(levels(f), used))
  f
}

#' Cases, deaths and case fatality ratio by group
#'
#' The denominator is cases with a recorded outcome, so a missing outcome does
#' not quietly count as survival.
cfr_table <- function(group, outcome, levels = NULL, top_n = Inf,
                      include_missing = TRUE) {
  f <- lump_levels(group, top_n = top_n, levels = levels)
  d <- tibble(level = f,
              dead  = outcome == "Dead",
              known = outcome %in% c("Dead", "Alive"))
  if (!include_missing) d <- d[d$level != LL_MISSING, , drop = FALSE]
  d$level <- droplevels_keep(d$level, keep = levels)
  tab <- d %>%
    dplyr::group_by(level, .drop = FALSE) %>%
    dplyr::summarise(cases = dplyr::n(), deaths = sum(dead),
                     outcome_known = sum(known), .groups = "drop")
  if (is.null(levels)) tab <- tab[tab$cases > 0, , drop = FALSE]
  tab$cfr <- ifelse(tab$outcome_known > 0,
                    100 * tab$deaths / tab$outcome_known, NA_real_)
  tab
}

#' Distribution of a numeric variable, overall or by group
describe_numeric <- function(x, by = NULL, digits = 1) {
  one <- function(v) {
    n <- sum(!is.na(v)); vv <- v[!is.na(v)]
    tibble(n = n, missing = sum(is.na(v)),
           mean = if (n) mean(vv) else NA_real_,
           sd = if (n > 1) stats::sd(vv) else NA_real_,
           median = if (n) stats::median(vv) else NA_real_,
           q1 = if (n) unname(stats::quantile(vv, 0.25, type = 7)) else NA_real_,
           q3 = if (n) unname(stats::quantile(vv, 0.75, type = 7)) else NA_real_,
           min = if (n) min(vv) else NA_real_,
           max = if (n) max(vv) else NA_real_)
  }
  res <- dplyr::bind_cols(tibble(group = "All cases"), one(x))
  if (!is.null(by)) {
    lv <- unique(as.character(by))
    for (g in lv[order(lv == LL_MISSING, lv)]) {
      res <- dplyr::bind_rows(res, dplyr::bind_cols(
        tibble(group = g), one(x[as.character(by) == g])))
    }
  }
  res[] <- lapply(res, function(col) if (is.numeric(col)) round(col, digits) else col)
  res$n <- as.integer(res$n); res$missing <- as.integer(res$missing)
  res
}

#' Two-way table with counts and percentages, and a chi-square test
#'
#' @return list(table = matrix with margins, long = tibble, test = list or NULL)
cross_tab <- function(row, col, row_levels = NULL, col_levels = NULL,
                      row_top = Inf, col_top = Inf, include_missing = TRUE) {
  rf <- lump_levels(row, top_n = row_top, levels = row_levels)
  cf <- lump_levels(col, top_n = col_top, levels = col_levels)
  if (!include_missing) {
    keep <- rf != LL_MISSING & cf != LL_MISSING
    rf <- rf[keep]; cf <- cf[keep]
  }
  rf <- droplevels_keep(rf, keep = row_levels)
  cf <- droplevels_keep(cf, keep = col_levels)
  tab <- table(rf, cf)

  test <- NULL
  valid <- tab[!rownames(tab) %in% LL_MISSING & !grepl("^All other", rownames(tab)),
               !colnames(tab) %in% LL_MISSING & !grepl("^All other", colnames(tab)),
               drop = FALSE]
  valid <- valid[rowSums(valid) > 0, colSums(valid) > 0, drop = FALSE]
  if (nrow(valid) >= 2 && ncol(valid) >= 2) {
    ct <- suppressWarnings(stats::chisq.test(valid))
    test <- list(p = ct$p.value, statistic = unname(ct$statistic),
                 df = unname(ct$parameter),
                 sparse = mean(ct$expected < 5) > 0.2, n = sum(valid))
  }
  list(table = stats::addmargins(tab), counts = tab, test = test)
}

#' Cross-tab as a display table: counts, row percent or column percent
format_cross_tab <- function(ct, type = c("count", "row", "col")) {
  type <- match.arg(type)
  m <- ct$table
  vals <- switch(type, count = m, row = 100 * prop.table(m, 1),
                 col = 100 * prop.table(m, 2))
  out <- as.data.frame.matrix(vals)
  names(out)[names(out) == "Sum"] <- "Total"
  rn <- rownames(out); rn[rn == "Sum"] <- "Total"
  out <- cbind(` ` = rn, out, stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

#' Counts per period (and group) with empty periods filled with zero
epi_curve_data <- function(date, unit = "day", group = NULL, top_n = 8,
                           levels = NULL) {
  keep <- !is.na(date)
  p <- period_start(date[keep], unit)
  g <- if (is.null(group)) factor(rep("Cases", sum(keep)))
       else lump_levels(group[keep], top_n = top_n, levels = levels)
  tab <- dplyr::count(tibble(period = p, group = g), period, group, name = "n")
  if (!nrow(tab)) return(tab)
  step <- c(day = "day", week = "week", month = "month")[[unit]]
  tab <- tidyr::complete(tab,
                         period = seq(min(tab$period), max(tab$period), by = step),
                         group = levels(g), fill = list(n = 0L))
  tab$group <- factor(tab$group, levels = levels(g))
  tab[order(tab$period, tab$group), ]
}

#' Age-sex pyramid data; males are negative so they draw to the left
age_sex_pyramid <- function(age_group, sex) {
  d <- tibble(age_group = age_group, sex = as.character(sex))
  dropped <- sum(!d$sex %in% c("Male", "Female") | is.na(d$age_group))
  d <- d[d$sex %in% c("Male", "Female") & !is.na(d$age_group), , drop = FALSE]
  d$sex <- factor(d$sex, levels = c("Male", "Female"))
  tab <- dplyr::count(d, age_group, sex, .drop = FALSE, name = "n")
  # an age group with no cases at all would otherwise leave a placeholder row
  # with a missing sex
  tab <- tab[!is.na(tab$sex), , drop = FALSE]
  tab <- tidyr::complete(tab, age_group, sex, fill = list(n = 0L))
  tab$sex <- factor(as.character(tab$sex), levels = c("Male", "Female"))
  tab$n_signed <- ifelse(tab$sex == "Male", -tab$n, tab$n)
  attr(tab, "dropped") <- dropped
  tab
}


# --- column detection --------------------------------------------------------

#' Guess which column plays which role in a line list, from names and values
#' @return named list; "" where nothing plausible was found
detect_linelist_columns <- function(df) {
  nm <- names(df)
  find <- function(pat, exclude = NULL) {
    hit <- grep(pat, nm, ignore.case = TRUE, value = TRUE)
    if (!is.null(exclude)) hit <- hit[!grepl(exclude, hit, ignore.case = TRUE)]
    if (length(hit)) hit[1] else ""
  }
  grp <- find("age.?group|age.?band|age.?categ|agegrp|age.?cat")
  age <- find("^age|[^a-z]age([^a-z]|$)", exclude = "group|band|categ|cat|vaccin|gestation")
  sex <- find("^sex|gender")
  if (!nzchar(sex)) {                      # look at the values instead
    for (n in nm) {
      v <- tolower(trimws(as.character(df[[n]]))); v <- v[!is.na(v) & nzchar(v)]
      if (length(v) && length(unique(v)) <= 6 &&
          all(grepl("^(m|f|male|female|famale)$", v))) { sex <- n; break }
    }
  }
  list(
    sex       = sex,
    age       = age,
    age_group = grp,
    district  = find("district|^dist$"),
    facility  = find("facility|hospital|clinic|health.?cent|^hf$|reporting.?site",
                     exclude = "date|dt_|day|week"),
    ta        = find("^ta$|^t\\.a\\.?$|traditional"),
    # date the patient was seen at the facility: the default time variable
    date_seen = find("date.*(seen|present|attend|admi|visit|consult)|(seen|present|attend|admi|visit|consult).*date",
                     exclude = "onset|specimen|result|outcome|vaccin|death"),
    status    = find("status|classif", exclude = "vaccin|marital|nutrition"),
    outcome   = find("outcome", exclude = "date|place")
  )
}


# --- the one-call preparation ------------------------------------------------

#' Build the analysis table for the line list page
#'
#' Every argument that names a column may be NULL or "" - that variable is then
#' simply absent, and the analyses that need it say so.
#'
#' @param age_source "derived" cuts the numeric age into bands (recommended: it
#'        guarantees the bands are consistent); "recorded" uses the age-group
#'        column from the file, with Excel-mangled labels repaired.
#' @param age_breaks lower bounds, see age_breaks_from_scheme()
#' @param date_slack see plausible_window(); 0 switches the check off
#' @return list(data, notes, recodes, age_levels, window)
prepare_linelist <- function(data,
                             sex_col = NULL, age_col = NULL, age_group_col = NULL,
                             district_col = NULL, facility_col = NULL,
                             ta_col = NULL, status_col = NULL,
                             outcome_col = NULL, date_col = NULL,
                             age_source = c("derived", "recorded"),
                             age_breaks = c(seq(0, 55, 5), 60),
                             date_slack = 90, date_max = Sys.Date()) {

  age_source <- match.arg(age_source)
  has <- function(col) !is.null(col) && length(col) == 1 && !is.na(col) &&
                       nzchar(col) && col %in% names(data)
  n <- nrow(data)
  out <- tibble(.row = seq_len(n))
  notes <- list(); recodes <- list()
  note <- function(level, text) {
    if (!is.null(text) && length(text) && nzchar(text))
      notes[[length(notes) + 1]] <<- tibble(level = level, text = text)
  }
  fmt <- function(k) format(k, big.mark = ",")

  # ---- sex
  if (has(sex_col)) {
    raw <- data[[sex_col]]; cl <- clean_sex(raw)
    out$sex <- factor(cl, levels = c("Male", "Female", "Other", LL_MISSING))
    recodes$Sex <- recode_log(raw, cl)
    note("info", recode_note("Sex", recodes$Sex, "standardised"))
    if (any(cl == "Other"))
      note("warn", sprintf("Sex: %d row(s) hold a value that is neither male nor female and are shown as 'Other'.",
                           sum(cl == "Other")))
    if (any(cl == LL_MISSING))
      note("warn", sprintf("Sex: %d row(s) have no sex recorded.", sum(cl == LL_MISSING)))
  }

  # ---- age
  if (has(age_col)) {
    pa <- parse_age_years(data[[age_col]])
    out$age <- as.numeric(pa)
    if (attr(pa, "n_converted") > 0)
      note("info", sprintf("Age: %d age(s) written in months, weeks or days (e.g. '6 Months') were converted to years.",
                           attr(pa, "n_converted")))
    if (attr(pa, "n_unreadable") > 0)
      note("warn", sprintf("Age: %d age(s) could not be read and are treated as not recorded.",
                           attr(pa, "n_unreadable")))
    if (attr(pa, "n_implausible") > 0)
      note("warn", sprintf("Age: %d age(s) outside 0-120 years were set to not recorded.",
                           attr(pa, "n_implausible")))
    n_na <- sum(is.na(out$age))
    if (n_na > 0)
      note("warn", sprintf("Age: %s of %s row(s) have no usable age.", fmt(n_na), fmt(n)))
  }

  # ---- age group
  age_levels <- NULL
  if (age_source == "derived" && "age" %in% names(out)) {
    out$age_group <- make_age_groups(out$age, age_breaks)
    age_levels <- levels(out$age_group)
    if (has(age_group_col)) {
      mm <- age_group_mismatch(out$age, repair_age_group_label(data[[age_group_col]]))
      if (any(mm, na.rm = TRUE))
        note("info", sprintf("The age group recorded in the file disagrees with the recorded age in %d row(s). Age groups here are cut from the age, so they are consistent.",
                             sum(mm, na.rm = TRUE)))
    }
  } else if (has(age_group_col)) {
    if (age_source == "derived")
      note("info", "No age column is selected, so the age group recorded in the file is used instead of cutting groups from the age.")
    raw <- data[[age_group_col]]
    rep <- repair_age_group_label(raw)
    age_levels <- order_age_groups(rep)
    out$age_group <- factor(rep, levels = age_levels)
    fixed <- sum(!is.na(rep) & !is.na(as.character(raw)) &
                   trimws(as.character(raw)) != rep)
    if (fixed > 0)
      note("info", sprintf("Age group: %d label(s) that Excel had turned into dates (e.g. '09-May') were restored (-> '5-9').", fixed))
    if (length(age_levels) > 14)
      note("warn", sprintf("Age group: the file uses %d different bands, some overlapping (e.g. '15-19' beside '15-24'). Cutting groups from the age column gives consistent bands.",
                           length(age_levels)))
    if ("age" %in% names(out)) {
      mm <- age_group_mismatch(out$age, rep)
      if (any(mm, na.rm = TRUE))
        note("warn", sprintf("Age group: in %d row(s) the recorded age falls outside the recorded age group.",
                             sum(mm, na.rm = TRUE)))
    }
  }

  # ---- place
  place <- list(district = district_col, facility = facility_col, ta = ta_col)
  place_name <- c(district = "District", facility = "Health facility",
                  ta = "TA")
  for (k in names(place)) {
    if (!has(place[[k]])) next
    raw <- data[[place[[k]]]]; cl <- tidy_labels(raw)
    out[[k]] <- cl
    recodes[[place_name[[k]]]] <- recode_log(raw, cl, merged_only = TRUE)
    nm <- sum(cl == LL_MISSING)
    note("info", recode_note(place_name[[k]],
                             recodes[[place_name[[k]]]], "had spelling or case variants merged"))
    if (nm > 0)
      note("warn", sprintf("%s: %d row(s) have no value recorded.", place_name[[k]], nm))
  }

  # ---- case classification and outcome
  if (has(status_col)) {
    raw <- data[[status_col]]; cl <- tidy_labels(raw)
    out$status <- cl
    recodes[["Case classification"]] <- recode_log(raw, cl, merged_only = TRUE)
    note("info", recode_note("Case classification",
                             recodes[["Case classification"]], "had case variants merged"))
  }
  if (has(outcome_col)) {
    raw <- data[[outcome_col]]; cl <- clean_outcome(raw)
    out$outcome <- cl
    recodes$Outcome <- recode_log(raw, cl)
    note("info", recode_note("Outcome", recodes$Outcome, "standardised"))
    if (any(cl == LL_MISSING))
      note("warn", sprintf("Outcome: %d row(s) have no outcome recorded; they are left out of the case fatality denominator.",
                           sum(cl == LL_MISSING)))
  }

  # ---- time
  win <- NULL
  if (has(date_col)) {
    rawd <- data[[date_col]]
    d <- parse_date_vector(rawd)
    blank <- if (inherits(rawd, c("Date", "POSIXct", "POSIXt"))) is.na(rawd)
             else is.na(rawd) | !nzchar(trimws(as.character(rawd)))
    n_blank <- sum(blank)
    n_unread <- sum(is.na(d) & !blank)
    n_future <- sum(!is.na(d) & d > date_max)
    d[!is.na(d) & d > date_max] <- as.Date(NA)
    win <- plausible_window(d, date_slack, date_max)
    n_out <- 0L; ex <- character(0)
    if (!is.null(win)) {
      bad <- !is.na(d) & (d < win[1] | d > win[2])
      n_out <- sum(bad)
      ex <- format(sort(unique(d[bad])), "%d %b %Y")
      d[bad] <- as.Date(NA)
    }
    out$date <- d
    if (n_blank > 0)
      note("warn", sprintf("Time: %d row(s) have no '%s' recorded.", n_blank, date_col))
    if (n_unread > 0)
      note("warn", sprintf("Time: %d '%s' value(s) could not be read as a date.", n_unread, date_col))
    if (n_future > 0)
      note("warn", sprintf("Time: %d date(s) fall after today and were set aside.", n_future))
    if (n_out > 0)
      note("warn", sprintf("Time: %d date(s) lie far outside the rest of the data and were set aside as probable typing errors (%s%s). They are still counted in the person and place tables.",
                           n_out, paste(utils::head(ex, 4), collapse = ", "),
                           if (length(ex) > 4) ", ..." else ""))
    n_ok <- sum(!is.na(d))
    if (n_ok < n)
      note("info", sprintf("Time: %s of %s row(s) have a usable date and appear in the epidemic curve.",
                           fmt(n_ok), fmt(n)))
  }

  list(data = out[, setdiff(names(out), ".row"), drop = FALSE],
       notes = if (length(notes)) dplyr::bind_rows(notes)
               else tibble(level = character(0), text = character(0)),
       recodes = recodes, age_levels = age_levels, window = win)
}


#' Headline figures for the summary boxes
ll_key_figures <- function(d, unit = "day") {
  has <- function(v) v %in% names(d)
  n <- nrow(d)
  k <- list(cases = n)
  if (has("outcome")) {
    k$deaths <- sum(d$outcome == "Dead")
    k$outcome_known <- sum(d$outcome %in% c("Dead", "Alive"))
    k$cfr <- if (k$outcome_known > 0) 100 * k$deaths / k$outcome_known else NA_real_
  }
  if (has("age")) {
    a <- d$age[!is.na(d$age)]
    if (length(a)) {
      k$age_median <- stats::median(a)
      k$age_q1 <- unname(stats::quantile(a, .25)); k$age_q3 <- unname(stats::quantile(a, .75))
      k$under5 <- 100 * mean(a < 5)
    }
  }
  if (has("sex")) {
    m <- sum(d$sex == "Male"); f <- sum(d$sex == "Female")
    k$male <- m; k$female <- f
    k$mf_ratio <- if (f > 0) m / f else NA_real_
  }
  if (has("status")) {
    k$confirmed <- sum(grepl("^confirmed", d$status, ignore.case = TRUE))
  }
  for (v in c("district", "facility", "ta"))
    if (has(v)) k[[paste0(v, "_n")]] <- length(setdiff(unique(d[[v]]), LL_MISSING))
  if (has("date") && any(!is.na(d$date))) {
    k$first <- min(d$date, na.rm = TRUE); k$last <- max(d$date, na.rm = TRUE)
    pk <- dplyr::count(tibble(p = period_start(d$date[!is.na(d$date)], unit)), p, name = "n")
    k$peak_period <- pk$p[which.max(pk$n)]; k$peak_n <- max(pk$n)
  }
  k
}


# -----------------------------------------------------------------------------
# 10. Change between two equal windows (last N days against the N before)
# -----------------------------------------------------------------------------

#' Percentage change, as the PHIM daily report calculates it
#'
#' (new - old) / old, rounded to a whole percent. 0 -> 0 is 0 (nothing
#' happened); 0 -> something is Inf (the percentage is undefined, and the
#' report shows "Inf").
pct_change <- function(new, old) {
  r <- (new - old) / old
  r[is.nan(r)] <- 0
  round(round(r, 2) * 100)
}

#' Cases in the last `days` days against the `days` days before, by place
#'
#' The two windows are exactly `days` days long and do not overlap:
#' last = end-days+1 .. end, previous = end-2*days+1 .. end-days.
#' (A filter written as `date >= max(date) - 7` takes eight days, one more
#' than the previous window, which inflates the change; this uses seven.)
#'
#' @param date      Date per case (NA allowed - those cases are left out)
#' @param place     place label per case
#' @param confirmed logical per case; FALSE counts as suspect, so that
#'                  suspect + confirmed always equals all cases in the window
#' @param end_date  last day of the "last" window; default is the latest date
#' @return list(table, prev, last, days, n_total, n_no_date, n_outside)
period_change_table <- function(date, place, confirmed, days = 7,
                                end_date = NULL, total_label = "National") {
  days <- max(1L, as.integer(days))
  ok <- !is.na(date)
  if (!any(ok)) stop("There are no usable dates to compare.")
  end <- if (is.null(end_date) || length(end_date) == 0 || is.na(end_date))
    max(date[ok]) else as.Date(end_date)
  last <- c(end - days + 1, end)
  prev <- c(end - 2 * days + 1, end - days)

  win <- rep(NA_character_, length(date))
  win[ok & date >= last[1] & date <= last[2]] <- "last"
  win[ok & date >= prev[1] & date <= prev[2]] <- "prev"
  conf <- confirmed %in% TRUE

  d <- tibble(place = as.character(place), conf = conf, win = win)
  d <- d[!is.na(d$win), , drop = FALSE]

  places <- unique(d$place)
  places <- c(sort(setdiff(places, LL_MISSING)), intersect(places, LL_MISSING))
  cnt <- function(w, want_conf) {
    x <- d[d$win == w & d$conf == want_conf, , drop = FALSE]
    v <- as.numeric(table(factor(x$place, levels = places)))
    v
  }
  tab <- tibble(
    place          = places,
    suspect_prev   = cnt("prev", FALSE), confirmed_prev = cnt("prev", TRUE),
    suspect_last   = cnt("last", FALSE), confirmed_last = cnt("last", TRUE))
  tab$total_prev <- tab$suspect_prev + tab$confirmed_prev
  tab$total_last <- tab$suspect_last + tab$confirmed_last

  tot <- tibble(place = total_label,
                suspect_prev = sum(tab$suspect_prev), confirmed_prev = sum(tab$confirmed_prev),
                suspect_last = sum(tab$suspect_last), confirmed_last = sum(tab$confirmed_last),
                total_prev = sum(tab$total_prev), total_last = sum(tab$total_last))
  tab <- dplyr::bind_rows(tab, tot)

  tab$pct_suspect   <- pct_change(tab$suspect_last,   tab$suspect_prev)
  tab$pct_confirmed <- pct_change(tab$confirmed_last, tab$confirmed_prev)
  tab$pct_total     <- pct_change(tab$total_last,     tab$total_prev)
  tab <- tab[, c("place", "suspect_prev", "confirmed_prev", "total_prev",
                 "suspect_last", "confirmed_last", "total_last",
                 "pct_suspect", "pct_confirmed", "pct_total")]

  list(table = tab, prev = prev, last = last, days = days,
       n_total = length(date), n_no_date = sum(!ok),
       n_outside = sum(ok & is.na(win)))
}

#' The change table with readable column names (for CSV export)
change_table_export <- function(res, place_label = "Reporting district") {
  t <- res$table; n <- res$days
  out <- t
  names(out) <- c(place_label,
    sprintf("Suspect cases in previous %d days", n), sprintf("Confirmed cases in previous %d days", n),
    sprintf("Total cases in previous %d days", n),
    sprintf("Suspect cases in last %d days", n), sprintf("Confirmed cases in last %d days", n),
    sprintf("Total cases in last %d days", n),
    "Percentage change in suspect cases", "Percentage change in confirmed cases",
    "Percentage change in total cases")
  out
}

#' Size, in inches, that change_table_plot() is designed for
change_table_size <- function(res) {
  c(width = 11, height = 0.27 * (1 + 2.6 + nrow(res$table) + 3.6))
}

#' Draw the change table as a picture
#'
#' A drawn table (rather than an HTML one) is what can be saved as an image
#' and dropped straight into a bulletin or a WhatsApp message. Layout follows
#' the PHIM daily report: a banner over each group of three columns, bold
#' place names, striped rows, a National row, and the percentage columns as
#' coloured pills - red when cases rose, green when they fell or held.
change_table_plot <- function(res, place_label = "Reporting district",
                              source_note = "") {
  tab <- res$table; n <- nrow(tab); k <- res$days
  w  <- c(1.9, rep(1.25, 9)); xr <- cumsum(w); xl <- xr - w; W <- sum(w)
  hdr_top <- 1; hdr_bot <- hdr_top + 2.6
  y_row <- hdr_bot + seq_len(n) - 0.5
  y_end <- hdr_bot + n
  ymax  <- y_end + 3.6
  Y <- function(y) -y

  wrap <- function(x) vapply(x, function(s) paste(strwrap(s, 13), collapse = "\n"), "")
  heads <- wrap(c(place_label,
    sprintf("Suspect cases in previous %d days", k), sprintf("Confirmed cases in previous %d days", k),
    sprintf("Total cases in previous %d days", k),
    sprintf("Suspect cases in last %d days", k), sprintf("Confirmed cases in last %d days", k),
    sprintf("Total cases in last %d days", k),
    "Percentage change in suspect cases", "Percentage change in confirmed cases",
    "Percentage change in total cases"))
  grp <- tibble(
    x = c(mean(c(xl[2], xr[4])), mean(c(xl[5], xr[7])), mean(c(xl[8], xr[10]))),
    xmin = c(xl[2], xl[5], xl[8]) + 0.06, xmax = c(xr[4], xr[7], xr[10]) - 0.06,
    label = c(sprintf("Number of Cases in Previous %d Days", k),
              sprintf("Number of Cases in Last %d Days", k),
              "Percentage Change in Cases"))
  hd <- tibble(x = c(xl[1] + 0.1, xr[2:7] - 0.12, (xl[8:10] + xr[8:10]) / 2),
               hj = c(0, rep(1, 6), rep(0.5, 3)), label = heads)

  nums <- tibble(
    r = rep(seq_len(n), 6), cidx = rep(2:7, each = n),
    v = unlist(lapply(c("suspect_prev", "confirmed_prev", "total_prev",
                        "suspect_last", "confirmed_last", "total_last"),
                      function(cn) tab[[cn]])))
  nums$x <- xr[nums$cidx] - 0.12; nums$y <- Y(y_row[nums$r])
  nums$label <- format(nums$v, big.mark = ",", trim = TRUE)

  pills <- tibble(
    r = rep(seq_len(n), 3), cidx = rep(8:10, each = n),
    v = c(tab$pct_suspect, tab$pct_confirmed, tab$pct_total))
  pills$x <- (xl[pills$cidx] + xr[pills$cidx]) / 2; pills$y <- Y(y_row[pills$r])
  pills$label <- ifelse(is.infinite(pills$v), "Inf", format(pills$v, trim = TRUE))
  pills$fill <- ifelse(pills$v > 0, "#f4a6a6", "#a6f4a6")

  places <- tibble(x = xl[1] + 0.1, y = Y(y_row), label = tab$place)
  stripes <- tibble(ymin = Y(hdr_bot + seq(0, n - 1, by = 2) + 1),
                    ymax = Y(hdr_bot + seq(0, n - 1, by = 2)))

  fmt <- function(d) format(d, "%d %b")
  foot <- c(
    sprintf("Table showing the percentage change in suspect, confirmed, and total cases between the previous %d days and the last %d days.", k, k),
    sprintf("Previous %d days: %s - %s %s.  Last %d days: %s - %s %s.", k,
            fmt(res$prev[1]), fmt(res$prev[2]), format(res$prev[2], "%Y"),
            k, fmt(res$last[1]), fmt(res$last[2]), format(res$last[2], "%Y")),
    source_note)
  foot <- foot[nzchar(foot)]

  ggplot2::ggplot() +
    ggplot2::geom_rect(data = stripes, ggplot2::aes(xmin = 0, xmax = W, ymin = ymin, ymax = ymax),
                       fill = "#f2f2f2") +
    ggplot2::geom_segment(data = grp, ggplot2::aes(x = xmin, xend = xmax, y = Y(hdr_top), yend = Y(hdr_top)),
                          colour = "grey75", linewidth = 0.4) +
    ggplot2::geom_text(data = grp, ggplot2::aes(x = x, y = Y(hdr_top - 0.1), label = label),
                       fontface = "bold", size = 3.4, vjust = 0) +
    ggplot2::geom_text(data = hd, ggplot2::aes(x = x, y = Y(hdr_bot - 0.15), label = label, hjust = hj),
                       fontface = "bold", size = 3.3, vjust = 0, lineheight = 0.9) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = W, y = Y(hdr_bot), yend = Y(hdr_bot)),
                          colour = "grey60", linewidth = 0.5) +
    ggplot2::geom_text(data = places, ggplot2::aes(x = x, y = y, label = label),
                       hjust = 0, fontface = "bold", size = 3.3) +
    ggplot2::geom_text(data = nums, ggplot2::aes(x = x, y = y, label = label), hjust = 1, size = 3.3) +
    ggplot2::geom_label(data = pills, ggplot2::aes(x = x, y = y, label = label, fill = fill),
                        size = 3.1, label.size = 0, label.r = grid::unit(0.25, "lines"),
                        label.padding = grid::unit(0.22, "lines")) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = W, y = Y(y_end - 1), yend = Y(y_end - 1)),
                          colour = "grey60", linewidth = 0.3) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = W, y = Y(y_end), yend = Y(y_end)),
                          colour = "grey70", linewidth = 0.4) +
    ggplot2::annotate("text", x = 0.05, y = Y(y_end + 0.8 + seq_along(foot) * 0.9 - 0.9),
                      label = foot, hjust = 0, size = 3.1, fontface = "italic", colour = "grey20") +
    ggplot2::coord_cartesian(xlim = c(0, W), ylim = c(Y(ymax), 0), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA),
                   plot.margin = ggplot2::margin(6, 8, 6, 8))
}


# -----------------------------------------------------------------------------
# 11. A clean line list to take away
# -----------------------------------------------------------------------------

#' Columns that identify a person directly (name, phone, address ...)
#' Facility, district and similar "...name" columns are not identifiers.
identifier_columns <- function(nm) {
  pat <- "(^|[^a-z])(name|surname|firstname|first.?name|phone|mobile|telephone|tel|address|nid|national.?id|guardian|next.?of.?kin)([^a-z]|$)"
  hit <- grepl(pat, nm, ignore.case = TRUE) &
         !grepl("facility|district|hospital|clinic|centre|center|site|occupation|village", nm, ignore.case = TRUE)
  nm[hit]
}

#' The whole line list with the cleaning applied, ready to hand on
#'
#' Same cleaning as the analysis (prepare_linelist) written back into a copy
#' of the original file: standardised sex, outcome, classification and place
#' names; age in years; age groups; every date column as a real date
#' (YYYY-MM-DD) with unreadable or implausible dates left blank; an ISO
#' epi-week for the chosen time variable. Blank means not recorded - the
#' "(not recorded)" label is for tables, not for a data file. Stray empty
#' columns left by a trailing comma are removed, and direct identifiers
#' optionally.
#'
#' @return list(data, dropped_junk, dropped_ids, notes)
clean_linelist <- function(data,
                           sex_col = NULL, age_col = NULL, age_group_col = NULL,
                           district_col = NULL, facility_col = NULL, ta_col = NULL,
                           status_col = NULL, outcome_col = NULL, time_col = NULL,
                           date_cols = character(0),
                           age_source = "derived", age_breaks = c(seq(0, 55, 5), 60),
                           date_slack = 90, drop_identifiers = TRUE,
                           date_max = Sys.Date()) {
  has <- function(col) !is.null(col) && length(col) == 1 && !is.na(col) &&
                       nzchar(col) && col %in% names(data)
  ll <- prepare_linelist(data, sex_col, age_col, age_group_col, district_col,
                         facility_col, ta_col, status_col, outcome_col,
                         date_col = time_col, age_source = age_source,
                         age_breaks = age_breaks, date_slack = date_slack,
                         date_max = date_max)
  d <- ll$data
  out <- tibble::as_tibble(data, .name_repair = "minimal")
  blank <- function(x) { x <- as.character(x); x[x %in% LL_MISSING] <- NA; x }
  put <- function(col, var) if (has(col) && var %in% names(d)) out[[col]] <<- blank(d[[var]])
  put(sex_col, "sex"); put(district_col, "district"); put(facility_col, "facility")
  put(ta_col, "ta"); put(status_col, "status"); put(outcome_col, "outcome")

  if (has(age_col) && "age" %in% names(d)) out[[age_col]] <- round(d$age, 2)
  if ("age_group" %in% names(d)) {
    g <- as.character(d$age_group)
    if (has(age_group_col)) out[[age_group_col]] <- g else out[["age_group"]] <- g
  }

  for (cn in intersect(date_cols, names(out))) {
    dd <- parse_date_vector(data[[cn]])
    dd[!is.na(dd) & dd > date_max] <- as.Date(NA)
    w <- plausible_window(dd, date_slack, date_max)
    if (!is.null(w)) dd[!is.na(dd) & (dd < w[1] | dd > w[2])] <- as.Date(NA)
    out[[cn]] <- dd
  }
  if ("date" %in% names(d))
    out[["epi_week_iso"]] <- ifelse(is.na(d$date), NA_character_, format(d$date, "%G-W%V"))

  # stray columns left by trailing commas: unnamed, or named "...32", or empty
  is_junk <- !nzchar(names(out)) | grepl("^\\.\\.\\.[0-9]+$", names(out)) |
    vapply(out, function(x) all(is.na(x) | !nzchar(as.character(x))), logical(1))
  junk <- names(out)[is_junk]
  out <- out[, !is_junk, drop = FALSE]
  ids <- character(0)
  if (drop_identifiers) {
    ids <- identifier_columns(names(out))
    out <- out[, !names(out) %in% ids, drop = FALSE]
  }
  list(data = out, dropped_junk = junk, dropped_ids = ids, notes = ll$notes)
}


# -----------------------------------------------------------------------------
# 12. Choosing a variable from any column; marking events on the curve
# -----------------------------------------------------------------------------

#' Choices for a "pick a variable" control: the mapped variables first, then
#' every other column of the line list
#'
#' Values are the derived names ("sex", "district" ...) or "col:<column>" for
#' any other column, which the app tidies on demand. Direct identifiers, empty
#' columns and the stray "...32" columns a trailing comma creates are left out;
#' so are columns already offered as a mapped variable.
#'
#' @param kind "any" lists sex, age group, classification, outcome and the
#'        place variables first; "place" lists the place variables first and
#'        then any other column that looks like a place (village, place of
#'        death, ward ...).
#' @param none add a "None" entry (for "colour by")
#' @return a named list of named vectors, as selectInput() takes for groups
ll_variable_choices <- function(data, mapped = character(0),
                                kind = c("any", "place"), none = FALSE) {
  kind <- match.arg(kind)
  derived <- if (kind == "place")
    c("District" = "district", "Health facility" = "facility", "TA" = "ta")
  else
    c("Sex" = "sex", "Age group" = "age_group", "Case classification" = "status",
      "Outcome" = "outcome", "District" = "district",
      "Health facility" = "facility", "TA" = "ta")
  if (none) derived <- c("None" = "none", derived)

  nm <- names(data)
  empty <- vapply(data, function(x) all(is.na(x) | !nzchar(trimws(as.character(x)))),
                  logical(1))
  keep <- nzchar(nm) & !grepl("^\\.\\.\\.[0-9]+$", nm) & !empty &
          !nm %in% mapped & !nm %in% identifier_columns(nm)
  nm <- nm[keep]
  mk <- function(v) stats::setNames(paste0("col:", v), v)

  out <- list()
  out[[if (kind == "place") "Place" else "Mapped variables"]] <- derived
  if (kind == "place") {
    isplace <- grepl("village|place|location|ward|zone|catchment|community|residen|area|section|camp",
                     nm, ignore.case = TRUE)
    if (any(isplace)) out[["Other place columns"]] <- mk(nm[isplace])
    nm <- nm[!isplace]
  }
  if (length(nm)) out[["Other columns in the line list"]] <- mk(nm)
  out
}

#' Read events typed one per line: "2026-06-05: Oral cholera vaccine campaign"
#'
#' The date comes first, then a colon and a space, then the description - the
#' description itself may contain colons. For convenience a comma, semicolon,
#' pipe, tab or plain space after the date is accepted too. Blank lines are
#' ignored; a line whose date cannot be read is reported rather than silently
#' dropped.
#' @return list(events = tibble(date, label), problems = character)
parse_events <- function(text) {
  empty <- list(events = tibble(date = as.Date(character(0)), label = character(0)),
                problems = character(0))
  txt <- if (is.null(text) || length(text) == 0 || is.na(text)) "" else as.character(text)
  lines <- trimws(unlist(strsplit(txt, "[\r\n]+")))
  keep_idx <- which(nzchar(lines))
  if (!length(keep_idx)) return(empty)

  # the first separator, in this order, that leaves a readable date before it
  seps <- c(":", "[,;|\t]", "[[:space:]]")
  date <- rep(as.Date(NA), length(keep_idx)); label <- character(length(keep_idx))
  problems <- character(0)
  for (k in seq_along(keep_idx)) {
    ln <- lines[keep_idx[k]]
    found <- FALSE
    for (sp in seps) {
      pos <- regexpr(sp, ln)
      if (pos < 0) next
      tok <- trimws(substr(ln, 1, pos - 1))
      d <- parse_date_vector(tok)
      if (!is.na(d)) {
        lab <- trimws(substr(ln, pos + attr(pos, "match.length"), nchar(ln)))
        date[k] <- d; label[k] <- if (nzchar(lab)) lab else "Event"
        found <- TRUE; break
      }
    }
    if (!found) {
      d <- parse_date_vector(ln)               # a bare date with no description
      if (!is.na(d)) { date[k] <- d; label[k] <- "Event"; next }
      problems <- c(problems, sprintf(
        "Line %d: could not read a date at the start of '%s' - write it as 2026-06-05: description.",
        keep_idx[k], ln))
    }
  }
  ok <- !is.na(date)
  list(events = tibble(date = date[ok], label = label[ok]), problems = problems)
}

#' Mark events on an epidemic curve with ggplot annotate()
#'
#' Each event is a dashed vertical line with a label at its top. Neighbouring
#' events sit at three alternating heights so their labels do not overwrite
#' one another, and a label near the right edge is written leftwards so it
#' stays inside the plot. An event outside the span of the data still appears;
#' the date axis stretches to hold it.
#'
#' @param ymax the tallest bar, so the labels clear the data
#' @param xrange c(first, last) date the curve covers
add_event_annotations <- function(p, events, ymax, xrange) {
  if (is.null(events) || !nrow(events)) return(p)
  ev <- events[order(events$date), , drop = FALSE]
  ymax <- max(ymax, 1)
  lev <- (seq_len(nrow(ev)) - 1) %% 3
  ev$y <- ymax * (1.10 + 0.17 * lev)
  span <- max(1, as.numeric(max(c(xrange, ev$date)) - min(c(xrange, ev$date))))
  ev$right <- as.numeric(ev$date - min(c(xrange, ev$date))) > 0.7 * span
  for (i in seq_len(nrow(ev))) {
    lab <- paste0(paste(strwrap(ev$label[i], 24), collapse = "\n"), "\n",
                  format(ev$date[i], "%d %b %Y"))
    p <- p +
      ggplot2::annotate("segment", x = ev$date[i], xend = ev$date[i],
                        y = 0, yend = ev$y[i], linetype = "dashed",
                        colour = "#c0392b", linewidth = 0.5) +
      ggplot2::annotate("label", x = ev$date[i], y = ev$y[i], label = lab,
                        hjust = if (ev$right[i]) 1 else 0, vjust = 0.5,
                        size = 3.1, colour = "#7b1e1e", fill = "white",
                        label.size = 0.25, lineheight = 0.95)
  }
  p + ggplot2::expand_limits(y = max(ev$y) * 1.16)
}


#' Age group by sex, with deaths when an outcome is known
#'
#' One row per age group (empty bands kept) and a Total row. Cases whose sex
#' is neither male nor female are counted in the Total and in `other`, so the
#' table always adds up to every case; the pyramid cannot draw them.
#' @param outcome NULL, or "Dead" / "Alive" / other per case
#' @return tibble: age_group, male, female, other, total, pct, and - when
#'         `outcome` is given - male_deaths, female_deaths, deaths, cfr
age_sex_table <- function(age_group, sex, outcome = NULL, levels = NULL) {
  g <- lump_levels(age_group, levels = levels)
  g <- droplevels_keep(g, keep = levels)
  sx <- as.character(sex); sx[!sx %in% c("Male", "Female")] <- "Other"
  has_o <- !is.null(outcome)
  dead  <- if (has_o) outcome == "Dead" else rep(FALSE, length(g))
  known <- if (has_o) outcome %in% c("Dead", "Alive") else rep(FALSE, length(g))
  d <- tibble(g = g, sx = sx, dead = dead, known = known)
  tab <- d %>%
    dplyr::group_by(g, .drop = FALSE) %>%
    dplyr::summarise(male = sum(sx == "Male"), female = sum(sx == "Female"),
                     other = sum(sx == "Other"), total = dplyr::n(),
                     male_deaths = sum(dead & sx == "Male"),
                     female_deaths = sum(dead & sx == "Female"),
                     deaths = sum(dead), known = sum(known), .groups = "drop")
  names(tab)[1] <- "age_group"
  tab$age_group <- as.character(tab$age_group)
  tot <- tibble(age_group = "Total", male = sum(tab$male), female = sum(tab$female),
                other = sum(tab$other), total = sum(tab$total),
                male_deaths = sum(tab$male_deaths), female_deaths = sum(tab$female_deaths),
                deaths = sum(tab$deaths), known = sum(tab$known))
  tab <- dplyr::bind_rows(tab, tot)
  tab$pct <- if (tot$total > 0) 100 * tab$total / tot$total else NA_real_
  tab$cfr <- ifelse(tab$known > 0, 100 * tab$deaths / tab$known, NA_real_)
  keep <- c("age_group", "male", "female", "other", "total", "pct",
            if (has_o) c("male_deaths", "female_deaths", "deaths", "cfr"))
  tab[, keep]
}


# -----------------------------------------------------------------------------
# 13. Days since the last reported case
# -----------------------------------------------------------------------------

#' Days from each place's most recent case to a reference date
#'
#' days = as_of - (latest date of onset, or date seen at the facility, among
#' the cases in that place). A case counts only if it has a usable date that
#' is not after `as_of`; a case with no place recorded cannot be assigned to a
#' place and is reported separately. The days are calendar days, so a case on
#' the as_of date gives 0.
#'
#' @param date  Date per case (NA allowed)
#' @param place place label per case
#' @param as_of the day to count to - the system date unless told otherwise
#' @return list(table, as_of, n_total, n_no_date, n_after, n_no_place) where
#'         table has place, cases (with a usable date), last_case, days, and
#'         is sorted with the most recently reporting place first
days_since_last_case <- function(date, place, as_of = Sys.Date()) {
  as_of <- as.Date(as_of)
  place <- as.character(place)
  no_date <- is.na(date)
  after   <- !no_date & date > as_of
  usable  <- !no_date & !after
  no_place <- usable & place %in% LL_MISSING
  use <- usable & !place %in% LL_MISSING

  d <- tibble(place = place[use], date = date[use])
  if (nrow(d)) {
    tab <- d %>%
      dplyr::group_by(place) %>%
      dplyr::summarise(cases = dplyr::n(), last_case = max(date), .groups = "drop")
    tab$days <- as.integer(as_of - tab$last_case)
    tab <- tab[order(tab$days, -tab$cases, tab$place), , drop = FALSE]
  } else {
    tab <- tibble(place = character(0), cases = integer(0),
                  last_case = as.Date(character(0)), days = integer(0))
  }
  list(table = tab, as_of = as_of, n_total = length(date),
       n_no_date = sum(no_date), n_after = sum(after), n_no_place = sum(no_place))
}
