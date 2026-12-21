library(data.table)

# helpers ----
  # suppress_results() for simple tables of counts
  suppress_counts <- function(dt, secondary = FALSE, ...) {
    suppress_results(ph.data = dt,
                     columns_to_suppress = "deaths",
                     numerator_col = "deaths", secondary = secondary,
                     denominator_col = NULL, rse_col = NULL, ...)
  }

  # Add total rows to a region x sex table
  add_totals <- function(dt) {
    rbind(dt,
          dt[, list(sex = 'Total', deaths = sum(deaths)), by = c('table', 'region')],
          dt[, list(region = 'Total', deaths = sum(deaths)), by = c('table', 'sex')],
          dt[, list(region = 'Total', sex = 'Total', deaths = sum(deaths)), by = 'table'],
          use.names = TRUE)
  }

  # Act like a nosy reader: count sets where a hidden value can be found by adding or
  # subtracting, i.e., there is exactly one hidden value and at least one other row
  count_exposed <- function(res, id_sets) {
    sum(vapply(id_sets, function(ids) {
      res[, list(hidden = sum(!is.na(suppression)), rows = .N), by = ids][hidden == 1 & rows > 1, .N]
    }, integer(1)))
  }

  region_sex <- CJ(region = c('East', 'North', 'South'), sex = c('Female', 'Male'))
  region_sex[, deaths := c(5, 40, 30, 35, 50, 60)]

  estimates <- data.table(group = c("a", "b", "c", "d", "e"),
                          numerator   = c(0, 1, 9, 10, 50),
                          denominator = c(100, 100, 100, 100, 5),
                          rate = c(0, 1, 9, 10, 50),
                          rse = c(NA, 100, 33, 32, 14))

# primary suppression ----
  test_that('suppresses numerators and denominators in the range, including its limits', {
    res <- suppress_results(ph.data = estimates,
                            columns_to_suppress = c("numerator", "rate"),
                            secondary = FALSE)
    expect_equal(res$suppression, c(NA, "^", "^", NA, "^")) # e: small denominator
    expect_equal(is.na(res$numerator), c(FALSE, TRUE, TRUE, FALSE, TRUE))
    expect_equal(is.na(res$rate), c(FALSE, TRUE, TRUE, FALSE, TRUE))
    expect_false(anyNA(res$denominator)) # not in columns_to_suppress
  })

  test_that('denominator_col = NULL only uses the numerator', {
    res <- suppress_results(ph.data = estimates,
                            columns_to_suppress = c("numerator", "rate"),
                            denominator_col = NULL,
                            secondary = FALSE)
    expect_equal(res$suppression, c(NA, "^", "^", NA, NA))
  })

  test_that('suppress_range can be changed, and can include zero', {
    res <- suppress_results(ph.data = estimates,
                            columns_to_suppress = c("numerator", "rate"),
                            suppress_range = c(0, 10),
                            denominator_col = NULL,
                            secondary = FALSE)
    expect_equal(res$suppression, c("^", "^", "^", "^", NA))
  })

  test_that('flag_only flags rows without changing values', {
    res <- suppress_results(ph.data = estimates,
                            flag_only = TRUE,
                            secondary = FALSE)
    expect_equal(res$suppression, c(NA, "^", "^", NA, "^"))
    expect_equal(res$numerator, estimates$numerator)
    expect_equal(res$rate, estimates$rate)
  })

  test_that('missing numerators are not suppressed', {
    res <- suppress_counts(data.table(sex = c("Female", "Male"), deaths = c(NA, 20)))
    expect_equal(res$suppression, c(NA_character_, NA_character_))
  })

# caution flag ----
  test_that('caution flags rse >= 30 and zero numerators', {
    res <- suppress_results(ph.data = estimates,
                            columns_to_suppress = c("numerator", "rate", "rse"),
                            secondary = FALSE)
    expect_equal(res$caution, c("!", NA, NA, "!", NA)) # suppressed rows have no rse left to flag
  })

  test_that('suppressed rows are never flagged, even when their rse is still visible', {
    res <- suppress_results(ph.data = estimates,
                            flag_only = TRUE,
                            secondary = FALSE)
    expect_equal(res$caution, c("!", NA, NA, "!", NA)) # b and c have rse >= 30 but are suppressed
  })

  test_that('rse_threshold changes the caution cutoff, including its limit', {
    res <- suppress_results(ph.data = estimates,
                            columns_to_suppress = c("numerator", "rate", "rse"),
                            denominator_col = NULL, # so e is not suppressed for its small denominator
                            secondary = FALSE,
                            rse_threshold = 14)
    expect_equal(res$caution, c("!", NA, NA, "!", "!")) # e: rse of exactly 14
  })

# secondary suppression: one direction ----
  test_that('hides the smallest other value when a set has one suppressed value', {
    dt <- data.table(year = rep(2024:2025, each = 3), race = rep(c("A", "B", "C"), 2),
                     deaths = c(5, 80, 20, 30, 40, 50))
    res <- suppress_counts(dt,
                           secondary = TRUE,
                           secondary_ids = "year")
    expect_equal(res$suppression, c("^", NA, "^", NA, NA, NA)) # 2025 has nothing to protect
  })

  test_that('does nothing more when two values are already suppressed', {
    dt <- data.table(year = 2025, race = c("A", "B", "C"), deaths = c(5, 7, 20))
    res <- suppress_counts(dt,
                           secondary = TRUE,
                           secondary_ids = "year")
    expect_equal(res$suppression, c("^", "^", NA))
  })

  test_that('ties only hide one value', {
    dt <- data.table(year = 2025, race = c("A", "B", "C"), deaths = c(5, 20, 20))
    res <- suppress_counts(dt,
                           secondary = TRUE,
                           secondary_ids = "year")
    expect_equal(sum(!is.na(res$suppression)), 2)
  })

# secondary suppression: zeros ----
  test_that('skips zeros and hides the smallest value above zero', {
    dt <- data.table(year = 2025, race = c("A", "B", "C"), deaths = c(5, 0, 90))
    res <- suppress_counts(dt,
                           secondary = TRUE,
                           secondary_ids = "year")
    expect_equal(res$suppression, c("^", NA, "^"))
  })

  test_that('leaves a set alone, with a message, when only zeros remain', {
    dt <- data.table(year = 2025, race = c("A", "B", "C"), deaths = c(5, 0, 0))
    expect_message(res <- suppress_counts(dt,
                                          secondary = TRUE,
                                          secondary_ids = "year"), "zero")
    expect_equal(res$suppression, c("^", NA, NA))
  })

# secondary suppression: totals ----
  test_that('protects hidden totals from being added up from their parts', {
    # The total is suppressed because of its small denominator, but 30 + 200 + 300 would reveal it
    dt <- data.table(year = 2025, region = c('East', 'North', 'South', 'Total'),
                     deaths = c(30, 200, 300, 530), pop = c(5000, 5000, 5000, 5))
    res <- suppress_results(ph.data = dt,
                            columns_to_suppress = 'deaths',
                            secondary = TRUE,
                            secondary_ids = 'year',
                            numerator_col = 'deaths',
                            denominator_col = 'pop',
                            rse_col = NULL)
    expect_equal(res$suppression, c('^', NA, NA, '^'))
  })

  test_that('a set with one row is left alone', {
    res <- suppress_counts(data.table(year = 2024:2025, deaths = c(5, 20)),
                           secondary = TRUE,
                           secondary_ids = 'year')
    expect_equal(res$suppression, c('^', NA))
  })

# secondary suppression: more than one direction ----
  test_that('a list protects both directions of a cross-tabulation', {
    id_sets <- list('region', 'sex')
    res <- suppress_counts(region_sex,
                           secondary = TRUE,
                           secondary_ids = id_sets)
    expect_equal(count_exposed(res, id_sets), 0)
    # 5 needs East-Male (40) and North-Female (30), which then need North-Male (35)
    expect_equal(sort(region_sex$deaths[!is.na(res$suppression)]), c(5, 30, 35, 40))
  })

  test_that('protects a total that was hidden to protect the other direction', {
    # Total-Male is hidden to protect Total-Female, but 30 + 200 + 300 would reveal it
    dt <- data.table(region = c('Total', 'Total', 'Total', 'East', 'North', 'South'),
                     sex = c('Female', 'Male', 'Total', 'Male', 'Male', 'Male'),
                     deaths = c(6, 530, 536, 30, 200, 300))
    res <- suppress_counts(dt,
                           secondary = TRUE,
                           secondary_ids = list('region', 'sex'))
    expect_equal(dt$deaths[!is.na(res$suppression)], c(6, 530, 30))
  })

  test_that('a list with one element is the same as a character vector', {
    expect_identical(suppress_counts(region_sex, secondary = TRUE, secondary_ids = list('region')),
                     suppress_counts(region_sex, secondary = TRUE, secondary_ids = 'region'))
  })

  test_that('nothing is exposed in either direction in many random tables with totals', {
    set.seed(98104)
    dt <- CJ(table = 1:200, region = LETTERS[1:4], sex = c('Female', 'Male', 'X'))
    dt[, deaths := rpois(.N, lambda = sample(c(0.5, 5, 40), .N, replace = TRUE))]
    dt <- add_totals(dt)
    id_sets <- list(c('table', 'region'), c('table', 'sex'))

    # confirms that the data needed secondary suppression
    expect_gt(count_exposed(suppress_counts(dt), id_sets), 0)

    # no message about unprotected sets, because every total is included
    expect_no_message(res <- suppress_counts(dt,
                                             secondary = TRUE,
                                             secondary_ids = id_sets))
    expect_equal(count_exposed(res, id_sets), 0)
    expect_true(all(!is.na(res$suppression[dt$deaths %in% 1:9]))) # primary suppression is kept
    expect_true(all(is.na(res$suppression[dt$deaths == 0])))      # zeros are always shown
  })

  test_that('a list gives a message when a set in either direction cannot be protected', {
    # East and Female each have one suppressed value (5) and only a zero left to hide
    dt <- data.table(region = c('East', 'East', 'North', 'North'),
                     sex = c('Female', 'Male', 'Female', 'Male'),
                     deaths = c(5, 0, 0, 50))
    expect_message(res <- suppress_counts(dt,
                                          secondary = TRUE,
                                          secondary_ids = list('region', 'sex')),
                   "2 set")
    expect_equal(res$suppression, c('^', NA, NA, NA))
  })

# skip_secondary ----
  test_that('skip_secondary leaves overlapping rows out of secondary, but not primary, suppression', {
    dt <- data.table(year = 2025, race = c('A', 'B', 'C', 'B alone or in combination'), deaths = c(5, 80, 20, 8))
    res <- suppress_counts(dt, secondary = TRUE,
                           secondary_ids = 'year',
                           skip_secondary = race == 'B alone or in combination')
    expect_equal(res$suppression, c('^', NA, '^', '^'))
  })

  test_that('skip_secondary can use a variable from the calling environment', {
    dt <- data.table(year = 2025, race = c('A', 'B', 'C', 'B alone or in combination'), deaths = c(5, 80, 20, 8))
    overlapping <- 'B alone or in combination'
    # called directly, because the filter can't see this test's variables through a helper's ...
    res <- suppress_results(ph.data = dt,
                            columns_to_suppress = 'deaths',
                            secondary_ids = 'year',
                            skip_secondary = race %in% overlapping,
                            numerator_col = 'deaths',
                            denominator_col = NULL,
                            rse_col = NULL)
    expect_equal(res$suppression, c('^', NA, '^', '^'))
  })

  test_that('rows where the skip_secondary filter is NA are used', {
    dt <- data.table(year = 2025, race = c('A', 'B', NA), deaths = c(5, 80, 20))
    res <- suppress_counts(dt,
                           secondary = TRUE,
                           secondary_ids = 'year',
                           skip_secondary = race == 'B')
    expect_equal(res$suppression, c('^', NA, '^'))
  })

  test_that('a skip_secondary filter that evaluates to NULL skips nothing', {
    no_filter <- NULL
    expect_identical(suppress_results(ph.data = estimates,
                                      columns_to_suppress = c("numerator", "rate"),
                                      secondary_ids = "group",
                                      skip_secondary = no_filter),
                     suppress_results(ph.data = estimates,
                                      columns_to_suppress = c("numerator", "rate"),
                                      secondary_ids = "group"))
  })

# output structure ----
  test_that('keeps every row (including duplicates), the row order, and the input', {
    dt <- data.table(year = c(2025, 2024, 2024, 2025), deaths = c(50, 20, 20, 5))
    original <- copy(dt)
    res <- suppress_counts(dt,
                           secondary = TRUE,
                           secondary_ids = "year",
                           skip_secondary = year == 2024)
    expect_equal(res$year, dt$year)
    expect_equal(res$deaths, c(NA, 20, 20, NA))
    expect_identical(dt, original)
    expect_equal(names(res), c(names(dt), "suppression")) # no leftover working columns
  })

  test_that('accepts a data.frame without changing it', {
    df <- data.frame(year = 2025, deaths = c(5, 20))
    res <- suppress_counts(df)
    expect_s3_class(res, "data.table")
    expect_false(is.data.table(df))
  })

  test_that('warns before overwriting existing suppression and caution columns', {
    dt <- copy(estimates)[, suppression := "old"]
    expect_warning(res <- suppress_results(ph.data = dt, columns_to_suppress = "numerator", secondary = FALSE), "suppression")
    expect_false("old" %in% res$suppression)
  })

# validation ----
  test_that('stops with informative errors', {
    expect_error(suppress_results(ph.data = "text",
                                  columns_to_suppress = "rate"),
                 "ph.data")
    expect_error(suppress_results(ph.data = estimates),
                 "columns_to_suppress")
    # A typo must be an error: otherwise a small number would be published by accident
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rat")),
                 "rat")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = "rate",
                                  numerator_col = "deaths"),
                 "numerator_col")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = "rate",
                                  denominator_col = "pop"),
                 "denominator_col")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = "rate",
                                  rse_col = "x"),
                 "rse_col")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = "rate",
                                  suppress_range = c(9, 1)),
                 "suppress_range")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = "rate",
                                  suppress_range = c(1, 9.5)),
                 "suppress_range")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = NA),
                 "secondary")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = TRUE),
                 "secondary_ids")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = TRUE, secondary_ids = c("group", "x")),
                 "secondary_ids")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = TRUE,
                                  secondary_ids = list("group", "x")),
                 "secondary_ids")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = TRUE,
                                  secondary_ids = list("group", 1)),
                 "secondary_ids")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = TRUE,
                                  secondary_ids = list()),
                 "secondary_ids")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = TRUE,
                                  secondary_ids = "group",
                                  skip_secondary = rate),
                 "skip_secondary")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = TRUE,
                                  secondary_ids = "group",
                                  skip_secondary = TRUE),
                 "skip_secondary")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = TRUE,
                                  secondary_ids = "group",
                                  skip_secondary = no_such_column == 1),
                 "could not be evaluated")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  secondary = FALSE,
                                  skip_secondary = group == "a"),
                 "only used when")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = "rate",
                                  flag_only = "no"),
                 "flag_only")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = "rate",
                                  numerator_col = "group"),
                 "numeric")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  rse_threshold = c(20, 30)),
                 "rse_threshold")
    expect_error(suppress_results(ph.data = estimates,
                                  columns_to_suppress = c("numerator", "rate"),
                                  rse_threshold = "30"),
                 "rse_threshold")
    expect_error(suppress_results(ph.data = copy(estimates)[, .candidate := 1],
                                  columns_to_suppress = c("numerator", "rate")),
                 ".candidate")
  })

  test_that('warns when the numerator would stay visible', {
    expect_warning(suppress_results(ph.data = estimates,
                                    columns_to_suppress = "rate",
                                    secondary = FALSE),
                   "numerator")
  })
