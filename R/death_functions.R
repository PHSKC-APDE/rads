# death_113() ----
#' View the NCHS 113 COD causeids
#'
#' @description
#' Function to view the National Center for Health Statistics (NCHS) 113
#' Selected Causes of Death (COD) causeids.
#'
#' Generates a table with three columns, `causeid`, `cause.of.death`, & `icd10`.
#' Use it to identify the causeids given as an argument in `death_113_count`
#' and to see the ICD-10 codes that define each cause.
#'
#' @details
#' There are actually 114 rows, with causeid 114 being the official
#' `CDC version of causeid 95 (Residual)`, i.e., `All other diseases
#' (Residual)`. Causeid 95 was intentionally changed to match the definition
#' used by WA DOH.
#'
#' The `icd10` column shows the codes as the CDC presents them. A 3-character code
#' includes all of its 4-character subcodes (e.g., `A16` includes `A160` through
#' `A169`) and `U07.1` is the same as `U071`. For the full list of 4-character
#' codes, see `rads.data::icd_nchs113causes`.
#'
#' Note that `death_113_count()` reports COVID-19 deaths (`U07.1`) separately
#' as `COVID-19 (U07.1)`, even though `U07.1` is listed under causeid 17.
#'
#' @note
#' This function does not take any arguments
#'
#' @source
#' `rads.data::icd_nchs113causes_raw`
#'
#' @references
#' <https://www.cdc.gov/nchs/data/dvs/Part9InstructionManual2020-508.pdf> &
#' <https://secureaccess.wa.gov/doh/chat/Content/FilesForDownload/CodeSetDefinitions/NCHS113CausesOfDeath.pdf>
#'
#' @seealso
#' - [death_113_count()] for using this information to count the NCHS 113 leading causes of death
#' - [death_rankable()] for the NCHS 52 rankable causes of death, which are related to, but **not** a strict subset of, these 113 causes
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#'
#' @return
#' A data.table with 114 rows and three columns: `causeid` (integers between 1
#' & 114, inclusive), `cause.of.death` (human readable description), and `icd10`
#' (the ICD-10 codes and code ranges that define the cause).
#'
#' @export
#'
#' @name death_113
#'
#' @examples
#' # Save and view table as a data.table named 'blah'
#' blah <- death_113()
#' print(blah)
#'
death_113 <- function(){
  deaths113_causeid_list <- data.table::copy(rads.data::icd_nchs113causes_raw)
  deaths113_causeid_list <- deaths113_causeid_list[, .SD, .SDcols = c("causeid", "cause.of.death", "icd10")] # from rads.data

  # Standardize the separator between codes to ", " so all death_xxx() functions display codes the same way
  deaths113_causeid_list[, icd10 := gsub("\\s*,\\s*", ", ", trimws(icd10))]

  return(deaths113_causeid_list)
}

# death_113_count() ----
#' Summarize NCHS 113 causes of deaths
#'
#' @description
#' Generate death counts for the National Center for Health
#' Statistics (NCHS) 113 Selected Causes of Death (COD). Needs line-level death
#' data with a properly formatted ICD10 column.
#'
#' In addition to the causes of death you specify with `causeids` or
#' `cause`, it will automatically return the total deaths as well as
#' COVID-19 deaths (since they do not have their own NCHS category).
#'
#' See `rads::death_113()` for a complete list of available causesid
#' and cause values.
#'
#' @details
#' There are actually 114 rows, with causeid 114 being the official
#' `CDC version of causeid 95 (Residual)`, i.e., `All other diseases
#' (Residual)`. Causeid 95 was intentionally changed to match the definition
#' used by WA DOH. You can get results for any or all of the 113(+1) causes of
#' death using the `causeids` or `cause` arguments.
#'
#' @param ph.data a data.table or data.frame. Must contain death data structured
#' with one person per row and with at least one column of ICD10 death codes.
#'
#' @param causeids an integer vector of length >=1 & <= 114, with a minimum value
#' of 1 and a maximum value of 114.
#'
#' The default is `1:113`, i.e., the standard panel of WA DOH / NCHS 113
#' causes of death.
#'
#' @param  cause an OPTIONAL character vector specifying the complete or partial
#' keyword for the cause of death of interest. It is not case sensitive and you
#' can specify it in two ways: 1) `cause = c('viral', 'cough')` or 2)
#' `cause = c("viral|cough")`. If you specify any keyword(s),
#' the function will ignore the `causeids` argument.
#'
#' The default is `NULL`, i.e., the function will rely on the `causeids`
#' argument to identify the causes of death.
#'
#' @param icdcol a character vector of length one that specifies the name of the
#' column in ph.data that contains the ICD10 death codes of interest.
#'
#' The default is `underlying_cod_code`, which is found in properly
#' formatted death data structured like `rads.data::synthetic_death`.
#'
#' @param by a character vector of indeterminate length. This is used to
#' specify all the variables by which you want to group (a.k.a. stratify) the
#' results. For example, if you specified `by = c('sex',
#' 'race_6')`, the results would be stratified by each combination of sex
#' and race.
#'
#' The default is `by = NULL`
#'
#' @param ypll_age an optional numeric vector of length 1. When specified, it
#' should be the age (an integer) used for **Years of Potential Life Lost** (YPLL)
#' calculations. Valid values are between 1 & 99 (inclusive), though 65 and 85 are the most
#' common. For example, `ypll_age = 65` would sum the total number of years
#' that could have been lived had everyone in the data lived to at least 65.
#' Note that this function returns the total number of YPLL. Additional
#' processing is necessary to calculate rates per 100,000.
#'
#' The default is `ypll_age = NULL`, which will skip YPLL calculations.
#'
#' @param death_age_col an optional character vector of length one that specifies
#' the name of the column in ph.data with the decedents' age at death
#' in years. It is only needed if `ypll_age` is
#' specified AND if ph.data lacks a column named `age` or `chi_age`.
#'
#' The default is `death_age_col = NULL`.
#'
#' @references
#' <https://www.cdc.gov/nchs/data/dvs/Part9InstructionManual2020-508.pdf> &
#' <https://secureaccess.wa.gov/doh/chat/Content/FilesForDownload/CodeSetDefinitions/NCHS113CausesOfDeath.pdf>
#'
#' @seealso
#' - [death_113()] for viewing the CDC NCHS 113 leading causes of death
#' - [death_rankable_count()] for counting the NCHS 52 rankable causes of death, which are related to, but **not** a strict subset of, these 113 causes
#' - [rads.data::synthetic_death] for properly formatted synthetic death data
#' - [death_icd10_clean()] for preparing ICD-10 codes for use with all rads death functions
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#' - [age_standardize()] for calculating age standardized rates
#' - [complete_counts()] for adding zero-count rows for values that never appear in ph.data (e.g., ages with no deaths). This function only adds zero-count rows for values that appear in ph.data.
#' - [death_130_count()] for generating CDC NCHS 130 causes of infant death counts
#' - [death_injury_matrix_count()] for generating injury matrix counts
#' - [death_multicause_count()] for generating counts of deaths defined by BOTH underlying & contributing causes
#' - [death_other_count()] for generating counts of causes NOT included in the NCHS
#'
#' @return
#' Generates a table with three columns, `causeid`,  `cause.of.death`,
#' and `deaths`. If `ypll_age` is specified, a `ypll_##` column
#' will also be added to the table. Columns in the `by`
#' argument will also be returned.
#'
#' By default, it will return all 113 causes of death. You can specify which
#' causes of death you want to assess using the `causeids` or `cause`
#' arguments.
#'
#' @note
#' Calls upon `rads::death_xxx_count`.
#'
#' @export
#'
#' @name death_113_count
#'
#' @examples
#' # example 1: death count only
#' deathDT <- rads.data::synthetic_death
#'
#' eg1 <- death_113_count(ph.data = deathDT,
#'                        causeids = seq(1, 113, 1),
#'                        cause = NULL,
#'                        icdcol = "underlying_cod_code",
#'                        ypll_age = NULL,
#'                        death_age_col = NULL)
#' head(eg1)
#'
#' # example 2: with YPLL calculation
#' eg2 <- death_113_count(ph.data = deathDT,
#'                        causeids = seq(1, 113, 1),
#'                        cause = NULL,
#'                        icdcol = "underlying_cod_code",
#'                        ypll_age = 65,
#'                        death_age_col = "age")
#' head(eg2)
#'
death_113_count <- function(ph.data,
                            causeids = seq(1, 113, 1),
                            cause = NULL,
                            icdcol = "underlying_cod_code",
                            by = NULL,
                            ypll_age = NULL,
                            death_age_col = NULL){

  # use the generalized function death_xxx_count()
  nchs113_countz <- death_xxx_count(ph.data = ph.data,
                                    causeids = causeids,
                                    cause = cause,
                                    icdcol = icdcol,
                                    by = by,
                                    ypll_age = ypll_age,
                                    death_age_col = death_age_col,
                                    nchsnum = 113)
  return(nchs113_countz)
}

# death_130() ----
#' View the NCHS 130 Infant COD causeids
#'
#' @description
#' Function to view the National Center for Health Statistics (NCHS) 130
#' Selected Causes of Infant Death (COD) causeids.
#'
#' Generates a table with three columns, `causeid`, `cause.of.death`, & `icd10`.
#' Use it to identify the causeids given as an argument in `death_130_count`
#' and to see the ICD-10 codes that define each cause.
#'
#' @details
#' To see the corresponding leading cause groups and 'levels' (i.e., the
#' hierarchy), check out `?rads.data::icd_nchs130causes_raw` &
#' `?rads.data::icd_nchs130causes`.
#'
#' The `icd10` column shows the codes as the CDC presents them. A 3-character
#' code includes all of its 4-character subcodes (e.g., `A09` includes `A090`
#' through `A099`) and `P07.0` is the same as `P070`. For the full list of
#' 4-character codes, see `rads.data::icd_nchs130causes`.
#'
#' Note that `death_130_count()` reports COVID-19 deaths (`U07.1`) separately
#' as `COVID-19 (U07.1)`.
#'
#' @note
#' This function does not take any arguments
#'
#' @source
#' `rads.data::icd_nchs130causes_raw`
#'
#' @references
#' <https://www.cdc.gov/nchs/data/dvs/Part9InstructionManual2020-508.pdf>, Table C.
#' <https://secureaccess.wa.gov/doh/chat/Content/FilesForDownload/CodeSetDefinitions/NCHS130CausesInfantDeath_Codes.pdf>
#'
#' @seealso
#' - [death_130_count()] for using this information to count the NCHS 130 causes of infant deaths
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#'
#' @return
#' A data.table with 130 rows and three columns: `causeid` (integers between 1
#' & 130, inclusive), `cause.of.death` (human readable description), and `icd10`
#' (the ICD-10 codes and code ranges that define the cause).
#'
#' @export
#'
#' @name death_130
#'
#' @examples
#' # Save and view table as a data.table named 'blah'
#' blah <- death_130()
#' print(blah)
#'
death_130<- function(){
  deaths130_causeid_list <- data.table::copy(rads.data::icd_nchs130causes_raw)
  deaths130_causeid_list <- deaths130_causeid_list[, .SD, .SDcols = c("causeid", "cause.of.death", "icd10")] # from rads.data

  # Standardize the separator between codes to ", " so all death_xxx() functions display codes the same way
  # (rads.data stores the 130 list as, e.g., "A33,A35")
  deaths130_causeid_list[, icd10 := gsub("\\s*,\\s*", ", ", trimws(icd10))]

  return(deaths130_causeid_list)
}

# death_130_count() ----
#' Summarize NCHS 130 Select Causes of Infant Death
#'
#' @description
#' Generate death counts for the National Center for Health
#' Statistics (NCHS) 130 Selected Causes of Infant Death. Needs line-level death
#' data with a properly formatted ICD10 column.
#'
#' In addition to the causes of death you specify with `causeids` or
#' `cause`, it will automatically return the total deaths as well as
#' COVID-19 deaths (since they do not have their own NCHS category).
#'
#' See `rads::death_130()` for a complete list of available causesid
#' and cause values.
#'
#' @details
#' These 130 causes of death are for decedents ages < 1 year old.
#'
#' @param ph.data a data.table or data.frame. Must contain death data structured
#' with one person per row and with at least one column of ICD10 death codes.
#'
#' @param causeids an integer vector of length >=1 & <= 130, with a minimum value
#' of 1 and a maximum value of 130.
#'
#' The default is `1:130`, i.e., the complete standard panel of WA DOH /
#' NCHS 130 causes of death.
#'
#' @param  cause an OPTIONAL character vector specifying the complete or partial
#' keyword for the cause of death of interest. It is not case sensitive and you
#' can specify it in two ways: 1) `cause = c('viral', 'cough')` or 2)
#' `cause = c("viral|cough")`. If you specify any keyword(s),
#' the function will ignore the `causeids` argument.
#'
#' The default is `NULL`, i.e., the function will rely on the `causeids`
#' argument to identify the causes of death.
#'
#' @param icdcol a character vector of length one that specifies the name of the
#' column in ph.data that contains the ICD10 death codes of interest.
#'
#' The default is `underlying_cod_code`, which is found in properly
#' formatted death data structured like `rads.data::synthetic_death`.
#'
#' @param by a character vector of indeterminate length. This is used to
#' specify all the variables by which you want to group (a.k.a. stratify) the
#' results. For example, if you specified `by = c('sex',
#' 'race')`, the results would be stratified by each combination of sex
#' and race.
#'
#' The default is `by = NULL`
#'
#' @param ypll_age an optional numeric vector of length 1. When specified, it
#' should be the age (an integer) used for **Years of Potential Life Lost** (YPLL)
#' calculations. Valid values are between 1 & 99 (inclusive), though 65 and 85 are the most
#' common. For example, `ypll_age = 65` would sum the total number of years
#' that could have been lived had everyone in the data lived to at least 65.
#' Note that this function returns the total number of YPLL. Additional
#' processing is necessary to calculate rates per 100,000.
#'
#' The default is `ypll_age = NULL`, which will skip YPLL calculations.
#'
#' @param death_age_col an optional character vector of length one that specifies
#' the name of the column in ph.data with the decedents' age at death
#' in years. It is only needed if `ypll_age` is
#' specified AND if ph.data lacks a column named `age` or `chi_age`.
#'
#' The default is `death_age_col = NULL`.
#'
#' @references
#' <https://www.cdc.gov/nchs/data/dvs/Part9InstructionManual2020-508.pdf> &
#' <https://secureaccess.wa.gov/doh/chat/Content/FilesForDownload/CodeSetDefinitions/NCHS130CausesInfantDeath_Codes.pdf>
#'
#' @seealso
#' - [death_130()] for viewing the CDC NCHS 130 causes of infant death
#' - [rads.data::synthetic_death] for properly formatted synthetic death data
#' - [death_icd10_clean()] for preparing ICD-10 codes for use with all rads death functions
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#' - [age_standardize()] for calculating age standardized rates
#' - [complete_counts()] for adding zero-count rows for values that never appear in ph.data (e.g., ages with no deaths). This function only adds zero-count rows for values that appear in ph.data.
#' - [death_113_count()] for generating CDC NCHS 113 leading causes of death counts
#' - [death_injury_matrix_count()] for generating injury matrix counts
#' - [death_multicause_count()] for generating counts of deaths defined by BOTH underlying & contributing causes
#' - [death_other_count()] for generating counts of causes NOT included in the NCHS
#'
#' @return
#' Generates a table with three columns, `causeid`,  `cause.of.death`,
#' and `deaths`. If `ypll_age` is specified, a `ypll_##` column
#' will also be added to the table. Columns identifies by the `by`
#' argument will also be returned.
#'
#' By default, it will return all 130 causes of death. You can specify which
#' causes of death you want to assess using the `causeids` or `cause`
#' arguments.
#'
#' @note
#' Calls upon `rads::death_xxx_count`.
#'
#' @export
#'
#' @name death_130_count
#'
#' @examples
#' # example 1: death count only
#' deathDT <- rads.data::synthetic_death
#'
#' eg1 <- death_130_count(ph.data = deathDT,
#'                        causeids = seq(1, 130, 1),
#'                        cause = NULL,
#'                        icdcol = "underlying_cod_code",
#'                        ypll_age = NULL,
#'                        death_age_col = NULL)
#' head(eg1)
#'
death_130_count <- function(ph.data,
                            causeids = seq(1, 130, 1),
                            cause = NULL,
                            icdcol = "underlying_cod_code",
                            by = NULL,
                            ypll_age = NULL,
                            death_age_col = NULL){

  # use generalized function death_xxx_count()
  nchs130_countz <- death_xxx_count(ph.data = ph.data,
                                    causeids = causeids,
                                    cause = cause,
                                    icdcol = icdcol,
                                    by =  by,
                                    ypll_age = ypll_age,
                                    death_age_col = death_age_col,
                                    nchsnum = 130)
  return(nchs130_countz)
}

# death_icd10_clean() ----
#' Clean and Standardize ICD-10 Death Codes
#'
#' @description
#' This function prepares ICD-10 codes for processing with the death functions
#' in the `rads` package.
#'
#' @details
#' This function prepares ICD-10 codes for processing with the death functions
#' in the `rads` package. It performs cleaning and tidying operations, such as
#' converting codes to uppercase, removing non-alphanumeric characters (e.g.,
#' hyphens and periods), validating the ICD-10 code format, trimming codes to a
#' maximum of 4 characters, and padding shorter codes with zeros when needed.
#' It is used internally by `rads` death functions but can also be used as a
#' standalone function.
#'
#' @param icdcol A character vector containing ICD-10 codes.
#'
#' @return A cleaned and standardized character vector of ICD-10 codes.
#'
#' @seealso
#' [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an
#' introduction to ICD-10 cause of death codes
#'
#' @examples
#' # Create sample data
#' icd_codes <- c("A85.2", "B99-1", "J20.9", "INVALID", "C34")
#' deathDT <- rads.data::synthetic_death
#'
#' # Example cleaning a vector
#' print(icd_codes)
#' print(death_icd10_clean(icd_codes))
#'
#' # Example cleaning underlying cause of death in a data.table
#' deathDT[, underlying_cod_code := death_icd10_clean(underlying_cod_code)]
#'
#' # Example cleaning underlying & contributing causes of death in a data.table
#' icd_cols <- c('underlying_cod_code', grep('record_axis', names(deathDT), value = TRUE))
#' deathDT[, (icd_cols) := lapply(.SD, death_icd10_clean), .SDcols = icd_cols]
#'
#' @export
#'
death_icd10_clean <- function(icdcol){

  # Validate
  if(missing(icdcol)){stop("\n\U0001f47f `icdcol` cannot be missing in death_icd10_clean()")}

  # Set icd10 to upper case as per standards
  icdcol <- toupper(icdcol)

  # Remove any white spaces
  icdcol <- gsub("[[:space:]]", "", icdcol)

  # Check for hyphens and periods which are sometimes present
  if(length(grep("\\.|-", icdcol, value = T) > 0 )){
    warning(paste0("\n\u26A0\ufe0f There is at least one row where `icdcol` contains a hyphen (-), period (.), " ,
                   "\nspace or some other non alpha-numeric character. These characters have been deleted, ",
                   "\ne.g., A85.2 will become A852. This is necessary because rads death functions expect",
                   "\npure alpha numeric ICD codes."
    ))

    icdcol <- gsub("[[:space:].]+", "", gsub("([^A-Za-z0-9 ])+", "", x = icdcol))
  }

  # Check for codes that don't follow the ICD pattern and replace with NA
  problem.icds <- grep("^[A-Z].*[0-9]$", icdcol, value = TRUE, invert = TRUE)
  problem.icds <- problem.icds[!is.na(problem.icds)]
  if (length(problem.icds) > 0) {
    warning(paste0("\n\u26A0\ufe0f  There is/are ", length(problem.icds), " value(s) in `icdcol` that do not follow the proper ",
                   "\nICD pattern. All ICDs that do not begin with a letter and end with",
                   "\na numeric have been replaced with NA."))
    icdcol[!grepl("^[A-Z].*[0-9]$", icdcol)] <- NA
  }

  # Trim codes to a maximum of 4 characters and pad shorter codes
  icdcol <- substr(icdcol, 1, 4)

  two_chars_idx <- which(nchar(icdcol) == 2 & !is.na(icdcol))
  icdcol[two_chars_idx] <- paste0(icdcol[two_chars_idx], "00")

  three_chars_idx <- which(nchar(icdcol) == 3 & !is.na(icdcol))
  icdcol[three_chars_idx] <- paste0(icdcol[three_chars_idx], "0")

  # Return ICD10 codes
  return(icdcol)
}

# death_injury_matrix() ----
#' View available combinations of injury death mechanisms and intents
#'
#' @description
#' Function to view the ICD10 Death Injury Matrix (ICE: International
#' Collaborative Effort on Injury Statistics) combinations of mechanism and
#' intent available in rads, and the ICD-10 codes that define them.
#'
#' Generates a table with three columns, `mechanism`, `intent` & `icd10`.
#' Use it to identify the combinations of `mechanism` & `intent` that
#' you want to use in [death_injury_matrix_count()].
#'
#' @details
#' This function provides the terms used by the death/mortality function and may
#' not be the same as those used with hospitalization functions.
#'
#' The `icd10` column shows the codes in the CDC's bracket notation. For example,
#' `V20-V28[.0-.2]` means every 3-character code from `V20` to `V28` combined with
#' every 4th digit from `.0` to `.2` (i.e., `V20.0`, `V20.1`, `V20.2`, `V21.0`, ...,
#' `V28.2`). A 3-character code without brackets includes all of its 4-character
#' subcodes (e.g., `X60` includes `X600` through `X609`). For the full list of
#' 4-character codes, see `rads.data::icd10_death_injury_matrix`.
#'
#' @note
#' This function does not take any arguments
#'
#' Some values of `mechanism` are aggregates/subtotals of OTHER `mechanism` in
#' this same table, not mutually-exclusive categories in their
#' own right:
#'
#' - `"All injury"` (every mechanism combined)
#' - `"All transport"` (every transport-related mechanism combined)
#' - `"Motor vehicle traffic"` (the 6 `"Motor vehicle traffic: ___"` mechanisms combined)
#' - `"Fire/hot object or substance"` (`"Fire/flame"` + `"Hot object/substance"`
#' combined)
#'
#' This hierarchy comes from WA DOH's own ICE coding (with one
#' additional aggregate, `"Motor vehicle traffic"`, synthesized by
#' `rads.data`). If you plan to sum / aggregate across mechanisms, be sure you
#' count either the aggregates OR the individual mechanisms, but not both!!!
#'
#'
#' @source
#' `rads.data::icd10_death_injury_matrix_display`
#'
#' @references
#' <https://secureaccess.wa.gov/doh/chat/Content/FilesForDownload/CodeSetDefinitions/CHATInjury(ICE)codes.pdf>
#'
#' <https://www.cdc.gov/nchs/data/ice/icd10_transcode.pdf>
#'
#' @seealso
#' - [death_injury_matrix_count()] for using this information to count injury related deaths
#'   by mechanism and intent
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#'
#' @return
#' A data.table with 88 rows and three columns: `mechanism`, `intent` & `icd10`
#' (the ICD-10 codes that define the mechanism and intent).
#'
#' @export
#'
#' @name death_injury_matrix
#'
#' @examples
#' # Save and view table as a data.table named 'blah'
#' blah <- death_injury_matrix()
#' print(blah)
#'
death_injury_matrix <- function(){
  death_injury_matrix_list <- rads.data::icd10_death_injury_matrix_display[, list(mechanism, intent, icd10)]

  return(death_injury_matrix_list)
}

# death_injury_matrix_count() ----
#' Generate a death injury matrix from line-level death data
#'
#' @description
#' Generate death counts for a death injury matrix
#' specifying the intent and mechanism of injury. Needs line-level death data
#' with a properly formatted ICD10 column.
#'
#' @param ph.data a data.table or data.frame. Must contain death data structured
#' with one person per row and with at least one column of ICD10 death codes.
#'
#' **Note:** `ph.data` and `icdcol` are validated by [death_validate_data()]
#'
#' @param intent a character vector of length 1 to 5. It specifies the
#' intent of death that you want returned ("Unintentional", "Suicide", "Homicide",
#' "Undetermined", or "Legal intervention/war"). "none" will ignore the intent
#' and only return the mechanism of death.
#'
#' **NOTE**
#' You do not have to type the entire keyword for the intent, a
#' partial string match is sufficient and is case insensitive. E.g.,
#' `intent = c("cide")` would return both "Suicide" and "Homicide" and
#' `intent = c("un")` would return both "Unintentional" and "Undetermined".
#'
#' The default is `'*'`, which selects all possible intents. When `'*'` is used,
#' the returned table also includes an extra `"Any intent"` row per mechanism,
#' summing deaths across all intents. To collapse straight to a single `"Any intent"`
#' total without the individual breakdown, use `intent = "none"` instead.
#'
#' @param mechanism a character vector of length 1 to 28. It specifies the
#' mechanism of death that you want returned (E.g., "Cut/pierce", "Drowning",
#' "Fall", "Firearm", etc.). "none" will ignore the mechanism
#' and only return the intent of death.
#'
#' To see the complete list of mechanisms, type
#' `unique(rads.data::icd10_death_injury_matrix$mechanism)` in your
#' R console.
#'
#' **NOTE**
#' You do not have to type the entire keyword for the mechanism, a
#' partial string match is sufficient and is case insensitive. E.g.,
#' `mechanism = c("cycl")` would return both "Pedal cyclist" and
#' "Motorcyclist".
#'
#' The default is `'*'`, which selects all possible mechanisms *except* the
#' known aggregate/subtotal categories (`"All injury"`, `"All transport"`,
#' `"Motor vehicle traffic"`, `"Fire/hot object or substance"` -- see
#' [death_injury_matrix()] for why these are excluded). When `'*'` is used,
#' the returned table also includes an extra `"Any mechanism"` row per
#' intent, computed as the sum across the individual mechanisms actually
#' returned.
#'
#' If you explicitly request one of the aggregate categories by name, it will be
#' returned as its own row, but be aware that it can overlap with -- and should
#' not be summed alongside -- its component mechanisms. E.g. `mechanism = "motor"`
#' matches both `"Motor vehicle traffic"` and its 6 `"Motor vehicle traffic: ___"`
#' sub-categories, since matching is partial-string based. It is your
#' responsibility to avoid mixing aggregate and component mechanisms in the same
#' request if you plan to sum across rows.
#'
#' @param icdcol a character vector of length one that specifies the name of the
#' column in ph.data that contains the ICD10 death codes of interest.
#'
#' The default is `underlying_cod_code`, which is found in properly
#' formatted death data structured like `rads.data::synthetic_death`.
#'
#' @param by a character vector of indeterminate length. This is used to
#' specify all the variables by which you want to group (a.k.a. stratify) the
#' results. For example, if you specified `by = c('sex',
#' 'race_6')`, the results would be stratified by each combination of sex
#' and race.
#'
#' The default is `by = NULL`
#'
#' @param ypll_age an optional numeric vector of length 1. When specified, it
#' should be the age (an integer) used for **Years of Potential Life Lost** (YPLL)
#' calculations. Valid values are between 1 & 99 (inclusive), though 65 and 85 are the most
#' common. For example, `ypll_age = 65` would sum the total number of years
#' that could have been lived had everyone in the data lived to at least 65.
#' Note that this function returns the total number of YPLL. Additional
#' processing is necessary to calculate rates per 100,000.
#'
#' The default is `ypll_age = NULL`, which will skip YPLL calculations.
#'
#' @param death_age_col an optional character vector of length one that specifies
#' the name of the column in ph.data with the decedents' age at death
#' in years. It is only needed if `ypll_age` is
#' specified AND if ph.data lacks a column named `age` or `chi_age`.
#'
#' The default is `death_age_col = NULL`.
#'
#' @details
#' The matrix coding is based on the ICE (International Collaborative Effort on
#' Injury Statistics) standard.
#'
#' @seealso
#' - [death_injury_matrix()] for viewing available injury death mechanisms and intents
#' - [rads.data::synthetic_death] for properly formatted synthetic death data
#' - [death_icd10_clean()] for preparing ICD-10 codes for use with all rads death functions
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#' - [age_standardize()] for calculating age standardized rates
#' - [complete_counts()] for adding zero-count rows for values that never appear in ph.data (e.g., ages with no deaths). This function only adds zero-count rows for values that appear in ph.data.
#' - [death_113_count()] for generating CDC NCHS 113 leading causes of death counts
#' - [death_130_count()] for generating CDC NCHS 130 causes of infant death counts
#' - [death_multicause_count()] for generating counts of deaths defined by BOTH underlying & contributing causes
#' - [death_other_count()] for generating counts of causes NOT included in the NCHS
#'
#' @return
#' The function returns a data.table with a minimum of three columns:
#' `mechanism`, `intent`, & `deaths`. `ypll_##` and
#' `by` columns will also be returned if specified in the arguments.
#'
#' @note
#' The function default is to return the matrix of all intents and mechanisms
#' of death. You can choose to only return the intent or only return the
#' mechanism. If you set both to "none", you will receive a summary of all
#' injury deaths without regard to the intent.
#'
#' When `intent = '*'` (the default), an additional `"Any intent"` row is
#' included for each mechanism, giving you the total across all intents in a
#' single call. This mirrors the `mechanism = '*'` default, which includes an
#' `"Any mechanism"` total row per intent.
#'
#' Also note that terrorism codes (U01.#, U02.#, & U03.#) are not included
#' because they are not included in the coding used by WA DOH. If they are
#' needed, they can be obtained from the CDC link below.
#'
#' @source
#' `rads.data::icd10_death_injury_matrix`
#'
#' @references
#' WA DOH CHAT: <https://secureaccess.wa.gov/doh/chat/Content/FilesForDownload/CodeSetDefinitions/CHATInjury(ICE)codes.pdf>
#'
#' CDC: <https://www.cdc.gov/nchs/data/ice/icd10_transcode.pdf>
#'
#'
#' @export
#'
#' @name death_injury_matrix_count
#'
#' @examples
#' # example 1: every available combination of mechanism and intent
#' deathDT <- rads.data::synthetic_death
#'
#' eg1 <- death_injury_matrix_count(ph.data = deathDT,
#'                             intent = "*",
#'                             mechanism = "*",
#'                             icdcol = "underlying_cod_code",
#'                             ypll_age = NULL,
#'                             death_age_col = NULL)
#' head(eg1)
#'
#' # example 1b: firearm deaths overall AND by intent
#' eg1b <- death_injury_matrix_count(ph.data = deathDT,
#'                             intent = "*",
#'                             mechanism = "firearm",
#'                             icdcol = "underlying_cod_code")
#' eg1b[] # includes an "Any intent" row alongside Homicide, Suicide, etc.
#'
#' # example 2: falls designated as homicides and or suicides
#' eg2 <- death_injury_matrix_count(ph.data = deathDT,
#'                             intent = "icide",
#'                             mechanism = "fall",
#'                             icdcol = "underlying_cod_code",
#'                             ypll_age = NULL,
#'                             death_age_col = NULL)
#' head(eg2)
#'
#' # example 3: summary of all injury deaths regardless of intent and mechanism
#' eg3 <- death_injury_matrix_count(ph.data = deathDT,
#'                             intent = "none",
#'                             mechanism = "none",
#'                             icdcol = "underlying_cod_code",
#'                             ypll_age = NULL,
#'                             death_age_col = NULL)
#' eg3[]
#'
#' # example 4: any intent and mechanism with YPLL_65 given death_age_col
#' eg4 <- death_injury_matrix_count(ph.data = deathDT,
#'                             intent = "none",
#'                             mechanism = "none",
#'                             icdcol = "underlying_cod_code",
#'                             ypll_age = 65,
#'                             death_age_col = "age")
#' eg4[]
#'
#' # example 5: all suicides, regardless of mechanism, stratified by age
#'
#' eg5 <- death_injury_matrix_count(ph.data = deathDT,
#'                             intent = "suicide",
#'                             mechanism = "none",
#'                             icdcol = "underlying_cod_code",
#'                             by = 'age',
#'                             ypll_age = NULL,
#'                             death_age_col = NULL)
#' eg5[]
death_injury_matrix_count <- function(ph.data,
                                intent = "*",
                                mechanism = "*",
                                icdcol = "underlying_cod_code",
                                by = NULL,
                                ypll_age = NULL,
                                death_age_col = NULL){
  # Check arguments ----
    # ph.data ----
      death_validate_data(ph.data = ph.data,
                          icdcol = icdcol,
                          verbose = FALSE)

      ph.data <- data.table::copy(ph.data)

    # intent ----
      if(isFALSE(is.character(intent)) || length(intent) > 5){
        stop("\n\U0001f47f `intent` must specify a character vector with a lenghth <= 5.\nTo select all options, use intent = '*'.")
      }
      myorig.intent <- data.table::copy(intent)

    # mechanism ----
      if(isFALSE(is.character(mechanism)) || length(mechanism) > 28){
        stop("\n\U0001f47f `mechanism` must specify a character vector with a lenghth <= 28.\nTo select all options, use mechanism = '*'.")
      }
      myorig.mechanism <- data.table::copy(mechanism)

    # icdcol ----
      # validated by death_validate_data()
      ph.data[, icd10_tempy := get(icdcol)]

    # by ----
      if (!is.null(by)) {
        group_col_error <- setdiff(by, names(ph.data))
        if (length(group_col_error) > 0) {
          stop(
            paste0(
              "\U0001f6d1 The following `by` values are not column names in `ph.data`: ",
              paste0(group_col_error, collapse = ', '),
              "."
            )
          )
        }
      }

    # ypll_age ----
      if (!is.null(ypll_age)) {
        if (!is.numeric(ypll_age) ||
            !all(ypll_age == floor(ypll_age)) ||
            length(ypll_age) != 1 || ypll_age < 1 | ypll_age > 99) {
          stop("\n\U0001f47f `ypll_age` must be an integer between 1 and 99.")
        }

        ypll_col_name <- paste0("ypll_", ypll_age)
      }

    # death_age_col ----
      if (!is.null(death_age_col)) {
        if (!(death_age_col %in% names(ph.data))) {
          stop("\n\U0001f47f `death_age_col` must be the name of column that exists in `ph.data`.")
        }
        col_data <- ph.data[[death_age_col]]
        if (!is.numeric(col_data) || !all(is.na(col_data) | col_data == floor(col_data), na.rm = TRUE)) {
          stop("\n\U0001f47f If `death_age_col` is specified, it must be a column of integers in `ph.data`.")
        }
        if (is.null(ypll_age)) {
          stop("\n\U0001f47f `death_age_col` should not be specified when `ypll_age` is NULL.")
        }
      }

      if (is.null(death_age_col) & !is.null(ypll_age)) {
        if ("age" %in% names(ph.data)) {
          death_age_col <- 'age'
          message("\U0001F4E3 \nYou requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                  "\nThe function found and used a column named `age` for the YPLL calculation. If this was not",
                  "\nyour intention, please specify the correct column with the decedent's age with the",
                  "\n`death_age_col` argument.")
        } else if ("chi_age" %in% names(ph.data)) {
          death_age_col <- 'chi_age'
          message("\U0001F4E3 \nYou requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                  "\nThe function found and used a column named `chi_age` for the YPLL calculation. If this was not",
                  "\nyour intention, please specify the correct column with the decedent's age with the",
                  "\n`death_age_col` argument.")
        } else {
          stop(paste0("\n\U0001f47f You requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                      "\nThe function attempted to use a column named `age` or `chi_age`, but neither was found.",
                      "\nTo calculate YPLL, please set death_age_col to the name of the column with the age at death."))
        }
      }

  # Identify intent of interest ----
    unique_intents <- unique(rads.data::icd10_death_injury_matrix$intent)

    intent = tolower(intent)

    if("*" %in% intent){x_intent = unique_intents}

    if("none" %in% intent){x_intent = unique_intents} # "Any intent" will be sum of all of intents

    if(length(intersect(c("*", "none"), intent)) == 0){
      x_intent <- unique(unlist(lapply(intent, function(i) grep(i, unique_intents, value = TRUE, ignore.case = TRUE))))
    }

    if(length(x_intent) == 0){
      stop(paste0("\n\U0001f47f Your `intent` value (", intent, ") has filtered out all of the death injury intents.",
                  "\nPlease enter 'none', '*', or a new partial keyword term and try again."))
      }

  # Identify mechanism of interest ----
    unique_mechanisms <- unique(rads.data::icd10_death_injury_matrix$mechanism)

    # Some mechanism categories in rads.data::icd10_death_injury_matrix are
    # aggregates/subtotals of other categories in the same table, not
    # mutually-exclusive categories in their own right -- this mirrors WA
    # DOH's own ICE coding, plus one aggregated by rads.data:
    #   'All injury'                   = every mechanism combined
    #   'All transport'                = every transport-related mechanism combined
    #   'Motor vehicle traffic'        = the 6 'Motor vehicle traffic: ___' mechanisms combined
    #   'Fire/hot object or substance' = 'Fire/flame' + 'Hot object/substance' combined
    # They are excluded from the automatic mechanism = '*' expansion below so
    # that a death isn't counted once under its specific mechanism AND again
    # under an aggregate that contains it. A user can still request any of
    # them explicitly by name/keyword (e.g. mechanism = "all transport") --
    # see @note in the roxygen docs above for the full explanation.
    aggregate_mechanisms <- c("All injury", "All transport", "Motor vehicle traffic",
                               "Fire/hot object or substance")

    mechanism = tolower(mechanism)

    if("*" %in% mechanism){x_mechanism = setdiff(unique_mechanisms, aggregate_mechanisms)}

    if("none" %in% mechanism){x_mechanism = "All injury"}

    if(length(intersect(c("*", "none"), mechanism)) == 0){
      x_mechanism <- unique(unlist(lapply(mechanism, function(i) grep(i, unique_mechanisms, value = TRUE, ignore.case = TRUE))))
    }

    if(length(x_mechanism) == 0){
      stop(paste0("\n\U0001f47f Your `mechanism` value (", mechanism, ") has filtered out all of the death injury mechanisms.",
      "\nPlease enter 'none', '*', or a new partial keyword term and try again."))
      }

  # Count deaths for each intent_x_mechanism of interest ----
    # prep injury matrix reference table ----
      # get reference table from rads.data
        x_reftable <- unique(rads.data::icd10_death_injury_matrix)[, list(mechanism, intent, icd10)]

      # subset for intent
        if(length(x_intent) == 1 && x_intent == "Any intent"){
          x_reftable[, intent := x_intent]
        } else {
          x_reftable <- x_reftable[intent %in% x_intent]
        }

      # subset for mechanism
        x_reftable <- x_reftable[mechanism %in% x_mechanism]

    # merge reference table onto death data ----
      x_combo <- ph.data[x_reftable, # data.table join faster than merge for large datasets
                         on = list(icd10_tempy = icd10),
                         allow.cartesian = TRUE, # needed because there can be duplicate icd10 in x_reftable
                         nomatch = 0]

      x_combo[, c(icdcol, 'icd10_tempy') := NULL]
      if("none" %in% intent){x_combo[, intent := "Any intent"]}

    # calculate YPLL count ----
      if(is.null(ypll_age)){
        x_combo <- x_combo[, list(deaths = .N), by = c("mechanism", "intent", by)]
      } else {
        # create table with ypll summary
          x_ypll <- data.table::copy(x_combo)
          x_ypll[get(death_age_col) < ypll_age, ypll_col_name := ypll_age - get(death_age_col)]
          x_ypll[, c(death_age_col) := NULL]
          x_ypll <- x_ypll[, list(temp_ypll = sum(ypll_col_name, na.rm = TRUE)), # use temporary name because data.table doesn't accept quoted value after list(
                           by = c("mechanism", "intent", by)]
          data.table::setnames(x_ypll, "temp_ypll", ypll_col_name)

        # calculate death count
          x_combo <- x_combo[, list(deaths = .N), by = c("mechanism", "intent", by)]

        # merge ypll onto death summaries
          x_combo <- merge(x_combo, x_ypll, all = T)
      }

  # Add an explicit 'Any intent' total when intent = '*' ----
    # Mirrors chars_injury_matrix_count(), which provides a total row alongside
    # the by-intent breakdown. Unlike mechanism (see 'All injury' -> 'Any
    # mechanism' relabeling below), death's reference table has no pre-coded
    # 'Any intent' aggregate to piggyback on, so we sum it here across the
    # intents actually selected. Both totals end up labeled consistently
    # ('Any mechanism' / 'Any intent') despite being computed differently --
    if(identical(myorig.intent, "*")){
      agg_cols <- c("mechanism", by)
      if(is.null(ypll_age)){
        any_intent <- x_combo[, list(intent = "Any intent", deaths = sum(deaths)), by = agg_cols]
      } else {
        any_intent <- x_combo[, list(intent = "Any intent", deaths = sum(deaths),
                                     temp_ypll = sum(get(ypll_col_name))), by = agg_cols]
        data.table::setnames(any_intent, "temp_ypll", ypll_col_name)
      }
      x_combo <- rbind(x_combo, any_intent, use.names = TRUE)
    }

  # Add an explicit 'Any mechanism' total when mechanism = '*' ----
    # Same idea as the 'Any intent' block above, run second so it also picks
    # up the 'Any intent' rows just added (their `intent` value is distinct
    # from all the real intent labels, so grouping by intent here naturally
    # produces the grand total 'Any mechanism' x 'Any intent' row too, when
    # both arguments are '*', without any extra special-casing).
    if(identical(myorig.mechanism, "*")){
      agg_cols <- c("intent", by)
      if(is.null(ypll_age)){
        any_mechanism <- x_combo[, list(mechanism = "Any mechanism", deaths = sum(deaths)), by = agg_cols]
      } else {
        any_mechanism <- x_combo[, list(mechanism = "Any mechanism", deaths = sum(deaths),
                                        temp_ypll = sum(get(ypll_col_name))), by = agg_cols]
        data.table::setnames(any_mechanism, "temp_ypll", ypll_col_name)
      }
      x_combo <- rbind(x_combo, any_mechanism, use.names = TRUE)
    }

  # Tidy ----
    # Rename & aggregate by mechanism and intent when needed ----
      if("none" %in% myorig.intent & "none" %in% mechanism){
        if(is.null(ypll_age)){
          x_combo[, intent := 'Any intent']
          x_combo <- x_combo[, list(deaths = sum(deaths)), by = setdiff(names(x_combo), c("deaths"))]
        } else {
          x_combo[, intent := 'Any intent']
          x_combo <- x_combo[, list(deaths = sum(deaths), temp_ypll = sum(get(ypll_col_name))),
                             by = setdiff(names(x_combo), c("deaths", ypll_col_name))]
          data.table::setnames(x_combo, "temp_ypll", paste0("ypll_", ypll_age))
        }
      }

      # 'All injury' is rads.data::icd10_death_injury_matrix's pre-coded
      # catch-all mechanism category (with its own ICD-10 codes). mechanism
      # = '*' no longer includes it (see aggregate_mechanisms above), but it
      # still surfaces in x_combo when mechanism = 'none' (the only category
      # selected) or when a user explicitly types a keyword that matches it.
      # Relabel it to 'Any mechanism' for consistency with the '*' path's
      # explicitly-computed total.
      x_combo[mechanism == 'All injury', mechanism := 'Any mechanism']

    # Create rows for zero values (otherwise rows would simply be missing) ----
      # Select columns to use for combination
        cols_to_use <- setdiff(names(x_combo), c('deaths', grep('^ypll_', names(x_combo), value = TRUE)))

      # Create list of unique values for each selected column
        unique_col_vals <- lapply(cols_to_use, function(col) unique(x_combo[[col]]))

      # Create names for the list
        names(unique_col_vals) <- c(cols_to_use)

      # If myorig.intent is '*', add intent column
        if (identical(myorig.intent, "*")) {
          unique_col_vals$intent <- c(unique(death_injury_matrix()$intent), "Any intent")
        }

      # If myorig.mechanism is '*', ensure every leaf mechanism is represented
      # here, not just the ones with >= 1 death in this dataset -- otherwise a
      # mechanism with zero deaths would be missing from the output entirely
      # instead of appearing as a zero-count row.
        if (identical(myorig.mechanism, "*")) {
          unique_col_vals$mechanism <- c(setdiff(unique(death_injury_matrix()$mechanism), aggregate_mechanisms), "Any mechanism")
        }

      # Use CJ to create all combinations
        template_xyz <- do.call(data.table::CJ, unique_col_vals)

      # Merge actual values onto template_xyz
        x_combo <- merge(template_xyz,
                         x_combo,
                         all.x = TRUE, # to ensure every combination of categorical vars are available
                         all.y = TRUE) # could also be FALSE because, by definition, all values of y are in X

      # Fill deaths with zeros
        x_combo[is.na(deaths), deaths := 0]

      # Ensure ALL combinations of by variables are present
        if (!is.null(by)) {
          # Create template from ALL combinations in original data
          unique_col_vals <- lapply(by, function(col) unique(ph.data[[col]]))
          names(unique_col_vals) <- by

          # Add the mechanism and intent columns
          unique_col_vals[["mechanism"]] <- unique(x_combo$mechanism)
          unique_col_vals[["intent"]] <- unique(x_combo$intent)

          # Create full template
          full_template <- do.call(data.table::CJ, unique_col_vals)

          # Merge with existing data
          x_combo <- merge(full_template, x_combo, all.x = TRUE, all.y = TRUE)

          # Fill missing values
          x_combo[is.na(deaths), deaths := 0]
          if(!is.null(ypll_age)){
            ypll_name = grep('^ypll_[0-9]', names(x_combo), value = T)
            x_combo[is.na(get(ypll_name)), paste0(ypll_name) := 0]
          }
        }

      # Fill ypll_## with zeros if needed
        if(!is.null(ypll_age)){
          ypll_name = grep('^ypll_[0-9]', names(x_combo), value = T)
          x_combo[is.na(get(ypll_name)), paste0(ypll_name) := 0]
        }

    # Sort columns and rows ----
      data.table::setcolorder(x_combo, c("mechanism", "intent", "deaths", grep('^ypll_', names(x_combo), value = TRUE)))
      sort_cols <- c("mechanism", "intent", setdiff(names(x_combo), c("deaths", "mechanism", "intent", grep('^ypll_', names(x_combo), value = TRUE))))
      data.table::setorderv(x_combo, sort_cols)

  # Return data ----
    return(x_combo)
}

# death_multicause() ----
#' View available multicause death definitions for `death_multicause_count()`
#'
#' @description
#' Function to view the multicause death definitions available in RADS. These are
#' causes of death that require BOTH specific underlying causes AND contributing
#' causes to be present.
#'
#' Generates a data.table showing the available cause names and their definitions.
#'
#' @details
#' Multicause deaths are those requiring specific combinations of underlying and
#' contributing causes. For example, opioid deaths require poisoning as the
#' underlying cause AND opioid codes in the contributing causes.
#'
#' Some definitions accept **any** underlying cause. They show `"ANY"` in
#' `underlying_codes`, so only their contributing codes decide whether a death
#' counts. For example, `"Carbon Monoxide"` counts every death with T58 (toxic
#' effect of carbon monoxide) in a contributing cause field.
#'
#' The carbon monoxide definitions follow the WA DOH CHAT definition, which splits
#' carbon monoxide deaths by the underlying cause:
#' - `"Carbon Monoxide"`: any underlying cause (i.e., all carbon monoxide deaths)
#' - `"Carbon Monoxide Unintentional Fire"`: X00-X09
#' - `"Carbon Monoxide Unintentional Non-Fire"`: X47
#' - `"Carbon Monoxide Intentional"`: X60-Y09, Y35, Y36
#'
#' CHAT also reports an "Unknown" group: T58 with any other underlying cause.
#' To get it, subtract the three groups (which do not overlap) from
#' `"Carbon Monoxide"`. These definitions replace `CO_Death`, which was removed
#' from [death_other()] because it ignored the contributing causes.
#'
#' @note
#' This function does not take any arguments
#'
#' @source
#' [rads.data::icd10_multicause()]
#'
#' @seealso
#' - [death_multicause_count()] for using this information to count multicause deaths
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#'
#' @return
#' A data.table with one row per multicause death definition and five columns:
#' - `cause_name`: the name to pass to `death_multicause_count(cause_name = ...)`
#' - `underlying_codes`: comma-separated ICD-10 codes and ranges for the
#'   underlying cause of death (e.g., `"X40-X44, X60-X64, X85, Y10-Y14"`), or
#'   `"ANY"` when the definition accepts any underlying cause
#' - `contributing_codes`: comma-separated ICD-10 codes and ranges for the
#'   contributing causes of death (e.g., `"T40.0, T40.1"`)
#' - `contributing_logic`: whether `"ANY"` or `"ALL"` of the contributing codes must
#'   be present. `death_multicause_count(cause_name = ...)` applies it automatically.
#' - `description`: a plain-language summary of the definition
#'
#' Codes are shown as originally specified, so a 3-character code includes all
#' of its 4-character subcodes (e.g., `X40` includes `X400` through `X409`) and
#' `T40.0` is the same as `T400`. For the full list of expanded 4-character
#' codes, along with a plain-language label for each code or range, see
#' `rads.data::icd10_multicause`.
#'
#' @section Adding or changing definitions:
#' The definitions are stored in `rads.data::icd10_multicause`, which is built from
#' `data-raw/icd_icd10_multicause_raw.csv` in the
#' [rads.data](https://github.com/PHSKC-APDE/rads.data) repository. To add or fix a
#' definition, edit that CSV (one row per code or range) and re-run
#' `data-raw/icd_icd10_multicause.R`. No changes to `rads` code are needed. The
#' header of that script describes each column.
#'
#' @export
#'
#' @name death_multicause
#'
#' @examples
#' # View available multicause definitions
#' available_causes <- death_multicause()
#' print(available_causes)
#'
death_multicause <- function(){
  # Get the reference table
  multicause_ref <- rads.data::icd10_multicause

  # Summarize by cause_name
  # orig.coding holds each code/range as originally defined (e.g., "X40-X44"),
  # which is far shorter than listing every expanded 4-character code
  summary_table <- multicause_ref[, list(
    # TRUE when the definition accepts any underlying cause (stored as icd10 == "ANY")
    underlying_any = any(underlying_contributing == "underlying" & toupper(icd10) == "ANY"),
    n_underlying = sum(underlying_contributing == "underlying"),
    n_contributing = sum(underlying_contributing == "contributing"),
    contributing_logic = unique(contributing_logic[underlying_contributing == "contributing"]),
    underlying_codes = paste(unique(orig.coding[underlying_contributing == "underlying"]), collapse = ", "),
    contributing_codes = paste(unique(orig.coding[underlying_contributing == "contributing"]), collapse = ", ")
  ), by = cause_name]

  # Add description
  summary_table[, description := paste0(
    data.table::fifelse(underlying_any,
                        "Requires any underlying cause",
                        paste0("Requires any of ", n_underlying, " underlying cause codes")),
    " AND ", tolower(contributing_logic), " of ", n_contributing, " contributing cause codes"
  )]

  # Keep only the columns we want to show
  summary_table <- summary_table[, list(cause_name, underlying_codes, contributing_codes, contributing_logic, description)]

  return(summary_table)
}

# death_multicause_count() ----
#' Summarize multicause deaths requiring **BOTH** underlying and contributing causes
#'
#' @description
#' Generate death counts for causes of death that require BOTH specific underlying
#' causes AND contributing causes. Needs line-level death data with properly
#' formatted ICD10 columns for both underlying and contributing causes of death.
#'
#' See [death_multicause()] for a complete list of available multicause
#' definitions.
#'
#' @details
#' This function identifies deaths where specific combinations of underlying and
#' contributing causes must both be present. For example, opioid-related deaths
#' require poisoning as the underlying cause AND opioid codes in the contributing
#' causes.
#'
#' The function will automatically include "All causes" in addition to your
#' specified multicause definition.
#'
#' **Any underlying cause:** when the underlying codes are `"ANY"` (from the
#' reference table or `underlying_codes = "ANY"`), every underlying cause
#' qualifies and only the contributing codes decide whether a death counts. For
#' example, `cause_name = "Carbon Monoxide"` counts every death with T58 (toxic
#' effect of carbon monoxide) in a contributing cause field. See
#' [death_multicause()] for the carbon monoxide definitions split by intent.
#'
#' @param ph.data a data.table or data.frame. Must contain death data structured
#' with one person per row, with at least one column of ICD10 underlying cause
#' codes and columns for contributing cause codes.
#'
#' **Note:** `ph.data`, `icdcol`, and `contributing_cols` are validated by
#' [death_validate_data()]
#'
#' @param cause_name a character vector of length one that specifies the multicause
#' death definition from the reference table. For example, `"Opioid"`. To see
#' available options, use `rads::death_multicause()`.
#'
#' The default is `NULL`, which means you must specify `cause_name` *OR* the
#' `underlying_codes` and `contributing_codes` directly.
#'
#' @param underlying_codes an optional character vector of ICD10 codes that must
#' appear in the underlying cause of death. Only used if `cause_name` is NULL.
#' For example, `c("X40", "X41", "X42")`.
#'
#' Use `underlying_codes = "ANY"` to accept any underlying cause, so that only
#' the `contributing_codes` decide whether a death counts. `"ANY"` is not case
#' sensitive (`"any"` and `"Any"` also work) and cannot be combined with other
#' codes.
#'
#' The default is `NULL`.
#'
#' @param contributing_codes an optional character vector of ICD10 codes that must
#' appear in the contributing causes of death. Only used if `cause_name` is NULL.
#' For example, `c("T400", "T401")`.
#'
#' `"ANY"` is not allowed here. To count deaths by their underlying cause alone,
#' use [death_other_count()] or [death_113_count()].
#'
#' The default is `NULL`.
#'
#' @param icdcol a character vector of length one that specifies the name of the
#' column in ph.data that contains the underlying ICD10 death codes.
#'
#' The default is `"underlying_cod_code"`, which is found in properly formatted
#' death data structured like `rads.data::synthetic_death`.
#'
#' @param contributing_cols a character vector of length one that specifies the
#' stem of the column names containing contributing cause codes. The function
#' expects columns named with this stem followed by numbers 1-20.
#'
#' The default is `"record_axis_code"`, expecting columns like `record_axis_code_1`
#' through `record_axis_code_20`.
#'
#' @param contributing_logic a character vector of length one. Specifies whether
#' ANY or ALL of the `contributing_codes` must be present.
#'
#' When `cause_name` is specified, the logic comes from the reference table (see
#' the `contributing_logic` column of [death_multicause()]) and this argument is
#' ignored (with a warning if it conflicts with the reference table).
#'
#' The default is `"ANY"`.
#'
#' @param by a character vector of indeterminate length. This is used to
#' specify all the variables by which you want to group (a.k.a. stratify) the
#' results. For example, if you specified `by = c('sex', 'race_6')`,
#' the results would be stratified by each combination of sex and race.
#'
#' The default is `by = NULL`
#'
#' @param ypll_age an optional numeric vector of length 1. When specified, it
#' should be the age (an integer) used for **Years of Potential Life Lost** (YPLL)
#' calculations. Valid values are between 1 & 99 (inclusive), though 65 and 85
#' are the most common. For example, `ypll_age = 65` would sum the total number
#' of years that could have been lived had everyone in the data lived to at least 65.
#' Note that this function returns the total number of YPLL. Additional
#' processing is necessary to calculate rates per 100,000.
#'
#' The default is `ypll_age = NULL`, which will skip YPLL calculations.
#'
#' @param death_age_col an optional character vector of length one that specifies
#' the name of the column in ph.data with the decedents' age at death
#' in years. It is only needed if `ypll_age` is specified AND if ph.data lacks
#' a column named `age` or `chi_age`.
#'
#' The default is `death_age_col = NULL`.
#'
#' @seealso
#' - [death_multicause()] for viewing available multicause definitions
#' - [rads.data::synthetic_death] for properly formatted synthetic death data
#' - [death_icd10_clean()] for preparing ICD-10 codes for use with all rads death functions
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#' - [age_standardize()] for calculating age standardized rates
#' - [complete_counts()] for adding zero-count rows for values that never appear in ph.data (e.g., ages with no deaths). This function only adds zero-count rows for values that appear in ph.data.
#' - [death_113_count()] for generating CDC NCHS 113 leading causes of death counts
#' - [death_130_count()] for generating CDC NCHS 130 causes of infant death counts
#' - [death_injury_matrix_count()] for generating injury matrix counts
#' - [death_other_count()] for generating counts of causes NOT included in the NCHS
#' 113 Causes of death or injury matrix
#'
#' @keywords mortality multicause
#'
#' @return
#' Generates a table with three columns: `cause.of.death`, `deaths`, and
#' if specified, `ypll_##`. Columns in the `by` argument will also be
#' returned.
#'
#' @export
#'
#' @name death_multicause_count
#'
#' @examples
#' # Example using reference table definition
#'
#' deathDT <- rads.data::synthetic_death
#'
#' opioid_deaths <- death_multicause_count(
#'   ph.data = deathDT,
#'   cause_name = "Opioid",
#'   icdcol = "underlying_cod_code",
#'   contributing_cols = "record_axis_code"
#' )
#'
#' # Example using custom codes
#' custom_deaths <- death_multicause_count(
#'   ph.data = deathDT,
#'   underlying_codes = c("X40", "X41", "X42"),
#'   contributing_codes = c("T400", "T401"),
#'   contributing_logic = "ANY",
#'   icdcol = "underlying_cod_code",
#'   contributing_cols = "record_axis_code"
#' )
#'
#' # Example with any underlying cause: all carbon monoxide deaths
#' # (T58 in a contributing cause field, whatever the underlying cause)
#' co_deaths <- death_multicause_count(
#'   ph.data = deathDT,
#'   cause_name = "Carbon Monoxide"
#' )
#'
#' # Same result (labeled "Custom multicause") with custom codes
#' co_custom <- death_multicause_count(
#'   ph.data = deathDT,
#'   underlying_codes = "any",
#'   contributing_codes = "T58"
#' )
#'
death_multicause_count <- function(ph.data,
                                   cause_name = NULL,
                                   underlying_codes = NULL,
                                   contributing_codes = NULL,
                                   icdcol = "underlying_cod_code",
                                   contributing_cols = "record_axis_code",
                                   contributing_logic = "ANY",
                                   by = NULL,
                                   ypll_age = NULL,
                                   death_age_col = NULL) {
  # Check arguments ----
    # ph.data ----
      death_validate_data(ph.data = ph.data,
                          icdcol = icdcol,
                          check_multicause = TRUE,
                          contributing_cols = contributing_cols,
                          verbose = FALSE)

      ph.data <- data.table::copy(ph.data)

    # contributing_logic ----
      if (!contributing_logic %in% c("ANY", "ALL")) {
        stop("\n\U0001f47f `contributing_logic` must be either 'ANY' or 'ALL'.")
      }

    # cause_name vs underlying/contributing codes ----
      if (!is.null(cause_name) && (!is.null(underlying_codes) || !is.null(contributing_codes))) {
        warning("\n\u26A0\ufe0f You specified both `cause_name` and custom codes. \n",
                "The custom codes have been ignored.\n",
                "If you want to use custom codes, set `cause_name = NULL`.\n",
                "Otherwise set `underlying_codes = NULL` and `contributing_codes = NULL`.")
        underlying_codes <- NULL
        contributing_codes <- NULL
      }

      if (is.null(cause_name) && (is.null(underlying_codes) || is.null(contributing_codes))) {
        stop("\n\U0001f47f You must specify either `cause_name` OR both `underlying_codes` ",
             "and `contributing_codes`.")
      }

    # Get codes from reference table if cause_name specified ----
      if (!is.null(cause_name)) {
        if (!is.character(cause_name) || length(cause_name) != 1) {
          stop("\n\U0001f47f `cause_name` must be a single character value.\n",
               "See `death_multicause()` for available options.")
        }

        # Make lower case
        cause_name <- tolower(cause_name)

        # Load reference table
        ref_table <- rads.data::icd10_multicause

        # Check if cause_name exists
        if (!cause_name %in% tolower(unique(ref_table$cause_name))) {
          stop("\n\U0001f47f '", cause_name, "' is not a valid cause_name. ",
               "Use `rads::death_multicause()` to see available options.")
        }

        # Extract codes
        underlying_codes <- ref_table[tolower(cause_name) == param_cause_name &
                                        underlying_contributing == "underlying",
                                      icd10,
                                      env = list(param_cause_name = I(cause_name))] # I() means use AsIs, it isn't a col name

        contributing_codes <- ref_table[tolower(cause_name) == param_cause_name &
                                          underlying_contributing == "contributing",
                                        icd10,
                                        env = list(param_cause_name = I(cause_name))]

        # Contributing logic (ANY / ALL) comes from the reference table
        ref_logic <- unique(ref_table[tolower(cause_name) == param_cause_name &
                                        underlying_contributing == "contributing",
                                      contributing_logic,
                                      env = list(param_cause_name = I(cause_name))])
        if (!missing(contributing_logic) && !identical(contributing_logic, ref_logic)) {
          warning("\n\u26A0\ufe0f The '", cause_name, "' definition uses contributing_logic = '", ref_logic,
                  "'.\nYour `contributing_logic` argument has been ignored.\n",
                  "If you want a different logic, set `cause_name = NULL` and specify your own codes.")
        }
        contributing_logic <- ref_logic

        # Set cause label
        cause_label <- unique(ref_table[tolower(cause_name) == param_cause_name,
                                        cause_name,
                                        env = list(param_cause_name = I(cause_name))])[1]
      } else {
        # Using custom codes - create a generic label
        cause_label <- "Custom multicause"
      }

    # "ANY" underlying cause ----
      # "ANY" means every underlying cause qualifies, so only the contributing
      # codes decide whether a death counts.
      #
      # using %in% (rather than ==) b/c it returns FALSE for NA codes instead of NA
      underlying_is_any <- toupper(trimws(underlying_codes)) %in% "ANY"

      if (any(underlying_is_any) && length(underlying_codes) > 1) {
        stop("\n\U0001f47f `underlying_codes = 'ANY'` accepts every underlying cause, so it cannot be ",
             "combined with other codes.\nUse either 'ANY' alone or specific ICD-10 codes.")
      }

      any_underlying <- any(underlying_is_any) # a single TRUE/FALSE used below

      # "ANY" contributing codes would ignore the contributing causes, which is an
      # underlying-only definition. Those are counted by death_other_count().
      if (any(toupper(trimws(contributing_codes)) %in% "ANY")) {
        stop("\n\U0001f47f 'ANY' is only allowed for `underlying_codes`, not `contributing_codes`.\n",
             "To count deaths by their underlying cause alone, use `death_other_count()` or `death_113_count()`.")
      }

    # Clean and validate ICD codes ----
      # Clean underlying ICD codes, unless they are "ANY", which is not an ICD-10 code
      if (!any_underlying) {
        underlying_codes <- death_icd10_clean(underlying_codes)
        underlying_codes <- underlying_codes[!is.na(underlying_codes)] # remove NA codes

        if (length(underlying_codes) == 0) {
          stop("\n\U0001f47f All underlying_codes became NA after cleaning with `death_icd10_clean()`.")
        }
      }

      # Clean contributing ICD codes
      contributing_codes <- death_icd10_clean(contributing_codes)
      contributing_codes <- contributing_codes[!is.na(contributing_codes)] # remove NA codes

      if (length(contributing_codes) == 0) {
        stop("\n\U0001f47f All contributing_codes became NA after cleaning with `death_icd10_clean()`.")
      }

    # icdcol ----
      # validated by death_validate_data()
      ph.data[, icd10_tempy := get(icdcol)]

    # contributing_cols ----
      # validated by death_validate_data()
      contributing_cols <- gsub("_$", "", contributing_cols)
      contrib_col_pattern <- paste0("^", contributing_cols, "_[0-9]+$")
      contrib_col_names <- grep(contrib_col_pattern, names(ph.data), value = TRUE)

      # Clean contributing causes columns in ph.data
      ph.data[, (contrib_col_names) := lapply(.SD, death_icd10_clean), .SDcols = contrib_col_names]

    # by ----
      if (!is.null(by)) {
        group_col_error <- setdiff(by, names(ph.data))
        if (length(group_col_error) > 0) {
          stop("\n\U0001f6d1 The following `by` values are not column names in `ph.data`: ",
               paste0(group_col_error, collapse = ', '), ".")
        }
      }

    # ypll_age ----
      if (!is.null(ypll_age)) {
        if (!is.numeric(ypll_age) ||
            !all(ypll_age == floor(ypll_age)) ||
            length(ypll_age) != 1 || ypll_age < 1 | ypll_age > 99) {
          stop("\n\U0001f47f `ypll_age` must be an integer between 1 and 99.")
        }

        ypll_col_name <- paste0("ypll_", ypll_age)
      }

    # death_age_col ----
      if (!is.null(death_age_col)) {
        if (!(death_age_col %in% names(ph.data))) {
          stop("\n\U0001f47f `death_age_col` must be the name of column that exists in `ph.data`.")
        }

        col_data <- unique(ph.data[[death_age_col]])
        if (!is.numeric(col_data) || !all(is.na(col_data) | col_data == floor(col_data), na.rm = TRUE)) {
          stop("\n\U0001f47f If `death_age_col` is specified, it must be a column of integers in `ph.data`.")
        }

        if (is.null(ypll_age)) {
          stop("\n\U0001f47f `death_age_col` should not be specified when `ypll_age` is NULL.")
        }
      }

      if (is.null(death_age_col) & !is.null(ypll_age)) {
        if ("age" %in% names(ph.data)) {
          death_age_col <- 'age'
          message("\U0001F4E3 \nYou requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                  "\nThe function found and used a column named `age` for the YPLL calculation. If this was not",
                  "\nyour intention, please specify the correct column with the decedent's age with the",
                  "\n`death_age_col` argument.")
        } else if ("chi_age" %in% names(ph.data)) {
          death_age_col <- 'chi_age'
          message("\U0001F4E3 \nYou requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                  "\nThe function found and used a column named `chi_age` for the YPLL calculation. If this was not",
                  "\nyour intention, please specify the correct column with the decedent's age with the",
                  "\n`death_age_col` argument.")
        } else {
          stop(paste0("\n\U0001f47f You requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                      "\nThe function attempted to use a column named `age` or `chi_age`, but neither was found.",
                      "\nTo calculate YPLL, please set death_age_col to the name of the column with the age at death."))
        }
      }

  # Identify deaths meeting criteria ----
    # Check underlying cause
    if (any_underlying) {
      # "ANY" accepts every underlying cause, so every death moves on to the contributing check
      ph.data[, meets_criteria := TRUE]
    } else {
      ph.data[, meets_criteria := icd10_tempy %in% underlying_codes]
    }

    # Check contributing causes (made my brain hurt, but it works!)
    if (contributing_logic == "ANY") {
      # ANY logic - at least one contributing code must be present
      ph.data[meets_criteria == TRUE,
              meets_criteria := Reduce(`|`, lapply(.SD, function(x) x %in% contributing_codes)),
              .SDcols = contrib_col_names]
    }

    if (contributing_logic == "ALL") {
      # For each contributing code, check if it appears in any contributing columns
      # If it does, it continues to `meet_criteria`.
      # If it doesn't, it is removed from further comparisons
      for(code in contributing_codes) {
        code_present <- ph.data[meets_criteria == TRUE,
                                Reduce(`|`, lapply(.SD, function(x) x %in% code)),
                                .SDcols = contrib_col_names]
        ph.data[meets_criteria == TRUE, meets_criteria := meets_criteria & code_present]
      }
    }

  # Calculate YPLL if needed ----
    if (!is.null(ypll_age)) {
      ph.data[, (ypll_col_name) := data.table::fifelse(get(death_age_col) < ypll_age,
                                           ypll_age - get(death_age_col),
                                           0)]
    }

  # Create summary of death and ypll counts ----
    if (is.null(ypll_age)) {
      # All causes
      all_causes <- ph.data[, list(cause.of.death = "All causes",
                                deaths = .N), by = by]

      # Specific multicause
      specific_cause <- ph.data[meets_criteria == TRUE,
                                list(cause.of.death = cause_label,
                                  deaths = .N), by = by]
    } else {
      # All causes with YPLL
      all_causes <- ph.data[, list(cause.of.death = "All causes",
                                deaths = .N,
                                temp_ypll = sum(get(ypll_col_name), na.rm = TRUE)),
                            by = by]

      # Specific multicause with YPLL
      specific_cause <- ph.data[meets_criteria == TRUE,
                                list(cause.of.death = cause_label,
                                  deaths = .N,
                                  temp_ypll = sum(get(ypll_col_name), na.rm = TRUE)),
                                by = by]

      # Rename YPLL column
      data.table::setnames(all_causes, "temp_ypll", ypll_col_name)
      data.table::setnames(specific_cause, "temp_ypll", ypll_col_name)
    }

    # Combine results
    result <- rbind(all_causes, specific_cause)

  # Create rows for zero values ----
    # Select columns to use for combination
    cols_to_use <- setdiff(names(result), c('deaths', grep('^ypll_', names(result), value = TRUE)))

    # Create list of unique values for each selected column
    unique_col_vals <- lapply(cols_to_use, function(col) unique(result[[col]]))
    names(unique_col_vals) <- cols_to_use

    # Use CJ to create all combinations
    template_xyz <- do.call(data.table::CJ, unique_col_vals)

    # Merge actual values onto template
    result <- merge(template_xyz,
                    result,
                    all.x = TRUE,
                    all.y = TRUE)

    # Fill deaths with zeros
    result[is.na(deaths), deaths := 0]

    # Fill ypll with zeros if needed
    if (!is.null(ypll_age)) {
      ypll_name <- grep('^ypll_[0-9]', names(result), value = TRUE)
      result[is.na(get(ypll_name)), (ypll_name) := 0]
    }

  # Sort columns and rows ----
    if (!is.null(ypll_age)) {
      data.table::setcolorder(result, c("cause.of.death", "deaths", ypll_name))
      sort_cols <- c("cause.of.death", setdiff(names(result),
                                               c("deaths", "cause.of.death", ypll_name)))
    } else {
      data.table::setcolorder(result, c("cause.of.death", "deaths"))
      sort_cols <- c("cause.of.death", setdiff(names(result),
                                               c("deaths", "cause.of.death")))
    }
    data.table::setorderv(result, sort_cols)

  # Return result ----
    return(result)
}


# death_other() ----
#' View "Other" Causes of Death available in RADS
#'
#' @description
#' Function to view the "Other" causes of death that are available in RADS (via
#' [rads.data](https://github.com/PHSKC-APDE/rads.data)) and the ICD-10 codes
#' that define them. These are causes of death that are NOT available as single
#' causes in the NCHS 113 Causes of Death (see [death_113_count()]) or the CDC
#' death injury matrix (see [death_injury_matrix_count()]).
#'
#' @details
#' The `icd10` column summarizes the ICD-10 codes and code ranges for each cause:
#' - **CDC** and **CDC 113 COD** causes show the codes as the CDC wrote them.
#' - **DOH** causes list most codes one at a time in the original DOH definitions.
#'   For readability, rads.data groups them into ranges (e.g., `K70.0-K70.4`) and
#'   shows a complete set of subcodes as the 3-character code (e.g., `F10`).
#'
#' **What `source == "CDC 113 COD"` means:** these causes are **not** among the
#' causes in [death_113()] and are not returned by [death_113_count()]. They
#' combine detailed causes from [death_113()] into one broader group, e.g.,
#' `"Influenza/pneumonia"` = `"Influenza"` + `"Pneumonia"`. The combined codes
#' match the broader NCHS group that contains those detailed causes (e.g.,
#' "Influenza and pneumonia (J09-J18)"), which [death_113_count()] would
#' otherwise report as separate rows. `"Cancer"` and `"Heart disease"` (source
#' `"CDC"`) are broad groups in the same way.
#'
#' A 3-character code includes all of its 4-character subcodes (e.g., `X40`
#' includes `X400` through `X409`) and `F11.1` is the same as `F111`. For the full
#' list of 4-character codes, see `rads.data::icd_other_causes_of_death`.
#'
#' Use the names in `cause.of.death` for the `cause` argument of
#' [death_other_count()], e.g., `cause = death_other()$cause.of.death` for all causes.
#'
#' Every cause here is matched against the **underlying** cause of death only.
#' Causes that also need the contributing causes are in [death_multicause()].
#'
#' **Four WA DOH causes were removed in rads.data v1.0.29.** Asking
#' [death_other_count()] for one of them gives an error naming its replacement:
#' - `CO_Death`: carbon monoxide deaths are identified by T58 in a contributing
#'   cause field. Use `death_multicause_count(cause_name = "Carbon Monoxide")`.
#' - `Opioid_Death`: opioid deaths are identified by T40 codes in a contributing
#'   cause field. Use `death_multicause_count(cause_name = "Opioid")`.
#' - `HeatStress_Death`: the DOH definition needs T67 or X30 anywhere on the
#'   record, between May 1 and September 30, and excludes W92. There is no
#'   replacement.
#' - `Drug_Death`: it had the same codes as `"Drug-induced"`. Use
#'   `death_other_count(cause = "Drug-induced")`.
#'
#' @note
#' This function does not take any arguments
#'
#' @source
#' `rads.data::icd_other_causes_of_death_display`
#'
#' @references
#' `?rads.data::icd_other_causes_of_death_display`
#'
#' @seealso
#' - [death_other_count()] for using this information to count 'Other' causes of death
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#'
#' @return
#' A data.table with one row per cause (sorted by cause name) and three columns:
#' `cause.of.death` (name of the cause), `icd10` (the ICD-10 codes and code
#' ranges that define the cause), and `source` (where the definition came from:
#' `"CDC"`, `"DOH"`, or `"CDC 113 COD"`).
#'
#' @export
#'
#' @name death_other
#'
#' @examples
#' # Save and view table as a data.table named 'blah'
#' blah <- death_other()
#' print(blah)
#'
#' # Names of all available causes, e.g., for death_other_count(cause = ...)
#' death_other()$cause.of.death
#'
death_other <- function(){
  # The display table has one row per cause (the long table has one row per ICD-10 code)
  other_ref <- rads.data::icd_other_causes_of_death_display[, list(cause.of.death, icd10, source)]

  data.table::setorderv(other_ref, "cause.of.death")

  return(other_ref)
}

# death_other_count() ----
#' Summarize "Other" causes of deaths
#'
#' @description
#' Generate death counts for causes of death that are **NOT** included in the NCHS
#' 113 Causes of death (see `?death_113_count`) or the CDC death injury
#' matrix (see `?death_injury_matrix_count`).
#'
#' Needs line-level death data with a properly formatted ICD10 column.
#'
#' Use the `cause` argument to specify the cause(s) for which you desire to
#' obtain death counts.
#'
#' @details
#' None
#'
#' @param ph.data a data.table or data.frame. Must contain death data structured
#' with one person per row and with at least one column of ICD10 death codes.
#'
#' **Note:** `ph.data` and `icdcol` are validated by [death_validate_data()]
#'
#' @param  cause a character vector specifying the complete or partial
#' keyword for the cause of death of interest. It is not case sensitive and you
#' can specify it in two ways: 1) `cause = c('induce', 'overdose')` or 2)
#' `cause = c("induce|overdose")`.
#'
#' The available causes are in the `cause.of.death` column of [death_other()].
#' To count all of them, use `cause = death_other()$cause.of.death`.
#'
#' @param icdcol a character vector of length one that specifies the name of the
#' column in ph.data that contains the ICD10 death codes of interest.
#'
#' The default is `underlying_cod_code`, which is found in properly
#' formatted death data structured like `rads.data::synthetic_death`.
#'
#' @param by a character vector of indeterminate length. This is used to
#' specify all the variables by which you want to group (a.k.a. stratify) the
#' results. For example, if you specified `by = c('sex',
#' 'race_6')`, the results would be stratified by each combination of sex
#' and race.
#'
#' The default is `by = NULL`
#'
#' @param ypll_age an optional numeric vector of length 1. When specified, it
#' should be the age (an integer) used for **Years of Potential Life Lost** (YPLL)
#' calculations. Valid values are between 1 & 99 (inclusive), though 65 and 85 are the most
#' common. For example, `ypll_age = 65` would sum the total number of years
#' that could have been lived had everyone in the data lived to at least 65.
#' Note that this function returns the total number of YPLL. Additional
#' processing is necessary to calculate rates per 100,000.
#'
#' The default is `ypll_age = NULL`, which will skip YPLL calculations.
#'
#' @param death_age_col an optional character vector of length one that specifies
#' the name of the column in ph.data with the decedents' age at death
#' in years. It is only needed if `ypll_age` is
#' specified AND if ph.data lacks columns named `date_of_birth` and
#' `date_of_death` that are of class `"Date"`. If the latter two
#' columns exist, the code calculates the age at death for you.
#'
#' The default is `death_age_col = NULL`.
#'
#' @seealso
#' - [death_other()] for viewing available 'Other' cause of death definitions
#' - [rads.data::synthetic_death] for properly formatted synthetic death data
#' - [death_icd10_clean()] for preparing ICD-10 codes for use with all rads death functions
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#' - [age_standardize()] for calculating age standardized rates
#' - [complete_counts()] for adding zero-count rows for values that never appear in ph.data (e.g., ages with no deaths). This function only adds zero-count rows for values that appear in ph.data.
#' - [death_113_count()] for generating CDC NCHS 113 leading causes of death counts
#' - [death_130_count()] for generating CDC NCHS 130 causes of infant death counts
#' - [death_injury_matrix_count()] for generating injury matrix counts
#' - [death_multicause_count()] for generating counts of deaths defined by BOTH underlying & contributing causes
#'
#' @return
#' Generates a table with two columns: `cause.of.death` and `deaths`.
#' If `ypll_age` is specified, a `ypll_##` column will also be added to the
#' table. Columns in the `by` argument will also be returned.
#'
#'
#' @export
#'
#' @name death_other_count
#'
#' @examples
#' # example 1: death count only
#' deathDT <- rads.data::synthetic_death
#'
#' eg1 <- death_other_count(ph.data = deathDT,
#'                        cause = "dose|induce",
#'                        icdcol = "underlying_cod_code",
#'                        ypll_age = NULL,
#'                        death_age_col = NULL)
#' head(eg1)
#'
#' # example 2: with YPLL calculation
#' eg2 <- death_other_count(ph.data = deathDT,
#'                        cause = "dose|induce",
#'                        icdcol = "underlying_cod_code",
#'                        ypll_age = 65,
#'                        death_age_col = "age")
#' head(eg2)
#'
death_other_count <- function(ph.data,
                              cause,
                              icdcol = "underlying_cod_code",
                              by = NULL,
                              ypll_age = NULL,
                              death_age_col = NULL){
  # Check arguments ----
    # ph.data ----
      death_validate_data(ph.data = ph.data,
                          icdcol = icdcol,
                          verbose = FALSE)

      ph.data <- data.table::copy(ph.data)

    # cause ----
      if(missing(cause)){
        stop("\n\U0001f47f `cause` cannot be missing. Please specify the `cause = XXX` argument and submit again")
      }
      if(is.data.frame(cause)){
        stop("\n\U0001f47f `cause` must be a character vector, not a table.",
             "\ndeath_other() now returns a table. To select all causes, use `cause = death_other()$cause.of.death`.")
      }
      if(isFALSE(is.character(cause))){
        stop("\n\U0001f47f `cause` must be a character vector with whole or partial keywords for the cause of death of interest.")
      }
      # Causes removed in rads.data v1.0.29 ----
      # Point old code to the replacement instead of the generic 'filtered out' error below.
      removed_causes <- c(
        CO_Death = paste0("Carbon monoxide deaths are identified by T58 in a contributing cause field, not by the underlying cause.\n",
                          "Use `death_multicause_count(cause_name = 'Carbon Monoxide')` instead. ",
                          "See `death_multicause()` for the definitions split by intent."),
        Opioid_Death = paste0("Opioid deaths are identified by opioid codes (T40) in a contributing cause field.\n",
                              "Use `death_multicause_count(cause_name = 'Opioid')` instead."),
        HeatStress_Death = paste0("Heat stress deaths need T67 or X30 anywhere on the record, which this function cannot check.\n",
                                  "There is no replacement."),
        Drug_Death = paste0("It had the same codes as the CDC's Drug-induced' (its extra T40 codes are never an underlying cause).\n",
                            "Use `cause = 'Drug-induced'` instead.")
      )
      available_causes <- unique(rads.data::icd_other_causes_of_death$cause.of.death)

      # Match each `cause` element the same way it is matched to the available causes below
      for(each_cause in cause){
        hit_removed <- grep(each_cause, names(removed_causes), value = TRUE, ignore.case = TRUE)
        if(length(hit_removed) == 0) next # nothing removed matches this element

        removed_msg <- paste0("`", hit_removed, "` is no longer available in `death_other_count()`. ",
                              removed_causes[hit_removed], collapse = "\n\n")

        if(any(grepl(each_cause, available_causes, ignore.case = TRUE))){
          # e.g., 'drug' matches the removed 'Drug_Death' AND the available 'Drug-induced', so continue
          warning("\n\u26A0\ufe0f ", removed_msg)
        } else {
          # e.g., 'CO_Death' or 'opioid' would otherwise match nothing
          stop("\n\U0001f47f ", removed_msg)
        }
      }

    # icdcol ----
      # validated by death_validate_data()
      ph.data[, icd10_tempy := get(icdcol)]

    # by ----
      if (!is.null(by)) {
        group_col_error <- setdiff(by, names(ph.data))
        if (length(group_col_error) > 0) {
          stop(
            paste0(
              "\U0001f6d1 The following `by` values are not column names in `ph.data`: ",
              paste0(group_col_error, collapse = ', '),
              "."
            )
          )
        }
      }

    # ypll_age ----
      if (!is.null(ypll_age)) {
        if (!is.numeric(ypll_age) ||
            !all(ypll_age == floor(ypll_age)) ||
            length(ypll_age) != 1 || ypll_age < 1 | ypll_age > 99) {
          stop("\n\U0001f47f `ypll_age` must be an integer between 1 and 99.")
        }

        ypll_col_name <- paste0("ypll_", ypll_age)
      }

    # death_age_col ----
      if (!is.null(death_age_col)) {
        if (!(death_age_col %in% names(ph.data))) {
          stop("\n\U0001f47f `death_age_col` must be the name of column that exists in `ph.data`.")
        }
        col_data <- ph.data[[death_age_col]]
        if (!is.numeric(col_data) || !all(is.na(col_data) | col_data == floor(col_data), na.rm = TRUE)) {
          stop("\n\U0001f47f If `death_age_col` is specified, it must be a column of integers in `ph.data`.")
        }
        if (is.null(ypll_age)) {
          stop("\n\U0001f47f `death_age_col` should not be specified when `ypll_age` is NULL.")
        }
      }

      if (is.null(death_age_col) & !is.null(ypll_age)) {
        if ("age" %in% names(ph.data)) {
          death_age_col <- 'age'
          message("\U0001F4E3 \nYou requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                  "\nThe function found and used a column named `age` for the YPLL calculation. If this was not",
                  "\nyour intention, please specify the correct column with the decedent's age with the",
                  "\n`death_age_col` argument.")
        } else if ("chi_age" %in% names(ph.data)) {
          death_age_col <- 'chi_age'
          message("\U0001F4E3 \nYou requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                  "\nThe function found and used a column named `chi_age` for the YPLL calculation. If this was not",
                  "\nyour intention, please specify the correct column with the decedent's age with the",
                  "\n`death_age_col` argument.")
        } else {
          stop(paste0("\n\U0001f47f You requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                      "\nThe function attempted to use a column named `age` or `chi_age`, but neither was found.",
                      "\nTo calculate YPLL, please set death_age_col to the name of the column with the age at death."))
        }
      }

  # Identify cause(s) of interest ----
    if (!is.null(cause)) {
      other_death_causes <- unique(rads.data::icd_other_causes_of_death$cause.of.death)

      # Create a pattern by joining all cause values with "|"
      pattern <- paste(cause, collapse = "|")

      # Use grep with the combined pattern
      x_cause <- unique(grep(pattern, other_death_causes, value = TRUE, ignore.case = TRUE))
    }

    if(!(is.null(cause)) & length(x_cause) == 0){
      stop("\n\U0001f47f Your `cause` value (", cause, ") has filtered out all of the available causes of death.",
           "\nPlease enter a new keyword or keywords and try again.",
           "\nTo view all available causes of death, type the following in your console: death_other()$cause.of.death")
      }

  # Count deaths for each cause of death ----
    # prep cause of death reference table ----
      # get reference table from rads.data
      x_reftable <- rads.data::icd_other_causes_of_death[, list(cause.of.death, icd10)]

      # subset for cause of death
      if(!(is.null(cause))){
        x_reftable <- x_reftable[cause.of.death %in% x_cause] # limit to named causes of death from arguments
      }

    # calculate YPLL line level if needed ----
    if(!(is.null(ypll_age))){
      ph.data[, c(ypll_col_name) := data.table::fifelse(get(death_age_col) < ypll_age,
                                            ypll_age - get(death_age_col),
                                            0)]
      ph.data[, c(death_age_col) := NULL]
    }

    # merge reference table onto death data ----
    # can't do a simple merge because some causes are sub-categories of others,
    # e.g., drug-overdose is a subset of drug-induced
      unique_cod <- unique(x_reftable$cause.of.death)

      x_combo <- data.table::rbindlist(
        lapply(unique_cod, function(each.cod) {
          ph.data[x_reftable[cause.of.death == each.cod], # data.table join faster alternative to merge
                  on = list(icd10_tempy = icd10),
                  nomatch = 0]
        })
      )

      x_combo[, (icdcol) := NULL]

    # calculate death count ----
    if(is.null(ypll_age)){
      x_all <- ph.data[, list(cause.of.death = "All causes", deaths = .N),
                             by = by]

      x_combo <- x_combo[, list(deaths = .N), by = c("cause.of.death", by)]

      x_combo <- rbind(x_all, x_combo)
    } else {
      # create summary table of YPLL ----
      # all deaths
      x_all <- ph.data[, list(cause.of.death = "All causes",
                                 deaths = .N,
                                 temp_ypll = sum(get(ypll_col_name), na.rm = TRUE)),
                             by = by]

      # NCHS causes of death
      x_combo <- x_combo[, list(deaths = .N,
                                   temp_ypll = sum(get(ypll_col_name), na.rm = TRUE)),
                               by = c('cause.of.death', by)]

      # combine all_deaths + NCHS_113
      x_combo <- rbind(x_all, x_combo)
      rm(list = c("x_all"))
      data.table::setnames(x_combo, "temp_ypll", ypll_col_name)
    }

  # Tidy ----
    # Create rows for zero values (otherwise rows would simply be missing) ----
      # Select columns to use for combination
        cols_to_use <- setdiff(names(x_combo), c('deaths', grep('^ypll_', names(x_combo), value = T)))

      # Create list of unique values for each selected column
        unique_col_vals <- lapply(cols_to_use, function(col) unique(x_combo[[col]]))

      # Create names for the list
        names(unique_col_vals) <- cols_to_use

      # Use CJ to create all combinations
        template_xyz <- do.call(data.table::CJ, unique_col_vals)

      # merge actual values onto template_xyz
        x_combo <- merge(template_xyz,
                         x_combo,
                         all.x = TRUE, # to ensure every combination of categorical vars are available
                         all.y = TRUE) # could also be FALSE because, by definition, all values of y are in X

      # Fill deaths with zeros
        x_combo[is.na(deaths), deaths := 0]

      # Ensure ALL combinations of by variables are present
        if (!is.null(by)) {
          # Create template from ALL combinations in original data
          unique_col_vals <- lapply(by, function(col) unique(ph.data[[col]]))
          names(unique_col_vals) <- by

          # Add the cause.of.death column
          unique_col_vals[["cause.of.death"]] <- unique(x_combo$cause.of.death)

          # Create full template
          full_template <- do.call(data.table::CJ, unique_col_vals)

          # Merge with existing data
          x_combo <- merge(full_template, x_combo, all.x = TRUE, all.y = TRUE)

          # Fill missing values
          x_combo[is.na(deaths), deaths := 0]
          if(!is.null(ypll_age)){
            ypll_name = grep('^ypll_[0-9]', names(x_combo), value = T)
            x_combo[is.na(get(ypll_name)), paste0(ypll_name) := 0]
          }
        }

      # Fill ypll_## with zeros if needed
        if(!is.null(ypll_age)){
          ypll_name = grep('^ypll_[0-9]', names(x_combo), value = T)
          x_combo[is.na(get(ypll_name)), paste0(ypll_name) := 0]
        }

    # Sort columns and rows ----
      if(!is.null(ypll_age)){
        data.table::setcolorder(x_combo, c("cause.of.death", "deaths", ypll_name))
        data.table::setorderv(x_combo, c('cause.of.death', setdiff(names(x_combo), c("deaths", 'cause.of.death', ypll_name)) ))
      } else{
        data.table::setorderv(x_combo, c('cause.of.death', setdiff(names(x_combo), c("deaths", 'cause.of.death')) ))
        data.table::setcolorder(x_combo, c("cause.of.death", "deaths"))
      }

  # Return data ----
  return(x_combo)
}

# death_rankable() ----
#' View the NCHS 52 rankable causes of death
#'
#' @description
#' Function to view the 52 causes of death that the National Center for Health
#' Statistics (NCHS) designates as eligible to be ranked as leading causes of death.
#'
#' Generates a table with the name of each rankable cause (`cause.of.death`), a
#' shorter public-facing name (`alias`), a high-level grouping (`cause_category`),
#' and the ICD-10 codes that define it (`icd10`). Use it to find the cause names to
#' give as the `cause` argument in [death_rankable_count()].
#'
#' @details
#' **The 52 rankable causes are related to, but are not a strict subset of, the 113
#' causes in [death_113()].**
#' - Many rankable causes are headings that combine several of the 113 causes. For
#'   example, "Malignant neoplasms" combines causeids 18-40 and "Diseases of heart"
#'   combines causeids 49-59.
#' - Two rankable causes are carved out of a 113 cause. "Enterocolitis due to
#'   Clostridium difficile" (A04.7) is also within causeid 3 and "COVID-19" (U07.1)
#'   is also within causeid 17 in the CDC list.
#'
#' Consequently, an ICD-10 code can belong to one rankable cause and to one of the 113
#' causes at the same time, and the two lists should not be mixed up.
#'
#' **The CDC does not assign cause ids to the 52 rankable causes**, so this table
#' intentionally has no `causeid` column. The causes are identified by name.
#'
#' The rankable causes do not cover all deaths (e.g., "Other and unspecified
#' infectious and parasitic diseases" is not rankable), and the list has changed over
#' time. This function uses the list defined in the 2020 edition of the NCHS manual
#' (Table B), which includes "Enterocolitis due to Clostridium difficile" (added in
#' 2006) and "COVID-19" (added in 2020).
#'
#' The `icd10` column shows the codes as the CDC presents them. A 3-character code
#' includes all of its 4-character subcodes (e.g., `X60` includes `X600` through
#' `X609`) and `A04.7` is the same as `A047`. A leading `*` marks codes that the CDC
#' flags for terrorism-related causes. For the full list of 4-character codes, see
#' `rads.data::icd_nchs52rankable`.
#'
#' The `alias` and `cause_category` columns are APDE additions, not part of the
#' NCHS manual. `alias` is a shorter name suited to public-facing products (e.g.,
#' "Cancer" for "Malignant neoplasms"). `cause_category` is one of 'Chronic
#' disease', 'Infectious disease', 'Injury/violence', or 'Other'. Use
#' `death_rankable_count(..., use_alias = TRUE)` to get counts labeled with them.
#'
#' @note
#' This function does not take any arguments
#'
#' @source
#' `rads.data::icd_nchs52rankable_raw`
#'
#' @references
#' <https://www.cdc.gov/nchs/data/dvs/Part9InstructionManual2020-508.pdf> &
#' <https://www.cdc.gov/nchs/data/nvsr/nvsr74/nvsr74-10.pdf>
#'
#' @seealso
#' - [death_rankable_count()] for using this information to count the NCHS 52 rankable causes of death
#' - [death_113()] for the NCHS 113 selected causes of death
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#'
#' @return
#' A data.table with 52 rows (sorted by cause name) and four columns:
#' `cause.of.death` (name as in the NCHS manual), `alias` (shorter public-facing
#' name), `cause_category` (high-level grouping), and `icd10` (the ICD-10 codes
#' and code ranges that define the cause).
#'
#' @export
#'
#' @name death_rankable
#'
#' @examples
#' # Save and view table as a data.table named 'blah'
#' blah <- death_rankable()
#' print(blah)
#'
death_rankable <- function(){
  # Start with the raw table because it has one row per cause (the long table has one row per ICD-10 code)
  rankable_ref <- data.table::copy(rads.data::icd_nchs52rankable_raw)

  # Use only the 2020 edition of the list (matches death_rankable_count(), see death_xxx_count())
  rankable_ref <- rankable_ref[version == "2020", list(cause.of.death, alias, cause_category, icd10)]

  data.table::setorderv(rankable_ref, "cause.of.death")

  return(rankable_ref)
}

# death_rankable_count() ----
#' Summarize NCHS 52 rankable causes of death
#'
#' @description
#' Generate death counts for the 52 causes of death that the National Center for
#' Health Statistics (NCHS) designates as eligible to be ranked as leading causes
#' of death. Needs line-level death data with a properly formatted ICD10 column.
#'
#' This function **counts** deaths. It does not rank the causes. To rank them,
#' obtain population denominators, calculate rates (e.g., with [age_standardize()]),
#' and sort the results.
#'
#' It automatically returns the total deaths ("All causes") in addition to the
#' causes of death you select.
#'
#' See [death_rankable()] for the names and definitions of the 52 causes.
#'
#' @details
#' **The 52 rankable causes are related to, but are not a strict subset of, the 113
#' causes in [death_113()].** Many rankable causes are headings that combine several
#' of the 113 causes (e.g., "Malignant neoplasms" combines causeids 18-40), and two
#' are carved out of a 113 cause: "Enterocolitis due to Clostridium difficile"
#' (A04.7, which is also within causeid 3) and "COVID-19" (U07.1, which is also
#' within causeid 17 in the CDC list). This is why the function is separate from
#' [death_113_count()], and why results from the two functions should not be added
#' together or mixed up.
#'
#' **The CDC does not assign cause ids to the 52 rankable causes**, so, unlike
#' [death_113_count()], this function has no `causeids` argument and does not return
#' a `causeid` column. Select causes by name with the `cause` argument.
#'
#' The rankable causes do not overlap each other, but they also do not cover all
#' deaths, so they will not add up to "All causes". The function uses the list defined
#' in the 2020 edition of the NCHS manual (Table B).
#'
#' @param ph.data a data.table or data.frame. Must contain death data structured
#' with one person per row and with at least one column of ICD10 death codes.
#'
#' @param cause an OPTIONAL character vector specifying the complete or partial
#' name of the cause(s) of death of interest. It is not case sensitive and you
#' can specify it in two ways: 1) `cause = c('heart', 'liver')` or 2)
#' `cause = c("heart|liver")`. Use [death_rankable()] to see the cause names.
#'
#' When `use_alias = TRUE`, `cause` matches either the NCHS name or the alias,
#' e.g., `cause = "stroke"` selects "Cerebrovascular diseases".
#'
#' The default is `NULL`, i.e., the function will count all 52 rankable causes.
#'
#' @param icdcol a character vector of length one that specifies the name of the
#' column in ph.data that contains the ICD10 death codes of interest.
#'
#' The default is `underlying_cod_code`, which is found in properly
#' formatted death data structured like `rads.data::synthetic_death`.
#'
#' @param by a character vector of indeterminate length. This is used to
#' specify all the variables by which you want to group (a.k.a. stratify) the
#' results. For example, if you specified `by = c('sex',
#' 'race_6')`, the results would be stratified by each combination of sex
#' and race.
#'
#' The default is `by = NULL`
#'
#' @param ypll_age an optional numeric vector of length 1. When specified, it
#' should be the age (an integer) used for **Years of Potential Life Lost** (YPLL)
#' calculations. Valid values are between 1 & 99 (inclusive), though 65 and 85 are the most
#' common. For example, `ypll_age = 65` would sum the total number of years
#' that could have been lived had everyone in the data lived to at least 65.
#' Note that this function returns the total number of YPLL. Additional
#' processing is necessary to calculate rates per 100,000.
#'
#' The default is `ypll_age = NULL`, which will skip YPLL calculations.
#'
#' @param death_age_col an optional character vector of length one that specifies
#' the name of the column in ph.data with the decedents' age at death
#' in years. It is only needed if `ypll_age` is
#' specified AND if ph.data lacks a column named `age` or `chi_age`.
#'
#' The default is `death_age_col = NULL`.
#'
#' @param use_alias a logical vector of length one. When `TRUE`, the
#' `cause.of.death` column holds the shorter public-facing alias (e.g., "Cancer"
#' instead of "Malignant neoplasms") and a `cause_category` column is added (e.g.,
#' "Chronic disease"). The counts are identical either way. See [death_rankable()]
#' for the aliases and categories.
#'
#' The default is `use_alias = FALSE`, which returns the names used by NCHS.
#'
#' @param ... not used. It exists only so that a `causeids` argument, which other
#' death functions have, produces an explanation instead of a generic error.
#'
#' @references
#' <https://www.cdc.gov/nchs/data/dvs/Part9InstructionManual2020-508.pdf> &
#' <https://www.cdc.gov/nchs/data/nvsr/nvsr74/nvsr74-10.pdf>
#'
#' @seealso
#' - [death_rankable()] for viewing the NCHS 52 rankable causes of death
#' - [death_113_count()] for generating CDC NCHS 113 selected causes of death counts
#' - [rads.data::synthetic_death] for properly formatted synthetic death data
#' - [death_icd10_clean()] for preparing ICD-10 codes for use with all rads death functions
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#' - [age_standardize()] for calculating age standardized rates
#' - [complete_counts()] for adding zero-count rows for values that never appear in ph.data (e.g., ages with no deaths). This function only adds zero-count rows for values that appear in ph.data.
#'
#' @return
#' Generates a table, sorted by cause name, with two columns, `cause.of.death`
#' and `deaths`. If `ypll_age` is specified, a `ypll_##` column
#' will also be added to the table. Columns in the `by`
#' argument will also be returned.
#'
#' If `use_alias = TRUE`, `cause.of.death` holds the alias, a `cause_category`
#' column follows it, and the rows are sorted by the alias.
#'
#' There is no `causeid` column because the CDC does not assign ids to the 52
#' rankable causes.
#'
#' By default, it will count all 52 rankable causes of death and also return
#' "All causes". You can specify which causes of death you want to assess using
#' the `cause` argument.
#'
#' Like [death_113_count()], a cause that has **no** deaths anywhere in `ph.data`
#' is not returned, so you may get fewer than 52 causes. A cause that has deaths
#' in some `by` groups but not others is returned with `deaths = 0` for the
#' groups without deaths.
#'
#' @note
#' Calls upon `rads::death_xxx_count`.
#'
#' @export
#'
#' @name death_rankable_count
#'
#' @examples
#' # example 1: all 52 rankable causes, death count only
#' deathDT <- rads.data::synthetic_death
#'
#' eg1 <- death_rankable_count(ph.data = deathDT,
#'                             icdcol = "underlying_cod_code")
#' head(eg1)
#'
#' # example 2: selected causes, with YPLL calculation
#' eg2 <- death_rankable_count(ph.data = deathDT,
#'                             cause = "heart|cerebrovascular",
#'                             icdcol = "underlying_cod_code",
#'                             ypll_age = 65,
#'                             death_age_col = "age")
#' head(eg2)
#'
#' # example 3: public-facing aliases and categories, selected by alias
#' eg3 <- death_rankable_count(ph.data = deathDT,
#'                             cause = "cancer|stroke",
#'                             icdcol = "underlying_cod_code",
#'                             use_alias = TRUE)
#' head(eg3)
#'
death_rankable_count <- function(ph.data,
                                 cause = NULL,
                                 icdcol = "underlying_cod_code",
                                 by = NULL,
                                 ypll_age = NULL,
                                 death_age_col = NULL,
                                 use_alias = FALSE,
                                 ...){

  # Check for arguments that do not exist in this function ----
    # death_xxx_count() has the specific message about not using `causeids` with
    # death_rankable_count so this is a generic rejection of additional arguments,
    # allowing `causeids` to pass through to the more specific message in death_xxx_count()
    extra_args <- list(...)
    if (length(extra_args) > 0 && !identical(names(extra_args), "causeids")) {
      extra_names <- names(extra_args)
      if (is.null(extra_names)) extra_names <- rep("", length(extra_args)) # names() is NULL when none are named
      stop("\n\U0001f47f Unused argument(s) in `death_rankable_count()`: ",
           paste(ifelse(extra_names == "", "<unnamed>", extra_names), collapse = ", "), ".")
    }

  # Validate use_alias ----
    if (!is.logical(use_alias) || length(use_alias) != 1 || is.na(use_alias)) {
      stop("\n\U0001f47f `use_alias` must be a single logical value (TRUE or FALSE).")
    }

  # Translate `cause` keywords when use_alias = TRUE ----
    # death_xxx_count() only matches keywords against the NCHS names. With aliases on,
    # users will naturally type alias keywords (e.g., "stroke", "cancer"), so find the
    # causes whose NCHS name OR alias matches, and hand death_xxx_count() an exact,
    # regex-escaped pattern for each matching NCHS name.
    if (use_alias) {
      rankable_ref <- death_rankable()

      if (!is.null(cause)) {
        matched <- unique(unlist(lapply(cause, function(i) {
          rankable_ref$cause.of.death[grepl(i, rankable_ref$cause.of.death, ignore.case = TRUE) |
                                        grepl(i, rankable_ref$alias, ignore.case = TRUE)]
        })))

        if (length(matched) == 0) {
          stop("\n\U0001f47f Your `cause` value(s) filtered out all available causes of death.\nPlease refer to rads::death_rankable() for valid keywords and try again.")
        }

        # escape regex special characters, e.g., the parentheses in "Assault (homicide)"
        cause <- paste0("^", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", matched), "$") # ugly, but it works!
      }
    }

  # use the generalized function death_xxx_count() ----
  rankable_countz <- death_xxx_count(ph.data = ph.data,
                                     causeids = extra_args[["causeids"]],
                                     cause = cause,
                                     icdcol = icdcol,
                                     by = by,
                                     ypll_age = ypll_age,
                                     death_age_col = death_age_col,
                                     nchsnum = 52)

  # Swap in aliases and add cause_category ----
    # The counts are already final, so this is just relabeling. "All causes" has no
    # alias, so it keeps its name and gets cause_category = NA.
    if (use_alias) {
      rankable_countz <- merge(rankable_countz,
                               rankable_ref[, list(cause.of.death, alias, cause_category)],
                               by = "cause.of.death",
                               all.x = TRUE) # keep "All causes", which has no alias
      rankable_countz[cause.of.death == "All causes", alias := "All causes"]
      rankable_countz[, cause.of.death := NULL]
      data.table::setnames(rankable_countz, "alias", "cause.of.death")
      data.table::setcolorder(rankable_countz, c("cause.of.death", "cause_category"))
      data.table::setorderv(rankable_countz, c("cause.of.death", by)) # same sort as death_xxx_count()
    }

  return(rankable_countz)
}

# death_validate_data() ----
#' Validate and prepare death data for use with rads death functions
#'
#' @description
#' Validates that a dataset meets the requirements for use with
#' [death_113_count()], [death_130_count()], [death_injury_matrix_count()],
#' [death_other_count()], and [death_multicause_count()]. This function
#' checks for required columns and validates data formats.
#'
#' @param ph.data a data.table or data.frame containing line-level death data,
#' structured with one person per row.
#'
#' The default is `ph.data = NULL`
#'
#' @param icdcol a character vector of length one. The name of the column in
#' `ph.data` that contains the underlying cause of death ICD-10 codes.
#'
#' The default is `icdcol = 'underlying_cod_code'`
#'
#' @param check_multicause a logical vector of length one. When TRUE, the
#' function will also validate the contributing cause of death columns required
#' by [death_multicause_count()]. These are columns following the naming
#' pattern `<contributing_cols>_1`, `<contributing_cols>_2`, etc.
#'
#' The default is `check_multicause = FALSE`
#'
#' @param contributing_cols a character vector of length one. The stem name of
#' the contributing cause of death columns in `ph.data`. Only used when
#' `check_multicause = TRUE`. The function will look for columns named
#' `<contributing_cols>_1`, `<contributing_cols>_2`, etc.
#'
#' The default is `contributing_cols = 'record_axis_code'`
#'
#' @param verbose a logical vector of length one. When TRUE (default), prints
#' informational messages about validation results. When FALSE, only shows
#' warnings and errors.
#'
#' The default is `verbose = TRUE`
#'
#' @details
#' This function performs the following validation checks:
#'
#' **Always checked:**
#' - `ph.data` is a data.frame or data.table
#' - The column specified by `icdcol` exists in `ph.data`
#' - ICD-10 codes in `icdcol` are consistent with the expectations of the rads death functions
#'
#' **Checked when `check_multicause = TRUE`:**
#' - Columns matching `<contributing_cols>_1`, `<contributing_cols>_2`, etc.
#'   must exist in `ph.data`
#' - A warning is issued if fewer than 20 such columns are found, as typically
#'   20 contributing cause columns are expected
#' - ICD-10 codes in `<contributing_cols>_#` are consistent with the expectations of the rads death functions
#'
#' @return
#' Returns `invisible(TRUE)` if validation passes. Informative messages, warnings, and errors are
#' printed as appropriate.
#'
#' @seealso
#' - [death_icd10_clean()] for ICD-10 code cleaning
#' - [ICD-10 wiki](https://github.com/PHSKC-APDE/rads.data/wiki/ICD-10) for an introduction to ICD-10 cause of death codes
#' - [death_113_count()] for NCHS 113 causes of death counts
#' - [death_130_count()] for NCHS 130 causes of infant death counts
#' - [death_injury_matrix_count()] for injury matrix counts
#' - [death_other_count()] for other cause of death counts
#' - [death_multicause_count()] for counts using both underlying and contributing causes
#'
#' @export
#'
#' @examples
#' # Validate synthetic death data
#' deathDT <- rads.data::synthetic_death
#' death_validate_data(ph.data = deathDT)
#'
#' # Also validate contributing cause columns for use with death_multicause_count()
#' death_validate_data(ph.data = deathDT, check_multicause = TRUE)
#'
death_validate_data <- function(ph.data = NULL,
                                icdcol = 'underlying_cod_code',
                                check_multicause = FALSE,
                                contributing_cols = 'record_axis_code',
                                verbose = TRUE) {
  # Helper function to assess ICD col validity ----
    is_valid_icd <- function(x) { is.na(x) | grepl("^[A-Z][A-Z0-9]{2}[0-9]$", x) }

  # Validate ph.data ----
    if (missing(ph.data) || !is.data.frame(ph.data)) {
      stop("\n\U0001f47f `ph.data` must be the unquoted name of a data.frame or data.table")
    }

    data.table::setDT(ph.data)

  # Validate icdcol ----
    if (!is.character(icdcol) || length(icdcol) != 1) {
      stop("\n\U0001f47f `icdcol` must be a single character string naming the ICD-10 column in `ph.data`.")
    }
    if (!icdcol %in% names(ph.data)) {
      stop(paste0("\n\U0001f47f `icdcol` ('", icdcol, "') was not found as a column in `ph.data`."))
    }

    bad_icd <- ph.data[[icdcol]][!is_valid_icd(ph.data[[icdcol]])]
    if (length(bad_icd) > 0) {
      stop(paste0('\n\U0001f47f Column `', icdcol, '` contains ', length(bad_icd), ' invalid ICD codes.\n',
      'Example: ', bad_icd[1]), '\n',
      'Please use `death_icd10_clean()` and try validating again.')
    }

  # Validate check_multicause ----
    if (!is.logical(check_multicause) || length(check_multicause) != 1 || is.na(check_multicause)) {
      stop("\n\U0001f47f `check_multicause` must be a logical vector of length 1, i.e., TRUE or FALSE.")
    }

  # Validate contributing cause columns (only when check_multicause = TRUE) ----
    if (isTRUE(check_multicause)) {

      if (!is.character(contributing_cols) || length(contributing_cols) != 1) {
        stop("\n\U0001f47f `contributing_cols` must be a single character string naming the stem of the contributing cause columns in `ph.data`.")
      }

      contributing_cols <- gsub("_$", "", contributing_cols) # Strip trailing underscore if present
      contrib_col_pattern <- paste0("^", contributing_cols, "_[0-9]+$")
      contrib_col_names <- grep(contrib_col_pattern, names(ph.data), value = TRUE)

      if (length(contrib_col_names) == 0) {
        stop(paste0("\n\U0001f47f No columns found matching the pattern '", contributing_cols, "_#'. ",
                    "Expected columns like '", contributing_cols, "_1', '", contributing_cols, "_2', etc. ",
                    "These are required for death_multicause_count()."))
      }

      if (length(contrib_col_names) < 20) {
        warning(paste0("\n\u26A0\ufe0f Only ", length(contrib_col_names), " column(s) were found matching the pattern '",
                       contributing_cols, "_#'.\n",
                       "Typically there are 20 contributing cause columns. You may want to check ph.data."))
      }

      if (verbose) {
        message(paste0("\U00002139 Found ", length(contrib_col_names),
                       " contributing cause column(s) matching '", contributing_cols, "_#'."))
      }

      for (col in contrib_col_names) {
        bad_icd <- ph.data[[col]][!is_valid_icd(ph.data[[col]])]
        if (length(bad_icd) > 0) {
          stop(paste0("\n\U0001f47f Column `", col, "` contains ",
                      length(bad_icd), " invalid ICD codes.\n",
                      "Example: ", bad_icd[1], "\n",
                      "Please use `death_icd10_clean()` and try validating again."))
        }
      }
    }

  # Validate verbose ----
    if (!is.logical(verbose) || length(verbose) != 1 || is.na(verbose)) {
      stop("\n\U0001f47f `verbose` must be a logical vector of length 1, i.e., TRUE or FALSE.")
    }

  # Return success message if verbose = TRUE ----
    if (verbose) {
      message("\U0001f642 Validation passed! Data is ready for use with rads death analysis functions.")
    }

    return(invisible(TRUE))
  }

# death_xxx_count() ----
#' Summarize NCHS causes of deaths
#'
#' @description
#' Generalized function that is called upon by `death_113_count()` and
#' `death_130_count()`. Generates death counts for the National Center for
#' Health Statistics (NCHS) Selected Causes of Death (COD). Needs line-level
#' death data with a properly formatted ICD10 column.
#'
#' In addition to the causes of death you specify with `causeids` or
#' `cause`, it will automatically return the total deaths as well as
#' COVID-19 deaths (since they do not have their own NCHS category).
#'
#'
#' @details
#' See `rads::death_113()` & `rads::death_130()` for a complete list
#' of available causesid and cause values.
#'
#' @param ph.data a data.table or data.frame. Must contain death data structured
#' with one person per row and with at least one column of ICD10 death codes.
#'
#' **Note:** `ph.data` and `icdcol` are validated by [death_validate_data()]
#'
#' @param causeids an integer vector, with a minimum value of 1 and a maximum
#' value of dependent upon the NCHS reference table.
#'
#' @param  cause an OPTIONAL character vector specifying the complete or partial
#' keyword for the cause of death of interest. It is not case sensitive and you
#' can specify it in two ways: 1) `cause = c('viral', 'cough')` or 2)
#' `cause = c("viral|cough")`. If you specify any keyword(s),
#' the function will ignore the `causeids` argument.
#'
#' The default is `NULL`, i.e., the function will rely on the `causeids`
#' argument to identify the causes of death.
#'
#' @param icdcol a character vector of length one that specifies the name of the
#' column in ph.data that contains the ICD10 death codes of interest.
#'
#' The default is `underlying_cod_code`, which is found in properly
#' formatted death data structured like `rads.data::synthetic_death`.
#'
#' @param by a character vector of indeterminate length. This is used to
#' specify all the variables by which you want to group (a.k.a. stratify) the
#' results. For example, if you specified `by = c('sex',
#' 'race_6')`, the results would be stratified by each combination of sex
#' and race.
#'
#' The default is `by = NULL`
#'
#' @param ypll_age an optional numeric vector of length 1. When specified, it
#' should be the age (an integer) used for **Years of Potential Life Lost** (YPLL)
#' calculations. Valid values are between 1 & 99 (inclusive), though 65 and 85 are the most
#' common. For example, `ypll_age = 65` would sum the total number of years
#' that could have been lived had everyone in the data lived to at least 65.
#' Note that this function returns the total number of YPLL. Additional
#' processing is necessary to calculate rates per 100,000.
#'
#' The default is `ypll_age = NULL`, which will skip YPLL calculations.
#'
#' @param death_age_col an optional character vector of length one that specifies
#' the name of the column in ph.data with the decedents' age at death
#' in years. It is only needed if `ypll_age` is
#' specified AND if ph.data lacks a column named `age` or `chi_age`.
#'
#' The default is `death_age_col = NULL`.
#'
#' @param nchsnum specifies which NCHS list of causes of death the function
#' should reference:
#' - `113`: NCHS 113 Selected COD (`rads::death_113()`)
#' - `130`: NCHS 130 Selected Causes of Infant Death (`rads::death_130()`)
#' - `52`: NCHS 52 rankable causes of death (`rads::death_rankable()`)
#'
#' The CDC does not assign cause ids to the 52 rankable causes, so for
#' `nchsnum = 52` the `causeids` argument is not allowed (use `cause`, or leave
#' both `causeids` and `cause` as `NULL` to get all 52) and the `causeid` column
#' is not returned. See [death_rankable_count()].
#'
#' @references
#' <https://www.cdc.gov/nchs/data/dvs/Part9InstructionManual2020-508.pdf> &
#' <https://secureaccess.wa.gov/doh/chat/Content/FilesForDownload/CodeSetDefinitions/NCHS113CausesOfDeath.pdf>
#' <https://secureaccess.wa.gov/doh/chat/Content/FilesForDownload/TechnicalNotes.pdf>
#'
#' @seealso
#' - [complete_counts()] for adding zero-count rows for values that never appear in ph.data (e.g., ages with no deaths). This function only adds zero-count rows for values that appear in ph.data.
#'
#' @return
#' Generates a table with three columns, `causeid`,  `cause.of.death`,
#' and `deaths`. If `ypll_age` is specified, a `ypll_##` column
#' will also be added to the table. Columns in the `by`
#' argument will also be returned.
#'
#' When `nchsnum = 52`, the `causeid` column is not returned (see `nchsnum`).
#'
#' By default, it will return all relevant causes of death. You can specify which
#' causes of death you want to assess using the `causeids` or `cause`
#' arguments.
#'
#' @examples
#' # example 1: death count only
#' deathDT <- rads.data::synthetic_death
#'
#' eg1 <- death_xxx_count(ph.data = deathDT,
#'                        causeids = seq(1, 113, 1),
#'                        cause = NULL,
#'                        icdcol = "underlying_cod_code",
#'                        ypll_age = NULL,
#'                        death_age_col = NULL,
#'                        nchsnum = 113)
#' head(eg1)
#'
#' @export
#'
#' @name death_xxx_count
#'
death_xxx_count <- function(ph.data,
                            causeids = NULL,
                            cause = NULL,
                            icdcol = "underlying_cod_code",
                            by = NULL,
                            ypll_age = NULL,
                            death_age_col = NULL,
                            nchsnum = NULL) {

  # Check arguments ----
    # ph.data ----
      death_validate_data(ph.data = ph.data,
                          icdcol = icdcol,
                          verbose = FALSE)

      ph.data <- data.table::copy(ph.data)

    # causeids ----
      # The CDC does not number the 52 rankable causes, so users may not select them by id.
      # (A temporary internal causeid is created below, but it is never shown to users.)
      if (nchsnum == 52 && !is.null(causeids)) {
        stop("\n\U0001f47f The 52 rankable causes of death do not have official cause ids, so `causeids` cannot be used. ",
             "\nTo count specific causes, use the `cause` argument with the cause name or part of it (e.g., `cause = 'heart'`). ",
             "\nTo count all 52 causes, leave `cause` as NULL. Use `rads::death_rankable()` to see the cause names.")
      }

      # For the 113 and 130 lists, the user must pick causes. For the 52 rankable causes,
      # leaving both NULL is allowed and means "all 52 causes".
      if (is.null(causeids) & is.null(cause) & nchsnum != 52) {
        stop("\U0001f6d1 You cannot have both `causeids` and `cause` == NULL.")
      }

      if (!is.null(causeids)) {
        if (any(is.na(causeids))) {
          stop("\n\U0001f47f `causeids` must not contain NA values.")
        }
        if (!is.numeric(causeids) || !all(causeids == floor(causeids))) {
          stop("\n\U0001f47f `causeids` must be a vector of integers.")
        }

        if (nchsnum == 113 &&
            (min(causeids) < 1 | max(causeids) > 114)) {
          stop("\n\U0001f47f `causeids` are limited to integers [1, 114].")
        }

        if (nchsnum == 130 &&
            (min(causeids) < 1 | max(causeids) > 130)) {
          stop("\n\U0001f47f `causeids` are limited to integers [1, 130].")
        }

        causeids <- sort(unique(causeids))
      }

    # cause ----
      if (!is.null(cause) && !is.character(cause)) {
        stop("\n\U0001f47f `cause` must either be NULL or a character vector.")
      }

      if (!is.null(cause) & !is.null(causeids)){
        message('\u26A0\ufe0f You specified both a cause and causeid argument. The causes will replace the causeids.')
        causeids <- NULL
        }

    # icdcol ----
      # validated by death_validate_data()
      ph.data[, icd10_tempy := get(icdcol)]

    # by ----
      if (!is.null(by)) {
        group_col_error <- setdiff(by, names(ph.data))
        if (length(group_col_error) > 0) {
          stop(
            paste0(
              "\U0001f6d1 The following `by` values are not column names in `ph.data`: ",
              paste0(group_col_error, collapse = ', '),
              "."
            )
          )
        }
      }

    # ypll_age ----
      if (!is.null(ypll_age)) {
        if (!is.numeric(ypll_age) ||
            !all(ypll_age == floor(ypll_age)) ||
            length(ypll_age) != 1 || ypll_age < 1 | ypll_age > 99) {
          stop("\n\U0001f47f `ypll_age` must be an integer between 1 and 99.")
        }

        ypll_col_name <- paste0("ypll_", ypll_age)
      }

    # death_age_col ----
      if (!is.null(death_age_col)) {
        if (!(death_age_col %in% names(ph.data))) {
          stop("\n\U0001f47f `death_age_col` must be the name of column that exists in `ph.data`.")
        }
        col_data <- ph.data[[death_age_col]]
        if (!is.numeric(col_data) || !all(is.na(col_data) | col_data == floor(col_data), na.rm = TRUE)) {
          stop("\n\U0001f47f If `death_age_col` is specified, it must be a column of integers in `ph.data`.")
        }
        if (is.null(ypll_age)) {
          stop("\n\U0001f47f `death_age_col` should not be specified when `ypll_age` is NULL.")
        }
      }

      if (is.null(death_age_col) & !is.null(ypll_age)) {
        if ("age" %in% names(ph.data)) {
          death_age_col <- 'age'
          message("\U0001F4E3 \nYou requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                  "\nThe function found and used a column named `age` for the YPLL calculation. If this was not",
                  "\nyour intention, please specify the correct column with the decedent's age with the",
                  "\n`death_age_col` argument.")
        } else if ("chi_age" %in% names(ph.data)) {
          death_age_col <- 'chi_age'
          message("\U0001F4E3 \nYou requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                  "\nThe function found and used a column named `chi_age` for the YPLL calculation. If this was not",
                  "\nyour intention, please specify the correct column with the decedent's age with the",
                  "\n`death_age_col` argument.")
        } else {
          stop(paste0("\n\U0001f47f You requested the calculation of YPLL by specifying `ypll_age` and did not provide `death_age_col`.",
                      "\nThe function attempted to use a column named `age` or `chi_age`, but neither was found.",
                      "\nTo calculate YPLL, please set death_age_col to the name of the column with the age at death."))
        }
      }


  # Import reference table once ----
    x_reftable <- if (nchsnum == 113) {
      unique(rads.data::icd_nchs113causes[, list(cause.of.death, causeid, icd10)])
    } else if (nchsnum == 130) {
      unique(rads.data::icd_nchs130causes[, list(cause.of.death, causeid, icd10)])
    } else {
      # nchsnum == 52 (rankable causes)
      # Use only the 2020 edition of the list. If rads.data ever adds another edition, this
      # prevents the same ICD-10 code from matching two rows and being double counted.
      ref52 <- unique(rads.data::icd_nchs52rankable[version == "2020", list(cause.of.death, icd10)])

      # TEMPORARY INTERNAL causeid ----
      # The CDC does not assign ids to the 52 rankable causes, so rads.data::icd_nchs52rankable
      # has no causeid. Everything below (selecting causes, joining, zero-filling and sorting)
      # was written, and has been thoroughly tested, for tables that have a `causeid`. Rather
      # than duplicate that code, we give each cause a throwaway number here so the same code
      # can be used. This number is arbitrary and is NOT an official id. It is removed in the
      # "Drop temporary causeid" step near the end, so users never see it.
      ref52[, causeid := .GRP, by = "cause.of.death"]
      ref52
    }

  # Identify cause(s) of interest ----
    if (!is.null(cause)) {
      cause <- tolower(cause)
      x_cause <- unique(unlist(lapply(cause, function(i)
        grep(
          i,
          unique(x_reftable$cause.of.death),
          value = TRUE,
          ignore.case = TRUE
        ))))

      if (length(x_cause) == 0) {
        stop(
          paste0(
            "\n\U0001f47f Your `cause` value(s) filtered out all available causes of death. Please enter new keywords and try again."
          )
        )
      }

      x_reftable <- x_reftable[cause.of.death %in% x_cause] # only keep selected causes in reference table
    }

    if (!is.null(causeids)) {
      x_reftable <- x_reftable[causeid %in% causeids]
    }

    # bring causeid 17 into alignment with WA DOH
    # (skipped for the 52 rankable causes: there `causeid` is a temporary number with no
    # meaning, so applying this would wrongly drop COVID-19 if it happened to be numbered 17)
    if (nchsnum != 52) {
      x_reftable <- x_reftable[!(causeid == 17 & icd10 == 'U071')]
    }

  # Calculate YPLL line level if needed ----
    if (!is.null(ypll_age) && !is.null(death_age_col)) {
      ph.data[, (ypll_col_name) := data.table::fifelse(get(death_age_col) < ypll_age,
                                           ypll_age - get(death_age_col),
                                           0)]
      ph.data[, (death_age_col) := NULL]
    }

  # Merge reference table onto death data ----
    data.table::setkey(ph.data, icd10_tempy)
    data.table::setkey(x_reftable, icd10)
    x_combo <- x_reftable[ph.data, on = list(icd10 = icd10_tempy), allow.cartesian = TRUE] # data.table join faster alternative to merge
    x_combo[, icd10 := tolower(icd10)]
    # Relabel COVID-19 for the 113 and 130 lists only. The 52 rankable causes have their
    # own "COVID-19" row, with the name used by the CDC, so it is left as is.
    if (nchsnum != 52) {
      x_combo[icd10 == "u071" |
                grepl("^u071", icd10), cause.of.death := "COVID-19 (U07.1)"]
    }
    x_combo <- x_combo[!is.na(cause.of.death)]

  # calculate death counts & YPLL summaries ----
    if (is.null(ypll_age)) {
      x_all <- ph.data[, list(causeid = NA_character_,
                           cause.of.death = "All causes",
                           deaths = .N), by = by]
      x_combo <- x_combo[, list(deaths = .N), by = c("causeid", "cause.of.death", by)]
      x_combo <- rbind(x_all, x_combo)
    } else {
      x_all <- ph.data[, list(
        causeid = NA_character_,
        cause.of.death = "All causes",
        deaths = .N,
        temp_ypll = sum(get(ypll_col_name), na.rm = TRUE)
      ), by = by]
      x_combo <- x_combo[, list(deaths = .N,
                             temp_ypll = sum(get(ypll_col_name), na.rm = TRUE)), by = c("causeid", "cause.of.death", by)]
      x_combo <- rbind(x_all, x_combo)
      data.table::setnames(x_combo, "temp_ypll", ypll_col_name)
    }

  # Tidy ----
    # Drop orig.coding if exists ----
      if ("orig.coding" %in% names(x_combo)) {
        x_combo[, orig.coding := NULL]
      }

    # Create rows for zero values ----
      # Select columns to use for combination
      cols_to_use <- setdiff(names(x_combo),
                             c('deaths', 'causeid', grep('^ypll_', names(x_combo), value = TRUE)))

      # Create list of unique values for each selected column
      unique_col_vals <- lapply(cols_to_use, function(col) unique(x_combo[[col]]))

      # Create names for the list
      names(unique_col_vals) <- cols_to_use

      # Use CJ to create all combinations
      template_xyz <- do.call(data.table::CJ, unique_col_vals)

      # merge actual values onto template_xyz
      x_combo <- merge(template_xyz,
                       x_combo,
                       all.x = TRUE, # to ensure every combination of categorical vars are available
                       all.y = TRUE) # could also be FALSE because, by definition, all values of y are in X

      # Fill deaths with zeros
      x_combo[is.na(deaths), deaths := 0]

      # Fill ypll_## with zeros if needed
      if (!is.null(ypll_age)) {
        ypll_name <- grep('^ypll_[0-9]', names(x_combo), value = TRUE)
        x_combo[is.na(get(ypll_name)), paste0(ypll_name) := 0]
      }

      # Fill causeid if needed
      x_reftable <- unique(x_reftable[, list(cause.of.death, causeid)])
      x_combo[is.na(causeid), causeid := x_reftable[x_combo[is.na(causeid)], on = list(cause.of.death), causeid]]

    # Sort columns and rows ----
      if (!is.null(ypll_age)) {
        data.table::setcolorder(x_combo,
                    c("cause.of.death", "causeid", "deaths", ypll_name))
        data.table::setorderv(x_combo, c('cause.of.death', setdiff(
          names(x_combo),
          c("deaths", 'cause.of.death', "causeid", ypll_name)
        )))
      } else {
        data.table::setcolorder(x_combo, c("cause.of.death", "causeid", "deaths"))
        data.table::setorderv(x_combo, c('cause.of.death', setdiff(
          names(x_combo), c("deaths", 'cause.of.death', "causeid")
        )))
      }

  # Drop temporary causeid ----
    # The 52 rankable causes have no official ids. The causeid used above was only a
    # temporary internal number (see "TEMPORARY INTERNAL causeid"), so remove it before
    # returning. Rows are already sorted by cause.of.death (and then `by`), not by causeid.
    if (nchsnum == 52) {
      x_combo[, causeid := NULL]
    }

  # Message about COVID-19 if selected causeid 17 ----
    if (nchsnum == 113 && 17 %in% x_combo$causeid) {
      message(
        "\u26A0\ufe0f You selected causeid == 17 (Other and unspecified infectious and parasitic diseases...).
            COVID-19 (U07.1) has been EXCLUDED from this cause, following the example of WA DOH. Note
            however that, as of October 2020, CDC INCLUDES COVID-19 (U07.1) in causeid == 17. In
            other words, APDE followed WA DOH's decision since we provide a separate row for COVID-19."
      )
    }

  # Return data ----
    return(x_combo)
}

# life_table() ----
#' Generate a standard life table
#'
#' @description
#' Generates a standard life table given a data.frame or data.table with basic
#' essential attributes.
#'
#' @references
#' Chiang, Chin Long & World Health Organization. (1979).
#' Life table and mortality analysis / Chin Long Chiang.
#' World Health Organization. https://apps.who.int/iris/handle/10665/62916
#'
#' Silcocks PB, Jenner DA, Reza R. Life expectancy as a summary of mortality in
#' a population: Statistical considerations and suitability for use by health
#' authorities. J Epidemiol Community Health 55(1):38-43. 2001
#'
#' @param ph.data a data.table or data.frame. Must contain aggregated deaths and
#' corresponding populations, as well as the age interval and the average
#' fraction of years lived in the interval by those who die in the interval. It
#' is *highly recommended*, though not necessary, that you use
#' [life_table_prep()] to prepare `ph.data`.
#'
#' The default value is `ph.data = NULL`.
#' @param myages a character vector of length one identifying a column
#' specifying the beginning and end of each age interval separated by a hyphen.
#' Note, the start of each interval should be the end of the previous
#' interval, e.g., '5-10', '10-15', '15-20', etc. Think of this as short-hand
#' for [5, 10), [10, 15), [15, 20), etc.. The final interval should be open ended with
#' the starting value followed by a '+' (e.g., '85+', '90+', etc.). The maximum
#' age cannot exceed 100 in order to align with WA State population estimates.
#' Leave the value blank (i.e., NA) for the total deaths
#' at an unknown age. These deaths will be distributed proportionately over the
#' other age groups.
#'
#' The default value is `myages = "ages"`.
#' @param mydeaths a character vector of length one identifying a numeric column
#' with the total deaths for the given age interval in the given year(s).
#'
#' The default value is `mydeaths = "deaths"`.
#' @param mypops a character vector of length one identifying a numeric column
#' with the total population in the age intervals corresponding to mydeaths.
#' This is technically the mid-year population. In practice we usually
#' use [OFM](https://ofm.wa.gov/) population estimates, e.g., from
#' `apde.data::population()` for KC users, or your own population
#' data source structured similarly.
#'
#' The default value is `mypops = "pop"`.
#' @param myprops a character vector of length one identifying a numeric column
#' with the average proportion of the interval lived by those who died in the
#' interval. For example, if those who died in '80-85' lived an average of 1000
#' days past their 80th birthday, myprops would be 0.54 (1000/(365.25*5)).
#'
#' The default value is `myprops = "fraction"`.
#' @param ci a numeric value representing the confidence level, which must be
#' greater than 0 and less than 1.
#'
#' The default value is `ci = 0.95`.
#' @param by a character vector used to
#' specify all the variables by which you want to group (a.k.a. stratify) the
#' results. For example, if you specified `by = c('sex',
#' 'race_6')`, the results would be stratified by each combination of sex
#' and race.
#'
#' The default is `by = NULL`
#'
#' @return a data.table with the pre-existing columns plus the
#' standard life table columns
#' @details
#' The function returns the following life table columns:
#'
#' - ***mx***: age interval specific death rate
#'
#' - ***qx***: probability of dying in the age interval
#'
#' - ***lx***: # of (theoretical) persons alive at the start of the age interval
#'
#' - ***dx***: # of deaths during the age interval
#'
#' - ***ax***: average fraction of the interval lived by those who died in the interval
#'
#' - ***Lx***: total person years lived in the age interval
#'
#' - ***Tx***: total person years lived beyond the start of the age interval
#'
#' - ex: expectation of life (a.k.a., life expectancy) at the start of the age
#' interval. ***The value of ex for those under one year of age is typically
#' referred to as 'Life Expectancy at Birth'.***
#'
#' @export
#' @name life_table
#' @examples
#' \donttest{
#' # 1970 CA abridged death data
#' dt <- data.table::data.table(
#'   ages = c("0-1", "1-5", "5-10", "10-15", "15-20", "20-25", "25-30", "30-35",
#'            "35-40", "40-45", "45-50", "50-55", "55-60", "60-65", "65-70",
#'            "70-75", "75-80", "80-85", "85+"),
#'   deaths = c(6234, 1049, 723, 735, 2054, 2702, 2071, 1964, 2588, 4114, 6722,
#'              8948, 11942, 14309, 17088, 19149, 21325, 20129, 22483),
#'   pop = c(340483, 1302198, 1918117, 1963681, 1817379, 1740966, 1457614,
#'           1219389, 1149999, 1208550, 1245903, 1083852, 933244, 770770,
#'           620805, 484431, 342097, 210953, 142691),
#'   fraction = c(0.09, 0.41, 0.44, 0.54, 0.59, 0.49, 0.51, 0.52, 0.53, 0.54, 0.53,
#'                0.53, 0.52, 0.52, 0.51, 0.52, 0.51, 0.50, NA))
#'
#' # Create arbitrary small variations for 'demographic' groups
#' # first create an empty table
#' mygroups <- data.table::CJ(shape = c('circle', 'square'), color = c('blue', 'orange'))
#' dt_groups <- merge(data.table::copy(dt)[,constant := 1],
#'                    mygroups[, constant := 1],
#'                    by = 'constant',
#'                    allow.cartesian = TRUE)[, constant := NULL]
#' # now modify the values
#' set.seed(98104)
#' dt_groups[, deaths := round(deaths * sample(seq(.75, 1.25, .01), .N, replace = TRUE))]
#' dt_groups[, pop := round(pop * sample(seq(.75, 1.25, .01), .N, replace = TRUE))]
#'
#'
#' nogroups <- life_table(ph.data = dt,
#'                      myages = 'ages',
#'                      mydeaths = 'deaths',
#'                      mypops = 'pop',
#'                      myprops = 'fraction',
#'                      by = NULL,
#'                      ci = 0.95)
#' head(nogroups)
#'
#' yesgroups <- life_table(ph.data = dt_groups,
#'                       myages = 'ages',
#'                       mydeaths = 'deaths',
#'                       mypops = 'pop',
#'                       myprops = 'fraction',
#'                       by = c('shape', 'color'),
#'                       ci = 0.95)
#' head(yesgroups)
#' }
#'

life_table <- function(ph.data,
                       myages = "ages",
                       mydeaths = "deaths",
                       mypops = "pop",
                       myprops = "fraction",
                       by = NULL,
                       ci = 0.95){


  # Get name of the data.frame/data.table ----
  ph.dataname <- deparse(substitute(ph.data))

  # Check arguments ----
    # ph.data ----
      ph.data.name <- deparse(substitute(ph.data))

      if(missing(ph.data)){stop("\n\U0001f47f `ph.data`, the name of a data.frame or data.table with line level death data, must be specified.")}

      if(!is.data.frame(ph.data)){
        stop("\n\U0001f47f `ph.data` must be the unquoted name of a data.frame or data.table")
      }

      if(is.data.frame(ph.data) && !data.table::is.data.table(ph.data)){
        data.table::setDT(ph.data)
      }

      ph.data <- data.table::setDT(data.table::copy(ph.data)) # to prevent changing of original by reference

    # by ----
      if(!is.null(by)){
        group_col_error <- setdiff(by, names(ph.data))
        if(length(group_col_error) > 0){stop(paste0("\U0001f6d1\n The following `by` values are not column names in `ph.data`: ", paste0(group_col_error, collapse = ', '), "."))}
      }

    # myages ----
      if(myages == "myages"){
        stop(paste0("\n\U0001f47f If the argument myages == 'myages', R will get confused and angry. Please rename the column 'myages' and run again."))
      }

      if(!myages %in% names(ph.data)){
        stop(paste0("\n\U0001f47f 'myages' (", myages, ") is not the name of a column in 'ph.data'."))}

      if(nrow(ph.data[!is.na(get(myages))]) != nrow(ph.data[!is.na(get(myages)) & grepl("[0-9]-[0-9]|[0-9]\\+", get(myages))])){
        stop(paste0("\n\U0001f47f The values in 'myages' (i.e., ", myages, ") must be in the form #-# or #+, e.g., '10-15' or '85+'"))}

      # check that myages is unique per combination of values in by
        if (is.null(by)) {
          if(nrow(ph.data) != length(unique(ph.data[[myages]]))){
            stop(paste0("\n\U0001f47f The values in 'myages' (i.e., ", myages, ") must be unique"))}
        } else {
          # Create a temporary data.table to check for duplicates
          temp <- ph.data[, list(count = .N), by = c(myages, by)]
          # Check if any group has more than one entry (which would mean a duplicate)
          if(any(temp$count > 1)){
            stop(paste0("\n\U0001f47f The values in 'myages' (i.e., ", myages, ") must be unique for each combination of the values in the `by` variables"))}
        }

      if(sum(grepl("[0-9]\\+", unique(ph.data[[myages]]))) != 1){
        stop(paste0("\n\U0001f47f The final age in 'myages' (i.e., ", myages, ") must be in the form #+, e.g., '85+' or '90+'. \nAll other values must be in the form #-#, e.g., 20-25"))}

    # mypops ----
      if(mypops == "mypops"){
        stop(paste0("\n\U0001f47f If the argument mypops == 'mypops', R will get confused and angry. Please rename the column 'mypops' and run again."))
      }
      if(!mypops %in% names(ph.data)){
        stop(paste0("\n\U0001f47f 'mypops' (", mypops, ") is not the name of a column in 'ph.data'."))}
      if(!is.numeric(ph.data[[mypops]])){
        stop(paste0("\n\U0001f47f 'mypops' (i.e., ", mypops, ") must be of class == numeric"))}

    # mydeaths ----
      if(mydeaths == "mydeaths"){
        stop(paste0("\n\U0001f47f If the argument mydeaths == 'mydeaths', R will get confused and angry. Please rename the column 'mydeaths' and run again."))
      }
      if(!mydeaths %in% names(ph.data)){
        stop(paste0("\n\U0001f47f 'mydeaths' (", mydeaths, ") is not the name of a column in 'ph.data'."))}
      if(!is.numeric(ph.data[[mydeaths]])){
        stop(paste0("\n\U0001f47f 'mydeaths' (i.e., ", mydeaths, ") must be of class == numeric"))}
      if(nrow(ph.data[is.na(get(myages)) & !is.na(get(mydeaths))]) > 1 ){
        stop(paste0("\n\U0001f47f 'ph.data' (i.e., ", ph.dataname, ") can only have 1 row with deaths where the myages is NA."))}

    # myprops ----
      if(myprops == "myprops"){
        stop(paste0("\n\U0001f47f If the argument myprops == 'myprops', R will get confused and angry. Please rename the column 'myprops' and run again."))
      }
      if(!myprops %in% names(ph.data)){
        stop(paste0("\n\U0001f47f 'myprops' (", myprops, ") is not the name of a column in 'ph.data'."))}
      if(!is.numeric(ph.data[[myprops]])){
        stop(paste0("\n\U0001f47f 'myprops' (i.e.,", myprops, ") must be of class == numeric"))}
      if(nrow(ph.data[get(myprops) < 0 | get(myprops) > 1]) > 0){
        stop(paste0("\n\U0001f47f 'myprops' (i.e., ", ax, ") should be a proportion (i.e., it must be between 0 & 1)"))}

    # ci ----
      if( !class(ci) %in% c("numeric")){
        stop(paste0("\n\U0001f47f `ci` (", ci, ") should be a two digit decimal between 0.01 & 0.99"))}
      if(!(ci >= 0.01 & ci <= 0.99)){
        stop(paste0("\n\U0001f47f `ci` (", ci, ") should be a two digit decimal between 0.00 & 0.99"))}

  # Copy ph.data to prevent changing original by reference ----
    ph.data <- data.table::setDT(data.table::copy(ph.data))

  # Get name of pre-existing variables ----
    orig_cols <- data.table::copy(names(ph.data))

  # Split myages to create intervals ----
    ph.data[,c("istart", "iend") := data.table::tstrsplit(gsub("\\+", "", get(myages)), "-")]
    ph.data[, c("istart", "iend") := lapply(.SD, as.integer), .SDcols = c("istart", "iend")]
    if(is.null(by)){
      ph.data[, irank := rank(istart)]
        data.table::setorder(ph.data, istart) # critical that table is sorted from youngest to oldest
    }else{
        ph.data[, irank := rank(istart), by]
        data.table::setorderv(ph.data, c(by, 'istart'))
      }
    ph.data[, ilength := iend - istart]
    ph.data[is.na(iend), ilength := 100-istart] # adjustment for final interval

  # Distribute deaths with unknown age proportionately among deaths with known ages ----
    # Create a simple function for a table of unique demographics
      distribute_deaths <- function(ph.data.sub, myages, mydeaths) {
        if(nrow(ph.data.sub[is.na(get(myages)) & !is.na(get(mydeaths))]) > 0){
          deaths.unk.age <- sum(ph.data.sub[is.na(get(myages)), get(mydeaths)], na.rm = TRUE)  # count num of deaths with unknown age
          ph.data.sub <- ph.data.sub[!is.na(get(myages))] # delete rows from summary table with unknown age
          # Distribute unknown death among rows with ages
          ph.data.sub[, newdeaths := get(mydeaths) + (deaths.unk.age * get(mydeaths) / sum(ph.data.sub[[mydeaths]])), by = list(get(myages))]
          ph.data.sub[, (mydeaths) := NULL] # drop original death count b/c to be replaced by newdeaths
          data.table::setnames(ph.data.sub, 'newdeaths', mydeaths)
        }
        return(ph.data.sub)
      }

    # Use the distribute_deaths function
      if(is.null(by)){
        ph.data <- distribute_deaths(ph.data.sub = ph.data, myages = myages, mydeaths = mydeaths)
      } else {
        ph.split <- split(ph.data, by = by) # create a list of tables with unique combo of by values
        ph.data <- data.table::rbindlist(lapply(ph.split,
                               FUN = function(x) distribute_deaths(ph.data.sub = x, myages = myages, mydeaths = mydeaths)), use.names = T)
      }

  # Check that beginning of each interval == end of previous interval ----
    if (is.null(by)) {
      invalid_rows <- ph.data[, list(rownumber = .I[data.table::shift(iend, n = 1L, type = "lag") != istart
                                                 & !is.na(data.table::shift(iend, n = 1L, type = "lag"))])]
      } else {
        invalid_rows <- ph.data[, list(rownumber = .I[data.table::shift(iend, n = 1L, type = "lag") != istart
                                               & !is.na(data.table::shift(iend, n = 1L, type = "lag"))]),
                            by = c(by)]
      }

    if(nrow(invalid_rows) > 0){
      stop(paste0("\n\U0001f47f The values in 'myages' (i.e., ", myages, ") are misspecified.",
      "\nThe start of each interval must be the end of the previous interval"))
    }

  # Calculate metrics for life table ----
  # ax ... the proportion (i.e., fraction) of person-years lived in the interval by those who died in the interval ----
    # Note that CDC approximates with 0.5 for 1 year intervals, but I have real data so will use that instead when possible.
    ph.data[get(myprops) == 0, paste0(myprops) := 0.5] # when zero deaths in age bin, approximate fraction half the time period
    if(is.null(by)){
      ph.data[irank == max(irank), paste0(myprops) := NA]} else { # fraction for oldest age bin is set to NA following WA DOH example for Adams County
        ph.data[irank == max(irank), paste0(myprops) := NA, by]
      }

  # mx ... calculate the age specific death rate ----
  # mx = #_deaths_in_age_group / #_person_years_lived_in_age_group
    # ph.data[, mx := deaths / ((ilength*(pop-deaths)) + (ilength*ax*deaths))] # Chiang ch 2, formula 1.2
    ph.data[, mx := get(mydeaths)/get(mypops)] # Chiang 2.4 ... "age specific death rate can be estimated from ..."
    ph.data[mx > 1, mx := 1] # due to small numbers, it is possible for #deaths>#pop, especially for single old age groups. Probability > 100% illogical.

    # Use predicted mx for highest age group if necessary
      if(nrow(ph.data[grepl('[0-9]+\\+', get(myages)) & mx == 0]) > 0){

        mxPredicted <- life_table_predict_mx(ph.data, by, myages)

        warning(paste0(
          "\n\u26A0\ufe0f",
          "\nWarning: Zero deaths detected in one or more oldest age groups (e.g., `", myages, "==", unique(ph.data[istart == max(istart)][[myages]]), "`).",
          "\nThis may indicate an error in data preparation or reflect small population sizes.\n",
          "\nThe function has provided modeled `mx` values, affecting `Tx` and `ex` calculations,",
          "\nincluding life expectancy at birth. `ex_se`, `ex_lower`, and `ex_upper` for the",
          "\noldest age group are based soley on modeled deaths and should be interpreted cautiously.",
          "\n\nPlease double-check your data preparation and consider whether life table calculations ",
          "\nare appropriate for your population size."))

        if(is.null(by)){
          ph.data <- merge(ph.data,
                           mxPredicted,
                           by = myages,
                           all = T)
        } else {
          ph.data <- merge(ph.data,
                           mxPredicted,
                           by = c(by, myages),
                           all = T)
        }

        ph.data[!is.na(predicted_mx) & mx == 0, mx := predicted_mx]
        ph.data[, predicted_mx := NULL]
      }

    ph.data[, mx_upper := stats::qgamma((ci+(1-ci)/2), get(mydeaths) + 1) / get(mypops)] # exact Poisson upper CI
    ph.data[, mx_se := (mx_upper - mx) / stats::qnorm((ci+(1-ci)/2))] # reverse_engineer poisson standard error
    ph.data[, mx_upper := NULL]

  # qx ... probability of dying in the interval ----
    ph.data[, qx := ilength*mx / (1 + ((1-get(myprops))*ilength*mx))] # Chiang formula 1.4 & 2.3
    ph.data[qx > 1, qx := 1]

    if(is.null(by)){
      ph.data[irank == max(irank), qx := 1] # probability of death for those in final age group is always 100%
      } else { ph.data[irank == max(irank), qx := 1, by]}

  # lx ... # alive at the start of the age interval ----
    # create mini-function to calculate lx
      create_lx <- function(ph.data.sub){
        ph.data.sub[1, lx := 100000] # start with hypothetical pop of 100K
          for(ii in seq(2, nrow(ph.data.sub), 1)){
            ph.data.sub[ii, lx := ph.data.sub[ii-1]$lx * (1-ph.data.sub[ii-1]$qx) ]
          }
        return(ph.data.sub)
      }
    # use create_lx()
      if(is.null(by)){
        ph.data <- create_lx(ph.data.sub = ph.data)
      } else {
        ph.split <- split(ph.data, by = by) # create a list of tables with unique combo of by values
        ph.data <- data.table::rbindlist(lapply(ph.split,
                                    FUN = function(x) create_lx(ph.data.sub = x)), use.names = T)
      }

  # dx ... # deaths in age interval ----
    ph.data[, dx := qx * lx] # same as ph.data[, dx := lx - shift(lx, n = 1L, type = "lead")]

  # Lx ... calculate person-years lived in age interval ----
    # ph.data[!grepl("^0", age.range), Lx := lx - (0.5*dx)] # approximation, approximation doesn't apply to first year
    ph.data[, Lx := ilength*(lx - dx) + (ilength*get(myprops)*dx)] # Chiang formula 2.3 & 2.7
    if(is.null(by)){
      ph.data[irank == max(irank), Lx := dx / mx] # Chiang formula 3.10, for final interval which is open ended
    }else{ph.data[irank == max(irank), Lx := dx / mx, by]}

  # Tx ... calculate total number of person-years lived over start of age interval ----
    # this is a sum of all Lx for the same age range or older
    # table is sorted from youngest to oldest, so reverse Lx before applying cumulative sum
    # then need to reverse the cumulative sum
    if(is.null(by)){
      ph.data[, Tx := rev(cumsum(rev(Lx)))]
      ph.data[irank == max(irank), Tx := Lx] # Chiang formula 3.12, for final interval which is open ended
    } else {
      ph.data[, Tx := rev(cumsum(rev(Lx))), by]
      ph.data[irank == max(irank), Tx := Lx, by] # Chiang formula 3.12, for final interval which is open ended
    }

  # ex ... expectation of life (aka life expectancy) at start of age interval ----
    ph.data[, ex := Tx / lx]
    if(is.null(by)){
      ph.data[irank == max(irank), ex := 1/mx] # Chiang formula 3.12, for final interval which is open ended
    } else {
      ph.data[irank == max(irank), ex := 1/mx, by]
    }

  # Calculate uncertainty for life expectancy ----
  ph.data[, qx_variance := ((qx^2)*(1-qx)) / get(mydeaths)] # Chiang 2.2 variance of qx
    # when have zero deaths, would have 0/0 (undefined) as variance, so ascribe the median of the
    # observed variances (except zero for 85+)
    # first create small function
      fill_variance <- function(ph.data.sub, by = NULL){
        # Get the group identification if by is provided
        group_text <- ""
        if(!is.null(by) && length(by) > 0) {
          # Create a vector of "column = value" pairs
          group_pairs <- sapply(by, function(col) {
            val <- unique(ph.data.sub[[col]])
            if(length(val) == 1) {  # Most common case - one value per split group
              paste0(col, " = ", val)
            } else {
              # Handle unlikely case of multiple values in what should be a unique group
              paste0(col, " = [", paste(val, collapse = ", "), "]")
            }
          })

          # Join the pairs with commas
          group_text <- paste0(" for ", paste(group_pairs, collapse = ", "))
        }

        obs.variances <- sort(ph.data.sub[!is.nan(qx_variance) & qx_variance != 0]$qx_variance)
        if(length(obs.variances) < 0.5*nrow(ph.data.sub)){
          warning(paste0(
            "\u26A0\ufe0f Small population issue", group_text, ".\n",
            "Found ", nrow(ph.data.sub[is.nan(qx_variance)]), " age groups where the variance of the probability of dying in the interval was NaN.\n",
            "This exceeds 50% of age groups and is likely due to zero deaths in these age groups.\n",
            "The median variance will be used as an approximation.\n",
            "Life expectancy calculations may be unreliable.\n"
          ))
        }
        ph.data.sub[is.nan(qx_variance), qx_variance := stats::median(obs.variances)]
        return(ph.data.sub)
      }

    # Then apply fill.variance() function
      if(is.null(by)){
        ph.data <- fill_variance(ph.data.sub = ph.data, by)
      } else {
        ph.split <- split(ph.data, by = by) # create a list of tables with unique combo of by values
        ph.data <- data.table::rbindlist(lapply(ph.split,
                                    FUN = function(x) fill_variance(ph.data.sub = x, by)), use.names = T)
      }

  ph.data[, px_variance := qx_variance] # Chiang 3.6, variance prob(survival) == variance of prob(death)

  if(is.null(by)){
      ph.data[, ex_temp := (lx^2) * ((((1-get(myprops))*ilength) + data.table::shift(ex, 1L, type = "lead"))^2) * px_variance] # Chiang page 137
  } else {
    ph.split <- split(ph.data, by = by) # create a list of tables with unique combo of by values
    ph.data <- data.table::rbindlist(lapply(ph.split,
                                FUN = function(x){
                                  x[, ex_temp := (lx^2) * ((((1-get(myprops))*ilength) + data.table::shift(ex, 1L, type = "lead"))^2) * px_variance]
                                  return(x)} ), use.names = T)}

  # reverse cumulative sum, so flip, get cumsum, then flip back
    # get original order
      ph.data[, original_order := .I]

    # sort by rank (and by if needed)
      data.table::setorderv(data.table::setorder(ph.data, -irank), by)

    # generate cumulative sum
      ph.data[!is.na(ex_temp), ex_temp_cumsum := cumsum(ex_temp),
              by = if (is.null(by)) NULL else mget(by)]

    # restore order
      data.table::setorder(ph.data, original_order)
      ph.data[, original_order := NULL]

  # divide ex_temp_cumsum by lx^2 to get sample variance
    ph.data[, ex_variance := ex_temp_cumsum / lx^2]

  # Variance for oldest age interval (Silcocks' formula) ----
  # variance for oldest age interval cannot be calculated using the Chiang method
  # and is assumed to be zero because qx for the oldest interval == 1.00.
  # CDC follows Silcocks' approximation, not Chiang's assumption, which is what we will use here.
  # The next commented out formula appears in multiple CDC publications, but it seems incorrect
  # because (a) I see nothing like this in Silcock's paper, and (b) the variance is enormous
  # to the point of uselessness. On March 9, 2022 I received confirmation from the
  # authors that the printed formula was incorrect.
  # ph.data[irank == max(irank), ex_variance := ((lx^2)/(mx^4)) * mx_se^2]
  # The replacement formula below was derived from careful study of Silcocks' original paper

  # When there are no deaths on record for the oldest age group, the Silcocks' method
  # cannot estimate the variance. For the sake of generating an uncertainty estimate, we
  # will use an estimate of deaths had they experienced the mx predicted by
  # rads:::life_table_predict_mx(). Afterward, we will restore the original death
  # records and will give a warning to the end user about interpreting the confidence
  # interval

  # Generate estimated deaths when needed for max age group
  ph.data[, deaths_original := get(mydeaths)]
  ph.data[irank == max(irank) & get(mydeaths) == 0, c(mydeaths) := as.integer(round2(pop * mx))]

  # Silcocks' formula
  ph.data[irank == max(irank),
          ex_variance := (0.5*ph.data[irank == max(irank)-1]$Lx) *
            (4 / get(mydeaths)*(mx^2))]

  if(is.null(by)){
    ph.data[irank == max(irank), ex_variance := (0.5*ph.data[irank == max(irank)-1]$Lx) * (4 / get(mydeaths)*(mx^2))]
  } else {
    ph.split <- split(ph.data, by = by) # create a list of tables with unique combo of by values
    ph.data <- data.table::rbindlist(lapply(ph.split,
                                FUN = function(x){
                                  x[irank == max(irank), ex_variance := (0.5*x[irank == max(irank)-1]$Lx) * (4 / get(mydeaths)*(mx^2))]
                                  return(x)} ), use.names = T)}

  # Use variance to calculate confidence intervals
  ph.data[, ex_se := sqrt(ex_variance)]
  zscore = stats::qnorm(1 - (1-ci)/2) # since two sided, need to split the alpha for upper and lower tails
  ph.data[, ex_lower := ex - ex_se * zscore]
  ph.data[, ex_upper := ex + ex_se * zscore]

  # Restore original death data
  ph.data[, c(mydeaths) := deaths_original][, deaths_original := NULL]

  # Tidy final output ----
  # order and subset columns
  if("ax" %in% names(ph.data)){
    ordered_cols <- c(myages, mypops, mydeaths, "mx", "qx", "lx", "dx", "ax", "Lx", "Tx", "ex", "ex_lower", "ex_upper", "ex_se")
  } else{
    ph.data[, ax := get(myprops)]
    ordered_cols <- c(myages, mypops, mydeaths, "mx", "qx", "lx", "dx", "ax", "Lx", "Tx", "ex", "ex_lower", "ex_upper", "ex_se")
  }
  ordered_cols <- c(setdiff(orig_cols, ordered_cols), ordered_cols)
  ph.data <- ph.data[, ordered_cols, with = FALSE]

  # rounding
  ph.data[, c("lx", "dx", "Lx", "Tx", mydeaths) := lapply(.SD, rads::round2, 0), .SDcols = c("lx", "dx", "Lx", "Tx", mydeaths)]
  ph.data[, c("qx", "mx") := lapply(.SD, rads::round2, 5), .SDcols = c("qx", "mx")]
  ph.data[, c("ex_se") := lapply(.SD, rads::round2, 5), .SDcols = c("ex_se")]
  ph.data[, c("ax", "ex", "ex_lower", "ex_upper") := lapply(.SD, rads::round2, 2), .SDcols = c("ax", "ex", "ex_lower", "ex_upper")]

  # Return object from function ----
  return(ph.data)
}

# life_table_predict_mx() ----
#' Predict Mortality Rate for Highest Age Group
#'
#' @description
#' This function predicts the `mx` value (age-specific mortality rate) for the
#' highest age group (e.g., '85+') where there is insufficient data for
#' calculating it directly. It is intended for internal use by `rads`'
#' [life_table()] only.
#'
#' @details
#' The function uses a simplification of the Gompertz-Makeham law of mortality.
#' In the log10-linear model `log10(mx) = a + b * istart`:
#' - `a` (intercept) represents the Makeham age-independent mortality term
#' - `b` represents the Gompertz age-dependent term
#'
#' The use of a base 10 log model and the value of the `empirical_adjustment_factor`
#' were determined empirically by modeling age and gender specific USA 2018
#' mortality data, and 2009-2018 WA and King County mortality data. These model
#' parameters best fit these mortality data.
#'
#' Age specific mortality rates and are known to increase exponentially
#' after age 30 and the `empirical_adjustment_factor` is based on predicting
#' `mx` for those >= 85 years old. It is recommended that you do not use
#' this function when the max age is less than '80+'.
#'
#' @keywords internal
#'
#' @param ph.data A data.table containing mortality data
#'
#' The default is `ph.data = ph.data`, where `ph.data` is passed
#' from `rads::life_table()`
#'
#' @param by Variables used for stratification
#'
#' The default is `by = by`, where `by` is passed
#' from `rads::life_table()`
#'
#' @param myages A vector of length one containing the name of the column with
#' the age categories in their proper format (e.g., `c('65-74', 75-84', '85+')`).
#'
#'
#' The default is `myages = myages`, where `myages` is passed from
#' `rads::life_table()`
#'
#' @param empirical_adjustment_factor Adjustment factor for predicted mx
#'
#' The default is `empirical_adjustment_factor = 1.8`
#'
#' @return A data.table with predicted mx values for the highest age group
#'
#' @examples
#' \donttest{
#' library(data.table)
#'
#' # create data set ----
#' deaths <- data.table(
#'            ages = c("35-44", "45-54", "55-64", "65-74", "75-84", "85+"),
#'            istart = c(35, 45, 55, 65, 75, 85),
#'            gender = rep("Both", 6),
#'            mx = c(0.001947, 0.003959, 0.008867, 0.017833, 0.043861, 0)
#' )
#'
#' # generate predictions ----
#' output <- rads:::life_table_predict_mx(
#'            ph.data = deaths,
#'            by = 'gender',
#'            myages = 'ages'
#' )
#'
#' print(output)
#' }
#' @keywords internal
#'
#' @note
#' This is an internal function and should not be called directly by users.
#' It is exposed for transparency and documentation purposes only.
#'
life_table_predict_mx <- function(ph.data = ph.data,
                                  by = by,
                                  myages = myages,
                                  empirical_adjustment_factor = 1.8) {
  # Filter for ages 30 and above, excluding the highest age group
  if (is.null(by)) {
    ph.data_2mod <- data.table::copy(ph.data)[istart >= 30 & istart < max(istart)]
  } else {
    ph.data_2mod <- data.table::copy(ph.data)
    ph.data_2mod[, mygroup := .GRP, by = c(by)]
    ph.data_2mod <- ph.data_2mod[mygroup %in% ph.data_2mod[grepl('[0-9]+\\+', get(myages)) & mx == 0]$mygroup]
    ph.data_2mod[, mygroup := NULL]
    ph.data_2mod <- ph.data_2mod[istart >= 30 & istart < max(istart)]
  }

  # Identify the maximum istart value
  max_istart <- max(ph.data$istart)

  # Function to perform log10-linear extrapolation for a single group
  extrapolate_group <- function(group) {
    # Fit log10-linear model: log10(mx) = a + b * istart
    # This is an empirically informed simplification of Gompertz-Makeham law of mortality
    model <- stats::lm(log10(mx) ~ istart, data = group)

    # Extract coefficients
    a <- stats::coef(model)[1] # Makeham age-independent component
    b <- stats::coef(model)[2] # Gompertz age-dependent component

    # Predict mx for the maximum istart value with adjustment
    predicted_mx <- unname(empirical_adjustment_factor * 10^(a + b * max_istart))
    return(predicted_mx)
  }

  # Function to check if any group has mx == 0
  check_for_zero_mx <- function(tempdt, by) {
    # Check for groups where any mx is zero
    zero_mx_groups <- tempdt[, list(any_zero_mx = any(mx == 0)), by = by]

    # Filter for groups where any mx is zero
    problematic_groups <- zero_mx_groups[any_zero_mx == TRUE]

    # Return the problematic groups
    return(problematic_groups)
  }

  if (is.null(by)) {
    # If no strata variables, perform extrapolation on entire dataset
    result <- data.table::data.table(ages = unique(ph.data[istart == max(istart)][[myages]]),
                         predicted_mx = extrapolate_group(ph.data_2mod))
  } else {
    # Check for groups with mx == 0
    problematic_groups <- check_for_zero_mx(ph.data_2mod, by)[, any_zero_mx := NULL]

    if (nrow(problematic_groups) > 0) {
      # Generate a message listing the problematic groups
      problematic_groups <- paste(utils::capture.output(print(problematic_groups, row.names = FALSE, class = FALSE, print.keys = FALSE)), collapse = "\n")

      problematic_groups_message <- paste0(
        "\n\U1F6D1 Your oldest age bin for at least one of your groups had zero deaths. This results in ",
        "\nan age specific death rate (mx) of zero for the oldest age group, which causes problems ",
        "\nin life table calculations. To get around this problem, we tried to extrapolate mx for ",
        "\nthe oldest age bin based on the mx for age bins above 30 years old. However, the ",
        "\nfollowing group(s) also have mx == 0 for at least one other age bin, which prevents ",
        "\n us from modeling mx for the oldest age bin:\n",
        problematic_groups,
        "\nThis almost certainly means that your population is too small for life table estimation.",
        "\nPlease drop these groups from the analysis or ensure the data is correct."
      )

      # Stop the function and inform the user
      stop(paste(problematic_groups_message))
    }

    # Perform extrapolation within each stratum
    result <- ph.data_2mod[, list(ages = unique(ph.data[istart == max(istart)][[myages]]),
                                  predicted_mx = extrapolate_group(.SD)),
                           by = by]
  }

  return(result)
}

# life_table_prep () ----
#' Prepare death data for use with life_table()
#'
#' @description
#' Processes individual-level death data to create a standardized data table.
#' This table is collapsed/aggregated by age bin and optionally, by
#' demographics, for use with [life_table()].
#'
#' @param ph.data a data.table or data.frame. Must contain individual-level
#' death data with the date of birth, date of death, and any demographics which
#' you want to use to aggregate the resulting table.
#'
#' The default value is `ph.data = NULL`.
#'
#' @param cuts integer vector of any length greater than 1 (typically of
#' length ~ 20). It specifies the cut-points for the age groupings to be created
#' in the data. Each number represents the beginning of an interval and the final
#' cut extends through to the maximum age observed. For example, when cuts =
#' c(0, 5, 10, 20), the data will be grouped into ages [0,5), [5,10), [10,20), and [20,
#' infinity).
#'
#' The default is `cuts= c(0, 1, 5, 10, 15, 18, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65,
#' 70, 75, 80, 85)`, which creates the standard age groupings used by WA DOH.
#'
#' @param dobvar character vector of length one identifying a column with
#' the decedent's date of birth. The referenced column must be of class
#' 'date' or class 'character' in the format "YYYY-MM-DD" or "YYYY/MM/DD."
#'
#' The default is `dobvar = "date_of_birth"`, which is the dob variable
#' available in `rads.data::synthetic_death`.
#'
#' @param dodvar character vector of length one identifying a column with
#' the decedent's date of death. The referenced column must be of class
#' 'date' or class 'character' in the format "YYYY-MM-DD" or "YYYY/MM/DD."
#'
#' The default is `dodvar = "date_of_death"`, which is the dod variable
#' available in `rads.data::synthetic_death`.
#'
#' @param by a character vector of indeterminate length. This is used to
#' specify all the variables by which you want to group (a.k.a. stratify) the
#' results. For example, if you specified `by = c('sex',
#' 'race_6')`, the results would be grouped by each combination of sex
#' and race. If you leave it blank (i.e., `by = NULL`), it will only
#' provide the death counts and death fractions by age group
#' described by `cuts`.
#'
#' The default is `by = NULL`
#'
#' @return a data.table with deaths aggregated by any demographics specified in
#' the `by` argument, as well as `ages` (age group), `deaths` (deaths per
#' demographic group and age group), and `fraction` (the mean fraction of the
#' age interval lived by those who died in that interval).
#'
#' @details
#' Note that population data must be merged onto the returned data.table
#' before running it through [life_table()].
#'
#' @export
#' @name life_table_prep
#' @examples
#' \donttest{
#'  # create data set ----
#' set.seed(98104)
#'
#' deaths <- data.table::data.table(
#'   date_of_death = as.Date("2020-01-01") + sample(0:365, 10000, replace = TRUE),
#'   race_eth = rep_len(c("AIAN", "Asian", "Black", "Hispanic", "NHPI", "White"),
#'   length.out = 10000),
#'   gender = sample(c('Male', 'Female'), 10000, replace = TRUE),
#'   year = 2020
#' )
#'
#' # Calculate a date of birth based on a maximum age of 120 years (~43800 days)
#' deaths[, date_of_birth := date_of_death - sample(1:43800, 10000, replace = TRUE)]
#'
#'  # process with life_table_prep ----
#'  output1 <- life_table_prep(ph.data = deaths)
#'  head(output1)
#'
#'  # process with life_table_prep using by argument----
#'  output2 <- life_table_prep(ph.data = deaths, by = c('gender', 'race_eth'))
#'  head(output2)
#' }
#'
life_table_prep <- function(ph.data,
                            cuts = c(0, 1, 5, 10, 15, 18, 20, 25, 30, 35, 40, 45, 50, 55, 60, 65, 70, 75, 80, 85),
                            dobvar = "date_of_birth",
                            dodvar = "date_of_death",
                            by = NULL){
  # Check arguments ----
    # ph.data ----
      ph.data.name <- deparse(substitute(ph.data))

      if(missing(ph.data)){stop("\n\U0001f47f `ph.data`, the name of a data.frame or data.table with line level death data, must be specified.")}

      if(!is.data.frame(ph.data)){
        stop("\n\U0001f47f `ph.data` must be the unquoted name of a data.frame or data.table")
      }

      if(is.data.frame(ph.data) && !data.table::is.data.table(ph.data)){
        data.table::setDT(ph.data)
      }

      ph.data <- data.table::setDT(data.table::copy(ph.data)) # to prevent changing of original by reference

      if(length(intersect(c("start", "end", "dob", "dod"), names(ph.data))) > 1){
        warning("\n\u26A0\ufe0f ph.data has a column named 'start', 'end', 'dob', or 'dod' which was overwritten by this function. \nTo preserve your columns, rename them, and run this function again.")}

    # cuts ----
      if(isTRUE(any(is.na(cuts))) || is.null(cuts) || !is.numeric(cuts)){stop("\n\U0001f47f 'cuts' must be specified as a numeric vector and cannot contain any NA's.")}
      if(length(cuts) <= 1){stop("\n\U0001f47f 'cuts' should be a numeric vector of length >1 and typically of length ~20.")}
      if(min(cuts) < 0){stop("\n\U0001f47f The minimum age in 'cuts' should be zero.")}
      if(max(cuts) > 100){warning("\n\u26A0\ufe0f You're maximum age in 'cuts' is greater than 100. \nYou do not have to change this, but know that ages are top coded at 100.")}

    # dobvar ----
      if(dobvar == "dobvar"){
        stop(paste0("\n\U0001f47f If the argument dobvar == 'dobvar', R will get confused and angry. Please rename the column 'dobvar' and run again."))
      }
      if(!dobvar %in% names(ph.data)){stop("\n\U0001f47f 'dobvar' must specify the name of a date of birth column that exists in ph.data.")}

    # dodvar ----
      if(dodvar == "dodvar"){
        stop(paste0("\n\U0001f47f If the argument dodvar == 'dodvar', R will get confused and angry. Please rename the column 'dodvar' and run again."))
      }
      if(!dodvar %in% names(ph.data)){stop("\n\U0001f47f 'dodvar' must specify the name of a date of death column that exists in ph.data.")}

      if(nrow(ph.data[get(dodvar) < get(dobvar)]) > 0){
        warning(paste0("\n\u26A0\ufe0f There are ", nrow(ph.data[dodvar < dobvar]), " rows where 'dodvar' is less than 'dobvar'. \nThese date pairs had their values set to NA and will only contribute indirectly to the life_table calculations."))
        ph.data[get(dodvar) < get(dobvar), paste0(dodvar) := NA]
        ph.data[get(dodvar) < get(dobvar), paste0(dobvar) := NA]
      }

    # by ----
      if(!is.null(by)){
        group_col_error <- setdiff(by, names(ph.data))
        if(length(group_col_error) > 0){stop(paste0("\U0001f6d1\nThe following `by` values are not column names in `ph.data`: ", paste0(group_col_error, collapse = ', '), "."))}
      }

  # Copy ph.data to prevent changing original by reference ----
    orig_cols <- data.table::copy(names(ph.data))

  # Standardize dob and dod ----
    ph.data[!is.na(get(dobvar)), dob := as.Date(get(dobvar))]
    ph.data[!is.na(get(dodvar)), dod := as.Date(get(dodvar))]

    # confirm that dob and dod are legitimate
    dob_na <- nrow(ph.data[is.na(dob)])/nrow(ph.data)
    dod_na <- nrow(ph.data[is.na(dod)])/nrow(ph.data)
    if(dob_na > 0.01){warning("\n\u26A0\ufe0f More than 1% of the date of birth values are missing. \nPlease check that your variable is of class Date or is of class character in the form 'YYYY-MM-DD' or 'YYYY/MM/DD'. \nDeaths with unknown dob will be distributed proportionately among deaths with known dates of birth.")}
    if(dod_na > 0.01){warning("\n\u26A0\ufe0f More than 1% of the date of death values are missing. \nPlease check that your variable is of class Date or is of class character in the form 'YYYY-MM-DD' or 'YYYY/MM/DD'.")}

  # Properly calculate age at death ----
    ph.data[, death_age := rads::calc_age(dob, dod)]

  # Mark the age bins and time intervals specified by 'cuts' ----
    ph.data[,  ages := cut(death_age, cuts, right = F)]
    ph.data[, ages := gsub("\\[|\\]|\\)", "", ages)]
    ph.data[, ages := gsub("\\,", "-", ages)]
    ph.data[death_age >= max(cuts), ages := paste0(max(cuts), "+")]

  # Calculate proportion of interval lived within the interval in which the person died ----
    ph.data[,  c("start", "end") := data.table::tstrsplit(gsub("\\+", "", ages), "-")]
    ph.data[, c("start", "end") := lapply(.SD, as.integer), .SDcols = c("start", "end")]
    ph.data[start == max(as.numeric(ph.data$start), na.rm = T), end := 100] # set max age == 100 because pop also tops out at 100

    ph.data[, interval.start := lubridate::add_with_rollback(dob, lubridate::years(as.integer(start)))] # intervals starts at birthday + # of years for start of interval
    ph.data[, interval.end := lubridate::add_with_rollback(dob, lubridate::years(1 + as.integer(end))) - 1] # end of interval is 1 day before birthday that would start next interval

    ph.data[, fraction := as.integer(dod - interval.start) / as.integer(interval.end - interval.start)]
    ph.data[fraction > 1, fraction := 1] # for oldest age group, can actually live > 100, but capped at 100 because of pop data, so force max prop to 1

  # Collapse/aggregate  ----
  if(!is.null(by)){
    collapse_cols <- c(by, "ages", "fraction")
  } else {collapse_cols <- c("ages", "fraction")}
  ph.data <- ph.data[, .SD, .SDcols = collapse_cols]
  ph.datasum <- ph.data[, list(deaths = .N, fraction = mean(fraction, na.rm = T)), by = setdiff(collapse_cols, "fraction")]
  data.table::setorderv(ph.datasum, c("ages", setdiff(collapse_cols, "ages")))

  # Ensure every possible combo of by and ages is present ----
  possibleAges <- cut(0:100, cuts, right = F)
  possibleAges <- gsub("\\[|\\]|\\)", "", possibleAges)
  possibleAges <- unique(gsub("\\,", "-", possibleAges))
  possibleAges[is.na(possibleAges)] <- paste0(max(cuts), "+")

  if (!is.null(by)) {

    # For each column in `by`, get full set of observed values (including NA)
    byLevels <- lapply(by, function(col) {
      unique(ph.data[[col]])
    })

    # Cartesian join of all by-values
    possibleBy <- do.call(data.table::CJ, c(byLevels, list(sorted = FALSE)))
    data.table::setnames(possibleBy, by)

    # Add age dimension (full cross-product)
    template <- possibleBy[, list(ages = possibleAges), by = by]

    # Merge completed template with actual summary
    ph.datasum <- merge(
      template,
      ph.datasum,
      by = c("ages", by),
      all.x = TRUE
    )

  } else {

    # No `by` variables -> template only consists of age bins
    template <- data.table::data.table(ages = possibleAges)
    ph.datasum <- merge(template, ph.datasum, by = "ages", all.x = TRUE)
  }

  # Fill missing deaths & fraction
  ph.datasum[is.na(deaths), deaths := 0]
  ph.datasum[is.na(fraction), fraction := 0] # later will be changed to 0.5 when there are zero deaths in an age bin, but keeping it simpler for user of this function


  # return the object from function ----
  #print("Note!! These aggregated deaths need to be merged with population data with the same demographics before running through the life_table() function.")
  return(ph.datasum)

}
