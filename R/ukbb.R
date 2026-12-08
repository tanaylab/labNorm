
#' Normalize UKBB labs to age and sex
#'
#' @param lab_code UKBB lab code (e.g. 30020 for hemoglobin). You can see the available labs by running \code{ln_ukbb_labs()}. For \code{ln_normalize_ukbb}, \code{units = NULL} means the UKBB units of the lab (the \code{ukbb_units} column of \code{ln_ukbb_labs()}).
#'
#' @examples
#' \dontrun{
#' hemoglobin_data1 <- hemoglobin_data
#' hemoglobin_data1$age <- 50
#' hemoglobin_data1$quantile <- ln_normalize_ukbb(
#'     hemoglobin_data1$value,
#'     hemoglobin_data1$age,
#'     hemoglobin_data1$sex,
#'     "30020"
#' )
#'
#' head(hemoglobin_data1)
#' }
#'
#' @export
#' @rdname ln_normalize
ln_normalize_ukbb <- function(values, age, sex, lab_code, reference = "UKBB", na.rm = FALSE, units = NULL) {
    if (!ln_ukbb_lab_code_exists(lab_code)) {
        cli::cli_warn("Lab code {lab_code} does not exist in the UKBB reference. Returning NA.")
        return(rep(NA, length(values)))
    }
    if (is.null(units)) {
        units <- ln_ukbb_units(lab_code)
    }
    ln_normalize(values = values, age = age, sex = sex, units = units, lab = ln_ukbb_name(lab_code), reference = reference, na.rm = na.rm)
}

#' Normalize UKBB multiple labs for age and sex
#'
#' @examples
#' \dontrun{
#' library(dplyr)
#' multi_labs_df <- bind_rows(
#'     hemoglobin_data %>% mutate(age = 50, lab_code = "30020"),
#'     creatinine_data %>% mutate(age = 50, lab_code = "30700")
#' )
#'
#'
#' multi_labs_df$quantile <- ln_normalize_multi_ukbb(multi_labs_df)
#'
#' head(multi_labs_df)
#' }
#'
#' @rdname ln_normalize
#' @export
ln_normalize_multi_ukbb <- function(labs_df, reference = "UKBB", na.rm = FALSE) {
    normalize_by_lab(labs_df, "lab_code", na.rm, function(code, df) {
        ln_normalize_ukbb(df$value, df$age, df$sex, code, reference = reference, na.rm = na.rm, units = df[["units"]])
    })
}

#' Normalize Clalit multiple labs for age and sex
#'
#' @examples
#' library(dplyr)
#' multi_labs_df <- bind_rows(
#'     hemoglobin_data %>% mutate(lab_code = "lab.103"),
#'     creatinine_data %>% mutate(lab_code = "lab.20300")
#' )
#' \donttest{
#' multi_labs_df$quantile <- ln_normalize_multi_clalit(multi_labs_df)
#' }
#' # on the demo data
#' \dontshow{
#' multi_labs_df$quantile <- ln_normalize_multi_clalit(multi_labs_df, reference = "Clalit-demo")
#' }
#' head(multi_labs_df)
#'
#' @rdname ln_normalize
#' @export
ln_normalize_multi_clalit <- function(labs_df, reference = "Clalit", na.rm = FALSE) {
    normalize_by_lab(labs_df, "lab_code", na.rm, function(code, df) {
        ln_normalize_clalit(df$value, df$age, df$sex, code, reference = reference, na.rm = na.rm, units = df[["units"]])
    })
}

ln_ukbb_units <- function(lab_code) {
    LAB_DETAILS %>%
        filter(ukbb_code == lab_code) %>%
        pull(ukbb_units)
}

ln_ukbb_name <- function(lab_code) {
    LAB_DETAILS %>%
        filter(ukbb_code == lab_code) %>%
        pull(short_name)
}

# the code columns contain NA, and NA %in% c(NA) is TRUE
ln_ukbb_lab_code_exists <- function(lab_code) {
    !is.na(lab_code) & lab_code %in% LAB_DETAILS$ukbb_code
}

ln_clalit_lab_code_exists <- function(lab_code) {
    !is.na(lab_code) & lab_code %in% LAB_DETAILS$clalit_code
}

#' Get available UKBB labs
#'
#' @return A data frame with the available UKBB labs.
#'
#' @examples
#' ln_ukbb_labs()
#'
#' @export
ln_ukbb_labs <- function() {
    LAB_DETAILS %>%
        select(short_name, long_name, ukbb_code, ukbb_units) %>%
        filter(!is.na(ukbb_code))
}

#' Normalize Clalit labs to age and sex
#'
#' @param lab_code Clalit lab code (e.g. "lab.103" for hemoglobin). You can see the available labs by running \code{ln_ukbb_labs()}.
#'
#' @examples
#' \dontrun{
#' hemoglobin_data$quantile <- ln_normalize_clalit(
#'     hemoglobin_data$value,
#'     hemoglobin_data$age,
#'     hemoglobin_data$sex,
#'     "lab.103"
#' )
#' }
#'
#' @export
#' @rdname ln_normalize
ln_normalize_clalit <- function(values, age, sex, lab_code, reference = "Clalit", na.rm = FALSE, units = NULL) {
    if (!ln_clalit_lab_code_exists(lab_code)) {
        cli::cli_warn("Lab code {lab_code} does not exist in the Clalit reference. Returning NA.")
        return(rep(NA, length(values)))
    }
    # the default units are the Clalit units
    ln_normalize(values = values, age = age, sex = sex, lab = ln_clalit_name(lab_code), units = units, reference = reference, na.rm = na.rm)
}

ln_clalit_name <- function(lab_code) {
    LAB_DETAILS %>%
        filter(clalit_code == lab_code) %>%
        pull(short_name)
}
