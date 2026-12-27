init_reference <- function(reference) {
    pkgenv[[reference]] <- list()
}

quantiles_file <- function(reference, lab) {
    file.path(getOption("labNorm.dir"), reference, glue("{LAB_TO_FILENAME[[lab]]}.rds"))
}

load_quantiles <- function(reference, lab) {
    # the cache belongs to one data directory: drop it when labNorm.dir changes
    if (!identical(pkgenv$cache_dir, getOption("labNorm.dir"))) {
        init_reference("Clalit")
        init_reference("UKBB")
        pkgenv$cache_dir <- getOption("labNorm.dir")
    }

    if (is.null(pkgenv[[reference]][[lab]])) {
        quantiles <- readRDS(quantiles_file(reference, lab))
        if (lab != "MPXI") {
            # Older downloads of the Clalit data have negative values at the low end of many labs,
            # which no lab except MPXI can have. Drop them and keep the quantiles of the other values,
            # so that low quantiles map to real values.
            quantiles <- lapply(quantiles, function(f) {
                if (!is.function(f) || all(environment(f)$x >= 0)) {
                    return(f)
                }
                keep <- environment(f)$x >= 0
                approxfun(environment(f)$x[keep], environment(f)$y[keep], rule = 2)
            })
        }
        pkgenv[[reference]][[lab]] <- quantiles
    }
    return(pkgenv[[reference]][[lab]])
}

has_reference <- function(reference) {
    if (reference == "Clalit-demo") {
        return(TRUE)
    }
    !is.null(getOption("labNorm.dir")) && file.exists(file.path(getOption("labNorm.dir"), reference, "WBC.rds"))
}

# whether the reference has data for the lab (UKBB lacks some labs, Clalit-demo has only the example labs)
lab_in_reference <- function(lab, reference) {
    if (reference == "Clalit-demo") {
        return(!is.null(LAB_QUANTILES[[lab]]))
    }
    file.exists(quantiles_file(reference, lab))
}

# downloads the reference if needed, and warns if it has no data for the lab
check_reference <- function(lab, reference) {
    if (!(reference %in% c("Clalit", "UKBB", "Clalit-demo"))) {
        cli::cli_abort("Invalid reference: {.val {reference}}. The reference can be one of: {.val {c('Clalit', 'UKBB', 'Clalit-demo')}}.", call = parent.frame(1))
    }
    if (reference %in% c("Clalit", "UKBB") && !has_reference(reference)) {
        ln_download_data()
    }
    if (!lab_in_reference(lab, reference)) {
        cli::cli_warn("The {.val {reference}} reference has no data for lab {.field {lab}}. Returning NA.", call = parent.frame(1))
        return(FALSE)
    }
    return(TRUE)
}

get_norm_func <- function(lab, age, sex, reference) {
    if (reference == "Clalit-demo") {
        return(LAB_QUANTILES[[lab]][[paste0(age, ".", sex)]])
    }
    quantiles <- load_quantiles(reference, lab)
    if (reference == "UKBB") {
        # 5-year bins from 35 to 80; age 80 belongs to the last bin
        age <- as.character(cut(min(age, 79), seq(35, 80, 5), right = FALSE))
        if (is.na(age)) {
            return(NA)
        }
        return(quantiles[[paste0(age, ".", sex)]])
    }
    return(quantiles[[paste0(age, ".", sex)]])
}
