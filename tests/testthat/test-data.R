test_that("LAB_DETAILS and LAB_QUANTILES match", {
    expect_true(all(names(LAB_QUANTILES) %in% LAB_DETAILS$short_name))
})

test_that("LAB_QUANTILES are valid", {
    field_names <- expand.grid(sex = c("female", "male"), age = 20:89) %>%
        mutate(s = paste0(age, ".", sex)) %>%
        pull(s)

    purrr::map(LAB_QUANTILES, function(x) {
        expect_true(all(names(x) %in% field_names))
        expect_true(all(field_names %in% names(x)))
        purrr::walk(x, function(y) {
            if (is.function(y)) {
                expect_true(is.function(y))
            } else {
                expect_true(is.na(y))
            }
        })
    })
})

test_that("Clalit data is valid", {
    skip_on_cran()
    if (!ln_data_downloaded()) {
        mockery::stub(ln_download_data, "yesno2", FALSE, depth = 1)
        ln_download_data()
    }
    field_names <- expand.grid(sex = c("female", "male"), age = 20:89) %>%
        mutate(s = paste0(age, ".", sex)) %>%
        pull(s)

    purrr::map(LAB_DETAILS$short_name[!is.na(LAB_DETAILS$clalit_code)], function(lab) {
        x <- load_quantiles("Clalit", lab)
        expect_true(all(names(x) %in% field_names))
        expect_true(all(field_names %in% names(x)))
        purrr::walk(x, function(y) {
            if (is.function(y)) {
                expect_true(is.function(y))
            } else {
                expect_true(is.na(y))
            }
        })
    })

    quantiles <- pkgenv[["Clalit"]]

    expect_true(all(names(quantiles) %in% LAB_DETAILS$short_name[!is.na(LAB_DETAILS$clalit_code)]))
    expect_true(all(LAB_DETAILS$short_name[!is.na(LAB_DETAILS$clalit_code)] %in% names(quantiles)))
})

test_that("UKBB data is valid", {
    skip_on_cran()
    if (!ln_data_downloaded()) {
        mockery::stub(ln_download_data, "yesno2", FALSE, depth = 1)
        ln_download_data()
    }
    field_names <- expand.grid(sex = c("male", "female"), age = levels(cut(35:80, seq(35, 80, 5), right = FALSE))) %>%
        mutate(s = paste0(age, ".", sex)) %>%
        pull(s)

    ukbb_labs <- c(
        "Albumin", "Basophils, %", "Basophils, Abs", "Direct Bilirubin",
        "Total Bilirubin", "BMI", "Blood Pressure, Diastolic", "Blood Pressure, Systolic",
        "CRP", "Calcium", "HDL Cholesterol", "LDL Cholesterol", "Total Cholesterol",
        "Creatinine", "Urine Creatinine", "Eosinophils, %", "Eosinophils, Abs",
        "Estradiol", "GGT", "Glucose", "AST", "ALT", "Hematocrit", "Hemoglobin A1c",
        "Hemoglobin", "Lymphocytes, Abs", "Lymphocytes, %", "MCH", "MCHC",
        "MCV", "Monocytes, Abs", "Monocytes, %", "MPV", "Neutrophils, Abs",
        "Neutrophils, %", "PCT", "PDW", "Alk. Phosphatase", "Phosphorus",
        "Platelets", "Total Protein", "RBC", "RDW", "Triglycerides",
        "Urea", "Vitamin D (25-OH)", "WBC", "NRBC"
    )



    purrr::map(ukbb_labs, function(lab) {
        x <- load_quantiles("UKBB", lab)
        expect_true(all(names(x) %in% field_names))
        expect_true(all(field_names %in% names(x)))
        purrr::walk(x, function(y) {
            if (is.function(y)) {
                expect_true(is.function(y))
            } else {
                expect_true(is.na(y))
            }
        })
    })

    quantiles <- pkgenv[["UKBB"]]

    expect_true(all(names(quantiles) %in% LAB_DETAILS$short_name))
})

test_that("all default units are in units", {
    purrr::map2(LAB_DETAILS$default_units, LAB_DETAILS$units, function(default_units, units) {
        if (!is.na(default_units)) {
            expect_true(default_units %in% units)
        }
    })
})

test_that("UNITS_CONVERSION and LAB_DETAILS are compatible", {
    purrr::map2(UNITS_CONVERSION, LAB_DETAILS$units, function(conversion, units) {
        expect_true(all(names(conversion) %in% units))
        expect_true(all(units %in% names(conversion)))
    })
})

test_that("UNITS_CONVERSION are valid", {
    purrr::map(UNITS_CONVERSION, function(x) {
        expect_true(all(sapply(x, is.function)))
    })
})

test_that("default units convert to themselves", {
    purrr::map2(LAB_DETAILS$default_units, LAB_DETAILS$short_name, function(default_units, lab) {
        if (!is.na(default_units)) {
            f <- UNITS_CONVERSION[[lab]][[which(names(UNITS_CONVERSION[[lab]]) == default_units)]]
            expect_equal(f(c(1, 7)), c(1, 7), label = lab)
        }
    })
})

test_that("every listed unit can be converted", {
    # Hematocrit used to list "" as a unit, which ln_convert_units() could not look up
    purrr::walk2(LAB_DETAILS$units, LAB_DETAILS$short_name, function(units, lab) {
        for (unit in units) {
            expect_no_error(ln_convert_units(1, unit, lab), message = paste(lab, unit))
        }
    })
    expect_error(ln_convert_units(42, "", "Hematocrit"), "Invalid units")
})

test_that("Clalit-demo has no negative values", {
    has_negative <- unlist(lapply(LAB_QUANTILES, function(l) sapply(l, function(f) is.function(f) && any(environment(f)$x < 0))))
    expect_false(any(has_negative))
})

test_that("all labs have units conversion", {
    expect_true(all(names(UNITS_CONVERSION) %in% LAB_DETAILS$short_name))
    expect_true(all(LAB_DETAILS$short_name %in% names(UNITS_CONVERSION)))
})
