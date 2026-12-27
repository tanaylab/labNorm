test_that("ln_normalize returns values", {
    expect_type(ln_normalize(c(1, 2, 3), c(25, 30, 35), c("male", "female", "male"), "Hemoglobin", reference = "Clalit-demo"), "double")
})

test_that("ln_normalize throws errors on invalid inputs", {
    expect_error(ln_normalize(c(1, 2, 3), c(25, 30), c("male", "female", "male"), "Hemoglobin"))
    expect_error(ln_normalize(c(1, 2, 3), c(25, 30, 35), c("male", "female"), "Hemoglobin"))
    expect_error(ln_normalize(c(1, 2, 3), c(25, 30, 35), c("male", "female", "male"), "InvalidLab"))
    expect_error(ln_normalize(c(1, 2, 3), c(25, 30, 35), c("male", "female", "male"), "Hemoglobin", "InvalidUnits"))
    expect_error(ln_normalize(c(1, 2, 3), c(25, 30, 35, 40), c("male", "female", "male"), "Hemoglobin"))
    expect_error(ln_normalize(c(1, 2, 3), c(25, 30), c("male", "female", "male", "female"), "Hemoglobin"))
    expect_error(ln_normalize(c(1, 2, 3), c(25, 30), c("male", "female"), "Hemoglobin"))
})

test_that("ln_normalize handles age and sex vectors of length 1", {
    expect_type(ln_normalize(c(1, 2, 3), 25, "male", "Hemoglobin", reference = "Clalit-demo"), "double")
    expect_type(ln_normalize(c(1, 2, 3), c(25), "male", "Hemoglobin", reference = "Clalit-demo"), "double")
    expect_type(ln_normalize(c(1, 2, 3), 25, c("male"), "Hemoglobin", reference = "Clalit-demo"), "double")
    expect_type(ln_normalize(c(1, 2, 3), c(25), c("male"), "Hemoglobin", reference = "Clalit-demo"), "double")
})

test_that("ln_normalize works", {
    hemoglobin_50 <- hemoglobin_data %>%
        filter(age == 50, sex == "male")

    q <- ln_normalize(
        hemoglobin_50$value,
        hemoglobin_50$age,
        hemoglobin_50$sex,
        "Hemoglobin",
        reference = "Clalit-demo"
    )

    expect_equal(q, LAB_QUANTILES[["Hemoglobin"]][["50.male"]](hemoglobin_50$value))
})

test_that("ln_normalize_multi works", {
    multi_labs_df <- bind_rows(
        hemoglobin_data %>% mutate(lab = "Hemoglobin"),
        creatinine_data %>% mutate(lab = "Creatinine")
    ) %>%
        filter(age == 50, sex == "male")

    multi_labs_df$quantile <- ln_normalize_multi(multi_labs_df, reference = "Clalit-demo")

    expect_equal(
        multi_labs_df$quantile[multi_labs_df$lab == "Hemoglobin"],
        LAB_QUANTILES[["Hemoglobin"]][["50.male"]](multi_labs_df$value[multi_labs_df$lab == "Hemoglobin"])
    )

    expect_equal(
        multi_labs_df$quantile[multi_labs_df$lab == "Creatinine"],
        LAB_QUANTILES[["Creatinine"]][["50.male"]](multi_labs_df$value[multi_labs_df$lab == "Creatinine"])
    )
})

test_that("ln_normalize returns NA when quantiles are missing", {
    expect_equal(ln_normalize(5, 50, "male", "Estradiol", reference = "Clalit-demo"), NA)
})

test_that("ln_normalize_multi fails with missing columns", {
    expect_error(ln_normalize_multi(hemoglobin_data %>% select(-lab), reference = "Clalit-demo"))
    expect_error(ln_normalize_multi(hemoglobin_data %>% select(-age), reference = "Clalit-demo"))
    expect_error(ln_normalize_multi(hemoglobin_data %>% select(-sex), reference = "Clalit-demo"))
})

test_that("ln_normalize returns NA when age is out of range", {
    expect_warning(q <- ln_normalize(c(1:10), 5:14, "male", "Hemoglobin", reference = "Clalit-demo"))
    expect_true(all(is.na(q)))

    expect_warning(q <- ln_normalize(c(1:10), 125:134, "male", "Hemoglobin", reference = "Clalit-demo"))
    expect_true(all(is.na(q)))
})

test_that("ln_normalize fails on NA values when na.rm=FALSE", {
    expect_error(ln_normalize(c(15, 16),
        age = c(50, NA), sex = c("male", "male"), lab = "WBC",
        reference = "Clalit-demo", na.rm = FALSE
    ))
    expect_error(ln_normalize(c(15, 16),
        age = c(50, 60), sex = c("male", NA), lab = "WBC",
        reference = "Clalit-demo", na.rm = FALSE
    ))
    expect_error(ln_normalize(c(15, NA),
        age = c(50, 60), sex = c("male", "male"), lab = "WBC",
        reference = "Clalit-demo", na.rm = FALSE
    ))
})

test_that("ln_normalize_multi fails on NA values when na.rm=FALSE", {
    expect_error(ln_normalize_multi(
        data.frame(
            value = c(15, 16),
            age = c(50, NA), sex = c("male", "male"), lab = "WBC"
        ),
        reference = "Clalit-demo", na.rm = FALSE
    ))

    expect_error(ln_normalize_multi(
        data.frame(
            value = c(15, 16),
            age = c(50, 60), sex = c("male", NA), lab = "WBC"
        ),
        reference = "Clalit-demo", na.rm = FALSE
    ))
    expect_error(ln_normalize_multi(
        data.frame(
            value = c(15, NA),
            age = c(50, 60), sex = c("male", "male"), lab = "WBC"
        ),
        reference = "Clalit-demo", na.rm = FALSE
    ))
})

test_that("ln_normalize works with NA values when na.rm=TRUE", {
    q <- ln_normalize(c(15, 16),
        age = c(50, NA), sex = c("male", "male"), lab = "WBC",
        reference = "Clalit-demo", na.rm = TRUE
    )
    expect_equal(q, c(0.951147651603799, NA), tolerance = 1e-5)
    q <- ln_normalize(c(15, 16),
        age = c(50, 60), sex = c("male", NA), lab = "WBC",
        reference = "Clalit-demo", na.rm = TRUE
    )
    expect_equal(q, c(0.951147651603799, NA), tolerance = 1e-5)

    q <- ln_normalize(c(15, NA),
        age = c(50, 60), sex = c("male", "male"), lab = "WBC",
        reference = "Clalit-demo", na.rm = TRUE
    )
    expect_equal(q, c(0.951147651603799, NA), tolerance = 1e-5)
})

test_that("ln_normalize_multi works with NA values when na.rm=TRUE", {
    q <- ln_normalize_multi(
        data.frame(
            value = c(15, 16),
            age = c(50, NA), sex = c("male", "male"), lab = "WBC"
        ),
        reference = "Clalit-demo", na.rm = TRUE
    )
    expect_equal(q, c(0.951147651603799, NA), tolerance = 1e-5)
    q <- ln_normalize_multi(
        data.frame(
            value = c(15, 16),
            age = c(50, 60), sex = c("male", NA), lab = "WBC"
        ),
        reference = "Clalit-demo", na.rm = TRUE
    )
    expect_equal(q, c(0.951147651603799, NA), tolerance = 1e-5)

    q <- ln_normalize_multi(
        data.frame(
            value = c(15, NA),
            age = c(50, 60), sex = c("male", "male"), lab = "WBC"
        ),
        reference = "Clalit-demo", na.rm = TRUE
    )
    expect_equal(q, c(0.951147651603799, NA), tolerance = 1e-5)
})


test_that("normalization works with different units", {
    hemoglobin_50 <- hemoglobin_data %>%
        filter(age == 50, sex == "male")

    hemoglobin_diff_units <- hemoglobin_50[1:2, ]

    hemoglobin_diff_units$value[1] <- hemoglobin_diff_units$value[1] * 10
    hemoglobin_diff_units$value[2] <- hemoglobin_diff_units$value[2] / 1.61

    q <- ln_normalize(
        hemoglobin_diff_units$value,
        hemoglobin_diff_units$age,
        hemoglobin_diff_units$sex,
        "Hemoglobin",
        c("mg/mL", "mmol/L"),
        reference = "Clalit-demo"
    )

    expect_equal(q, LAB_QUANTILES[["Hemoglobin"]][["50.male"]](hemoglobin_50$value[1:2]))
})

test_that("ln_normalize works with high resolution", {
    skip_on_cran()
    clean_downloaded_data()

    hemoglobin_50 <- hemoglobin_data %>%
        filter(age == 50, sex == "male")

    mockery::stub(ln_normalize, "yesno2", FALSE, depth = 2)

    q <- ln_normalize(
        hemoglobin_50$value,
        hemoglobin_50$age,
        hemoglobin_50$sex,
        "Hemoglobin",
        reference = "Clalit"
    )


    expect_equal(q, pkgenv$Clalit[["Hemoglobin"]][["50.male"]](hemoglobin_50$value))
})

test_that("ln_normalize works with UKBB", {
    skip_on_cran()
    clean_downloaded_data()

    hemoglobin_50 <- hemoglobin_data %>%
        filter(age == 50, sex == "male")

    mockery::stub(ln_normalize, "yesno2", FALSE, depth = 2)
    q <- ln_normalize(
        hemoglobin_50$value,
        hemoglobin_50$age,
        hemoglobin_50$sex,
        "Hemoglobin",
        reference = "UKBB"
    )

    expect_equal(q, pkgenv$UKBB[["Hemoglobin"]][["[50,55).male"]](hemoglobin_50$value))
})


test_that("ln_normalize_ukbb works", {
    skip_on_cran()
    clean_downloaded_data()

    hemoglobin_50 <- hemoglobin_data %>%
        filter(age == 50, sex == "male")

    mockery::stub(ln_normalize_ukbb, "yesno2", FALSE, depth = 2)
    q <- ln_normalize_ukbb(
        hemoglobin_50$value,
        hemoglobin_50$age,
        hemoglobin_50$sex,
        "30020"
    )

    expect_equal(q, pkgenv$UKBB[["Hemoglobin"]][["[50,55).male"]](hemoglobin_50$value))
})

test_that("ln_normalize_clalit works", {
    skip_on_cran()
    clean_downloaded_data()

    hemoglobin_50 <- hemoglobin_data %>%
        filter(age == 50, sex == "male")

    mockery::stub(ln_normalize_clalit, "yesno2", FALSE, depth = 2)
    q <- ln_normalize_clalit(
        hemoglobin_50$value,
        hemoglobin_50$age,
        hemoglobin_50$sex,
        "lab.103"
    )

    expect_equal(q, pkgenv$Clalit[["Hemoglobin"]][["50.male"]](hemoglobin_50$value))
})

test_that("ln_normalize_multi_clalit works", {
    skip_on_cran()
    clean_downloaded_data()

    multi_labs_df <- bind_rows(
        hemoglobin_data %>% mutate(lab_code = "lab.103"),
        creatinine_data %>% mutate(lab_code = "lab.20300")
    ) %>%
        filter(age == 50, sex == "male")

    mockery::stub(ln_normalize_multi_clalit, "yesno2", FALSE, depth = 2)

    multi_labs_df$quantile <- ln_normalize_multi_clalit(
        multi_labs_df
    )

    expect_equal(
        multi_labs_df$quantile[multi_labs_df$lab_code == "lab.103"],
        pkgenv$Clalit[["Hemoglobin"]][["50.male"]](multi_labs_df$value[multi_labs_df$lab_code == "lab.103"])
    )

    expect_equal(
        multi_labs_df$quantile[multi_labs_df$lab_code == "lab.20300"],
        pkgenv$Clalit[["Creatinine"]][["50.male"]](multi_labs_df$value[multi_labs_df$lab_code == "lab.20300"])
    )
})

test_that("ln_normalize_multi_ukbb works", {
    skip_on_cran()
    clean_downloaded_data()

    multi_labs_df <- bind_rows(
        hemoglobin_data %>% mutate(lab_code = "30020"),
        creatinine_data %>% mutate(lab_code = "30700")
    ) %>%
        filter(age == 50, sex == "male")

    mockery::stub(ln_normalize_multi_ukbb, "yesno2", FALSE, depth = 2)

    multi_labs_df$quantile <- ln_normalize_multi_ukbb(
        multi_labs_df
    )

    expect_equal(
        multi_labs_df$quantile[multi_labs_df$lab_code == "30020"],
        pkgenv$UKBB[["Hemoglobin"]][["[50,55).male"]](multi_labs_df$value[multi_labs_df$lab_code == "30020"])
    )

    expect_equal(
        multi_labs_df$quantile[multi_labs_df$lab_code == "30700"],
        pkgenv$UKBB[["Creatinine"]][["[50,55).male"]](ln_convert_units(multi_labs_df$value[multi_labs_df$lab_code == "30700"], units = "umol/L", lab = "Creatinine"))
    )
})

test_that("ln_normalize_ukbb returns NA when code doesn't exist", {
    skip_on_cran()
    clean_downloaded_data()

    hemoglobin_50 <- hemoglobin_data %>%
        filter(age == 50, sex == "male")

    mockery::stub(ln_normalize_ukbb, "yesno2", FALSE, depth = 2)
    expect_warning(q <- ln_normalize_ukbb(
        hemoglobin_50$value,
        hemoglobin_50$age,
        hemoglobin_50$sex,
        "30"
    ))

    expect_equal(q, rep(NA, length(hemoglobin_50$value)))
})

test_that("ln_normalize_clalit returns NA when code doesn't exist", {
    skip_on_cran()
    clean_downloaded_data()

    hemoglobin_50 <- hemoglobin_data %>%
        filter(age == 50, sex == "male")

    mockery::stub(ln_normalize_clalit, "yesno2", FALSE, depth = 2)
    expect_warning(q <- ln_normalize_clalit(
        hemoglobin_50$value,
        hemoglobin_50$age,
        hemoglobin_50$sex,
        "30"
    ))

    expect_equal(q, rep(NA, length(hemoglobin_50$value)))
})

test_that("ln_normalize works for labs with NA default units (#11)", {
    skip_on_cran()
    clean_downloaded_data()

    # MPXI (lab.124) has NA units and NA default units
    mpxi_values <- c(-6, 1.3, 7.4)

    mockery::stub(ln_normalize, "yesno2", FALSE, depth = 2)
    q <- ln_normalize(mpxi_values, 50, "male", "MPXI")
    expect_false(any(is.na(q)))

    expected <- pkgenv$Clalit[["MPXI"]][["50.male"]](mpxi_values)
    expect_equal(q, expected)
    expect_equal(ln_normalize(mpxi_values, 50, "male", "MPXI", units = NA), expected)
    expect_equal(ln_normalize_clalit(mpxi_values, 50, "male", "lab.124"), expected)
    expect_equal(
        ln_normalize_multi(data.frame(value = mpxi_values, age = 50, sex = "male", lab = "MPXI")),
        expected
    )

    # Total:HDL (lab.33300) has "" and "ratio units" as units, and NA default units
    ratio_values <- c(3.3, 4.8, 6.2)
    q <- ln_normalize(ratio_values, 50, "male", "Total:HDL")
    expect_false(any(is.na(q)))

    expected <- pkgenv$Clalit[["Total:HDL"]][["50.male"]](ratio_values)
    expect_equal(q, expected)
    expect_equal(ln_normalize(ratio_values, 50, "male", "Total:HDL", units = NA), expected)
    expect_equal(ln_normalize(ratio_values, 50, "male", "Total:HDL", units = "ratio units"), expected)
    expect_equal(ln_normalize(ratio_values, 50, "male", "Total:HDL", units = c("ratio units", NA, "")), expected)
    expect_equal(ln_normalize_clalit(ratio_values, 50, "male", "lab.33300"), expected)
})

test_that("downloaded data is found in a new session", {
    dir <- withr::local_tempdir()
    withr::local_options(labNorm.dir = dir)
    expect_false(has_reference("Clalit"))
    dir.create(file.path(dir, "Clalit"))
    saveRDS(list(), file.path(dir, "Clalit", "WBC.rds"))
    expect_true(has_reference("Clalit"))
    expect_false(has_reference("UKBB"))
})

test_that("negative values in downloaded data are dropped, except for MPXI", {
    dir <- withr::local_tempdir()
    withr::local_options(labNorm.dir = dir)
    dir.create(file.path(dir, "Clalit"))
    saveRDS(list(), file.path(dir, "Clalit", "WBC.rds"))
    # older downloads have points such as -999999.875 at quantile 0
    f <- approxfun(c(-999999.875, 0, 1), c(0, 0.02, 1), rule = 2)
    saveRDS(list("50.male" = f), file.path(dir, "Clalit", paste0(LAB_TO_FILENAME[["Direct Bilirubin"]], ".rds")))
    saveRDS(list("50.male" = f), file.path(dir, "Clalit", paste0(LAB_TO_FILENAME[["MPXI"]], ".rds")))

    expect_equal(ln_patients_quantile_value(0.01, 50, "male", "Direct Bilirubin"), 0)
    expect_equal(ln_normalize(c(-1, 0.5), 50, "male", "Direct Bilirubin"), c(0.02, 0.51))
    expect_lt(ln_patients_quantile_value(0.01, 50, "male", "MPXI"), 0)
})

test_that("low quantiles of the Clalit data are not negative", {
    skip_on_cran()
    clean_downloaded_data()
    mockery::stub(ln_quantile_value, "yesno2", FALSE, depth = 2)
    res <- ln_quantile_value(0.01, c(50, 89), "female", "Direct Bilirubin", reference = "Clalit")
    expect_true(all(res$value >= 0))
    expect_gte(ln_patients_quantile_value(0.01, 50, "male", "Urine pH"), 4)
})

test_that("an unknown reference gives an error", {
    expect_error(ln_normalize(14, 50, "male", "Hemoglobin", reference = "clalit"), "Invalid reference")
    expect_error(ln_quantile_value(0.5, 50, "male", "Hemoglobin", reference = "clalit"), "Invalid reference")
    expect_error(ln_plot_dist("Hemoglobin", reference = "clalit"), "Invalid reference")
})

test_that("labs without reference data return NA with a warning", {
    # MPXI is not one of the Clalit-demo labs
    expect_warning(q <- ln_normalize(c(1, 2), 50, "male", "MPXI", reference = "Clalit-demo"), "no data")
    expect_true(all(is.na(q)) && length(q) == 2)
})

test_that("labs missing from UKBB return NA with a warning", {
    skip_on_cran()
    expect_warning(q <- ln_normalize(100, 50, "male", "Ferritin", reference = "UKBB"), "no data")
    expect_true(is.na(q))
})

test_that("Clalit-demo clamps values outside its grid", {
    f <- LAB_QUANTILES[["Hemoglobin"]][["50.male"]]
    outside <- range(environment(f)$x) + c(-1, 1)
    expect_equal(ln_normalize(outside, 50, "male", "Hemoglobin", reference = "Clalit-demo"), range(environment(f)$y))
})

test_that("UKBB age 80 uses the 75-80 bin", {
    skip_on_cran()
    q <- ln_normalize(c(27, 27), c(79, 80), "male", "BMI", reference = "UKBB")
    expect_false(is.na(q[2]))
    expect_equal(q[2], q[1])
})

test_that("ln_normalize_multi_clalit and ln_normalize_multi_ukbb use the units column", {
    df <- data.frame(value = 140, age = 50, sex = "male", units = "g/L", lab = "Hemoglobin", lab_code = "lab.103")
    expected <- ln_normalize(14, 50, "male", "Hemoglobin", reference = "Clalit-demo")
    expect_equal(ln_normalize_multi(df, reference = "Clalit-demo"), expected)
    expect_equal(ln_normalize_multi_clalit(df, reference = "Clalit-demo"), expected)
    df$lab_code <- "30020"
    expect_equal(ln_normalize_multi_ukbb(df, reference = "Clalit-demo"), expected)
})

test_that("a column whose name starts with 'units' is not taken as the units", {
    df <- data.frame(value = 14, age = 50, sex = "male", lab = "Hemoglobin", units_note = "g/L")
    expect_equal(ln_normalize_multi(df, reference = "Clalit-demo"), ln_normalize(14, 50, "male", "Hemoglobin", reference = "Clalit-demo"))
})

test_that("ln_normalize_multi handles missing lab names", {
    df <- data.frame(value = c(14, 14), age = 50, sex = "male", lab = c("Hemoglobin", NA))
    expect_error(ln_normalize_multi(df, reference = "Clalit-demo"), "Missing values in")
    q <- ln_normalize_multi(df, reference = "Clalit-demo", na.rm = TRUE)
    expect_equal(q[1], ln_normalize(14, 50, "male", "Hemoglobin", reference = "Clalit-demo"))
    expect_true(is.na(q[2]))
})

test_that("invalid and missing sex values are reported", {
    expect_error(ln_normalize(14, 50, "Male", "Hemoglobin", reference = "Clalit-demo"), "Male")
    expect_error(ln_normalize(14, 50, NA, "Hemoglobin", reference = "Clalit-demo"), "Missing values in sex")
})

test_that("NA lab codes return NA with a warning", {
    expect_warning(q <- ln_normalize_clalit(14, 50, "male", NA, reference = "Clalit-demo"))
    expect_true(is.na(q))
    expect_warning(q <- ln_normalize_ukbb(14, 50, "male", NA, reference = "Clalit-demo"))
    expect_true(is.na(q))
})
