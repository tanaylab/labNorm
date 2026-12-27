library(tgutil)
library(tidyverse)

l2q <- fread("/net/mraid20/export/tgdata/users/aviezerl/src/mldpEHR-app/backend/rawdata/lab2quantile.csv")
aft <- fread("/net/mraid20/export/tgdata/users/aviezerl/src/mldpEHR-app/backend/rawdata/all_features_with_text.csv")
lab_info <- l2q %>%
    mutate(lab = gsub("\\.quantiles_.+", "", feature)) %>%
    select(feature, label, quantile_file, lab) %>%
    left_join(aft %>% select(feature, units, default_units, conversion, full_name = text_name)) %>%
    select(quantile_file, short_name = label, full_name, units, default_units, conversion, lab) %>%
    # LUC.csv holds the absolute counts (used by "Large unstained cells, Abs"); there are no "%" quantiles
    filter(short_name != "Large unstained cells, %") %>%
    # specific gravity and pH have no units (the upstream table lists "fL" and "/uL")
    mutate(across(c(units, default_units, conversion), ~ ifelse(short_name %in% c("Urine Specific Gravity", "Urine pH"), "", .x))) %>%
    # a hematocrit without units could be a fraction or a percentage, so drop the empty unit
    mutate(
        units = ifelse(short_name == "Hematocrit", sub("^\\|", "", units), units),
        conversion = ifelse(short_name == "Hematocrit", sub("^x\\|", "", conversion), conversion)
    )



refs <- lab_info %>%
    select(quantile_file, short_name, lab) %>%
    left_join(fread("/home/aviezerl/src/lab-trends-site/src/data/tables/normal_reference_ranges_american_board_of_internal_medicine_tidy.tsv")) %>%
    select(short_name, units, variable, value, sex = gender) %>%
    filter(variable %in% c("low", "high")) %>%
    distinct(short_name, units, variable, sex, .keep_all = TRUE) %>%
    pivot_wider(names_from = c("variable", "sex"), values_from = "value") %>%
    as.data.frame() %>%
    select(short_name, low_male, high_male, low_female, high_female)

# ranges that the table gives in other units than the labs' default units
refs <- rows_update(refs, tribble(
    ~short_name, ~low_male, ~high_male, ~low_female, ~high_female,
    "Vitamin B12", 148, 590, 148, 590, # ABIM: 200-800 pg/mL, x 0.7378
    "Vitamin D (25-OH)", 74.9, 150, 74.9, 150, # ABIM: 30-60 ng/mL, x 2.496
    "Urea", 17.2, 42.9, 17.2, 42.9 # ABIM: blood urea nitrogen 8-20 mg/dL, x 60.06 / 28.014 for urea
), by = "short_name")

fwrite(refs, "/home/aviezerl/src/labNorm/data-raw/reference-ranges.csv")

lab_info <- lab_info %>%
    mutate(short_name = ifelse(is.na(short_name), quantile_file, short_name)) %>%
    mutate(short_name = ifelse(short_name == "", quantile_file, short_name)) %>%
    mutate(full_name = ifelse(is.na(full_name), short_name, full_name)) %>%
    left_join(readr::read_csv("data-raw/reference-ranges.csv", show_col_types = FALSE))

# cp /net/mraid20/export/data4/users/nettam/projects/emr/ukbiobank/clalit_conversion_data/ukbb_lab_field_to_clalit_lab.csv data-raw/
ukbb_to_clalit <- fread("data-raw/ukbb_lab_field_to_clalit_lab.csv")

lab_info <- lab_info %>%
    left_join(ukbb_to_clalit %>% select(ukbb_code = field, ukbb_units, lab = track))

fwrite(lab_info, "/home/aviezerl/src/labNorm/data-raw/quantile2feature.csv")


example_labs <- c(
    "WBC", "RBC", "Hemoglobin", "Hematocrit", "Platelets", "MCV",
    "MCH", "MCHC", "RDW", "MPV", "Albumin", "Total Cholesterol",
    "Triglycerides", "BMI", "Iron", "Transferrin", "Ferritin", "Total Globulin",
    "Fibrinogen", "Lymphocytes, Abs", "Lymphocytes, %", "Neutrophils, Abs",
    "Neutrophils, %", "Monocytes, Abs", "Monocytes, %", "Eosinophils, Abs",
    "Eosinophils, %", "Basophils, Abs", "Basophils, %", "Glucose",
    "Urea", "Creatinine", "Uric Acid", "Calcium", "Phosphorus", "Total Protein",
    "HDL Cholesterol", "LDL Cholesterol", "Alk. Phosphatase", "AST",
    "ALT", "GGT", "LDH", "CPK", "Total Bilirubin", "Direct Bilirubin",
    "Hemoglobin A1c", "Sodium", "Potassium", "Vitamin D (25-OH)",
    "TSH", "T3, Free", "T4, Free", "Blood Pressure, Systolic", "Blood Pressure, Diastolic",
    "Vitamin B12", "PSA", "ESR", "CRP", "Amylase", "Folic Acid",
    "Magnesium", "Indirect Bilirubin", "LH", "Estradiol"
)

fwrite(tibble(short_name = example_labs), "/home/aviezerl/src/labNorm/data-raw/example-labs.csv")
