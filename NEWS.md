# labNorm 1.0.4

* Fix: `ln_normalize` and related functions now work for labs without default units (e.g. MPXI, `lab.124`, which used to return only NA, and ratio labs such as Total:HDL, which used to fail with an "Invalid units" error) (#11).
* Fix: wrong unit conversions for Total Protein, Total Globulin, Transferrin and Hematocrit, and Estradiol values in pmol/L becoming 1 when mixed with other units (#15).
* Fix: the Vitamin B12 and Vitamin D reference ranges were in pg/mL and ng/mL instead of pmol/L and nmol/L.
* Fix: downloaded data was not found in a new R session, so it was downloaded again.
* Fix: `ln_plot_dist()` failed with ggplot2 3.5.0 and later.
* Labs that a reference has no data for (e.g. Ferritin in UKBB) now return NA with a warning instead of an error.
* Fix: "Clalit-demo" returned NA for values beyond its 20 quantile bins, and UKBB returned NA at age 80.
* `ln_normalize_multi_clalit()` and `ln_normalize_multi_ukbb()` now use the `units` column; `ln_normalize_clalit()` and `ln_normalize_ukbb()` have a new `units` argument.
* Fix: `ln_patients_quantile_value()` failed on a missing age or sex; it now returns NA for those rows, and gives an error for quantiles outside 0-1. `ln_quantile_value()` returns `sex` as character, and it and `ln_plot_dist()` give a clear error for missing quantiles.
* `ln_plot_dist()`: the default y range works when some ages have no data, only patients of the plotted lab and sex are drawn, and quantiles that round to the same value give a clear error.
* Removed "Large unstained cells, %": it used the absolute-count reference data.
* Urine Specific Gravity and Urine pH no longer have units ("fL" and "/uL" were wrong), and the Urea reference range is now 17.2-42.9 mg/dL (the ABIM blood urea nitrogen range converted to urea).
* Fix: the Clalit reference data had impossible negative values at the low end of most labs (e.g. -243 for Urine pH, -999999.875 for Direct Bilirubin), so low quantiles in `ln_quantile_value()`, `ln_patients_quantile_value()` and `ln_plot_dist()` could be negative. These values are now dropped (except for MPXI, which can be negative). With the full Clalit data, `ln_normalize()` results change only for values below the lowest non-negative value of the reference; with "Clalit-demo", results for low values change.
* Hematocrit no longer accepts an empty unit, which gave an error.

# labNorm 1.0.3

* Fix: `ln_normalize_ukbb` and `ln_normalize_clalit` now return NA when the lab code is not found in the reference table.
* Require R >= 4.0 

# labNorm 1.0.2

* Added `ln_normalize_ukbb` and `ln_normalize_clalit` utility function for normalizing using lab codes. 
* Fixed the wrong formula for converting hemoglobin A1C from mmol/mol to % 

# labNorm 1.0.1

* Fixed an issue with downloading to home directory in unix (#4)
* Allow NA's when normalizing if `na.rm=TRUE`
* Fix: hang when age wasn't an integer. 

# labNorm 1.0.0

* Initial release.
