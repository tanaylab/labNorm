# labNorm 1.0.4

* Fix: `ln_normalize` and related functions now work for labs without default units (e.g. MPXI, `lab.124`, which used to return only NA, and ratio labs such as Total:HDL, which used to fail with an "Invalid units" error) (#11).
* Fix: wrong unit conversions for Total Protein, Total Globulin, Transferrin and Hematocrit, and Estradiol values in pmol/L becoming 1 when mixed with other units (#15).
* Fix: the Vitamin B12 and Vitamin D reference ranges were in pg/mL and ng/mL instead of pmol/L and nmol/L.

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
