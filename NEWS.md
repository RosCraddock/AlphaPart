# NEWS

## Changes in version 1.0.0

NEW FEATURES

* Removal of centring and scaling functionality in favour of implementing unknown parent (genetic) groups.

* Added new vignette, founders.rmd, with instructions for including unknown parent groups (UPGs) or centering to handling non-zero means in the pedigree founders.

* Added error handling for unknown parent groups with appropriate warnings. This included:
    * If UPGs not detected, test if the complete pedigree founders (both parents unknown) have a mean genetic value consistent with zero. Warning is issued if zero falls outside of the 95% confidence interval
    * If UPGs are detected, tests whether the pooled mean Mendelian sampling residual of the complete pedigree founders (both parents allocated to UPGs) is consistent with zero. Warning is issued if zero falls outside of the 95% confidence interval
    * If UPGs are detected, checks no unknown parents in pedigree founders, checks UPGs included in the pedigree with their own record and both parents unknown, etc.

* Added GitHub Actions workflows for:
    * R-CMD-check - comprehensive package checks across multiple platforms
    * Documentation check - ensures roxygen2 documentation is up to date
    * Test coverage - monitors and reports test coverage
    * Code formatting (lint) - automatic code style checks using ```air```

* New testing to improve the test coverage to 71.61% (as of November 2026)

* Added CONTRIBUTING.rmd with comprehensive guidelines for contributors

CHANGES

* Removed dependencies:
    * reshape
    * RColorBrewer
    * DirectLabel
    * Tibble
    * magrittr

* Added the relevant references for the method and listed key publications using the method

* Improved README and vignettes:
    * intro - complete
    * variance - complete
    * founders - complete
    * samples - TODO
    * genotypes - TODO
    * ibd - TODO

BUG FIXES

* Implemented the 'addSum' parameter and added testing to check functionality

* Resolved depreciation warnings from ggplot() and other packages

---

## Changes in version 0.9.6

FIXES

* Downgrade for package methods from 4.1.3 to 3.6.2 to support old MAC

* Using function ```inherits()``` to test the class of an object

---

## Changes in version 0.9.5

CHANGES

* Removed dependency: ```gdata```

* Added dependency: ```methods```
    
BUG FIXES

* tibble data is converted into data.frame to avoid crash R/RStudio

---

## Changes in version 0.9.4

FIXES

* Internal function to transform tibble data into a data frame (stop crashing)

* Covariance is only returned when the levels of ```colPath``` is higher than 1. 

---

## Changes in version 0.9.1

CHANGES

* Improving performance - memory usage and execution time.
    
    * Execution time was improved in approximately 25%
    
    * Memory usage was improved in approximately 5%

---

## Changes in version 0.9.0

NEW FEATURES

* AlphaPart now  has a method for partitioning trends in genetic mean and variance to understand breeding practices

* New Arguments:

    * center: detect a shift in base population mean and attributes it as parent average effect rather than Mendelian sampling effect

    * scaleEBV: you can define whether is appropriate to center and/or scale the colBV columns in respect to the base population

CHANGES

* New dependencies: dplyr, magrittr

---

## Changes in version 0.8.2

NEW FEATURES

* The AlphaPart now has an associated paper at the Genetics Selection Evolution that you can use to cite the AlphaPart if you use it in a paper.
* DOI: [https://doi.org/10.1186/s12711-021-00600-x](https://doi.org/10.1186/s12711-021-00600-x)
