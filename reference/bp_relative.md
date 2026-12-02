# Compute Blood Pressure Z-score and Percentile

Computes z-scores and percentiles for observed BP values against
expected values (\\\mu, \sigma\\) from a specified reference (currently
only NHBPEP Fourth Report is available). For `ref = "NICE/BHF"`,
z-scores are not defined and `NA` is returned with a message.

## Usage

``` r
bp_relative(bp_value, ..., .quiet = FALSE)
```

## Arguments

- bp_value:

  Numeric vector of observed BP values (mmHg).

- ...:

  Arguments passed on to
  [`.bp_validate_demo_input`](https://rcpch.github.io/npdar/reference/dot-bp_validate_demo_input.md)

  `bp_type`

  :   Character; `"systolic"` or `"diastolic"`.

  `sex`

  :   Vector of sex codes in your data. Will be mapped to `"male"` or
      `"female"` using `male_code` and `female_code`. Values not
      matching these codes become `NA`.

  `male_code,female_code`

  :   Scalar values that identify the male and female codes in `sex`
      (e.g., `1` and `2`, or `"M"` and `"F"`).

  `height_z`

  :   Numeric vector of height z-scores. Must already be z-transformed
      (e.g., US CDC, UK-WHO).

  `height_limit`

  :   Positive numeric; z-scores with `|z| > height_limit` are treated
      as invalid and set to `NA`. Default `5`.

  `age_years`

  :   Numeric vector of ages in years.

  `ref`

  :   Reference: `"Fourth Report"` (children/adolescents, 0-17) or
      `"NICE/BHF"` (adults, \>17).

- .quiet:

  Logical; suppress validation messages (default `FALSE`).

## Value

A tibble with two columns: `zscore` and `percentile` (0-100). `NA` where
expected BP could not be computed (e.g., invalid inputs or adult
reference).

## References

National High Blood Pressure Education Program Working Group on High
Blood Pressure in Children and Adolescents (2004). “The Fourth Report on
the Diagnosis, Evaluation, and Treatment of High Blood Pressure in
Children and Adolescents.” *Pediatrics*, **114**(2), 555–576.
[doi:10.1542/peds.114.2.S2.555](https://doi.org/10.1542/peds.114.2.S2.555)
. Paediatric BP categories.

National Institute for Health and Care Excellence (n.d.).
“Hypertension.” Clinical Knowledge Summaries; adult BP categories,
<https://cks.nice.org.uk/topics/hypertension/>.

British Heart Foundation (n.d.). “High blood pressure.” Adult BP
categories,
<https://www.bhf.org.uk/informationsupport/risk-factors/high-blood-pressure>.

NHS Digital (n.d.). “National Diabetes Audit Core Report 1, 2020-21:
Methodology.” Adult BP range,
<https://digital.nhs.uk/data-and-information/publications/statistical/national-diabetes-audit/core-report-1-2020-21/methodology>.

Royal College of Paediatrics and Child Health (n.d.). “National
Paediatric Diabetes Audit: Transparency and open data.” Paediatric BP
range,
<https://www.rcpch.ac.uk/work-we-do/clinical-audits/npda/transparency-open-data>.

Royal College of Paediatrics and Child Health (n.d.). “RCPCH Digital
Growth Charts API.” Python library for paediatric SDS calculation,
<https://growth.rcpch.ac.uk/>.

Vogel M (n.d.). *childsds: Data and Methods Around Reference Values in
Pediatrics*.
[doi:10.32614/CRAN.package.childsds](https://doi.org/10.32614/CRAN.package.childsds)
. R package for paediatric SDS calculation,
<https://CRAN.R-project.org/package=childsds>.

## See also

Other BP functions:
[`.bp_message()`](https://rcpch.github.io/npdar/reference/dot-bp_message.md),
[`.bp_resolve_limit()`](https://rcpch.github.io/npdar/reference/dot-bp_resolve_limit.md),
[`.bp_validate_demo_input()`](https://rcpch.github.io/npdar/reference/dot-bp_validate_demo_input.md),
[`bp_assess()`](https://rcpch.github.io/npdar/reference/bp_assess.md),
[`bp_category()`](https://rcpch.github.io/npdar/reference/bp_category.md),
[`bp_expected()`](https://rcpch.github.io/npdar/reference/bp_expected.md),
[`bp_family`](https://rcpch.github.io/npdar/reference/bp_family.md)

## Examples

``` r
# Z-score and percentile for systolic BP in children using Fourth Report:
bp_relative(
  bp_value = c(95, 110, 130),
  bp_type = "systolic",
  sex = c("M","F","M"),
  male_code = "M", female_code = "F",
  height_z = c(0, 0.5, -1),
  age_years = c(8, 12, 16),
  ref = "Fourth Report"
)
#> # A tibble: 3 × 2
#>   zscore percentile
#>    <dbl>      <dbl>
#> 1 -0.375       35.4
#> 2  0.298       61.7
#> 3  1.53        93.6
```
