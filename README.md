# The Male–Female Suicide Gap Across Countries

STAT 499 Special Study, San Diego State University, December 2026.

This project examines why the ratio of male to female suicide rates differs between countries. It uses registered death data from the WHO Mortality Database (2017–2019) and tests four country-level predictors :  post-socialist transition, income inequality (Gini), the male–female heavy drinking gap, and the divorce rate.


## R packages

`tidyverse`, `readxl`, `broom`, `car`, `lmtest`, `sandwich`

```r
install.packages(c("tidyverse", "readxl", "broom", "car", "lmtest", "sandwich"))
```

## Data not included

The WHO mortality file is larger than GitHub's upload limit.


| `Morticd10_part5` | WHO Mortality Database, ICD-10 deaths, part 5 (2017 onward) | https://www.who.int/data/data-collection-tools/who-mortality-database (Downloads section). Accessed November 2026. |


## Notes

- Suicide is defined as ICD-10 X60–X84 (cause 1101 for countries reporting in List 101).
- Rates are crude (not age-standardized), pooled over 2017–2019.
- The outcome is the log of the male-to-female rate ratio.
- Analysis is at the country level; results are associations, not causal effects.
