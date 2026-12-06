# Edmonton, Built

How Edmonton grew, block by block and megawatt by megawatt: every building permit since 2009, animated on the city map, alongside Edmonton-area electricity load from 2015 to 2025.

**Status:** in progress.

## Chapters

| Chapter | Question |
|---|---|
| Growing out | Where did the city build, month by month since 2009? |
| Growing up | Where is new housing densifying? |
| Permit to keys | How long does it take to go from application to issued permit to occupancy? |
| Powering the growth | How has Edmonton-area electricity load changed as the city added homes? |

## Stack

R, `targets`, `renv`, `sf`, `ggplot2`, `gganimate`, `rayshader`, Quarto, GitHub Actions.

## Reproduce

```r
renv::restore()
targets::tar_make()
```

## Data sources

- City of Edmonton Open Data: General Building Permits, neighbourhood boundaries. Contains information licensed under the Open Government Licence – Edmonton.
- Alberta Electric System Operator (AESO): planning-area hourly load and generation.

This is an independent analysis and is not affiliated with the City of Edmonton or the AESO.
