# Introduction to NeuroblastomaPSM

The **NeuroblastomaPSM** (*Neuroblastoma Partitioned Survival Model*)
package documents the cost-effectiveness of Dinutuximab Beta (Qarziba®)
for the treatment of high-risk neuroblastoma patients after stem cell
transplantation.

## Installation

You can install the development version of NeuroblastomaPSM from
[GitHub](https://github.com/) with:

``` r

# install.packages("devtools")
devtools::install_github("W-Mohammed/NeuroblastomaPSM")
```

## Building vignettes without installation

The vignettes are available in the package’s
[website](https://w-mohammed.github.io/NeuroblastomaPSM/articles/).
However, the one can locally build the package vignettes by cloning the
repository, restoring the `renv` library and building documents with:

``` r

# install.packages("renv")
renv::restore()
# install.packages("devtools")
devtools::document()
```
