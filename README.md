# Playing With Statistics

This repository contains the R package and supporting material for:

**Stuart Coles, *Playing With Statistics*, Springer.**

The `pws` package provides datasets, functions and simulations used throughout the book.

## Installation

You can install the package directly from GitHub using:

```r
install.packages("remotes")
remotes::install_github("stuart-coles1111/pws")
```

## Using PWS Lab

After installation, launch the console menu for all eight activities and the
PWS Explorer with:

```r
library(pws)
pws_lab()
```

Choose **PWS Explorer** from the menu to explore chapter-by-chapter models and
simulations. To launch PWS Explorer directly, use `launch_pws_explorer()`.

The older function names `stats_lab()` and `launch_stats_lab()` continue to
work as compatibility aliases.

## Book corrections and feedback

If you find an error in the book, have a problem with the accompanying R code or package, or have a suggestion or comment, please let me know by [opening an issue](../../issues).

When reporting a book correction, please give the chapter and page number where possible, together with a brief description of the problem.

Confirmed corrections are recorded in [`Corrections.md`](Corrections.md).

Corrections will be reviewed and, where appropriate, incorporated into subsequent versions of the book or accompanying materials.


## Versions

Released versions of the package will be listed under [Releases](../../releases). The version corresponding to the first published edition of the book will be identified clearly so that the software used with the book can be reproduced.

## Licence

See `LICENSE.md` for details.
