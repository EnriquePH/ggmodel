
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ggmodel

[![R](https://img.shields.io/badge/R-%E2%89%A5%204.1.0-blue)](https://cran.r-project.org/)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue)](LICENSE.md)

R package to `ggplot2` Machine Learning models: error rate and variable
importance of `randomForest` models, and `caret` confusion matrices.

## Installation

You can install the development version of `ggmodel` from
[GitHub](https://github.com/EnriquePH/ggmodel) with:

``` r
# install.packages("pak")
pak::pak("EnriquePH/ggmodel")
```

## Example

``` r
library(ggmodel)

set.seed(1)
model <- randomForest::randomForest(Species ~ ., data = iris,
                                    ntree = 200, importance = TRUE)

ggplotModel(model)
```

![](man/figures/README-example-1.png)<!-- -->

``` r
ggMeanDecreaseAccuracy(model)
```

![](man/figures/README-example-2.png)<!-- -->

``` r
ggMeanDecreaseGini(model)
```

![](man/figures/README-example-3.png)<!-- -->

``` r

m <- caret::confusionMatrix(predict(model), iris$Species)
ggConfusionMatrix(m)
```

![](man/figures/README-example-4.png)<!-- -->

Models trained with `caret::train(method = "rf")` work too: pass their
`finalModel`.

## Links

[Package ‘caret’](https://CRAN.R-project.org/package=caret)
