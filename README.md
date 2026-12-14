# modelador

A point and click interface for **linear** (`lm`), **generalized linear**
(`glm`) and **multinomial** models, in the spirit of
esquisse but for models instead of plots.

## Install

    # from a local checkout
    install.packages("modelador", repos = NULL, type = "source")

    # or with remotes
    remotes::install_github("your-user/modelador")

## Use

    library(modelador)
    modelador()

The application opens with five tabs:

1. **Data** - import a CSV or XLSX file, inspect the variables (type, missing
   values, range) and look at the pairwise correlations with a `ggpairs` plot.
2. **Linear regression** - drag variables into the *response* and *predictors*
   areas. Right click a variable to transform it (`log(x)`, `x^2`,
   `scale(x)`, `factor(x)`, ...). The model is fitted as soon as the chips are
   in place, and the panel shows the coefficients, R2, adjusted R2, AIC, BIC,
   residual SD and the F statistic.
3. **GLM** - the same builder with a family and a link, plus a multinomial
   mode based on `nnet::multinom`.
4. **Auto / Modify** - the models you saved, with the possibility of
   reloading them in the builder, changing the variables, or optimizing them
   automatically with a stepwise procedure (AIC, AICc or BIC).
5. **Comparison & assumptions** - drop up to three models to compare their
   statistics and to check the assumptions (residuals vs fitted, Q-Q,
   scale-location, leverage, Breusch-Pagan, Shapiro-Wilk, Durbin-Watson and
   influential observations).

A model is **not** added to the registry until you press *Save model* and give
it a name. The saved models live in the session; the data set and the models
disappear when the application is closed.

## Layout

The application keeps the size of the browser window: the navigation bar stays
at the top and the content of the active tab scrolls inside the window, so the
coefficients, the R code and the diagnostics are always reachable, even on a
small screen. The long tables (preview, coefficients, comparison) scroll
inside their own box and the wide ones scroll horizontally.

## Embedding

    shiny::shinyApp(
      ui = modelador::modelador_module("mod"),
      server = function(input, output, session) {
        modelador::modelador_module_server("mod")
      }
    )

## Notes

* The transformations are inserted in the formula itself, so the exported code
  is exactly what you see on the screen: `lm(y ~ log(price) + I(discount^2))`.
* For generalized linear models the R2 values shown are pseudo R2 (McFadden,
  Cox-Snell, Nagelkerke), never the OLS R2.
* The automatic optimization keeps the transformed terms fixed: only the raw
  variables of the data set can be added or removed.
* A saved model stays bound to the data set it was fitted on. If another file
  is loaded afterwards, the optimization still refits the model on its own
  variables and says so in the panel.

## Demo data

The *Data* tab ships with a demo data set (sales of 220 observations) and the
package also contains two more files used to try the other tabs:

- inst/extdata/demo_sales.csv - continuous response (linear regression)
- inst/extdata/demo_logistic.csv - binary response (binomial GLM)
- inst/extdata/demo_multinom.csv - three level response (multinomial)
- inst/extdata/demo_sales.xlsx - the same data in Excel format, to test the
  spreadsheet importer

## Notes on the pairwise plot

The *Pairwise correlations* panel uses GGally::ggpairs() when the installed
versions of ggplot2 and GGally are compatible (GGally 2.3 or later). With older
combinations it falls back on an equivalent matrix drawn with ggplot2 only
(scatter plots, histograms and Pearson correlations), so the panel always works.

## Requirements

R >= 4.1. The package is built on shiny, bslib and ggplot2. GGally is
optional: it is only used for the pairwise plot when a compatible version is
installed.

## License

GPL-3.
