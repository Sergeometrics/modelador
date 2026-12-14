# modelador 0.1.0

First release.

* Five tabs: data, linear regression, generalized linear models, automatic
  optimization and comparison of models.
* Drag and drop variables into the response and predictor areas, with a
  contextual menu to transform them (log, log10, log1p, sqrt, square, cube,
  poly, scale, center, factor).
* Live fitting with R2, adjusted R2, AIC, BIC, residual SD, the F statistic, the
  significance of every coefficient and the generated R code.
* Models are only added to the registry when the user saves them.
* Automatic optimization with an AIC, AICc or BIC criterion, available for
  linear, generalized linear and multinomial models.
* Comparison of up to three models with residual diagnostics and assumption
  tests (Breusch-Pagan, Shapiro-Wilk, Durbin-Watson, Cook distance).
* Saved models keep the data set they were fitted on, so the automatic
  optimization never refits them on the wrong variables.
