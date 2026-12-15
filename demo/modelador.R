## The modelador application is interactive: it is started with
##
##     library(modelador)
##     modelador()
##
## This demo shows the parts of the package that can be used from R.

library(modelador)

# The transformations that can be applied to a variable in the builder.
print(modelador_transform_catalogue())

# Reading a data set with the reader used by the application.
path <- system.file('extdata', 'demo_sales.csv', package = 'modelador')
if (nzchar(path)) {
  sales <- modelador_read_file(path)
  print(head(sales))
}
