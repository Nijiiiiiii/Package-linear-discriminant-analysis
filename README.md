# lda: Linear Discriminant Analysis in R

In this repository there is a package that implement a linear discriminant analysis (LDA) in R. You give it
data, it learns to predict a category, and then you can use it on new
individuals. It comes with a Shiny app, so you can also use it without writing
code.

## how to install

```r
install.packages("remotes")
remotes::install_github("Nijiiiiiii/Package-linear-discriminant-analysis",
                        subdir = "lda")
library(lda)
```
Or with the .zip or the .tar.gz.

## First example with  `iris`

We want to predict the species of a flower from four  measurements.

```r
X <- iris[, 1:4]     # the variables we use (a data frame)
y <- iris$Species    # what we want to predict (a factor)

model <- LDA$new()   # create the model
model$fit(X, y)      # train it
model$summary()      # look at the details
```

`summary()` shows the variables used, the prior probabilities, the mean of each
class, the classification functions and the covariance matrix. A new individual
goes to the class that has the highest score.

## Predict new individuals

```r
new_data <- iris[c(1, 51, 101), 1:4]

model$predict(new_data)         # the predicted class
model$predict_proba(new_data)   # the probability of each class
```

## Keep only the useful variables

You can ask  the model to select the variables for you, with `"forward"` or
`"backward"`.

```r
model <- LDA$new(variable_selection = "forward", alpha = 0.001)
model$fit(X, y)
model$summary()    # see which variables are used and which are removed
```

## Plots

```r
model$plot("confusion_matrix", X, y)
model$plot("confidence", X, y)
```

## The Shiny app

```r
shiny::runApp(system.file("shiny", package = "lda"))
```

The app has four tabs. Just follow them from left to right:

1. **Load data**: choose a text file (tab, `;` or `,`) or an Excel file. You can also try the `iris` example.
2. **Settings**: choose what you want to predict, the variables to use, and the variable selection. Then click **Fit the model**.
3. **Results**: see the accuracy, the confusion matrix, the tables and the plots.
4. **Predict**: fill a form for one individual, or load a file for many. You can download the predictions.
