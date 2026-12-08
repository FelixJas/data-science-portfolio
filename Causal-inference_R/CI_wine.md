Causal Inference for Wine Quality Assessment
================

# Causal Inference for Wine Quality Assessment

## Preliminaries

### Loading data

``` r
data_raw <- read.csv("winequality-white.csv", sep=";")
head(data_raw)
```

    ##   fixed.acidity volatile.acidity citric.acid residual.sugar chlorides
    ## 1           7.0             0.27        0.36           20.7     0.045
    ## 2           6.3             0.30        0.34            1.6     0.049
    ## 3           8.1             0.28        0.40            6.9     0.050
    ## 4           7.2             0.23        0.32            8.5     0.058
    ## 5           7.2             0.23        0.32            8.5     0.058
    ## 6           8.1             0.28        0.40            6.9     0.050
    ##   free.sulfur.dioxide total.sulfur.dioxide density   pH sulphates alcohol
    ## 1                  45                  170  1.0010 3.00      0.45     8.8
    ## 2                  14                  132  0.9940 3.30      0.49     9.5
    ## 3                  30                   97  0.9951 3.26      0.44    10.1
    ## 4                  47                  186  0.9956 3.19      0.40     9.9
    ## 5                  47                  186  0.9956 3.19      0.40     9.9
    ## 6                  30                   97  0.9951 3.26      0.44    10.1
    ##   quality
    ## 1       6
    ## 2       6
    ## 3       6
    ## 4       6
    ## 5       6
    ## 6       6

### Inspecting data

#### Plotting raw data

``` r
variable_names <- names(data_raw)

# Add a small value to zeros in citric.acid, such that log transforms can be applied
# The rest of the variables seem all positive
data_plot <- data_raw
data_plot$citric.acid[data_plot$citric.acid == 0] <- 0.00000001

# Create a directory to save plots if needed
plot_directory = "plots_A2"

if (!dir.exists(plot_directory)) {
  dir.create(plot_directory)
}

# Loop through variable pairs for plotting
for (i in 1:(length(variable_names) - 1)) {
  for (j in (i + 1):length(variable_names)) {
    #if (i == 1 & j == 2){
      var_x <- variable_names[i]
      var_y <- variable_names[j]

      # Base plot
      plot(data_plot[[var_x]], data_plot[[var_y]],
           xlab = var_x, ylab = var_y,
           pch = 19, main = paste(var_y, "vs", var_x))

      # Fit linear model
      model <- lm(data_plot[[var_y]] ~ data_plot[[var_x]])
      abline(model, col = 2)

      # Extract and display coefficient and p-value
      summary_model <- summary(model)
      coef <- summary_model$coefficients[2, "Estimate"]
      pval <- summary_model$coefficients[2, "Pr(>|t|)"]
      text(x = 0.7 * max(data_plot[[var_x]], na.rm = TRUE),
           y = 0.9 * max(data_plot[[var_y]], na.rm = TRUE),
           labels = paste("Coeff =", round(coef, 3), "\nP-value =", round(pval, 3)), col = "blue")

      # Save the plot
      file_name <- paste0(plot_directory, "/", var_y, "_vs_", var_x, ".png")
      dev.copy(png, file_name)
      dev.off()

      # Log transformation plots
      if (all(data_plot[[var_x]] > 0) && all(data_plot[[var_y]] > 0)) { # Log works only for positive values
        plot(log(data_plot[[var_x]]), log(data_plot[[var_y]]),
             xlab = paste("log(", var_x, ")", sep = ""),
             ylab = paste("log(", var_y, ")", sep = ""),
             pch = 19, main = paste("log(", var_y, ") vs log(", var_x, ")"))

        # Fit linear model for log-transformed data
        model_log <- lm(log(data_plot[[var_y]]) ~ log(data_plot[[var_x]]))
        abline(model_log, col = 2)

        # Extract and display coefficient and p-value for log-transformed data
        summary_model_log <- summary(model_log)
        coef_log <- summary_model_log$coefficients[2, "Estimate"]
        pval_log <- summary_model_log$coefficients[2, "Pr(>|t|)"]
        text(x = 0.7 * max(log(data_plot[[var_x]]), na.rm = TRUE),
             y = 0.9 * max(log(data_plot[[var_y]]), na.rm = TRUE),
             labels = paste("Coeff =", round(coef_log, 3), "\nP-value =", round(pval_log, 3)), col = "blue")

        # Save the log-transformed plot
        log_file_name <- paste0(plot_directory, "/", var_y, "_vs_log_", var_x, ".png")
        dev.copy(png, log_file_name)
        dev.off()
    #}
    }
  }
}
```

#### Residual plots

``` r
#Create a directory to save residual plots if needed
plot_directory = "res_plots_A2"
if (!dir.exists(plot_directory)) {
  dir.create(plot_directory)
}

# Loop through variable pairs for residual plots
for (i in 1:(length(variable_names) - 1)) {
  for (j in (i + 1):length(variable_names)) {
    var_x <- variable_names[i]
    var_y <- variable_names[j]

    # Fit the linear model for raw data
    model_raw <- lm(data_plot[[var_y]] ~ data_plot[[var_x]])
    residuals_raw <- residuals(model_raw)

    # Plot residuals for raw data
    plot(data_plot[[var_x]], residuals_raw,
         xlab = var_x, ylab = paste("Residuals of", var_y),
         pch = 19, main = paste("Residuals of", var_y, "vs", var_x))

    # Add a horizontal line at zero (representing the fitted model)
    abline(h = 0, col = "red", lwd = 2, lty = 2)

    # Save the residual plot for raw data
    file_name_raw <- paste0(plot_directory, "/raw_residuals_", var_y, "_vs_", var_x, ".png")
    dev.copy(png, file_name_raw)
    dev.off()

    # If both variables are positive, do the same for log-transformed data
    if (all(data_plot[[var_x]] > 0) && all(data_plot[[var_y]] > 0)) {
      # Fit the linear model for log-transformed data
      model_log <- lm(log(data_plot[[var_y]]) ~ log(data_plot[[var_x]]))
      residuals_log <- residuals(model_log)

      # Plot residuals for log-transformed data
      plot(log(data_plot[[var_x]]), residuals_log,
           xlab = paste("log(", var_x, ")", sep = ""),
           ylab = paste("Residuals of log(", var_y, ")", sep = ""),
           pch = 19, main = paste("Residuals of log(", var_y, ") vs log(", var_x, ")"))

      # Add a horizontal line at zero (representing the fitted model)
      abline(h = 0, col = "red", lwd = 2, lty = 2)

      # Save the residual plot for log-transformed data
      file_name_log <- paste0(plot_directory, "/log_residuals_", var_y, "_vs_", var_x, ".png")
      dev.copy(png, file_name_log)
      dev.off()
    }
  }
}
```

### Preprocessing

#### Applying log to alcohol seems useful

``` r
hist(data_raw$chlorides)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
hist(data_raw$alcohol)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-4-2.png)<!-- -->

``` r
var_x <- "chlorides"
var_y <- "alcohol"
plot_directory = "res_plots_A2"
data_plot = data_raw

if (all(data_plot[[var_x]] > 0) && all(data_plot[[var_y]] > 0)) {
      # Fit the linear model for log-transformed data
      model_log <- lm(data_plot[[var_y]] ~ log(data_plot[[var_x]]))
      residuals_log <- residuals(model_log)

      # Plot residuals for log-transformed data
      plot(log(data_plot[[var_x]]), residuals_log,
           xlab = paste("log(", var_x, ")", sep = ""),
           ylab = paste("Residuals of ", var_y, "", sep = ""),
           pch = 19, main = paste("Residuals of ", var_y, " vs log(", var_x, ")"))

      # Add a horizontal line at zero (representing the fitted model)
      abline(h = 0, col = "red", lwd = 2, lty = 2)

      # Save the residual plot for log-transformed data
      file_name_log <- paste0(plot_directory, "/log_residuals_", var_y, "_vs_", var_x, ".png")
      dev.copy(png, file_name_log)
      dev.off()
}
```

![](CI_wine_files/figure-gfm/unnamed-chunk-4-3.png)<!-- -->

    ## quartz_off_screen 
    ##                 2

``` r
var_x <- "alcohol"
var_y <- "chlorides"

if (all(data_plot[[var_x]] > 0) && all(data_plot[[var_y]] > 0)) {
      # Fit the linear model for log-transformed data
      model_log <- lm(data_plot[[var_y]] ~ log(data_plot[[var_x]]))
      residuals_log <- residuals(model_log)

      # Plot residuals for log-transformed data
      plot(log(data_plot[[var_x]]), residuals_log,
           xlab = paste("log(", var_x, ")", sep = ""),
           ylab = paste("Residuals of ", var_y, "", sep = ""),
           pch = 19, main = paste("Residuals of ", var_y, " vs log(", var_x, ")"))

      # Add a horizontal line at zero (representing the fitted model)
      abline(h = 0, col = "red", lwd = 2, lty = 2)

      # Save the residual plot for log-transformed data
      file_name_log <- paste0(plot_directory, "/log_residuals_", var_y, "_vs_", var_x, ".png")
      dev.copy(png, file_name_log)
      dev.off()
}
```

![](CI_wine_files/figure-gfm/unnamed-chunk-4-4.png)<!-- -->

    ## quartz_off_screen 
    ##                 2

``` r
var_x <- "alcohol"
var_y <- "density"

if (all(data_plot[[var_x]] > 0) && all(data_plot[[var_y]] > 0)) {
      # Fit the linear model for log-transformed data
      model_log <- lm(data_plot[[var_y]] ~ log(data_plot[[var_x]]))
      residuals_log <- residuals(model_log)

      # Plot residuals for log-transformed data
      plot(log(data_plot[[var_x]]), residuals_log,
           xlab = paste("log(", var_x, ")", sep = ""),
           ylab = paste("Residuals of ", var_y, "", sep = ""),
           pch = 19, main = paste("Residuals of ", var_y, " vs log(", var_x, ")"))

      # Add a horizontal line at zero (representing the fitted model)
      abline(h = 0, col = "red", lwd = 2, lty = 2)

      # Save the residual plot for log-transformed data
      file_name_log <- paste0(plot_directory, "/log_residuals_", var_y, "_vs_", var_x, ".png")
      dev.copy(png, file_name_log)
      dev.off()
}
```

![](CI_wine_files/figure-gfm/unnamed-chunk-4-5.png)<!-- -->

    ## quartz_off_screen 
    ##                 2

``` r
var_x <- "alcohol"
var_y <- "residual.sugar"

if (all(data_plot[[var_x]] > 0) && all(data_plot[[var_y]] > 0)) {
      # Fit the linear model for log-transformed data
      model_log <- lm(data_plot[[var_y]] ~ log(data_plot[[var_x]]))
      residuals_log <- residuals(model_log)

      # Plot residuals for log-transformed data
      plot(log(data_plot[[var_x]]), residuals_log,
           xlab = paste("log(", var_x, ")", sep = ""),
           ylab = paste("Residuals of ", var_y, "", sep = ""),
           pch = 19, main = paste("Residuals of ", var_y, " vs log(", var_x, ")"))

      # Add a horizontal line at zero (representing the fitted model)
      abline(h = 0, col = "red", lwd = 2, lty = 2)

      # Save the residual plot for log-transformed data
      file_name_log <- paste0(plot_directory, "/log_residuals_", var_y, "_vs_", var_x, ".png")
      dev.copy(png, file_name_log)
      dev.off()
}
```

![](CI_wine_files/figure-gfm/unnamed-chunk-4-6.png)<!-- -->

    ## quartz_off_screen 
    ##                 2

``` r
var_x <- "residual.sugar"
var_y <- "alcohol"

if (all(data_plot[[var_x]] > 0) && all(data_plot[[var_y]] > 0)) {
      # Fit the linear model for log-transformed data
      model_log <- lm(data_plot[[var_y]] ~ log(data_plot[[var_x]]))
      residuals_log <- residuals(model_log)

      # Plot residuals for log-transformed data
      plot(log(data_plot[[var_x]]), residuals_log,
           xlab = paste("log(", var_x, ")", sep = ""),
           ylab = paste("Residuals of ", var_y, "", sep = ""),
           pch = 19, main = paste("Residuals of ", var_y, " vs log(", var_x, ")"))

      # Add a horizontal line at zero (representing the fitted model)
      abline(h = 0, col = "red", lwd = 2, lty = 2)

      # Save the residual plot for log-transformed data
      file_name_log <- paste0(plot_directory, "/log_residuals_", var_y, "_vs_", var_x, ".png")
      dev.copy(png, file_name_log)
      dev.off()
}
```

![](CI_wine_files/figure-gfm/unnamed-chunk-4-7.png)<!-- -->

    ## quartz_off_screen 
    ##                 2

#### Outlier removal

``` r
# Removing residual sugar outlier
max_sugar <- max(data_raw$residual.sugar)
h <- hist(data_raw$residual.sugar, plot = FALSE)

plot(h, xlab = "Residual sugar concentration [g/L]", ylab = "Frequency",
     main = "Histogram of residual sugar in raw data", col = "blue")
abline(v = max_sugar, col = "red", lwd = 2, lty = 2)
legend("topright", 
       legend = paste("Outlier =", paste(round(max_sugar, 2), "g/L")),
       col = "red", 
       lty = 2, 
       lwd = 2)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
print(max_sugar)
```

    ## [1] 65.8

``` r
data_no_outlier <- data_raw[data_raw$residual.sugar != max_sugar,]
print(max(data_no_outlier$residual.sugar)) # outlier was removed
```

    ## [1] 31.6

#### Plot outlier removal result

``` r
var_x <- "residual.sugar"
var_y <- "alcohol"

# Plot raw data
data_plot = data_raw
# Fit the linear model for raw data
model_raw <- lm(data_plot[[var_y]] ~ data_plot[[var_x]])
residuals_raw <- residuals(model_raw)

# Plot residuals for raw data
plot(data_plot[[var_x]], residuals_raw, 
     xlab = var_x, ylab = paste("Residuals of", var_y), 
     pch = 19, main = paste("Residuals of", var_y, "vs", var_x))

# Add a horizontal line at zero (representing the fitted model)
abline(h = 0, col = "red", lwd = 2, lty = 2)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
# Remove outlier and plot result
data_plot = data_no_outlier
# Fit the linear model for raw data
model_raw <- lm(data_plot[[var_y]] ~ data_plot[[var_x]])
residuals_raw <- residuals(model_raw)

# Plot residuals for raw data
plot(data_plot[[var_x]], residuals_raw, 
     xlab = var_x, ylab = paste("Residuals of", var_y), 
     pch = 19, main = paste("Residuals of", var_y, "vs", var_x))

# Add a horizontal line at zero (representing the fitted model)
abline(h = 0, col = "red", lwd = 2, lty = 2)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-6-2.png)<!-- -->

#### Combined preprocessing: Outlier removal, normalizing, log(alcohol)

``` r
max_sugar <- max(data_raw$residual.sugar)
data_no_outlier <- data_raw[data_raw$residual.sugar != max_sugar,]
data_normalized <- data_no_outlier
data_normalized_incl_outlier <- data_raw

# Ordered factor for quality, such that lavaan applies polychoric relationship for quality
data_normalized$quality <- ordered(data_no_outlier$quality, levels = sort(unique(data_no_outlier$quality)))

# log transform of alcohol
data_normalized$alcohol <- log(data_normalized$alcohol)

# scaling for normalization
data_normalized[ , 1:(ncol(data_normalized) - 1)] <- scale(data_normalized[ , 1:(ncol(data_normalized) - 1)]) 
head(data_normalized)
```

    ##   fixed.acidity volatile.acidity citric.acid residual.sugar   chlorides
    ## 1     0.1723126      -0.08074572  0.21379048      2.8635703 -0.03508996
    ## 2    -0.6572224       0.21828007  0.04846368     -0.9556654  0.14800595
    ## 3     1.4758676       0.01892955  0.54444409      0.1041225  0.19377993
    ## 4     0.4093226      -0.47944677 -0.11686313      0.4240585  0.55997175
    ## 5     0.4093226      -0.47944677 -0.11686313      0.4240585  0.55997175
    ## 6     1.4758676       0.01892955  0.54444409      0.1041225  0.19377993
    ##   free.sulfur.dioxide total.sulfur.dioxide      density          pH
    ## 1           0.5696374            0.7445367  2.389888725 -1.24662114
    ## 2          -1.2534207           -0.1495541 -0.006228829  0.74028527
    ## 3          -0.3124875           -0.9730587  0.370303929  0.47536442
    ## 4           0.6872540            1.1209959  0.541455183  0.01175292
    ## 5           0.6872540            1.1209959  0.541455183  0.01175292
    ## 6          -0.3124875           -0.9730587  0.370303929  0.47536442
    ##      sulphates    alcohol quality
    ## 1 -0.348864459 -1.4889000       6
    ## 2  0.001700206 -0.8235207       6
    ## 3 -0.436505625 -0.2911167       6
    ## 4 -0.787070291 -0.4649868       6
    ## 5 -0.787070291 -0.4649868       6
    ## 6 -0.436505625 -0.2911167       6

``` r
# Including outlier for comparison
data_normalized_incl_outlier$quality <- ordered(data_normalized_incl_outlier$quality,
                                                levels = sort(unique(data_normalized_incl_outlier$quality))
                                                )
data_normalized_incl_outlier[ , 1:(ncol(data_normalized_incl_outlier) - 1)] <- scale(data_raw[ , 1:(ncol(data_raw) - 1)]) # scaling
```

``` r
# Sanity check preprocessing
class(data_normalized["quality"])
```

    ## [1] "data.frame"

``` r
hist(as.numeric(data_normalized$quality))
```

![](CI_wine_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

``` r
hist(data_no_outlier$alcohol)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-8-2.png)<!-- -->

``` r
hist(scale(data_no_outlier$alcohol))
```

![](CI_wine_files/figure-gfm/unnamed-chunk-8-3.png)<!-- -->

``` r
hist(log(data_no_outlier$alcohol))
```

![](CI_wine_files/figure-gfm/unnamed-chunk-8-4.png)<!-- -->

``` r
hist(scale(log(data_no_outlier$alcohol)))
```

![](CI_wine_files/figure-gfm/unnamed-chunk-8-5.png)<!-- -->

``` r
hist(data_normalized$alcohol)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-8-6.png)<!-- -->

``` r
# Sanity check: Ordered factor does not affect plotting
#data_test <- data_raw
#data_test$quality <- ordered(data_test$quality, levels = sort(unique(data_test$quality)))
data_test <- data_normalized
var_x = "fixed.acidity"
var_y = "quality"
plot(data_raw$fixed.acidity, data_raw$quality,
         xlab = var_x, ylab = var_y,
         pch = 19, main = paste(var_y, "vs", var_x))
```

![](CI_wine_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
plot(data_test$fixed.acidity, data_test$quality,
         xlab = var_x, ylab = var_y,
         pch = 19, main = paste(var_y, "vs", var_x))
```

![](CI_wine_files/figure-gfm/unnamed-chunk-9-2.png)<!-- -->

## Adjustments

### Initial iteration

``` r
# Our proposed model
library(dagitty)

graph_white <- dagitty('dag {
bb="0,0,1,1"
alcohol [pos="0.713,0.893"]
chlorides [pos="0.165,0.786"]
citric.acid [pos="0.169,0.671"]
density [pos="0.433,0.687"]
fixed.acidity [pos="0.167,0.538"]
free.sulfur.dioxide [pos="0.172,0.281"]
pH [pos="0.719,0.515"]
quality [outcome,pos="0.433,0.378"]
residual.sugar [exposure,pos="0.164,0.895"]
sulphates [pos="0.699,0.194"]
total.sulfur.dioxide [pos="0.173,0.156"]
volatile.acidity [pos="0.171,0.434"]
alcohol -> density
alcohol -> pH
alcohol -> quality
chlorides -> alcohol
chlorides -> density
chlorides -> quality
citric.acid -> density
citric.acid -> pH
citric.acid -> quality
density -> quality
fixed.acidity -> density
fixed.acidity -> pH
fixed.acidity -> quality
free.sulfur.dioxide -> quality
pH -> quality
residual.sugar -> alcohol
residual.sugar -> density
residual.sugar -> quality
sulphates -> quality
total.sulfur.dioxide -> free.sulfur.dioxide
volatile.acidity -> pH
volatile.acidity -> quality
}')

#free.sulfur.dioxide -> volatile.acidity

plot(graph_white)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

``` r
library(lavaan)
```

    ## This is lavaan 0.7-2
    ## lavaan is FREE software! Please report any bugs.

``` r
CorM <- lavCor(data_normalized)
results <- localTests(graph_white, sample.cov = CorM, sample.nobs = nrow(data_normalized), abbreviate.names = FALSE)
results_ordered <- results[order(-abs(results$estimate), results$p.value),]
results_ordered
```

    ##                                                              estimate
    ## density _||_ total.sulfur.dioxide                        0.5409590859
    ## alcohol _||_ total.sulfur.dioxide                       -0.4540386484
    ## residual.sugar _||_ total.sulfur.dioxide                 0.4059599447
    ## free.sulfur.dioxide _||_ residual.sugar                  0.3073563591
    ## density _||_ free.sulfur.dioxide                         0.3063695052
    ## citric.acid _||_ fixed.acidity                           0.2888575497
    ## alcohol _||_ free.sulfur.dioxide                        -0.2543284420
    ## quality _||_ total.sulfur.dioxide | free.sulfur.dioxide -0.2422906624
    ## chlorides _||_ total.sulfur.dioxide                      0.1988150901
    ## pH _||_ residual.sugar | alcohol                        -0.1592976313
    ## pH _||_ sulphates                                        0.1555501522
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity    0.1544444355
    ## citric.acid _||_ volatile.acidity                       -0.1533322774
    ## sulphates _||_ total.sulfur.dioxide                      0.1344257620
    ## citric.acid _||_ total.sulfur.dioxide                    0.1209651830
    ## alcohol _||_ fixed.acidity                              -0.1161671293
    ## chlorides _||_ citric.acid                               0.1138603514
    ## chlorides _||_ free.sulfur.dioxide                       0.1018602598
    ## free.sulfur.dioxide _||_ volatile.acidity               -0.0952550483
    ## citric.acid _||_ free.sulfur.dioxide                     0.0948692706
    ## fixed.acidity _||_ total.sulfur.dioxide                  0.0909673306
    ## citric.acid _||_ residual.sugar                          0.0902747225
    ## total.sulfur.dioxide _||_ volatile.acidity               0.0889770874
    ## fixed.acidity _||_ residual.sugar                        0.0875879995
    ## chlorides _||_ residual.sugar                            0.0868334536
    ## alcohol _||_ citric.acid                                -0.0791484509
    ## density _||_ sulphates                                   0.0707832612
    ## chlorides _||_ volatile.acidity                          0.0690534464
    ## citric.acid _||_ sulphates                               0.0615938610
    ## free.sulfur.dioxide _||_ sulphates                       0.0598269617
    ## alcohol _||_ volatile.acidity                            0.0547595853
    ## fixed.acidity _||_ free.sulfur.dioxide                  -0.0490477137
    ## residual.sugar _||_ volatile.acidity                     0.0489051291
    ## chlorides _||_ pH | alcohol                             -0.0476480669
    ## sulphates _||_ volatile.acidity                         -0.0383630944
    ## residual.sugar _||_ sulphates                           -0.0313115531
    ## fixed.acidity _||_ volatile.acidity                     -0.0243749985
    ## chlorides _||_ fixed.acidity                             0.0227968695
    ## fixed.acidity _||_ sulphates                            -0.0175519759
    ## chlorides _||_ sulphates                                 0.0163079788
    ## alcohol _||_ sulphates                                  -0.0149021408
    ## density _||_ volatile.acidity                            0.0063763056
    ## pH _||_ total.sulfur.dioxide                             0.0021824857
    ## free.sulfur.dioxide _||_ pH                             -0.0001797314
    ##                                                               p.value
    ## density _||_ total.sulfur.dioxide                        0.000000e+00
    ## alcohol _||_ total.sulfur.dioxide                       2.761944e-257
    ## residual.sugar _||_ total.sulfur.dioxide                1.684506e-199
    ## free.sulfur.dioxide _||_ residual.sugar                 2.199840e-109
    ## density _||_ free.sulfur.dioxide                        1.196975e-108
    ## citric.acid _||_ fixed.acidity                           4.363503e-96
    ## alcohol _||_ free.sulfur.dioxide                         6.047157e-74
    ## quality _||_ total.sulfur.dioxide | free.sulfur.dioxide  5.397894e-67
    ## chlorides _||_ total.sulfur.dioxide                      4.004245e-45
    ## pH _||_ residual.sugar | alcohol                         2.635855e-29
    ## pH _||_ sulphates                                        5.274248e-28
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity    1.310520e-27
    ## citric.acid _||_ volatile.acidity                        3.021562e-27
    ## sulphates _||_ total.sulfur.dioxide                      3.041171e-21
    ## citric.acid _||_ total.sulfur.dioxide                    1.831381e-17
    ## alcohol _||_ fixed.acidity                               3.252546e-16
    ## chlorides _||_ citric.acid                               1.243838e-15
    ## chlorides _||_ free.sulfur.dioxide                       8.636747e-13
    ## free.sulfur.dioxide _||_ volatile.acidity                2.324515e-11
    ## citric.acid _||_ free.sulfur.dioxide                     2.798520e-11
    ## fixed.acidity _||_ total.sulfur.dioxide                  1.754137e-10
    ## citric.acid _||_ residual.sugar                          2.410630e-10
    ## total.sulfur.dioxide _||_ volatile.acidity               4.345415e-10
    ## fixed.acidity _||_ residual.sugar                        8.090251e-10
    ## chlorides _||_ residual.sugar                            1.129415e-09
    ## alcohol _||_ citric.acid                                 2.879592e-08
    ## density _||_ sulphates                                   7.046101e-07
    ## chlorides _||_ volatile.acidity                          1.308350e-06
    ## citric.acid _||_ sulphates                               1.600433e-05
    ## free.sulfur.dioxide _||_ sulphates                       2.785531e-05
    ## alcohol _||_ volatile.acidity                            1.257384e-04
    ## fixed.acidity _||_ free.sulfur.dioxide                   5.947601e-04
    ## residual.sugar _||_ volatile.acidity                     6.170800e-04
    ## chlorides _||_ pH | alcohol                              8.514395e-04
    ## sulphates _||_ volatile.acidity                          7.251034e-03
    ## residual.sugar _||_ sulphates                            2.843858e-02
    ## fixed.acidity _||_ volatile.acidity                      8.809324e-02
    ## chlorides _||_ fixed.acidity                             1.106944e-01
    ## fixed.acidity _||_ sulphates                             2.194425e-01
    ## chlorides _||_ sulphates                                 2.538863e-01
    ## alcohol _||_ sulphates                                   2.971391e-01
    ## density _||_ volatile.acidity                            6.555437e-01
    ## pH _||_ total.sulfur.dioxide                             8.786501e-01
    ## free.sulfur.dioxide _||_ pH                              9.899681e-01
    ##                                                                 2.5%
    ## density _||_ total.sulfur.dioxide                        0.523706437
    ## alcohol _||_ total.sulfur.dioxide                       -0.477780214
    ## residual.sugar _||_ total.sulfur.dioxide                 0.382872900
    ## free.sulfur.dioxide _||_ residual.sugar                  0.281894596
    ## density _||_ free.sulfur.dioxide                         0.280889165
    ## citric.acid _||_ fixed.acidity                           0.263061816
    ## alcohol _||_ free.sulfur.dioxide                        -0.280459447
    ## quality _||_ total.sulfur.dioxide | free.sulfur.dioxide -0.268576041
    ## chlorides _||_ total.sulfur.dioxide                      0.171772330
    ## pH _||_ residual.sugar | alcohol                        -0.186492907
    ## pH _||_ sulphates                                        0.128101257
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity    0.126978200
    ## citric.acid _||_ volatile.acidity                       -0.180579050
    ## sulphates _||_ total.sulfur.dioxide                      0.106819568
    ## citric.acid _||_ total.sulfur.dioxide                    0.093272359
    ## alcohol _||_ fixed.acidity                              -0.143712966
    ## chlorides _||_ citric.acid                               0.086126020
    ## chlorides _||_ free.sulfur.dioxide                       0.074062395
    ## free.sulfur.dioxide _||_ volatile.acidity               -0.122938248
    ## citric.acid _||_ free.sulfur.dioxide                     0.067038180
    ## fixed.acidity _||_ total.sulfur.dioxide                  0.063118904
    ## citric.acid _||_ residual.sugar                          0.062423309
    ## total.sulfur.dioxide _||_ volatile.acidity               0.061120151
    ## fixed.acidity _||_ residual.sugar                        0.059725257
    ## chlorides _||_ residual.sugar                            0.058967603
    ## alcohol _||_ citric.acid                                -0.106921670
    ## density _||_ sulphates                                   0.042858927
    ## chlorides _||_ volatile.acidity                          0.041123678
    ## citric.acid _||_ sulphates                               0.033642588
    ## free.sulfur.dioxide _||_ sulphates                       0.031871055
    ## alcohol _||_ volatile.acidity                            0.026791363
    ## fixed.acidity _||_ free.sulfur.dioxide                  -0.076951494
    ## residual.sugar _||_ volatile.acidity                     0.020924476
    ## chlorides _||_ pH | alcohol                             -0.075559557
    ## sulphates _||_ volatile.acidity                         -0.066301253
    ## residual.sugar _||_ sulphates                           -0.059268938
    ## fixed.acidity _||_ volatile.acidity                     -0.052348601
    ## chlorides _||_ fixed.acidity                            -0.005215777
    ## fixed.acidity _||_ sulphates                            -0.045538917
    ## chlorides _||_ sulphates                                -0.011706684
    ## alcohol _||_ sulphates                                  -0.042893562
    ## density _||_ volatile.acidity                           -0.021636875
    ## pH _||_ total.sulfur.dioxide                            -0.025828410
    ## free.sulfur.dioxide _||_ pH                             -0.028188906
    ##                                                                97.5%
    ## density _||_ total.sulfur.dioxide                        0.564707687
    ## alcohol _||_ total.sulfur.dioxide                       -0.432589884
    ## residual.sugar _||_ total.sulfur.dioxide                 0.430132217
    ## free.sulfur.dioxide _||_ residual.sugar                  0.332785355
    ## density _||_ free.sulfur.dioxide                         0.331811849
    ## citric.acid _||_ fixed.acidity                           0.314535774
    ## alcohol _||_ free.sulfur.dioxide                        -0.227984666
    ## quality _||_ total.sulfur.dioxide | free.sulfur.dioxide -0.215774418
    ## chlorides _||_ total.sulfur.dioxide                      0.225607916
    ## pH _||_ residual.sugar | alcohol                        -0.131876587
    ## pH _||_ sulphates                                        0.182776946
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity    0.181689529
    ## citric.acid _||_ volatile.acidity                       -0.125865629
    ## sulphates _||_ total.sulfur.dioxide                      0.161833240
    ## citric.acid _||_ total.sulfur.dioxide                    0.148476301
    ## alcohol _||_ fixed.acidity                              -0.088445956
    ## chlorides _||_ citric.acid                               0.141422458
    ## chlorides _||_ free.sulfur.dioxide                       0.129502549
    ## free.sulfur.dioxide _||_ volatile.acidity               -0.067425719
    ## citric.acid _||_ free.sulfur.dioxide                     0.122554788
    ## fixed.acidity _||_ total.sulfur.dioxide                  0.118675849
    ## citric.acid _||_ residual.sugar                          0.117987239
    ## total.sulfur.dioxide _||_ volatile.acidity               0.116697025
    ## fixed.acidity _||_ residual.sugar                        0.115315782
    ## chlorides _||_ residual.sugar                            0.114565454
    ## alcohol _||_ citric.acid                                -0.051252781
    ## density _||_ sulphates                                   0.098597722
    ## chlorides _||_ volatile.acidity                          0.096875962
    ## citric.acid _||_ sulphates                               0.089449242
    ## free.sulfur.dioxide _||_ sulphates                       0.087689682
    ## alcohol _||_ volatile.acidity                            0.082642404
    ## fixed.acidity _||_ free.sulfur.dioxide                  -0.021067340
    ## residual.sugar _||_ volatile.acidity                     0.076809410
    ## chlorides _||_ pH | alcohol                             -0.019662134
    ## sulphates _||_ volatile.acidity                         -0.010364916
    ## residual.sugar _||_ sulphates                           -0.003305136
    ## fixed.acidity _||_ volatile.acidity                      0.003636800
    ## chlorides _||_ fixed.acidity                             0.050773787
    ## fixed.acidity _||_ sulphates                             0.010462483
    ## chlorides _||_ sulphates                                 0.044297072
    ## alcohol _||_ sulphates                                   0.013112648
    ## density _||_ volatile.acidity                            0.034379484
    ## pH _||_ total.sulfur.dioxide                             0.030189958
    ## free.sulfur.dioxide _||_ pH                              0.027829725

``` r
# , fig.width=16, fig.height=8
plotLocalTestResults(results)
```

    ## Warning in plotLocalTestResults(results): Warning: Plotting area too narrow to
    ## fit the Y axis labels.

![](CI_wine_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

``` r
#par = c("width = 12", "height=800", "res=150")
par(mar = c(5, 20, 4, 2)) #, cex.axis = 1.5, cex.lab = 2
plotLocalTestResults(results, n=10, auto.margin = FALSE)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-12-2.png)<!-- --> The model
at the current state shows a huge misfit of density *\|\|*
total.sulfur.dioxide. Looking into this revealed that it made sense.
Total.sulfur.dioxide includes includes both the bound and free Sulfur
dioxide (SO2). The main compound bound by sulfur dioxide is acetaldehyde
which has a low density of 0.784 g/ mL. Therefore it makes sense that
the bound compounds reduce the density of the wine. A direct edge can be
established.

### Update 1 - total.sulfite.dioxide -\> density

``` r
graph_white_1 <- dagitty('dag {
bb="0,0,1,1"
alcohol [pos="0.713,0.893"]
chlorides [pos="0.165,0.786"]
citric.acid [pos="0.169,0.671"]
density [pos="0.433,0.687"]
fixed.acidity [pos="0.167,0.538"]
free.sulfur.dioxide [pos="0.172,0.281"]
pH [pos="0.719,0.515"]
quality [outcome,pos="0.433,0.378"]
residual.sugar [exposure,pos="0.164,0.895"]
sulphates [pos="0.699,0.194"]
total.sulfur.dioxide [pos="0.173,0.156"]
volatile.acidity [pos="0.171,0.434"]
alcohol -> density
alcohol -> pH
alcohol -> quality
chlorides -> alcohol
chlorides -> density
chlorides -> quality
citric.acid -> density
citric.acid -> pH
citric.acid -> quality
density -> quality
fixed.acidity -> density
fixed.acidity -> pH
fixed.acidity -> quality
free.sulfur.dioxide -> quality
pH -> quality
residual.sugar -> alcohol
residual.sugar -> density
residual.sugar -> quality
sulphates -> quality
total.sulfur.dioxide -> free.sulfur.dioxide
volatile.acidity -> pH
volatile.acidity -> quality

total.sulfur.dioxide -> density

}')

plot(graph_white_1)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

``` r
CorM <- lavCor(data_normalized)
results <- localTests(graph_white_1, sample.cov = CorM, sample.nobs = nrow(data_normalized), abbreviate.names = FALSE)
results_ordered <- results[order(-abs(results$estimate), results$p.value),]
results_ordered
```

    ##                                                                                                                                       estimate
    ## alcohol _||_ total.sulfur.dioxide                                                                                                -0.4540386484
    ## residual.sugar _||_ total.sulfur.dioxide                                                                                          0.4059599447
    ## free.sulfur.dioxide _||_ residual.sugar                                                                                           0.3073563591
    ## citric.acid _||_ fixed.acidity                                                                                                    0.2888575497
    ## alcohol _||_ free.sulfur.dioxide                                                                                                 -0.2543284420
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.1988150901
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.1592976313
    ## pH _||_ sulphates                                                                                                                 0.1555501522
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.1544444355
    ## citric.acid _||_ volatile.acidity                                                                                                -0.1533322774
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.1344257620
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.1209651830
    ## alcohol _||_ fixed.acidity                                                                                                       -0.1161671293
    ## chlorides _||_ citric.acid                                                                                                        0.1138603514
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.1018602598
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.0952550483
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.0948692706
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.0909673306
    ## citric.acid _||_ residual.sugar                                                                                                   0.0902747225
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.0889770874
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.0875879995
    ## chlorides _||_ residual.sugar                                                                                                     0.0868334536
    ## alcohol _||_ citric.acid                                                                                                         -0.0791484509
    ## density _||_ sulphates                                                                                                            0.0707832612
    ## chlorides _||_ volatile.acidity                                                                                                   0.0690534464
    ## citric.acid _||_ sulphates                                                                                                        0.0615938610
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.0598269617
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.0562934270
    ## alcohol _||_ volatile.acidity                                                                                                     0.0547595853
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.0490477137
    ## residual.sugar _||_ volatile.acidity                                                                                              0.0489051291
    ## chlorides _||_ pH | alcohol                                                                                                      -0.0476480669
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.0404117755
    ## sulphates _||_ volatile.acidity                                                                                                  -0.0383630944
    ## residual.sugar _||_ sulphates                                                                                                    -0.0313115531
    ## fixed.acidity _||_ volatile.acidity                                                                                              -0.0243749985
    ## chlorides _||_ fixed.acidity                                                                                                      0.0227968695
    ## fixed.acidity _||_ sulphates                                                                                                     -0.0175519759
    ## chlorides _||_ sulphates                                                                                                          0.0163079788
    ## alcohol _||_ sulphates                                                                                                           -0.0149021408
    ## density _||_ volatile.acidity                                                                                                     0.0063763056
    ## pH _||_ total.sulfur.dioxide                                                                                                      0.0021824857
    ## free.sulfur.dioxide _||_ pH                                                                                                      -0.0001797314
    ##                                                                                                                                        p.value
    ## alcohol _||_ total.sulfur.dioxide                                                                                                2.761944e-257
    ## residual.sugar _||_ total.sulfur.dioxide                                                                                         1.684506e-199
    ## free.sulfur.dioxide _||_ residual.sugar                                                                                          2.199840e-109
    ## citric.acid _||_ fixed.acidity                                                                                                    4.363503e-96
    ## alcohol _||_ free.sulfur.dioxide                                                                                                  6.047157e-74
    ## chlorides _||_ total.sulfur.dioxide                                                                                               4.004245e-45
    ## pH _||_ residual.sugar | alcohol                                                                                                  2.635855e-29
    ## pH _||_ sulphates                                                                                                                 5.274248e-28
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             1.310520e-27
    ## citric.acid _||_ volatile.acidity                                                                                                 3.021562e-27
    ## sulphates _||_ total.sulfur.dioxide                                                                                               3.041171e-21
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             1.831381e-17
    ## alcohol _||_ fixed.acidity                                                                                                        3.252546e-16
    ## chlorides _||_ citric.acid                                                                                                        1.243838e-15
    ## chlorides _||_ free.sulfur.dioxide                                                                                                8.636747e-13
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                         2.324515e-11
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              2.798520e-11
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           1.754137e-10
    ## citric.acid _||_ residual.sugar                                                                                                   2.410630e-10
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        4.345415e-10
    ## fixed.acidity _||_ residual.sugar                                                                                                 8.090251e-10
    ## chlorides _||_ residual.sugar                                                                                                     1.129415e-09
    ## alcohol _||_ citric.acid                                                                                                          2.879592e-08
    ## density _||_ sulphates                                                                                                            7.046101e-07
    ## chlorides _||_ volatile.acidity                                                                                                   1.308350e-06
    ## citric.acid _||_ sulphates                                                                                                        1.600433e-05
    ## free.sulfur.dioxide _||_ sulphates                                                                                                2.785531e-05
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar  8.166044e-05
    ## alcohol _||_ volatile.acidity                                                                                                     1.257384e-04
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                            5.947601e-04
    ## residual.sugar _||_ volatile.acidity                                                                                              6.170800e-04
    ## chlorides _||_ pH | alcohol                                                                                                       8.514395e-04
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           4.678960e-03
    ## sulphates _||_ volatile.acidity                                                                                                   7.251034e-03
    ## residual.sugar _||_ sulphates                                                                                                     2.843858e-02
    ## fixed.acidity _||_ volatile.acidity                                                                                               8.809324e-02
    ## chlorides _||_ fixed.acidity                                                                                                      1.106944e-01
    ## fixed.acidity _||_ sulphates                                                                                                      2.194425e-01
    ## chlorides _||_ sulphates                                                                                                          2.538863e-01
    ## alcohol _||_ sulphates                                                                                                            2.971391e-01
    ## density _||_ volatile.acidity                                                                                                     6.555437e-01
    ## pH _||_ total.sulfur.dioxide                                                                                                      8.786501e-01
    ## free.sulfur.dioxide _||_ pH                                                                                                       9.899681e-01
    ##                                                                                                                                          2.5%
    ## alcohol _||_ total.sulfur.dioxide                                                                                                -0.477780214
    ## residual.sugar _||_ total.sulfur.dioxide                                                                                          0.382872900
    ## free.sulfur.dioxide _||_ residual.sugar                                                                                           0.281894596
    ## citric.acid _||_ fixed.acidity                                                                                                    0.263061816
    ## alcohol _||_ free.sulfur.dioxide                                                                                                 -0.280459447
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.171772330
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.186492907
    ## pH _||_ sulphates                                                                                                                 0.128101257
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.126978200
    ## citric.acid _||_ volatile.acidity                                                                                                -0.180579050
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.106819568
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.093272359
    ## alcohol _||_ fixed.acidity                                                                                                       -0.143712966
    ## chlorides _||_ citric.acid                                                                                                        0.086126020
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.074062395
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.122938248
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.067038180
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.063118904
    ## citric.acid _||_ residual.sugar                                                                                                   0.062423309
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.061120151
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.059725257
    ## chlorides _||_ residual.sugar                                                                                                     0.058967603
    ## alcohol _||_ citric.acid                                                                                                         -0.106921670
    ## density _||_ sulphates                                                                                                            0.042858927
    ## chlorides _||_ volatile.acidity                                                                                                   0.041123678
    ## citric.acid _||_ sulphates                                                                                                        0.033642588
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.031871055
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.084190227
    ## alcohol _||_ volatile.acidity                                                                                                     0.026791363
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.076951494
    ## residual.sugar _||_ volatile.acidity                                                                                              0.020924476
    ## chlorides _||_ pH | alcohol                                                                                                      -0.075559557
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.068346681
    ## sulphates _||_ volatile.acidity                                                                                                  -0.066301253
    ## residual.sugar _||_ sulphates                                                                                                    -0.059268938
    ## fixed.acidity _||_ volatile.acidity                                                                                              -0.052348601
    ## chlorides _||_ fixed.acidity                                                                                                     -0.005215777
    ## fixed.acidity _||_ sulphates                                                                                                     -0.045538917
    ## chlorides _||_ sulphates                                                                                                         -0.011706684
    ## alcohol _||_ sulphates                                                                                                           -0.042893562
    ## density _||_ volatile.acidity                                                                                                    -0.021636875
    ## pH _||_ total.sulfur.dioxide                                                                                                     -0.025828410
    ## free.sulfur.dioxide _||_ pH                                                                                                      -0.028188906
    ##                                                                                                                                         97.5%
    ## alcohol _||_ total.sulfur.dioxide                                                                                                -0.432589884
    ## residual.sugar _||_ total.sulfur.dioxide                                                                                          0.430132217
    ## free.sulfur.dioxide _||_ residual.sugar                                                                                           0.332785355
    ## citric.acid _||_ fixed.acidity                                                                                                    0.314535774
    ## alcohol _||_ free.sulfur.dioxide                                                                                                 -0.227984666
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.225607916
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.131876587
    ## pH _||_ sulphates                                                                                                                 0.182776946
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.181689529
    ## citric.acid _||_ volatile.acidity                                                                                                -0.125865629
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.161833240
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.148476301
    ## alcohol _||_ fixed.acidity                                                                                                       -0.088445956
    ## chlorides _||_ citric.acid                                                                                                        0.141422458
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.129502549
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.067425719
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.122554788
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.118675849
    ## citric.acid _||_ residual.sugar                                                                                                   0.117987239
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.116697025
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.115315782
    ## chlorides _||_ residual.sugar                                                                                                     0.114565454
    ## alcohol _||_ citric.acid                                                                                                         -0.051252781
    ## density _||_ sulphates                                                                                                            0.098597722
    ## chlorides _||_ volatile.acidity                                                                                                   0.096875962
    ## citric.acid _||_ sulphates                                                                                                        0.089449242
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.087689682
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.028308738
    ## alcohol _||_ volatile.acidity                                                                                                     0.082642404
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.021067340
    ## residual.sugar _||_ volatile.acidity                                                                                              0.076809410
    ## chlorides _||_ pH | alcohol                                                                                                      -0.019662134
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.012413652
    ## sulphates _||_ volatile.acidity                                                                                                  -0.010364916
    ## residual.sugar _||_ sulphates                                                                                                    -0.003305136
    ## fixed.acidity _||_ volatile.acidity                                                                                               0.003636800
    ## chlorides _||_ fixed.acidity                                                                                                      0.050773787
    ## fixed.acidity _||_ sulphates                                                                                                      0.010462483
    ## chlorides _||_ sulphates                                                                                                          0.044297072
    ## alcohol _||_ sulphates                                                                                                            0.013112648
    ## density _||_ volatile.acidity                                                                                                     0.034379484
    ## pH _||_ total.sulfur.dioxide                                                                                                      0.030189958
    ## free.sulfur.dioxide _||_ pH                                                                                                       0.027829725

``` r
plotLocalTestResults(results, n=10)
```

    ## Warning in plotLocalTestResults(results, n = 10): Warning: Plotting area too
    ## narrow to fit the Y axis labels.

![](CI_wine_files/figure-gfm/unnamed-chunk-15-1.png)<!-- --> As expected
this resolves the worst misfitting.

The next misfitting implied coniditonal independence is alcohol *\|\|*
total.sulfur.dioxide. Acetaldehyde plays a role here to as it is the
compound that is transformed to alcohol by yeast during the fermentation
process. When acetaldehyde is bound by sulphur dioxide though it cannot
be transformed into alcohol. Therefore we introduce the connection
between total.sulfur.dioxide and alcohol.

### Update 2: total.sulfite.dioxide -\> alcohol

``` r
graph_white_2 <- dagitty('dag {
bb="0,0,1,1"
alcohol [pos="0.713,0.893"]
chlorides [pos="0.165,0.786"]
citric.acid [pos="0.169,0.671"]
density [pos="0.433,0.687"]
fixed.acidity [pos="0.167,0.538"]
free.sulfur.dioxide [pos="0.172,0.281"]
pH [pos="0.719,0.515"]
quality [outcome,pos="0.433,0.378"]
residual.sugar [exposure,pos="0.164,0.895"]
sulphates [pos="0.699,0.194"]
total.sulfur.dioxide [pos="0.173,0.156"]
volatile.acidity [pos="0.171,0.434"]
alcohol -> density
alcohol -> pH
alcohol -> quality
chlorides -> alcohol
chlorides -> density
chlorides -> quality
citric.acid -> density
citric.acid -> pH
citric.acid -> quality
density -> quality
fixed.acidity -> density
fixed.acidity -> pH
fixed.acidity -> quality
free.sulfur.dioxide -> quality
pH -> quality
residual.sugar -> alcohol
residual.sugar -> density
residual.sugar -> quality
sulphates -> quality
total.sulfur.dioxide -> free.sulfur.dioxide
volatile.acidity -> pH
volatile.acidity -> quality


total.sulfur.dioxide -> density
total.sulfur.dioxide -> alcohol

}')

plot(graph_white_2)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-16-1.png)<!-- -->

``` r
CorM <- lavCor(data_normalized)
results <- localTests(graph_white_2, sample.cov = CorM, sample.nobs = nrow(data_normalized), abbreviate.names = FALSE)
results_ordered <- results[order(-abs(results$estimate), results$p.value),]
results_ordered
```

    ##                                                                                                                                      estimate
    ## residual.sugar _||_ total.sulfur.dioxide                                                                                          0.405959945
    ## free.sulfur.dioxide _||_ residual.sugar                                                                                           0.307356359
    ## citric.acid _||_ fixed.acidity                                                                                                    0.288857550
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.198815090
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.159297631
    ## pH _||_ sulphates                                                                                                                 0.155550152
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.154444435
    ## citric.acid _||_ volatile.acidity                                                                                                -0.153332277
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.134425762
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.120965183
    ## alcohol _||_ fixed.acidity                                                                                                       -0.116167129
    ## chlorides _||_ citric.acid                                                                                                        0.113860351
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.101860260
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.095255048
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.094869271
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.090967331
    ## citric.acid _||_ residual.sugar                                                                                                   0.090274722
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.088977087
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.087587999
    ## chlorides _||_ residual.sugar                                                                                                     0.086833454
    ## alcohol _||_ citric.acid                                                                                                         -0.079148451
    ## density _||_ sulphates                                                                                                            0.070783261
    ## chlorides _||_ volatile.acidity                                                                                                   0.069053446
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            0.068724697
    ## citric.acid _||_ sulphates                                                                                                        0.061593861
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.059826962
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.056293427
    ## alcohol _||_ volatile.acidity                                                                                                     0.054759585
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.049047714
    ## residual.sugar _||_ volatile.acidity                                                                                              0.048905129
    ## chlorides _||_ pH | alcohol                                                                                                      -0.047648067
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.040411775
    ## sulphates _||_ volatile.acidity                                                                                                  -0.038363094
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           0.036026430
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             0.034003242
    ## residual.sugar _||_ sulphates                                                                                                    -0.031311553
    ## fixed.acidity _||_ volatile.acidity                                                                                              -0.024374999
    ## chlorides _||_ fixed.acidity                                                                                                      0.022796870
    ## fixed.acidity _||_ sulphates                                                                                                     -0.017551976
    ## chlorides _||_ sulphates                                                                                                          0.016307979
    ## alcohol _||_ sulphates                                                                                                           -0.014902141
    ## density _||_ volatile.acidity                                                                                                     0.006376306
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                               -0.001934099
    ##                                                                                                                                        p.value
    ## residual.sugar _||_ total.sulfur.dioxide                                                                                         1.684506e-199
    ## free.sulfur.dioxide _||_ residual.sugar                                                                                          2.199840e-109
    ## citric.acid _||_ fixed.acidity                                                                                                    4.363503e-96
    ## chlorides _||_ total.sulfur.dioxide                                                                                               4.004245e-45
    ## pH _||_ residual.sugar | alcohol                                                                                                  2.635855e-29
    ## pH _||_ sulphates                                                                                                                 5.274248e-28
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             1.310520e-27
    ## citric.acid _||_ volatile.acidity                                                                                                 3.021562e-27
    ## sulphates _||_ total.sulfur.dioxide                                                                                               3.041171e-21
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             1.831381e-17
    ## alcohol _||_ fixed.acidity                                                                                                        3.252546e-16
    ## chlorides _||_ citric.acid                                                                                                        1.243838e-15
    ## chlorides _||_ free.sulfur.dioxide                                                                                                8.636747e-13
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                         2.324515e-11
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              2.798520e-11
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           1.754137e-10
    ## citric.acid _||_ residual.sugar                                                                                                   2.410630e-10
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        4.345415e-10
    ## fixed.acidity _||_ residual.sugar                                                                                                 8.090251e-10
    ## chlorides _||_ residual.sugar                                                                                                     1.129415e-09
    ## alcohol _||_ citric.acid                                                                                                          2.879592e-08
    ## density _||_ sulphates                                                                                                            7.046101e-07
    ## chlorides _||_ volatile.acidity                                                                                                   1.308350e-06
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            1.472874e-06
    ## citric.acid _||_ sulphates                                                                                                        1.600433e-05
    ## free.sulfur.dioxide _||_ sulphates                                                                                                2.785531e-05
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar  8.166044e-05
    ## alcohol _||_ volatile.acidity                                                                                                     1.257384e-04
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                            5.947601e-04
    ## residual.sugar _||_ volatile.acidity                                                                                              6.170800e-04
    ## chlorides _||_ pH | alcohol                                                                                                       8.514395e-04
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           4.678960e-03
    ## sulphates _||_ volatile.acidity                                                                                                   7.251034e-03
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           1.169755e-02
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             1.733880e-02
    ## residual.sugar _||_ sulphates                                                                                                     2.843858e-02
    ## fixed.acidity _||_ volatile.acidity                                                                                               8.809324e-02
    ## chlorides _||_ fixed.acidity                                                                                                      1.106944e-01
    ## fixed.acidity _||_ sulphates                                                                                                      2.194425e-01
    ## chlorides _||_ sulphates                                                                                                          2.538863e-01
    ## alcohol _||_ sulphates                                                                                                            2.971391e-01
    ## density _||_ volatile.acidity                                                                                                     6.555437e-01
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                                8.923823e-01
    ##                                                                                                                                          2.5%
    ## residual.sugar _||_ total.sulfur.dioxide                                                                                          0.382872900
    ## free.sulfur.dioxide _||_ residual.sugar                                                                                           0.281894596
    ## citric.acid _||_ fixed.acidity                                                                                                    0.263061816
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.171772330
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.186492907
    ## pH _||_ sulphates                                                                                                                 0.128101257
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.126978200
    ## citric.acid _||_ volatile.acidity                                                                                                -0.180579050
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.106819568
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.093272359
    ## alcohol _||_ fixed.acidity                                                                                                       -0.143712966
    ## chlorides _||_ citric.acid                                                                                                        0.086126020
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.074062395
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.122938248
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.067038180
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.063118904
    ## citric.acid _||_ residual.sugar                                                                                                   0.062423309
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.061120151
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.059725257
    ## chlorides _||_ residual.sugar                                                                                                     0.058967603
    ## alcohol _||_ citric.acid                                                                                                         -0.106921670
    ## density _||_ sulphates                                                                                                            0.042858927
    ## chlorides _||_ volatile.acidity                                                                                                   0.041123678
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            0.040791056
    ## citric.acid _||_ sulphates                                                                                                        0.033642588
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.031871055
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.084190227
    ## alcohol _||_ volatile.acidity                                                                                                     0.026791363
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.076951494
    ## residual.sugar _||_ volatile.acidity                                                                                              0.020924476
    ## chlorides _||_ pH | alcohol                                                                                                      -0.075559557
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.068346681
    ## sulphates _||_ volatile.acidity                                                                                                  -0.066301253
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           0.008022350
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             0.005996777
    ## residual.sugar _||_ sulphates                                                                                                    -0.059268938
    ## fixed.acidity _||_ volatile.acidity                                                                                              -0.052348601
    ## chlorides _||_ fixed.acidity                                                                                                     -0.005215777
    ## fixed.acidity _||_ sulphates                                                                                                     -0.045538917
    ## chlorides _||_ sulphates                                                                                                         -0.011706684
    ## alcohol _||_ sulphates                                                                                                           -0.042893562
    ## density _||_ volatile.acidity                                                                                                    -0.021636875
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                               -0.029944654
    ##                                                                                                                                         97.5%
    ## residual.sugar _||_ total.sulfur.dioxide                                                                                          0.430132217
    ## free.sulfur.dioxide _||_ residual.sugar                                                                                           0.332785355
    ## citric.acid _||_ fixed.acidity                                                                                                    0.314535774
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.225607916
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.131876587
    ## pH _||_ sulphates                                                                                                                 0.182776946
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.181689529
    ## citric.acid _||_ volatile.acidity                                                                                                -0.125865629
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.161833240
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.148476301
    ## alcohol _||_ fixed.acidity                                                                                                       -0.088445956
    ## chlorides _||_ citric.acid                                                                                                        0.141422458
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.129502549
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.067425719
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.122554788
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.118675849
    ## citric.acid _||_ residual.sugar                                                                                                   0.117987239
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.116697025
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.115315782
    ## chlorides _||_ residual.sugar                                                                                                     0.114565454
    ## alcohol _||_ citric.acid                                                                                                         -0.051252781
    ## density _||_ sulphates                                                                                                            0.098597722
    ## chlorides _||_ volatile.acidity                                                                                                   0.096875962
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            0.096551561
    ## citric.acid _||_ sulphates                                                                                                        0.089449242
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.087689682
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.028308738
    ## alcohol _||_ volatile.acidity                                                                                                     0.082642404
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.021067340
    ## residual.sugar _||_ volatile.acidity                                                                                              0.076809410
    ## chlorides _||_ pH | alcohol                                                                                                      -0.019662134
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.012413652
    ## sulphates _||_ volatile.acidity                                                                                                  -0.010364916
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           0.063974117
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             0.061956465
    ## residual.sugar _||_ sulphates                                                                                                    -0.003305136
    ## fixed.acidity _||_ volatile.acidity                                                                                               0.003636800
    ## chlorides _||_ fixed.acidity                                                                                                      0.050773787
    ## fixed.acidity _||_ sulphates                                                                                                      0.010462483
    ## chlorides _||_ sulphates                                                                                                          0.044297072
    ## alcohol _||_ sulphates                                                                                                            0.013112648
    ## density _||_ volatile.acidity                                                                                                     0.034379484
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                                0.026079491

``` r
plotLocalTestResults(results)
```

    ## Warning in plotLocalTestResults(results): Warning: Plotting area too narrow to
    ## fit the Y axis labels.

![](CI_wine_files/figure-gfm/unnamed-chunk-18-1.png)<!-- --> Again, a
direct edge is guaranteed to resolve the misfit.

The next large problem is residual.sugar *\|\|* total.sulfur.dioxide.
The process of fermentation seems like a fitting context here too. Here,
sugar is consumed by yeast to produce alcohol. Sugar that is left when
the fermentation process stopped is called residual sugar.

My idea to resolve this independence misfit is to find some latent
representation of the fermentation process. I tried several explicit
representations but they did not work out. When the SEM models where
fit, the latent variable did not seem to express much of the variance.
Then Johannes suggested to use implicit latent variables anyways. Those
are much easier to fit and test as well.

Domain-wise, I would find that it makes more sense to fit
free.sulfur.dioxide \<-\> residual.sugar, but that did not resolve the
independence problem (after fitting this only finds a covariance of 6%)

### Update 3: Implicit latent variableresidual.sugar *\|\|* total.sulfur.dioxide (e.g. Yeast)

#### Just some investigation of the data

``` r
# Plot 1: residual.sugar ~ total.sulfur.dioxide
plot(residual.sugar ~ total.sulfur.dioxide, data = data_normalized, pch = 19)
model1 <- lm(residual.sugar ~ total.sulfur.dioxide, data = data_normalized)
abline(model1, col = 2)

# Extract and print coefficient and p-value
summary1 <- summary(model1)
print(summary1)
```

    ## 
    ## Call:
    ## lm(formula = residual.sugar ~ total.sulfur.dioxide, data = data_normalized)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -3.5769 -0.6684 -0.2128  0.6030  4.6836 
    ## 
    ## Coefficients:
    ##                        Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)          -2.621e-15  1.306e-02    0.00        1    
    ## total.sulfur.dioxide  4.060e-01  1.306e-02   31.08   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.914 on 4895 degrees of freedom
    ## Multiple R-squared:  0.1648, Adjusted R-squared:  0.1646 
    ## F-statistic: 965.9 on 1 and 4895 DF,  p-value: < 2.2e-16

``` r
coef1 <- summary1$coefficients["total.sulfur.dioxide", "Estimate"]
pval1 <- summary1$coefficients["total.sulfur.dioxide", "Pr(>|t|)"]
text(x = 0.7 * max(data_normalized$total.sulfur.dioxide), 
     y = 0.9 * max(data_normalized$residual.sugar),
     labels = paste("Coeff =", round(coef1, 3), "\nP-value =", round(pval1, 3)), col = "blue")
```

![](CI_wine_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->

``` r
# Plot 2: free.sulfur.dioxide ~ residual.sugar
plot(free.sulfur.dioxide ~ residual.sugar, data = data_normalized, pch = 19)
model2 <- lm(free.sulfur.dioxide ~ residual.sugar, data = data_normalized)
abline(model2, col = 2)

# Extract and print coefficient and p-value
summary2 <- summary(model2)
coef2 <- summary2$coefficients["residual.sugar", "Estimate"]
pval2 <- summary2$coefficients["residual.sugar", "Pr(>|t|)"]
text(x = 0.7 * max(data_normalized$residual.sugar), 
     y = 0.9 * max(data_normalized$free.sulfur.dioxide),
     labels = paste("Coeff =", round(coef2, 3), "\nP-value =", round(pval2, 3)), col = "blue")
```

![](CI_wine_files/figure-gfm/unnamed-chunk-19-2.png)<!-- -->

``` r
# Plot 3: free.sulfur.dioxide ~ total.sulfur.dioxide
plot(free.sulfur.dioxide ~ total.sulfur.dioxide, data = data_normalized, pch = 19)
model3 <- lm(free.sulfur.dioxide ~ total.sulfur.dioxide, data = data_normalized)
abline(model3, col = 2)

# Extract and print coefficient and p-value
summary3 <- summary(model3)
coef3 <- summary3$coefficients["total.sulfur.dioxide", "Estimate"]
pval3 <- summary3$coefficients["total.sulfur.dioxide", "Pr(>|t|)"]
text(x = 0.7 * max(data_normalized$total.sulfur.dioxide), 
     y = 0.9 * max(data_normalized$free.sulfur.dioxide),
     labels = paste("Coeff =", round(coef3, 3), "\nP-value =", round(pval3, 3)), col = "blue")
```

![](CI_wine_files/figure-gfm/unnamed-chunk-19-3.png)<!-- -->

#### Update of graph

``` r
graph_white_3 <- dagitty('dag {
bb="0,0,1,1"
alcohol [pos="0.673,0.581"]
chlorides [pos="0.233,0.498"]
citric.acid [pos="0.236,0.423"]
density [pos="0.494,0.464"]
fixed.acidity [pos="0.236,0.349"]
free.sulfur.dioxide [pos="0.228,0.200"]
pH [pos="0.667,0.348"]
quality [outcome,pos="0.494,0.199"]
residual.sugar [exposure,pos="0.237,0.585"]
sulphates [pos="0.658,0.125"]
total.sulfur.dioxide [pos="0.223,0.092"]
volatile.acidity [pos="0.232,0.276"]
alcohol -> density
alcohol -> pH
alcohol -> quality
chlorides -> alcohol
chlorides -> density
chlorides -> quality
citric.acid -> density
citric.acid -> pH
citric.acid -> quality
density -> quality
fixed.acidity -> density
fixed.acidity -> pH
fixed.acidity -> quality
free.sulfur.dioxide -> quality
pH -> quality
residual.sugar -> alcohol
residual.sugar -> density
residual.sugar -> quality
sulphates -> quality
total.sulfur.dioxide -> free.sulfur.dioxide
volatile.acidity -> pH
volatile.acidity -> quality

total.sulfur.dioxide -> alcohol
total.sulfur.dioxide -> density
total.sulfur.dioxide <-> residual.sugar [pos="0.140,0.380"]
}
')

plot(graph_white_3)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-20-1.png)<!-- -->

#### Test of fit of implicit latent variable total.sulfur.dioxide \<-\> residual.sugar

``` r
CorM <- lavCor(data_normalized)
results <- localTests(graph_white_3, sample.cov = CorM, sample.nobs = nrow(data_normalized), abbreviate.names = FALSE)
results_ordered <- results[order(-abs(results$estimate), results$p.value),]
results_ordered
```

    ##                                                                                                                                      estimate
    ## citric.acid _||_ fixed.acidity                                                                                                    0.288857550
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.198815090
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.159297631
    ## pH _||_ sulphates                                                                                                                 0.155550152
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.154444435
    ## citric.acid _||_ volatile.acidity                                                                                                -0.153332277
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.134425762
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.120965183
    ## alcohol _||_ fixed.acidity                                                                                                       -0.116167129
    ## chlorides _||_ citric.acid                                                                                                        0.113860351
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.101860260
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.095255048
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.094869271
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.090967331
    ## citric.acid _||_ residual.sugar                                                                                                   0.090274722
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.088977087
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.087587999
    ## chlorides _||_ residual.sugar                                                                                                     0.086833454
    ## free.sulfur.dioxide _||_ residual.sugar | total.sulfur.dioxide                                                                    0.079646507
    ## alcohol _||_ citric.acid                                                                                                         -0.079148451
    ## density _||_ sulphates                                                                                                            0.070783261
    ## chlorides _||_ volatile.acidity                                                                                                   0.069053446
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            0.068724697
    ## citric.acid _||_ sulphates                                                                                                        0.061593861
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.059826962
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.056293427
    ## alcohol _||_ volatile.acidity                                                                                                     0.054759585
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.049047714
    ## residual.sugar _||_ volatile.acidity                                                                                              0.048905129
    ## chlorides _||_ pH | alcohol                                                                                                      -0.047648067
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.040411775
    ## sulphates _||_ volatile.acidity                                                                                                  -0.038363094
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           0.036026430
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             0.034003242
    ## residual.sugar _||_ sulphates                                                                                                    -0.031311553
    ## fixed.acidity _||_ volatile.acidity                                                                                              -0.024374999
    ## chlorides _||_ fixed.acidity                                                                                                      0.022796870
    ## fixed.acidity _||_ sulphates                                                                                                     -0.017551976
    ## chlorides _||_ sulphates                                                                                                          0.016307979
    ## alcohol _||_ sulphates                                                                                                           -0.014902141
    ## density _||_ volatile.acidity                                                                                                     0.006376306
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                               -0.001934099
    ##                                                                                                                                       p.value
    ## citric.acid _||_ fixed.acidity                                                                                                   4.363503e-96
    ## chlorides _||_ total.sulfur.dioxide                                                                                              4.004245e-45
    ## pH _||_ residual.sugar | alcohol                                                                                                 2.635855e-29
    ## pH _||_ sulphates                                                                                                                5.274248e-28
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                            1.310520e-27
    ## citric.acid _||_ volatile.acidity                                                                                                3.021562e-27
    ## sulphates _||_ total.sulfur.dioxide                                                                                              3.041171e-21
    ## citric.acid _||_ total.sulfur.dioxide                                                                                            1.831381e-17
    ## alcohol _||_ fixed.acidity                                                                                                       3.252546e-16
    ## chlorides _||_ citric.acid                                                                                                       1.243838e-15
    ## chlorides _||_ free.sulfur.dioxide                                                                                               8.636747e-13
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        2.324515e-11
    ## citric.acid _||_ free.sulfur.dioxide                                                                                             2.798520e-11
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                          1.754137e-10
    ## citric.acid _||_ residual.sugar                                                                                                  2.410630e-10
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                       4.345415e-10
    ## fixed.acidity _||_ residual.sugar                                                                                                8.090251e-10
    ## chlorides _||_ residual.sugar                                                                                                    1.129415e-09
    ## free.sulfur.dioxide _||_ residual.sugar | total.sulfur.dioxide                                                                   2.362724e-08
    ## alcohol _||_ citric.acid                                                                                                         2.879592e-08
    ## density _||_ sulphates                                                                                                           7.046101e-07
    ## chlorides _||_ volatile.acidity                                                                                                  1.308350e-06
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                           1.472874e-06
    ## citric.acid _||_ sulphates                                                                                                       1.600433e-05
    ## free.sulfur.dioxide _||_ sulphates                                                                                               2.785531e-05
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar 8.166044e-05
    ## alcohol _||_ volatile.acidity                                                                                                    1.257384e-04
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           5.947601e-04
    ## residual.sugar _||_ volatile.acidity                                                                                             6.170800e-04
    ## chlorides _||_ pH | alcohol                                                                                                      8.514395e-04
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          4.678960e-03
    ## sulphates _||_ volatile.acidity                                                                                                  7.251034e-03
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          1.169755e-02
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                            1.733880e-02
    ## residual.sugar _||_ sulphates                                                                                                    2.843858e-02
    ## fixed.acidity _||_ volatile.acidity                                                                                              8.809324e-02
    ## chlorides _||_ fixed.acidity                                                                                                     1.106944e-01
    ## fixed.acidity _||_ sulphates                                                                                                     2.194425e-01
    ## chlorides _||_ sulphates                                                                                                         2.538863e-01
    ## alcohol _||_ sulphates                                                                                                           2.971391e-01
    ## density _||_ volatile.acidity                                                                                                    6.555437e-01
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                               8.923823e-01
    ##                                                                                                                                          2.5%
    ## citric.acid _||_ fixed.acidity                                                                                                    0.263061816
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.171772330
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.186492907
    ## pH _||_ sulphates                                                                                                                 0.128101257
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.126978200
    ## citric.acid _||_ volatile.acidity                                                                                                -0.180579050
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.106819568
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.093272359
    ## alcohol _||_ fixed.acidity                                                                                                       -0.143712966
    ## chlorides _||_ citric.acid                                                                                                        0.086126020
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.074062395
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.122938248
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.067038180
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.063118904
    ## citric.acid _||_ residual.sugar                                                                                                   0.062423309
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.061120151
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.059725257
    ## chlorides _||_ residual.sugar                                                                                                     0.058967603
    ## free.sulfur.dioxide _||_ residual.sugar | total.sulfur.dioxide                                                                    0.051749813
    ## alcohol _||_ citric.acid                                                                                                         -0.106921670
    ## density _||_ sulphates                                                                                                            0.042858927
    ## chlorides _||_ volatile.acidity                                                                                                   0.041123678
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            0.040791056
    ## citric.acid _||_ sulphates                                                                                                        0.033642588
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.031871055
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.084190227
    ## alcohol _||_ volatile.acidity                                                                                                     0.026791363
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.076951494
    ## residual.sugar _||_ volatile.acidity                                                                                              0.020924476
    ## chlorides _||_ pH | alcohol                                                                                                      -0.075559557
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.068346681
    ## sulphates _||_ volatile.acidity                                                                                                  -0.066301253
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           0.008022350
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             0.005996777
    ## residual.sugar _||_ sulphates                                                                                                    -0.059268938
    ## fixed.acidity _||_ volatile.acidity                                                                                              -0.052348601
    ## chlorides _||_ fixed.acidity                                                                                                     -0.005215777
    ## fixed.acidity _||_ sulphates                                                                                                     -0.045538917
    ## chlorides _||_ sulphates                                                                                                         -0.011706684
    ## alcohol _||_ sulphates                                                                                                           -0.042893562
    ## density _||_ volatile.acidity                                                                                                    -0.021636875
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                               -0.029944654
    ##                                                                                                                                         97.5%
    ## citric.acid _||_ fixed.acidity                                                                                                    0.314535774
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.225607916
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.131876587
    ## pH _||_ sulphates                                                                                                                 0.182776946
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.181689529
    ## citric.acid _||_ volatile.acidity                                                                                                -0.125865629
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.161833240
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.148476301
    ## alcohol _||_ fixed.acidity                                                                                                       -0.088445956
    ## chlorides _||_ citric.acid                                                                                                        0.141422458
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.129502549
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.067425719
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.122554788
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.118675849
    ## citric.acid _||_ residual.sugar                                                                                                   0.117987239
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.116697025
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.115315782
    ## chlorides _||_ residual.sugar                                                                                                     0.114565454
    ## free.sulfur.dioxide _||_ residual.sugar | total.sulfur.dioxide                                                                    0.107419981
    ## alcohol _||_ citric.acid                                                                                                         -0.051252781
    ## density _||_ sulphates                                                                                                            0.098597722
    ## chlorides _||_ volatile.acidity                                                                                                   0.096875962
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            0.096551561
    ## citric.acid _||_ sulphates                                                                                                        0.089449242
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.087689682
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.028308738
    ## alcohol _||_ volatile.acidity                                                                                                     0.082642404
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.021067340
    ## residual.sugar _||_ volatile.acidity                                                                                              0.076809410
    ## chlorides _||_ pH | alcohol                                                                                                      -0.019662134
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.012413652
    ## sulphates _||_ volatile.acidity                                                                                                  -0.010364916
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           0.063974117
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             0.061956465
    ## residual.sugar _||_ sulphates                                                                                                    -0.003305136
    ## fixed.acidity _||_ volatile.acidity                                                                                               0.003636800
    ## chlorides _||_ fixed.acidity                                                                                                      0.050773787
    ## fixed.acidity _||_ sulphates                                                                                                      0.010462483
    ## chlorides _||_ sulphates                                                                                                          0.044297072
    ## alcohol _||_ sulphates                                                                                                            0.013112648
    ## density _||_ volatile.acidity                                                                                                     0.034379484
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                                0.026079491

``` r
plotLocalTestResults(results)
```

    ## Warning in plotLocalTestResults(results): Warning: Plotting area too narrow to
    ## fit the Y axis labels.

![](CI_wine_files/figure-gfm/unnamed-chunk-22-1.png)<!-- -->

``` r
plotLocalTestResults(results, n=10)
```

    ## Warning in plotLocalTestResults(results, n = 10): Warning: Plotting area too
    ## narrow to fit the Y axis labels.

![](CI_wine_files/figure-gfm/unnamed-chunk-22-2.png)<!-- --> The last
remaining issue to be fixed is citric.acid *\|\|* fixed.acidity. Its not
clear to me how you could explain this domain wise. The data set’s paper
says with fixed.acidity is the concentration of tartaric acid meant. But
technically citric acid is also a fixed (non-volatile) acid and can be
found naturally in wine with roughly 1/20 the amount of tartaric acid.
This would support a direct edge between the two variables. But citric
acid is also added manually as a metal binding agent and then its
concentration would be independent of that of tartaric acid. I decided
to fit it as a latent variable as the exact conditions are not known.

### Update 4: implicit latent variable citric.acid \<-\> fixed.acidity

#### Investigation of citric.acid \<-\> fixed.acidity

``` r
# Plot 1: residual.sugar ~ total.sulfur.dioxide
plot(citric.acid ~ fixed.acidity, data = data_normalized, pch = 19)
model1 <- lm(citric.acid ~ fixed.acidity, data = data_normalized)
abline(model1, col = 2)

# Extract and print coefficient and p-value
summary1 <- summary(model1)
print(summary1)
```

    ## 
    ## Call:
    ## lm(formula = citric.acid ~ fixed.acidity, data = data_normalized)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -2.8803 -0.5599 -0.1408  0.3920 10.7733 
    ## 
    ## Coefficients:
    ##                Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)   4.654e-14  1.368e-02    0.00        1    
    ## fixed.acidity 2.889e-01  1.368e-02   21.11   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.9575 on 4895 degrees of freedom
    ## Multiple R-squared:  0.08344,    Adjusted R-squared:  0.08325 
    ## F-statistic: 445.6 on 1 and 4895 DF,  p-value: < 2.2e-16

``` r
coef1 <- summary1$coefficients["fixed.acidity", "Estimate"]
pval1 <- summary1$coefficients["fixed.acidity", "Pr(>|t|)"]
text(x = 0.7 * max(data_normalized$fixed.acidity), 
     y = 0.9 * max(data_normalized$citric.acid),
     labels = paste("Coeff =", round(coef1, 3), "\nP-value =", round(pval1, 3)), col = "blue")
```

![](CI_wine_files/figure-gfm/unnamed-chunk-23-1.png)<!-- --> \#### Graph
update

``` r
graph_white_4 <- dagitty('dag {
bb="0,0,1,1"
alcohol [pos="0.673,0.581"]
chlorides [pos="0.233,0.498"]
citric.acid [pos="0.236,0.423"]
density [pos="0.494,0.464"]
fixed.acidity [pos="0.236,0.349"]
free.sulfur.dioxide [pos="0.228,0.200"]
pH [pos="0.667,0.348"]
quality [outcome,pos="0.494,0.199"]
residual.sugar [exposure,pos="0.237,0.585"]
sulphates [pos="0.658,0.125"]
total.sulfur.dioxide [pos="0.223,0.092"]
volatile.acidity [pos="0.232,0.276"]
alcohol -> density
alcohol -> pH
alcohol -> quality
chlorides -> alcohol
chlorides -> density
chlorides -> quality
citric.acid -> density
citric.acid -> pH
citric.acid -> quality
density -> quality
fixed.acidity -> density
fixed.acidity -> pH
fixed.acidity -> quality
fixed.acidity <-> citric.acid [pos="0.170,0.400"]
free.sulfur.dioxide -> quality
pH -> quality
residual.sugar -> alcohol
residual.sugar -> density
residual.sugar -> quality
sulphates -> quality
total.sulfur.dioxide -> alcohol
total.sulfur.dioxide -> density
total.sulfur.dioxide -> free.sulfur.dioxide
total.sulfur.dioxide <-> residual.sugar [pos="0.140,0.380"]
volatile.acidity -> pH
volatile.acidity -> quality
}
')

plot(graph_white_4)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-24-1.png)<!-- -->

#### Test of fit

``` r
CorM <- lavCor(data_normalized)
results <- localTests(graph_white_4, sample.cov = CorM, sample.nobs = nrow(data_normalized), abbreviate.names = FALSE)
results_ordered <- results[order(-abs(results$estimate), results$p.value),]
results_ordered
```

    ##                                                                                                                                      estimate
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.198815090
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.159297631
    ## pH _||_ sulphates                                                                                                                 0.155550152
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.154444435
    ## citric.acid _||_ volatile.acidity                                                                                                -0.153332277
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.134425762
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.120965183
    ## alcohol _||_ fixed.acidity                                                                                                       -0.116167129
    ## chlorides _||_ citric.acid                                                                                                        0.113860351
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.101860260
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.095255048
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.094869271
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.090967331
    ## citric.acid _||_ residual.sugar                                                                                                   0.090274722
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.088977087
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.087587999
    ## chlorides _||_ residual.sugar                                                                                                     0.086833454
    ## free.sulfur.dioxide _||_ residual.sugar | total.sulfur.dioxide                                                                    0.079646507
    ## alcohol _||_ citric.acid                                                                                                         -0.079148451
    ## density _||_ sulphates                                                                                                            0.070783261
    ## chlorides _||_ volatile.acidity                                                                                                   0.069053446
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            0.068724697
    ## citric.acid _||_ sulphates                                                                                                        0.061593861
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.059826962
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.056293427
    ## alcohol _||_ volatile.acidity                                                                                                     0.054759585
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.049047714
    ## residual.sugar _||_ volatile.acidity                                                                                              0.048905129
    ## chlorides _||_ pH | alcohol                                                                                                      -0.047648067
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.040411775
    ## sulphates _||_ volatile.acidity                                                                                                  -0.038363094
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           0.036026430
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             0.034003242
    ## residual.sugar _||_ sulphates                                                                                                    -0.031311553
    ## fixed.acidity _||_ volatile.acidity                                                                                              -0.024374999
    ## chlorides _||_ fixed.acidity                                                                                                      0.022796870
    ## fixed.acidity _||_ sulphates                                                                                                     -0.017551976
    ## chlorides _||_ sulphates                                                                                                          0.016307979
    ## alcohol _||_ sulphates                                                                                                           -0.014902141
    ## density _||_ volatile.acidity                                                                                                     0.006376306
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                               -0.001934099
    ##                                                                                                                                       p.value
    ## chlorides _||_ total.sulfur.dioxide                                                                                              4.004245e-45
    ## pH _||_ residual.sugar | alcohol                                                                                                 2.635855e-29
    ## pH _||_ sulphates                                                                                                                5.274248e-28
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                            1.310520e-27
    ## citric.acid _||_ volatile.acidity                                                                                                3.021562e-27
    ## sulphates _||_ total.sulfur.dioxide                                                                                              3.041171e-21
    ## citric.acid _||_ total.sulfur.dioxide                                                                                            1.831381e-17
    ## alcohol _||_ fixed.acidity                                                                                                       3.252546e-16
    ## chlorides _||_ citric.acid                                                                                                       1.243838e-15
    ## chlorides _||_ free.sulfur.dioxide                                                                                               8.636747e-13
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        2.324515e-11
    ## citric.acid _||_ free.sulfur.dioxide                                                                                             2.798520e-11
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                          1.754137e-10
    ## citric.acid _||_ residual.sugar                                                                                                  2.410630e-10
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                       4.345415e-10
    ## fixed.acidity _||_ residual.sugar                                                                                                8.090251e-10
    ## chlorides _||_ residual.sugar                                                                                                    1.129415e-09
    ## free.sulfur.dioxide _||_ residual.sugar | total.sulfur.dioxide                                                                   2.362724e-08
    ## alcohol _||_ citric.acid                                                                                                         2.879592e-08
    ## density _||_ sulphates                                                                                                           7.046101e-07
    ## chlorides _||_ volatile.acidity                                                                                                  1.308350e-06
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                           1.472874e-06
    ## citric.acid _||_ sulphates                                                                                                       1.600433e-05
    ## free.sulfur.dioxide _||_ sulphates                                                                                               2.785531e-05
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar 8.166044e-05
    ## alcohol _||_ volatile.acidity                                                                                                    1.257384e-04
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           5.947601e-04
    ## residual.sugar _||_ volatile.acidity                                                                                             6.170800e-04
    ## chlorides _||_ pH | alcohol                                                                                                      8.514395e-04
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          4.678960e-03
    ## sulphates _||_ volatile.acidity                                                                                                  7.251034e-03
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          1.169755e-02
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                            1.733880e-02
    ## residual.sugar _||_ sulphates                                                                                                    2.843858e-02
    ## fixed.acidity _||_ volatile.acidity                                                                                              8.809324e-02
    ## chlorides _||_ fixed.acidity                                                                                                     1.106944e-01
    ## fixed.acidity _||_ sulphates                                                                                                     2.194425e-01
    ## chlorides _||_ sulphates                                                                                                         2.538863e-01
    ## alcohol _||_ sulphates                                                                                                           2.971391e-01
    ## density _||_ volatile.acidity                                                                                                    6.555437e-01
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                               8.923823e-01
    ##                                                                                                                                          2.5%
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.171772330
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.186492907
    ## pH _||_ sulphates                                                                                                                 0.128101257
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.126978200
    ## citric.acid _||_ volatile.acidity                                                                                                -0.180579050
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.106819568
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.093272359
    ## alcohol _||_ fixed.acidity                                                                                                       -0.143712966
    ## chlorides _||_ citric.acid                                                                                                        0.086126020
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.074062395
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.122938248
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.067038180
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.063118904
    ## citric.acid _||_ residual.sugar                                                                                                   0.062423309
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.061120151
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.059725257
    ## chlorides _||_ residual.sugar                                                                                                     0.058967603
    ## free.sulfur.dioxide _||_ residual.sugar | total.sulfur.dioxide                                                                    0.051749813
    ## alcohol _||_ citric.acid                                                                                                         -0.106921670
    ## density _||_ sulphates                                                                                                            0.042858927
    ## chlorides _||_ volatile.acidity                                                                                                   0.041123678
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            0.040791056
    ## citric.acid _||_ sulphates                                                                                                        0.033642588
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.031871055
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.084190227
    ## alcohol _||_ volatile.acidity                                                                                                     0.026791363
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.076951494
    ## residual.sugar _||_ volatile.acidity                                                                                              0.020924476
    ## chlorides _||_ pH | alcohol                                                                                                      -0.075559557
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.068346681
    ## sulphates _||_ volatile.acidity                                                                                                  -0.066301253
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           0.008022350
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             0.005996777
    ## residual.sugar _||_ sulphates                                                                                                    -0.059268938
    ## fixed.acidity _||_ volatile.acidity                                                                                              -0.052348601
    ## chlorides _||_ fixed.acidity                                                                                                     -0.005215777
    ## fixed.acidity _||_ sulphates                                                                                                     -0.045538917
    ## chlorides _||_ sulphates                                                                                                         -0.011706684
    ## alcohol _||_ sulphates                                                                                                           -0.042893562
    ## density _||_ volatile.acidity                                                                                                    -0.021636875
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                               -0.029944654
    ##                                                                                                                                         97.5%
    ## chlorides _||_ total.sulfur.dioxide                                                                                               0.225607916
    ## pH _||_ residual.sugar | alcohol                                                                                                 -0.131876587
    ## pH _||_ sulphates                                                                                                                 0.182776946
    ## density _||_ pH | alcohol, citric.acid, fixed.acidity                                                                             0.181689529
    ## citric.acid _||_ volatile.acidity                                                                                                -0.125865629
    ## sulphates _||_ total.sulfur.dioxide                                                                                               0.161833240
    ## citric.acid _||_ total.sulfur.dioxide                                                                                             0.148476301
    ## alcohol _||_ fixed.acidity                                                                                                       -0.088445956
    ## chlorides _||_ citric.acid                                                                                                        0.141422458
    ## chlorides _||_ free.sulfur.dioxide                                                                                                0.129502549
    ## free.sulfur.dioxide _||_ volatile.acidity                                                                                        -0.067425719
    ## citric.acid _||_ free.sulfur.dioxide                                                                                              0.122554788
    ## fixed.acidity _||_ total.sulfur.dioxide                                                                                           0.118675849
    ## citric.acid _||_ residual.sugar                                                                                                   0.117987239
    ## total.sulfur.dioxide _||_ volatile.acidity                                                                                        0.116697025
    ## fixed.acidity _||_ residual.sugar                                                                                                 0.115315782
    ## chlorides _||_ residual.sugar                                                                                                     0.114565454
    ## free.sulfur.dioxide _||_ residual.sugar | total.sulfur.dioxide                                                                    0.107419981
    ## alcohol _||_ citric.acid                                                                                                         -0.051252781
    ## density _||_ sulphates                                                                                                            0.098597722
    ## chlorides _||_ volatile.acidity                                                                                                   0.096875962
    ## pH _||_ total.sulfur.dioxide | alcohol                                                                                            0.096551561
    ## citric.acid _||_ sulphates                                                                                                        0.089449242
    ## free.sulfur.dioxide _||_ sulphates                                                                                                0.087689682
    ## quality _||_ total.sulfur.dioxide | alcohol, chlorides, citric.acid, density, fixed.acidity, free.sulfur.dioxide, residual.sugar -0.028308738
    ## alcohol _||_ volatile.acidity                                                                                                     0.082642404
    ## fixed.acidity _||_ free.sulfur.dioxide                                                                                           -0.021067340
    ## residual.sugar _||_ volatile.acidity                                                                                              0.076809410
    ## chlorides _||_ pH | alcohol                                                                                                      -0.019662134
    ## density _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                          -0.012413652
    ## sulphates _||_ volatile.acidity                                                                                                  -0.010364916
    ## alcohol _||_ free.sulfur.dioxide | total.sulfur.dioxide                                                                           0.063974117
    ## free.sulfur.dioxide _||_ pH | alcohol                                                                                             0.061956465
    ## residual.sugar _||_ sulphates                                                                                                    -0.003305136
    ## fixed.acidity _||_ volatile.acidity                                                                                               0.003636800
    ## chlorides _||_ fixed.acidity                                                                                                      0.050773787
    ## fixed.acidity _||_ sulphates                                                                                                      0.010462483
    ## chlorides _||_ sulphates                                                                                                          0.044297072
    ## alcohol _||_ sulphates                                                                                                            0.013112648
    ## density _||_ volatile.acidity                                                                                                     0.034379484
    ## free.sulfur.dioxide _||_ pH | total.sulfur.dioxide                                                                                0.026079491

``` r
plotLocalTestResults(results)
```

    ## Warning in plotLocalTestResults(results): Warning: Plotting area too narrow to
    ## fit the Y axis labels.

![](CI_wine_files/figure-gfm/unnamed-chunk-26-1.png)<!-- -->

``` r
plotLocalTestResults(results, n=10)
```

    ## Warning in plotLocalTestResults(results, n = 10): Warning: Plotting area too
    ## narrow to fit the Y axis labels.

![](CI_wine_files/figure-gfm/unnamed-chunk-26-2.png)<!-- -->

## Fitting adjusted SEM

Note that the connection pH -\> quality is pruned here as described in
Part 1.

``` r
# Note that there are several edges set 0 as they were implied by lavaan

lvsem <- "
density~alcohol
pH~alcohol
quality~alcohol
alcohol~chlorides
density~chlorides
quality~chlorides
density~citric.acid
pH~citric.acid
quality~citric.acid
citric.acid ~~ fixed.acidity
quality~density
density~fixed.acidity
pH~fixed.acidity
quality~fixed.acidity
quality~free.sulfur.dioxide

pH ~~ 0*quality

alcohol~residual.sugar
density~residual.sugar
quality~residual.sugar
total.sulfur.dioxide ~~ residual.sugar
quality~sulphates
alcohol~total.sulfur.dioxide
density~total.sulfur.dioxide
free.sulfur.dioxide~total.sulfur.dioxide
pH~volatile.acidity
quality~volatile.acidity

volatile.acidity ~~ 0*chlorides
volatile.acidity ~~ 0*sulphates
sulphates ~~ 0*chlorides
"

lvsem.fit <- sem(lvsem, data_normalized, ordered = c("quality"))
cg <- coordinates(graph_white_4)
fg <- lavaanToGraph(lvsem.fit, digits=2)
coordinates(fg) <- cg
plot(fg, show.coefficients=TRUE)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-27-1.png)<!-- -->

``` r
# Sanity check: Lavaan did incorporate the polychoric correlations for the quality variable. As can be seen in the summary, it assigned thresholds for the different quality levels.
summary(lvsem.fit)
```

    ## lavaan 0.7-2 ended normally after 88 iterations
    ## 
    ##   Estimator                                       DWLS
    ##   Optimization method                           NLMINB
    ##   Number of model parameters                        53
    ## 
    ##   Number of observations                          4897
    ## 
    ## Model Test User Model:
    ##                                               Standard      Scaled
    ##   Test Statistic                              2209.036    1784.188
    ##   Degrees of freedom                                41          41
    ##   P-value (Unknown)                                 NA       0.000
    ##   Scaling correction factor                                  1.247
    ##   Shift parameter                                           12.929
    ##     simple second-order correction                                
    ## 
    ## Parameter Estimates:
    ## 
    ##   Parameterization                               Delta
    ##   Standard errors                           Robust.sem
    ##   Information                                 Expected
    ##   Information saturated (h1) model        Unstructured
    ## 
    ## Regressions:
    ##                         Estimate  Std.Err  z-value  P(>|z|)
    ##   density ~                                                
    ##     alcohol               -0.425    0.007  -62.604    0.000
    ##   pH ~                                                     
    ##     alcohol                0.108    0.015    7.126    0.000
    ##   quality ~                                                
    ##     alcohol               -0.927    0.235   -3.954    0.000
    ##   alcohol ~                                                
    ##     chlorides             -0.364    0.005  -72.897    0.000
    ##   density ~                                                
    ##     chlorides              0.105    0.006   18.376    0.000
    ##   quality ~                                                
    ##     chlorides              0.305    0.051    5.999    0.000
    ##   density ~                                                
    ##     citric.acid            0.082    0.013    6.264    0.000
    ##   pH ~                                                     
    ##     citric.acid           -0.044    0.012   -3.778    0.000
    ##   quality ~                                                
    ##     citric.acid            0.303    0.056    5.452    0.000
    ##     density               -3.342    0.527   -6.335    0.000
    ##   density ~                                                
    ##     fixed.acidity          0.212    0.012   17.033    0.000
    ##   pH ~                                                     
    ##     fixed.acidity         -0.395    0.012  -33.591    0.000
    ##   quality ~                                                
    ##     fixed.acidity          0.582    0.109    5.348    0.000
    ##     free.sulfr.dxd         0.201    0.013   15.434    0.000
    ##   alcohol ~                                                
    ##     residual.sugar        -0.379    0.015  -25.231    0.000
    ##   density ~                                                
    ##     residual.sugar         0.621    0.006   98.478    0.000
    ##   quality ~                                                
    ##     residual.sugar         2.237    0.330    6.788    0.000
    ##     sulphates              0.057    0.014    4.064    0.000
    ##   alcohol ~                                                
    ##     total.slfr.dxd        -0.256    0.013  -20.128    0.000
    ##   density ~                                                
    ##     total.slfr.dxd         0.051    0.005    9.430    0.000
    ##   free.sulfur.dioxide ~                                    
    ##     total.slfr.dxd         0.618    0.009   69.984    0.000
    ##   pH ~                                                     
    ##     volatile.acdty        -0.034    0.014   -2.488    0.013
    ##   quality ~                                                
    ##     volatile.acdty        -0.213    0.012  -17.116    0.000
    ## 
    ## Covariances:
    ##                     Estimate  Std.Err  z-value  P(>|z|)
    ##   citric.acid ~~                                       
    ##     fixed.acidity      0.291    0.011   25.700    0.000
    ##  .pH ~~                                                
    ##    .quality            0.000                           
    ##   residual.sugar ~~                                    
    ##     total.slfr.dxd     0.455    0.014   33.518    0.000
    ##   chlorides ~~                                         
    ##     volatile.acdty     0.000                           
    ##   sulphates ~~                                         
    ##     volatile.acdty     0.000                           
    ##   chlorides ~~                                         
    ##     sulphates          0.000                           
    ## 
    ## Intercepts:
    ##                    Estimate  Std.Err  z-value  P(>|z|)
    ##    .density          -0.000    0.008   -0.002    0.999
    ##    .pH                0.000    0.013    0.000    1.000
    ##    .alcohol           0.000    0.013    0.000    1.000
    ##    .free.sulfr.dxd    0.000    0.012    0.000    1.000
    ##     chlorides         0.000    0.024    0.000    1.000
    ##     citric.acid       0.000    0.016    0.000    1.000
    ##     fixed.acidity     0.000    0.015    0.000    1.000
    ##     residual.sugar    0.000    0.018    0.000    1.000
    ##     sulphates         0.000    0.017    0.000    1.000
    ##     total.slfr.dxd    0.000    0.015    0.000    1.000
    ##     volatile.acdty   -0.000    0.018   -0.000    1.000
    ## 
    ## Thresholds:
    ##                    Estimate  Std.Err  z-value  P(>|z|)
    ##     quality|t1       -2.645    0.079  -33.284    0.000
    ##     quality|t2       -1.782    0.040  -44.421    0.000
    ##     quality|t3       -0.426    0.030  -14.286    0.000
    ##     quality|t4        0.784    0.030   25.819    0.000
    ##     quality|t5        1.790    0.041   44.139    0.000
    ##     quality|t6        3.084    0.135   22.806    0.000
    ## 
    ## Variances:
    ##                    Estimate  Std.Err  z-value  P(>|z|)
    ##    .density           0.005    0.002    2.969    0.003
    ##    .pH                0.818    0.016   52.308    0.000
    ##    .quality           0.628                           
    ##    .alcohol           0.577    0.016   35.427    0.000
    ##    .free.sulfr.dxd    0.619    0.007   87.522    0.000
    ##     chlorides         1.000    0.008  132.324    0.000
    ##     citric.acid       1.000    0.011   89.457    0.000
    ##     fixed.acidity     1.007    0.015   68.183    0.000
    ##     residual.sugar    0.993    0.027   37.230    0.000
    ##     sulphates         1.000    0.018   56.807    0.000
    ##     total.slfr.dxd    0.998    0.020   49.688    0.000
    ##     volatile.acdty    1.000    0.014   73.658    0.000

``` r
# Extract all parameter estimates
params <- parameterEstimates(lvsem.fit)

# Filter for both regression (~) and bidirectional (~~) paths
edge_coeffs <- params[params$op %in% c("~", "~~"), ]

# Sort by magnitude in ascending order
edge_coeffs_sorted <- edge_coeffs[order(abs(edge_coeffs$est)), ]

# Display relevant columns (lhs, rhs, estimate)
edge_coeffs_sorted[, c("lhs", "rhs", "est")]
```

    ##                     lhs                  rhs    est
    ## 16                   pH              quality  0.000
    ## 27            chlorides     volatile.acidity  0.000
    ## 28            sulphates     volatile.acidity  0.000
    ## 29            chlorides            sulphates  0.000
    ## 36              density              density  0.005
    ## 25                   pH     volatile.acidity -0.034
    ## 8                    pH          citric.acid -0.044
    ## 23              density total.sulfur.dioxide  0.051
    ## 21              quality            sulphates  0.057
    ## 7               density          citric.acid  0.082
    ## 5               density            chlorides  0.105
    ## 2                    pH              alcohol  0.108
    ## 15              quality  free.sulfur.dioxide  0.201
    ## 12              density        fixed.acidity  0.212
    ## 26              quality     volatile.acidity -0.213
    ## 22              alcohol total.sulfur.dioxide -0.256
    ## 10          citric.acid        fixed.acidity  0.291
    ## 9               quality          citric.acid  0.303
    ## 6               quality            chlorides  0.305
    ## 4               alcohol            chlorides -0.364
    ## 17              alcohol       residual.sugar -0.379
    ## 13                   pH        fixed.acidity -0.395
    ## 1               density              alcohol -0.425
    ## 20       residual.sugar total.sulfur.dioxide  0.455
    ## 39              alcohol              alcohol  0.577
    ## 14              quality        fixed.acidity  0.582
    ## 24  free.sulfur.dioxide total.sulfur.dioxide  0.618
    ## 40  free.sulfur.dioxide  free.sulfur.dioxide  0.619
    ## 18              density       residual.sugar  0.621
    ## 38              quality              quality  0.628
    ## 37                   pH                   pH  0.818
    ## 3               quality              alcohol -0.927
    ## 44       residual.sugar       residual.sugar  0.993
    ## 46 total.sulfur.dioxide total.sulfur.dioxide  0.998
    ## 41            chlorides            chlorides  1.000
    ## 47     volatile.acidity     volatile.acidity  1.000
    ## 45            sulphates            sulphates  1.000
    ## 42          citric.acid          citric.acid  1.000
    ## 43        fixed.acidity        fixed.acidity  1.007
    ## 19              quality       residual.sugar  2.237
    ## 11              quality              density -3.342

Pruning was done on in combinations of causal effects.

## Causal Inference

### Covariate Adjustment

##### General covariance matrix

``` r
graph_white_inference <- lavaanToGraph(lvsem.fit)
#print(graph_white_inference)
imCovM <- impliedCovarianceMatrix(graph_white_inference)
```

Sanity check: Sulphates has no parents. Therefore a simple linear model
should get similar results than what inference on our fitted graph
finds.

``` r
print(lm(quality ~ sulphates, data_normalized))
```

    ## Warning in model.response(mf, "numeric"): using type = "numeric" with a factor
    ## response will be ignored

    ## Warning in Ops.ordered(y, z$residuals): '-' is not meaningful for ordered
    ## factors

    ## 
    ## Call:
    ## lm(formula = quality ~ sulphates, data = data_normalized)
    ## 
    ## Coefficients:
    ## (Intercept)    sulphates  
    ##     3.87788      0.04752

``` r
print(impliedCovarianceMatrix( graph_white_inference)['sulphates','quality'])
```

    ## [1] 0.0573

seems good, its in the same magnitude. But weird it has a different
value Edit: Probably as lm() is not suited for the ordered factor as the
warning states.Better suited would be something like logistic regression
which can handle (ordered) categorical data. Lavaan fits the ordered
factor via polychoric correlations though.

#### Via Interventional graphs

I decided to switch over to the regression adjustment as our treatment
variables are not binary. E.g. the alcohol level can be changed with
different percentage levels. Its not including alcohol and not including
alcohol

#### Via adjustment sets

``` r
alcohol_adjustment <- adjustmentSets(graph_white_inference, exposure = "alcohol", outcome = "quality")
print(alcohol_adjustment)
```

    ## { chlorides, residual.sugar, total.sulfur.dioxide }

``` r
# Test, normalization is difficult to interpret together with log transform of alcohol.
# Run regression again without the normalization

# Unadjusted estimate
#mdl <- glm(quality ~ alcohol, 
#            data = data_normalized, 
#            family = "binomial")
library(MASS)
# I'm using data_normalized here, simply because quality is saved as the ordered factor in that dataframe.
mdl <- polr(data_normalized$quality ~ log(data_no_outlier$alcohol), 
            method = "logistic")  # or "probit" for a probit link
summary(mdl)
```

    ## 
    ## Re-fitting to get Hessian

    ## Call:
    ## polr(formula = data_normalized$quality ~ log(data_no_outlier$alcohol), 
    ##     method = "logistic")
    ## 
    ## Coefficients:
    ##                              Value Std. Error t value
    ## log(data_no_outlier$alcohol) 8.333     0.2638   31.59
    ## 
    ## Intercepts:
    ##     Value   Std. Error t value
    ## 3|4 13.6765  0.6427    21.2783
    ## 4|5 15.9311  0.6075    26.2235
    ## 5|6 18.6959  0.6122    30.5379
    ## 6|7 21.0816  0.6321    33.3499
    ## 7|8 23.2561  0.6448    36.0697
    ## 8|9 26.9149  0.7825    34.3959
    ## 
    ## Residual Deviance: 11530.50 
    ## AIC: 11544.50

``` r
# Interpret coefficients
# coeff = change in logs(odds_ratio) per unit change in log(alcohol)
# exp(coeff) = change in odds_ratio per unit change in log(alcohol)
# log(1.01) = represents the change in log scale for a 1% increase in alcohol
# exp(coef*log(1.01)) = change in odds_ratio upon a 1% increase in alcohol

exp(coef(mdl))
```

    ## log(data_no_outlier$alcohol) 
    ##                     4160.206

``` r
exp(coef(mdl)*log(1.10))
```

    ## log(data_no_outlier$alcohol) 
    ##                     2.212781

``` r
stde <- summary(mdl)$coefficients[1, "Std. Error"]
```

    ## 
    ## Re-fitting to get Hessian

``` r
#print(stde)
exp(stde*log(1.10))
```

    ## [1] 1.025465

``` r
# Adjusted estimate
#mdl <- glm(quality ~ alcohol+chlorides+residual.sugar+total.sulfur.dioxide, 
#            data = data_normalized, 
#            family = "binomial")
mdl <- polr(data_normalized$quality ~ log(alcohol)+chlorides+residual.sugar+total.sulfur.dioxide, 
            data = data_no_outlier, 
            method = "logistic")  # or "probit" for a probit link
normalized_coefficients <- coef(mdl)
summary(mdl)
```

    ## 
    ## Re-fitting to get Hessian

    ## Call:
    ## polr(formula = data_normalized$quality ~ log(alcohol) + chlorides + 
    ##     residual.sugar + total.sulfur.dioxide, data = data_no_outlier, 
    ##     method = "logistic")
    ## 
    ## Coefficients:
    ##                           Value Std. Error t value
    ## log(alcohol)          9.0879571  0.3259692  27.880
    ## chlorides            -4.8747046  1.3477829  -3.617
    ## residual.sugar        0.0529911  0.0064329   8.238
    ## total.sulfur.dioxide -0.0005152  0.0007499  -0.687
    ## 
    ## Intercepts:
    ##     Value   Std. Error t value
    ## 3|4 15.4546  0.8481    18.2225
    ## 4|5 17.7116  0.8222    21.5415
    ## 5|6 20.5012  0.8259    24.8241
    ## 6|7 22.9156  0.8418    27.2213
    ## 7|8 25.1100  0.8531    29.4332
    ## 8|9 28.7738  0.9619    29.9127
    ## 
    ## Residual Deviance: 11438.76 
    ## AIC: 11458.76

``` r
# Interpret coefficients
print("Exponentiated coefficients")
```

    ## [1] "Exponentiated coefficients"

``` r
exp(coef(mdl))
```

    ##         log(alcohol)            chlorides       residual.sugar 
    ##         8.848091e+03         7.637350e-03         1.054420e+00 
    ## total.sulfur.dioxide 
    ##         9.994850e-01

``` r
print("Alcohol 10% change")
```

    ## [1] "Alcohol 10% change"

``` r
exp(coef(mdl)*log(1.10))["log(alcohol)"]
```

    ## log(alcohol) 
    ##     2.377798

``` r
print("Alcohol 10% change -> Standard errors")
```

    ## [1] "Alcohol 10% change -> Standard errors"

``` r
stde <- summary(mdl)$coefficients[1, "Std. Error"]
```

    ## 
    ## Re-fitting to get Hessian

``` r
print(stde)
```

    ## [1] 0.3259692

``` r
exp(stde*log(1.10))
```

    ## [1] 1.031556

### Propensity Scores - Adjustment

``` r
#Another sanity check about preprocessing
hist(data_raw$alcohol)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-35-1.png)<!-- -->

``` r
hist(log(data_raw$alcohol), breaks=20)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-35-2.png)<!-- -->

``` r
#hist(scale(data_raw$alcohol), breaks=20)
hist(scale(log(data_raw$alcohol)), breaks=20)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-35-3.png)<!-- -->

``` r
hist(data_normalized$alcohol, breaks=20)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-35-4.png)<!-- -->

``` r
data = data_no_outlier
mdl <- lm( log(alcohol) ~ chlorides + residual.sugar + total.sulfur.dioxide, data )
pscores <- dnorm(mdl$residuals, sd=sigma(mdl))
hist(mdl$residuals)
```

![](CI_wine_files/figure-gfm/unnamed-chunk-36-1.png)<!-- --> Assumption
for propensity scores to work is that this linear regression for the
scores is correct. That is the case when the residuals are normally
distributed.

``` r
# Omitted, we dont use normalized data anymore for better interpretability.

#bins <- length(sort(unique(data_raw$quality)))
#print(sum(data_raw$quality == 3))
#hist(data_raw$quality)
#quality_normalized <- scale(data_no_outlier$quality)
#hist(quality_normalized)
# hist(data_normalized$quality) does not work as stored as ordered factor here
```

For the propensity score regression we do not treat quality as an
ordered factor but as continous, which should be decent. Simply for the
reason that the course did not treat the case of an ordinal outcome
variable and we did not find a reasonably easy attempt to account for
this.

``` r
# Unadjusted effect

mdl <- lm(data$quality ~ log(data$alcohol))

summary(mdl)
```

    ## 
    ## Call:
    ## lm(formula = data$quality ~ log(data$alcohol))
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -3.5013 -0.5276 -0.0199  0.5075  3.1361 
    ## 
    ## Coefficients:
    ##                   Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)       -1.91573    0.23320  -8.215 2.69e-16 ***
    ## log(data$alcohol)  3.32205    0.09928  33.460  < 2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.7991 on 4895 degrees of freedom
    ## Multiple R-squared:  0.1861, Adjusted R-squared:  0.186 
    ## F-statistic:  1120 on 1 and 4895 DF,  p-value: < 2.2e-16

``` r
coef(mdl)*log(1.10)
```

    ##       (Intercept) log(data$alcohol) 
    ##        -0.1825882         0.3166254

``` r
stde <- summary(mdl)$coefficients[2, "Std. Error"]
#print(stde)
stde*log(1.10)
```

    ## [1] 0.009462738

``` r
# Omitted: Denormalized effect:

# Normalized effect
#normalized_effect <- coef(mdl)[2]
#print(normalized_effect)
# denormalized effect = normalized effect ∗ variable std/quality std
#parent_sd <- sd(data$alcohol)
#child_sd <- sd(data$quality)
#denormalized_effect <- normalized_effect * parent_sd / child_sd
#print(denormalized_effect)
```

``` r
# Same procedure for adjusted effect

mdl <- lm(data$quality ~ log(data$alcohol) + pscores)

summary(mdl)
```

    ## 
    ## Call:
    ## lm(formula = data$quality ~ log(data$alcohol) + pscores)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -3.4980 -0.5247 -0.0206  0.5004  3.1405 
    ## 
    ## Coefficients:
    ##                    Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)       -1.887245   0.246722  -7.649 2.42e-14 ***
    ## log(data$alcohol)  3.314411   0.101614  32.618  < 2e-16 ***
    ## pscores           -0.003394   0.009591  -0.354    0.723    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.7992 on 4894 degrees of freedom
    ## Multiple R-squared:  0.1862, Adjusted R-squared:  0.1858 
    ## F-statistic: 559.8 on 2 and 4894 DF,  p-value: < 2.2e-16

``` r
coef(mdl)*log(1.10)
```

    ##       (Intercept) log(data$alcohol)           pscores 
    ##     -0.1798736800      0.3158970623     -0.0003234456

``` r
stde <- summary(mdl)$coefficients[2:3, "Std. Error"]
stde*log(1.10)
```

    ## log(data$alcohol)           pscores 
    ##      0.0096848253      0.0009141057

``` r
# Omitted: 
# Normalized effect
#normalized_effect <- coef(mdl)[2]
#print(normalized_effect)
# Denormalized effect
#parent_sd <- sd(data_no_outlier$alcohol)
#child_sd <- sd(data_no_outlier$quality)
#denormalized_effect <- normalized_effect * parent_sd / child_sd
#print(denormalized_effect)
```

## Omitted Code

### Left out normalisation from logistic regression. Otherwise interpretation is too difficult

``` r
# Unadjusted estimate
#mdl <- glm(quality ~ alcohol, 
#            data = data_normalized, 
#            family = "binomial")
library(MASS)
mdl <- polr(quality ~ alcohol, 
            data = data_normalized, 
            method = "logistic")  # or "probit" for a probit link
normalized_coefficients <- coef(mdl)
summary(mdl)
```

    ## 
    ## Re-fitting to get Hessian

    ## Call:
    ## polr(formula = quality ~ alcohol, data = data_normalized, method = "logistic")
    ## 
    ## Coefficients:
    ##          Value Std. Error t value
    ## alcohol 0.9586    0.03035   31.59
    ## 
    ## Intercepts:
    ##     Value    Std. Error t value 
    ## 3|4  -5.8735   0.2249   -26.1172
    ## 4|5  -3.6190   0.0777   -46.5629
    ## 5|6  -0.8543   0.0333   -25.6695
    ## 6|7   1.5314   0.0390    39.2367
    ## 7|8   3.7060   0.0800    46.3360
    ## 8|9   7.3650   0.4482    16.4312
    ## 
    ## Residual Deviance: 11530.50 
    ## AIC: 11544.50

``` r
# Interpret coefficients
exp(coef(mdl))  # Get odds ratios for each predictor
```

    ##  alcohol 
    ## 2.608034

``` r
# Converting normalized data back for interpretation

# Initialize a dataframe to store results
results_df <- data.frame(
  Predictor = names(normalized_coefficients),
  Normalized_Coefficient = as.numeric(normalized_coefficients),
  Normalized_Odds_Ratio = as.numeric(exp(normalized_coefficients)),
  Std_Dev_Original = NA,  # Placeholder for standard deviations
  Denormalized_Coefficient = NA,  # Placeholder for denormalized coefficients
  Denormalized_Odds_Ratio = NA  # Placeholder for odds ratios
)

# Loop through each predictor
for (predictor in results_df$Predictor) {
  # Compute the original standard deviation of the predictor
  sd_original <- sd(data_no_outlier[[predictor]])
  
  # Denormalize the coefficient
  denormalized_coeff <- normalized_coefficients[predictor] * sd_original
  
  # Compute the odds ratio
  odds_ratio <- exp(denormalized_coeff)
  
  # Store values in the dataframe
  results_df[results_df$Predictor == predictor, "Std_Dev_Original"] <- sd_original
  results_df[results_df$Predictor == predictor, "Denormalized_Coefficient"] <- denormalized_coeff
  results_df[results_df$Predictor == predictor, "Denormalized_Odds_Ratio"] <- odds_ratio
}

# Display the results
print(results_df)
```

    ##   Predictor Normalized_Coefficient Normalized_Odds_Ratio Std_Dev_Original
    ## 1   alcohol              0.9585968              2.608034          1.23063
    ##   Denormalized_Coefficient Denormalized_Odds_Ratio
    ## 1                 1.179678                3.253325

``` r
# Adjusted estimate
#mdl <- glm(quality ~ alcohol+chlorides+residual.sugar+total.sulfur.dioxide, 
#            data = data_normalized, 
#            family = "binomial")
mdl <- polr(quality ~ alcohol+chlorides+residual.sugar+total.sulfur.dioxide, 
            data = data_normalized, 
            method = "logistic")  # or "probit" for a probit link
normalized_coefficients <- coef(mdl)
summary(mdl)
```

    ## 
    ## Re-fitting to get Hessian

    ## Call:
    ## polr(formula = quality ~ alcohol + chlorides + residual.sugar + 
    ##     total.sulfur.dioxide, data = data_normalized, method = "logistic")
    ## 
    ## Coefficients:
    ##                         Value Std. Error t value
    ## alcohol               1.04511    0.03750 27.8727
    ## chlorides            -0.10665    0.02945 -3.6219
    ## residual.sugar        0.26483    0.03217  8.2318
    ## total.sulfur.dioxide -0.02233    0.03184 -0.7013
    ## 
    ## Intercepts:
    ##     Value    Std. Error t value 
    ## 3|4  -5.9146   0.2251   -26.2798
    ## 4|5  -3.6530   0.0781   -46.7749
    ## 5|6  -0.8630   0.0335   -25.7725
    ## 6|7   1.5513   0.0394    39.3613
    ## 7|8   3.7458   0.0805    46.5125
    ## 8|9   7.4101   0.4483    16.5279
    ## 
    ## Residual Deviance: 11438.76 
    ## AIC: 11458.76

``` r
# Interpret coefficients
exp(coef(mdl))  # Get odds ratios for each predictor
```

    ##              alcohol            chlorides       residual.sugar 
    ##            2.8437249            0.8988411            1.3032068 
    ## total.sulfur.dioxide 
    ##            0.9779184

``` r
# Converting normalized data back for interpretation

# Initialize a dataframe to store results
results_df <- data.frame(
  Predictor = names(normalized_coefficients),
  Normalized_Coefficient = as.numeric(normalized_coefficients),
  Normalized_Odds_Ratio = as.numeric(exp(normalized_coefficients)),
  Std_Dev_Original = NA,  # Placeholder for standard deviations
  Denormalized_Coefficient = NA,  # Placeholder for denormalized coefficients
  Denormalized_Odds_Ratio = NA  # Placeholder for odds ratios
)

# Loop through each predictor
for (predictor in results_df$Predictor) {
  # Compute the original standard deviation of the predictor
  sd_original <- sd(data_no_outlier[[predictor]])
  
  # Denormalize the coefficient
  denormalized_coeff <- normalized_coefficients[predictor] * sd_original
  
  # Compute the odds ratio
  odds_ratio <- exp(denormalized_coeff)
  
  # Store values in the dataframe
  results_df[results_df$Predictor == predictor, "Std_Dev_Original"] <- sd_original
  results_df[results_df$Predictor == predictor, "Denormalized_Coefficient"] <- denormalized_coeff
  results_df[results_df$Predictor == predictor, "Denormalized_Odds_Ratio"] <- odds_ratio
}

# Display the results
print(results_df)
```

    ##              Predictor Normalized_Coefficient Normalized_Odds_Ratio
    ## 1              alcohol             1.04511477             2.8437249
    ## 2            chlorides            -0.10664905             0.8988411
    ## 3       residual.sugar             0.26482802             1.3032068
    ## 4 total.sulfur.dioxide            -0.02232902             0.9779184
    ##   Std_Dev_Original Denormalized_Coefficient Denormalized_Odds_Ratio
    ## 1       1.23062954              1.286149109               3.6188240
    ## 2       0.02184647             -0.002329906               0.9976728
    ## 3       5.00100063              1.324405081               3.7599478
    ## 4      42.50127904             -0.949012095               0.3871233
