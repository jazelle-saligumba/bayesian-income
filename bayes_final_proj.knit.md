---
title: "draft3"
author: "Jazelle Saligumba"
date: "2026-04-27"
output: pdf_document
---


``` r
## LOAD PACKAGES 

library(ipumsr)
```

```
## Warning: package 'ipumsr' was built under R version 4.4.3
```

``` r
library(dplyr)
```

```
## 
## Attaching package: 'dplyr'
```

```
## The following objects are masked from 'package:stats':
## 
##     filter, lag
```

```
## The following objects are masked from 'package:base':
## 
##     intersect, setdiff, setequal, union
```

``` r
library(Bolstad)
```

```
## 
## Attaching package: 'Bolstad'
```

```
## The following objects are masked from 'package:stats':
## 
##     IQR, sd, var
```

``` r
library(xml2)

ddi  <- read_ipums_ddi("cps_00007.xml")
cps <- read_ipums_micro(ddi)
```

```
## Use of data from IPUMS CPS is subject to conditions including that users should cite the data appropriately. Use command `ipums_conditions()` for more details.
```


``` r
## data wrangling

# Subset columns and filter for your specific project scope
df_final <- cps %>%
  select(
    YEAR, SERIAL, MONTH, HWTFINL, CPSID, 
    METRO, PERNUM, WTFINL, CPSIDP, CPSIDV, 
    EARNWEEK2, HOURWAGE2, AGE, SEX, RACE, EDUC, CINETHP
  ) %>%
  filter(
    YEAR == 2023,             # Only 2023
    AGE >= 22 & AGE <= 35,    # Age 22-35 scope
    HOURWAGE2 != 999.99       # Remove NIU/Missing wage codes
  )

# Verify the new dimensions
dim(df_final)
```

```
## [1] 1831   17
```

``` r
head(df_final)
```

```
## # A tibble: 6 x 17
##    YEAR SERIAL MONTH       HWTFINL   CPSID METRO   PERNUM WTFINL  CPSIDP  CPSIDV
##   <dbl>  <dbl> <int+lbl>     <dbl>   <dbl> <int+l>  <dbl>  <dbl>   <dbl>   <dbl>
## 1  2023  26864 11 [Novemb~   2197. 2.02e13 1 [Not~      1  2595. 2.02e13 2.02e14
## 2  2023  26865 11 [Novemb~   2770. 2.02e13 1 [Not~      1  2770. 2.02e13 2.02e14
## 3  2023  26865 11 [Novemb~   2770. 2.02e13 1 [Not~      2  2818. 2.02e13 2.02e14
## 4  2023  26866 11 [Novemb~   2319. 2.02e13 1 [Not~      3  2595. 2.02e13 2.02e14
## 5  2023  26869 11 [Novemb~   2818. 2.02e13 1 [Not~      1  2818. 2.02e13 2.02e14
## 6  2023  26869 11 [Novemb~   2818. 2.02e13 1 [Not~      2  2770. 2.02e13 2.02e14
## # i 7 more variables: EARNWEEK2 <dbl+lbl>, HOURWAGE2 <dbl+lbl>, AGE <int+lbl>,
## #   SEX <int+lbl>, RACE <int+lbl>, EDUC <int+lbl>, CINETHP <int+lbl>
```


``` r
# Cleaning and Recoding

df_analysis <- df_final %>%
  # 1. Remove ID columns you don't need for math
  select(-SERIAL, -CPSIDP, -CPSIDV) %>%
  # 2. Filter out all NIU / Missing codes
  filter(
    !METRO %in% c(0, 9),
    !RACE == 999,
    !EDUC %in% c(0, 1, 999)
  ) %>%
  # 3. Create Binary Dummies for Regression
  mutate(
    Is_Female = ifelse(SEX == 2, 1, 0),
    In_Metro  = ifelse(METRO %in% c(2, 3), 1, 0),
    Has_Degree = ifelse(EDUC >= 111, 1, 0),
    Has_Internet = ifelse(CINETHP == 2, 1, 0),
    Is_White = ifelse(RACE == 100, 1, 0),
    Is_Black = ifelse(RACE == 200, 1, 0),
    Is_Asian = ifelse(RACE %in% c(650, 651), 1, 0),
    Has_HS_Degree = ifelse(EDUC >= 73, 1, 0),
    Has_Higher_Ed = ifelse(EDUC >= 91, 1, 0)
  )
```


``` r
# HOURWAGE2 ~ Gender + Living in City + Having a Degree + Internet
library(Bolstad)
model_fit <- bayes.lm(HOURWAGE2 ~ Is_Female + In_Metro + Has_Degree + Has_Internet, 
                      data = df_analysis)
```

```
## Warning in model.matrix.default(mt, mf, contrasts): non-list contrasts argument
## ignored
```

``` r
summary(model_fit)
```

```
## 
## Call:
## bayes.lm(formula = HOURWAGE2 ~ Is_Female + In_Metro + Has_Degree + 
##      Has_Internet, data = df_analysis)
##  
## Residuals: 
##     Min      1Q  Median      3Q     Max 
## -27.902  -5.532  -1.458   3.616  50.882 
## 
## Coefficients:
##               Posterior Mean  Std. Error  t value  
## (Intercept)    21.93565         0.04374   501.52957
## Is_Female      -2.75670         0.17933   -15.37203
## In_Metro        0.18178         0.18902     0.96170
## Has_Degree      7.36963         0.26471    27.84052
## Has_Internet    0.14854         0.34586     0.42947
## ---
## 
## Note: No prior given (Using flat prior).
```


``` r
# Testing if finishing High School correlates with higher wages
fit_hs <- bayes.lm(HOURWAGE2 ~ Has_HS_Degree + Is_Female, data = df_analysis)
```

```
## Warning in model.matrix.default(mt, mf, contrasts): non-list contrasts argument
## ignored
```

``` r
summary(fit_hs)
```

```
## 
## Call:
## bayes.lm(formula = HOURWAGE2 ~ Has_HS_Degree + Is_Female, data = df_analysis)
##  
## Residuals: 
##     Min      1Q  Median      3Q     Max 
## -22.163  -5.363  -2.044   3.006  51.357 
## 
## Coefficients:
##                Posterior Mean  Std. Error  t value  
## (Intercept)     21.93565         0.04806   456.45734
## Has_HS_Degree    4.67977         0.77781     6.01661
## Is_Female       -1.91866         0.19266    -9.95857
## ---
## 
## Note: No prior given (Using flat prior).
```


``` r
# Testing the impact of college/university degrees specifically
fit_higher <- bayes.lm(HOURWAGE2 ~ Has_Higher_Ed + Is_Female, data = df_analysis)
```

```
## Warning in model.matrix.default(mt, mf, contrasts): non-list contrasts argument
## ignored
```

``` r
summary(fit_higher)
```

```
## 
## Call:
## bayes.lm(formula = HOURWAGE2 ~ Has_Higher_Ed + Is_Female, data = df_analysis)
##  
## Residuals: 
##     Min      1Q  Median      3Q     Max 
## -26.236  -5.404  -1.231   3.769  48.777 
## 
## Coefficients:
##                Posterior Mean  Std. Error  t value  
## (Intercept)     21.93565         0.04408   497.68615
## Has_Higher_Ed    6.17324         0.19625    31.45590
## Is_Female       -2.83190         0.18137   -15.61403
## ---
## 
## Note: No prior given (Using flat prior).
```


``` r
fit_race <- bayes.lm(HOURWAGE2 ~ Is_Black + Is_Asian + Is_Female + Has_Degree, 
                     data = df_analysis)
```

```
## Warning in model.matrix.default(mt, mf, contrasts): non-list contrasts argument
## ignored
```

``` r
summary(fit_race)
```

```
## 
## Call:
## bayes.lm(formula = HOURWAGE2 ~ Is_Black + Is_Asian + Is_Female + 
##      Has_Degree, data = df_analysis)
##  
## Residuals: 
##     Min      1Q  Median      3Q     Max 
## -28.105  -5.396  -1.396   3.519  50.568 
## 
## Coefficients:
##              Posterior Mean  Std. Error  t value  
## (Intercept)   21.93565         0.04332   506.32970
## Is_Black      -2.57931         0.39794    -6.48161
## Is_Asian       0.74328         1.31319     0.56601
## Is_Female     -2.62379         0.17855   -14.69512
## Has_Degree     7.20952         0.26112    27.61023
## ---
## 
## Note: No prior given (Using flat prior).
```

``` r
library(Bolstad)

# Analysis focusing only on the variables with the "most say"
final_fit <- bayes.lm(HOURWAGE2 ~ Has_Degree + Is_Female + Is_Black, 
                      data = df_analysis)
```

```
## Warning in model.matrix.default(mt, mf, contrasts): non-list contrasts argument
## ignored
```

``` r
summary(final_fit)
```

```
## 
## Call:
## bayes.lm(formula = HOURWAGE2 ~ Has_Degree + Is_Female + Is_Black, 
##      data = df_analysis)
##  
## Residuals: 
##     Min      1Q  Median      3Q     Max 
## -28.166  -5.416  -1.337   3.577  50.553 
## 
## Coefficients:
##              Posterior Mean  Std. Error  t value  
## (Intercept)   21.93565         0.04331   506.49190
## Has_Degree     7.24361         0.25827    28.04654
## Is_Female     -2.63526         0.17818   -14.78992
## Is_Black      -2.60498         0.39625    -6.57407
## ---
## 
## Note: No prior given (Using flat prior).
```


``` r
# 1. Define the Skeptical Prior
# We have 4 terms: (Intercept), Has_Degree, Is_Female, Is_Black
prior_means <- c(22, 0, 0, 0) # Baseline wage ~22, others expected to be 0

# 2. Define the Prior Covariance (V0)
# A smaller number (e.g., 1) means a "stronger" skeptical belief.
prior_cov <- diag(c(1, 1, 1, 1)) 

# 3. Run the Skeptical Model
fit_skeptical <- bayes.lm(HOURWAGE2 ~ Has_Degree + Is_Female + Is_Black, 
                          data = df_analysis, 
                          prior = list(b0 = prior_means, V0 = prior_cov))
```

```
## Warning in model.matrix.default(mt, mf, contrasts): non-list contrasts argument
## ignored
```

``` r
summary(fit_skeptical)
```

```
## 
## Call:
## bayes.lm(formula = HOURWAGE2 ~ Has_Degree + Is_Female + Is_Black, 
##      data = df_analysis, prior = list(b0 = prior_means, V0 = prior_cov))
##  
## Residuals: 
##     Min      1Q  Median      3Q     Max 
## -26.673  -5.560  -1.818   3.182  50.022 
## 
## Coefficients:
##              Posterior Mean  Std. Error  t value  
## (Intercept)   21.93832         0.04151   528.49190
## Has_Degree     5.74188         0.20445    28.08436
## Is_Female     -2.11333         0.15047   -14.04486
## Is_Black      -1.99518         0.28340    -7.04007
## ---
## Prior Coefficients:
## (Intercept)   Has_Degree    Is_Female     Is_Black  
##          22            0            0            0  
## 
## Prior Covariance Matrix:
##              (Intercept)  Has_Degree  Is_Female  Is_Black
## (Intercept)  1            0           0          0       
## Has_Degree   0            1           0          0       
## Is_Female    0            0           1          0       
## Is_Black     0            0           0          1
```

``` r
library(ggplot2)

# Create a summary dataframe for plotting
results_df <- data.frame(
  Variable = c("Has_Degree", "Is_Female", "Is_Black"),
  Mean = c(7.2436, -2.6353, -2.6050),
  SD = c(0.5082, 0.4221, 0.6295)
)

# Calculate 95% Credible Intervals
results_df$Lower <- results_df$Mean - (1.96 * results_df$SD)
results_df$Upper <- results_df$Mean + (1.96 * results_df$SD)

# Plot 1: Forest Plot
ggplot(results_df, aes(x = Mean, y = Variable)) +
  geom_point(size = 4, color = "blue") +
  geom_errorbarh(aes(xmin = Lower, xmax = Upper), height = 0.2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Posterior Means and 95% Credible Intervals",
       subtitle = "2023 CPS Data: Ages 22-35",
       x = "Effect on Hourly Wage ($)", y = "") +
  theme_minimal()
```

![](bayes_final_proj_files/figure-latex/unnamed-chunk-10-1.pdf)<!-- --> 

``` r
# Plot 2: Posterior Density for Has_Degree
x_vals <- seq(4, 10, length.out = 100)
y_vals <- dnorm(x_vals, mean = 7.2436, sd = 0.5082)
ggplot(data.frame(x = x_vals, y = y_vals), aes(x = x, y = y)) +
  geom_line(color = "blue", size = 1) +
  geom_area(fill = "blue", alpha = 0.2) +
  labs(title = "Posterior Distribution of College Degree Premium",
       x = "Wage Boost ($/hour)", y = "Density") +
  theme_minimal()
```

```
## Warning: Using `size` aesthetic for lines was deprecated in ggplot2 3.4.0.
## i Please use `linewidth` instead.
## This warning is displayed once every 8 hours.
## Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
## generated.
```

![](bayes_final_proj_files/figure-latex/unnamed-chunk-10-2.pdf)<!-- --> 

``` r
library(Bolstad)

# --- MODEL 1: FLAT PRIOR (Data Only) ---
# This assumes we have no strong outside opinion before seeing the data.
fit_flat <- bayes.lm(HOURWAGE2 ~ Has_Degree + Is_Female + Is_Black, 
                     data = df_analysis)
```

```
## Warning in model.matrix.default(mt, mf, contrasts): non-list contrasts argument
## ignored
```

``` r
# --- MODEL 2: SKEPTICAL PRIOR (Informed) ---
# We set the prior means (b0) to 0 for the gaps to see if the data can overcome them.
# The baseline intercept is set to 22 (average starting wage).
prior_means <- c(22, 0, 0, 0) 
prior_cov   <- diag(c(1, 1, 1, 1)) # Smaller numbers = stronger skeptical belief

fit_skeptical <- bayes.lm(HOURWAGE2 ~ Has_Degree + Is_Female + Is_Black, 
                          data = df_analysis, 
                          prior = list(b0 = prior_means, V0 = prior_cov))
```

```
## Warning in model.matrix.default(mt, mf, contrasts): non-list contrasts argument
## ignored
```

``` r
# --- VIEW POSTERIORS ---
summary(fit_flat)      # Posterior 1
```

```
## 
## Call:
## bayes.lm(formula = HOURWAGE2 ~ Has_Degree + Is_Female + Is_Black, 
##      data = df_analysis)
##  
## Residuals: 
##     Min      1Q  Median      3Q     Max 
## -28.166  -5.416  -1.337   3.577  50.553 
## 
## Coefficients:
##              Posterior Mean  Std. Error  t value  
## (Intercept)   21.93565         0.04331   506.49190
## Has_Degree     7.24361         0.25827    28.04654
## Is_Female     -2.63526         0.17818   -14.78992
## Is_Black      -2.60498         0.39625    -6.57407
## ---
## 
## Note: No prior given (Using flat prior).
```

``` r
summary(fit_skeptical) # Posterior 2
```

```
## 
## Call:
## bayes.lm(formula = HOURWAGE2 ~ Has_Degree + Is_Female + Is_Black, 
##      data = df_analysis, prior = list(b0 = prior_means, V0 = prior_cov))
##  
## Residuals: 
##     Min      1Q  Median      3Q     Max 
## -26.673  -5.560  -1.818   3.182  50.022 
## 
## Coefficients:
##              Posterior Mean  Std. Error  t value  
## (Intercept)   21.93832         0.04151   528.49190
## Has_Degree     5.74188         0.20445    28.08436
## Is_Female     -2.11333         0.15047   -14.04486
## Is_Black      -1.99518         0.28340    -7.04007
## ---
## Prior Coefficients:
## (Intercept)   Has_Degree    Is_Female     Is_Black  
##          22            0            0            0  
## 
## Prior Covariance Matrix:
##              (Intercept)  Has_Degree  Is_Female  Is_Black
## (Intercept)  1            0           0          0       
## Has_Degree   0            1           0          0       
## Is_Female    0            0           1          0       
## Is_Black     0            0           0          1
```


``` r
# 1. Define the parameters for your "Has_Degree" variable
# Prior (Skeptical): Mean 0, SD 1
# Posterior (From your output): Mean 5.7419, SD 0.4522
x_range <- seq(-4, 10, length.out = 1000)

# 2. Create the data for the plot
plot_data <- data.frame(
  x = x_range,
  Prior = dnorm(x_range, mean = 0, sd = 1),
  Posterior = dnorm(x_range, mean = 5.7419, sd = 0.4522)
)

# 3. Create the ggplot
ggplot(plot_data, aes(x = x)) +
  # Prior Area
  geom_area(aes(y = Prior), fill = "gray", alpha = 0.2) +
  geom_line(aes(y = Prior, color = "Skeptical Prior (Mean=0)"), linetype = "dashed", size = 1) +
  
  # Posterior Area
  geom_area(aes(y = Posterior), fill = "blue", alpha = 0.3) +
  geom_line(aes(y = Posterior, color = "Final Posterior (2023 Data)"), size = 1.2) +
  
  # Reference Line at Zero
  geom_vline(xintercept = 0, color = "red", linetype = "dotted") +
  
  # Formatting
  scale_color_manual(values = c("Skeptical Prior (Mean=0)" = "gray40", 
                                "Final Posterior (2023 Data)" = "blue")) +
  labs(title = "Bayesian Learning: Prior vs. Posterior",
       subtitle = "Variable: Educational Degree Effect on Hourly Wage",
       x = "Estimated Wage Boost ($/hour)",
       y = "Probability Density",
       color = "Distribution") +
  theme_minimal() +
  theme(legend.position = "bottom")
```

![](bayes_final_proj_files/figure-latex/unnamed-chunk-12-1.pdf)<!-- --> 

## MCMC 



``` r
mcmc_wage_posterior <- function(wages, n_iter = 50000, proposal_sd = 0.5, prior_range = c(0, 100)) {
  
  # Log likelihood: normal model, unknown mean, known SD estimated from data
  sigma <- sd(wages)
  n <- length(wages)
  xbar <- mean(wages)
  
  log_likelihood <- function(mu) {
    -n/2 * log(2*pi*sigma^2) - (1/(2*sigma^2)) * sum((wages - mu)^2)
  }
  
  # Log prior: uniform on (0, 100)
  log_prior <- function(mu) {
    if (mu >= prior_range[1] && mu <= prior_range[2]) return(0)
    else return(-Inf)
  }
  
  log_posterior <- function(mu) log_likelihood(mu) + log_prior(mu)
  
  # Metropolis-Hastings
  samples <- numeric(n_iter)
  current <- xbar  # initialize at sample mean
  accepted <- 0
  
  for (i in 1:n_iter) {
    proposed <- rnorm(1, mean = current, sd = proposal_sd)
    log_alpha <- log_posterior(proposed) - log_posterior(current)
    
    if (log(runif(1)) < log_alpha) {
      current <- proposed
      accepted <- accepted + 1
    }
    samples[i] <- current
  }
  
  cat("Acceptance rate:", round(accepted/n_iter, 3), "\n")
  return(samples)
}

# --- Run for each group ---
burn_in <- 5000

degree_wages  <- df_analysis$HOURWAGE2[df_analysis$Has_Degree == 1]
female_wages  <- df_analysis$HOURWAGE2[df_analysis$Is_Female == 1]
black_wages   <- df_analysis$HOURWAGE2[df_analysis$Is_Black == 1]

samples_degree <- mcmc_wage_posterior(degree_wages)[(burn_in+1):50000]
```

```
## Acceptance rate: 0.76
```

``` r
samples_female <- mcmc_wage_posterior(female_wages)[(burn_in+1):50000]
```

```
## Acceptance rate: 0.579
```

``` r
samples_black  <- mcmc_wage_posterior(black_wages)[(burn_in+1):50000]
```

```
## Acceptance rate: 0.679
```

``` r
# --- Plot ---
plot_df <- data.frame(
  mu = c(samples_degree, samples_female, samples_black),
  Group = rep(c("Degree Holders", "Female Workers", "Black Workers"),
              each = 50000 - burn_in)
)

ggplot(plot_df, aes(x = mu, fill = Group, color = Group)) +
  geom_density(alpha = 0.4, linewidth = 1) +
  geom_hline(yintercept = 0.01, linetype = "dashed", color = "red", linewidth = 0.8) +
  annotate("text", x = 32, y = 0.03, label = "Uniform Prior", color = "red") +
  labs(
    title = "MCMC Posterior Overlays: The 'Big Three'",
    subtitle = "Comparison of Mean Hourly Wage ($
    mu$) for Ages 22-35",
    x = "Hourly Wage ($)", y = "Probability Density"
  ) +
  theme_minimal()
```

![](bayes_final_proj_files/figure-latex/unnamed-chunk-13-1.pdf)<!-- --> 



## Beta Binomial Prior



``` r
# Define your 'High Earner' success threshold
threshold <- 25 

# Calculate y and n for each 'Big Three' group
counts <- df_analysis %>%
  summarise(
    # Degree Holders
    y_degree = sum(Has_Degree == 1 & HOURWAGE2 > threshold),
    n_degree = sum(Has_Degree == 1),
    
    # Female Workers
    y_female = sum(Is_Female == 1 & HOURWAGE2 > threshold),
    n_female = sum(Is_Female == 1),
    
    # Black Workers
    y_black = sum(Is_Black == 1 & HOURWAGE2 > threshold),
    n_black = sum(Is_Black == 1)
  )

# View the results
print(counts)
```

```
## # A tibble: 1 x 6
##   y_degree n_degree y_female n_female y_black n_black
##      <int>    <int>    <int>    <int>   <int>   <int>
## 1      168      401      165      867      25     229
```



``` r
# 1. Set the 'Success' threshold (e.g., Median Wage from your data)
threshold <- 25 

# 2. Function to run the analysis for a specific group
run_beta_binomial <- function(group_name, group_data) {
  y <- sum(group_data$HOURWAGE2 > threshold) # Successes
  n <- nrow(group_data)                       # Total trials
  
  # Prior: Beta(1,1) is flat (Uniform) - we are skeptical/neutral
  cat("\n--- Analysis for:", group_name, "---\n")
  binobp(y, n, a = 1, b = 1) 
}

# 3. Run for your Big Three
run_beta_binomial("Degree Holders", df_analysis[df_analysis$Has_Degree == 1, ])
```

```
## 
## --- Analysis for: Degree Holders ---
```

![](bayes_final_proj_files/figure-latex/unnamed-chunk-15-1.pdf)<!-- --> 

```
## Posterior Mean           :  0.4193548 
## Posterior Variance       :  0.0006027 
## Posterior Std. Deviation :  0.0245502 
## 
## Prob.	Quantile 
## ------	---------
## 0.005	0.3570104
## 0.010	0.3629165
## 0.025	0.3716428
## 0.050	0.3791952
## 0.500	0.4192213
## 0.950	0.4599702
## 0.975	0.4678252
## 0.990	0.4769689
## 0.995	0.4831994
```

``` r
run_beta_binomial("Female Workers", df_analysis[df_analysis$Is_Female == 1, ])
```

```
## 
## --- Analysis for: Female Workers ---
```

![](bayes_final_proj_files/figure-latex/unnamed-chunk-15-2.pdf)<!-- --> 

```
## Posterior Mean           :  0.1910242 
## Posterior Variance       :  0.0001776 
## Posterior Std. Deviation :  0.0133276 
## 
## Prob.	Quantile 
## ------	---------
## 0.005	0.1580652
## 0.010	0.1610898
## 0.025	0.1655888
## 0.050	0.1695122
## 0.500	0.1907871
## 0.950	0.2133450
## 0.975	0.2178064
## 0.990	0.2230484
## 0.995	0.2266509
```

``` r
run_beta_binomial("Black Workers",  df_analysis[df_analysis$Is_Black == 1, ])
```

```
## 
## --- Analysis for: Black Workers ---
```

![](bayes_final_proj_files/figure-latex/unnamed-chunk-15-3.pdf)<!-- --> 

```
## Posterior Mean           :  0.1125541 
## Posterior Variance       :  0.0004305 
## Posterior Std. Deviation :  0.0207495 
## 
## Prob.	Quantile 
## ------	---------
## 0.005	0.0655855
## 0.010	0.0693729
## 0.025	0.0751867
## 0.050	0.0804281
## 0.500	0.1114358
## 0.950	0.1484977
## 0.975	0.1562653
## 0.990	0.1655566
## 0.995	0.1720401
```

### Bayesian Binomial-Beta Results

#### 1. Educational Degree Holders
* **Successes ($y$):** 168
* **Total ($n$):** 401
* **Prior:** $Beta(1, 1)$
* **Posterior:** $Beta(169, 234)$
* **Posterior Mean ($\theta$):** 0.42 (42% chance of being a high earner)

#### 2. Female Workers
* **Successes ($y$):** 165
* **Total ($n$):** 867
* **Prior:** $Beta(1, 1)$
* **Posterior:** $Beta(166, 703)$
* **Posterior Mean ($\theta$):** 0.19 (19% chance of being a high earner as a female)

#### 3. Black Workers
* **Successes ($y$):** 25
* **Total ($n$):** 229
* **Prior:** $Beta(1, 1)$
* **Posterior:** $Beta(26, 205)$
* **Posterior Mean ($\theta$):** 0.11 (11% chance of being a high earner)


``` r
# 1. To get the exact count of 'Yes' responses
internet_count <- df_analysis %>%
  filter(Has_Internet == 1) %>% # or whatever your dummy/original variable name is
  nrow()

# 2. Or to see a full frequency table using count()
df_analysis %>%
  count(Has_Internet)
```

```
## # A tibble: 2 x 2
##   Has_Internet     n
##          <dbl> <int>
## 1            0   273
## 2            1  1540
```

