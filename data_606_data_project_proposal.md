---
title: "DATA 606 Data Project Proposal"
author: "Student Name"
output: pdf_document
---

### Data Preparation

```{r setup, echo=TRUE, results='hide', warning=FALSE, message=FALSE}
# Load required packages
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(xts)
library(zoo)
library(viridis)

# Load data
yc_raw <- read_csv("FED-SVENY.csv")

# Clean & convert Date column to Date object
yc_raw$Date <- as.Date(yc_raw$Date)

# Sort chronologically (oldest to newest)
yc_raw <- yc_raw %>% arrange(Date)

# Convert into xts object for time-series evaluation
yc_all <- as.xts(x = yc_raw[, -1], order.by = yc_raw$Date)

# Compute daily log returns (yield differences) for key maturities (1, 5, 10, 20, 30 years)
yc_key <- yc_raw %>%
  select(Date, SVENY01, SVENY05, SVENY10, SVENY20, SVENY30) %>%
  drop_na()

# Compute yield changes (daily percentage difference)
yc_returns <- yc_key %>%
  mutate(across(starts_with("SVENY"), ~ . - lag(.), .names = "diff_{.col}")) %>%
  drop_na()
```


### Research question 

**You should phrase your research question in a way that matches up with the scope of inference your dataset allows for.**

How do the daily return volatility and volatility clustering patterns of short-term US Treasury bond yields (e.g., 1-Year SVENY01) compare to long-term US Treasury bond yields (e.g., 30-Year SVENY30) across different macroeconomic cycles and financial crises over time?


### Cases 

**What are the cases, and how many are there?**

The cases in this dataset are daily observations of zero-coupon yield curves for U.S. Treasury securities from 1961 through March 2019. There are **14,409 daily observations (rows)** across **30 maturity variables** (ranging from SVENY01 to SVENY30 representing 1-year to 30-year bond maturities).


### Data Collection 

**Describe the method of data collection.**

The dataset is compiled and published by the Federal Reserve Board (US Federal Reserve Economic Data / FED). The Federal Reserve calculates zero-coupon yield curves using price data for U.S. Treasury coupon securities using the Svensson yield curve fitting model.


### Type of study 

**What type of study is this (observational/experiment)?**

This is an **observational study**. The data represents historical market financial data collected over time without any experimental manipulation or control groups.


### Data Source 

**If you collected the data, state self-collected. If not, provide a citation/link.**

The dataset is sourced from the Federal Reserve Board's Gurkaynak, Sack, and Wright (2007) dataset on U.S. Treasury yield curves.
* **Source Link:** [Federal Reserve Board - US Treasury Yield Curve Data](https://www.federalreserve.gov/data/yield-curve-tables.htm)
* **Dataset File:** `FED-SVENY.csv`


### Describe your variables?

**Are they quantitative or qualitative?**
* **Date:** Quantitative discrete / temporal variable (recorded in `YYYY-MM-DD` format).
* **SVENY01 to SVENY30:** Quantitative continuous variables representing the estimated annualized zero-coupon yield percentage for U.S. Treasury maturities from 1 year (`SVENY01`) to 30 years (`SVENY30`).

**If you are running a regression or similar model, which one is your dependent variable?**
If running a volatility or yield curve regression model (e.g., modeling long-term yields or yield variance/volatility clustering using GARCH/time-series regression models):
* **Dependent Variable ($Y$):** Volatility / daily return changes of short-term (`diff_SVENY01`) or long-term (`diff_SVENY30`) yields.
* **Independent Variables ($X$):** Lagged yield variations, maturity length, and historical macroeconomic time indicators (e.g., market crisis regime indicators).


### Relevant summary statistics 

**Provide summary statistics for each of the variables. Also include appropriate visualizations related to your research question (e.g. scatter plot, boxplots, etc). This step requires the use of R, hence a code chunk is provided below. Insert more code chunks as needed.**

```{r summary-stats, echo=TRUE, warning=FALSE, message=FALSE}
# Summary statistics for selected key maturities (1, 5, 10, 20, 30 years)
summary(yc_raw %>% select(SVENY01, SVENY05, SVENY10, SVENY20, SVENY30))

# Standard deviation (measuring historical volatility across maturities)
sapply(yc_raw %>% select(SVENY01, SVENY05, SVENY10, SVENY20, SVENY30), sd, na.rm = TRUE)
```

```{r yield-evolution-plot, echo=TRUE, fig.width=9, fig.height=5, warning=FALSE}
# Visualization 1: Evolution of US Treasury Bond Yields Over Time
plot.zoo(x = yc_all, plot.type = "single", col = viridis(n = 30),
         xlab = "Date", ylab = "Yield (%)",
         main = "Evolution of US Treasury Bond Yields (1 to 30 Year Maturities)")
legend("topright", legend = c("SVENY01", "SVENY05", "SVENY10", "SVENY20", "SVENY30"),
       col = viridis(30)[c(1, 5, 10, 20, 30)], lty = 1, lwd = 2, cex = 0.7)
```

```{r volatility-boxplot, echo=TRUE, fig.width=8, fig.height=5, warning=FALSE}
# Visualization 2: Distribution and Spread of Yield Changes (Short vs Long Term)
yc_long <- yc_returns %>%
  pivot_longer(cols = starts_with("diff_"), names_to = "Maturity", values_to = "Yield_Change")

ggplot(yc_long, aes(x = Maturity, y = Yield_Change, fill = Maturity)) +
  geom_boxplot(outlier.alpha = 0.2, outlier.size = 0.8) +
  theme_minimal() +
  scale_fill_viridis_d() +
  coord_cartesian(ylim = c(-0.5, 0.5)) +
  labs(title = "Distribution of Daily Yield Changes Across Maturities",
       x = "Bond Maturity Difference",
       y = "Daily Yield Change (%)")
```

```{r volatility-clustering-plot, echo=TRUE, fig.width=9, fig.height=5, warning=FALSE}
# Visualization 3: Volatility Clustering in Short-Term (1-Yr) vs Long-Term (30-Yr) Yield Changes
ggplot(yc_returns, aes(x = Date)) +
  geom_line(aes(y = diff_SVENY01, color = "1-Year Maturity (SVENY01)"), alpha = 0.6) +
  geom_line(aes(y = diff_SVENY30, color = "30-Year Maturity (SVENY30)"), alpha = 0.6) +
  scale_color_manual(values = c("1-Year Maturity (SVENY01)" = "#440154FF", 
                                "30-Year Maturity (SVENY30)" = "#FDE725FF")) +
  theme_minimal() +
  labs(title = "Volatility Clustering: Daily Yield Changes (1-Yr vs 30-Yr)",
       x = "Year", y = "Daily Yield Difference", color = "Maturity")
```