# Sharia Stock Portfolio Optimization Using MOO and VaR

## Project Overview

This project analyzes and optimizes a Sharia stock portfolio using Multi-Objective Optimization (MOO) and several Value at Risk (VaR) models. The study focuses on stocks listed in the Jakarta Islamic Index (JII) over the 2021–2025 period.

The analysis evaluates the relationship between portfolio return and risk while comparing different VaR estimation approaches.

## Objectives

- Analyze the historical performance of selected Sharia stocks.
- Estimate portfolio risk using Historical Simulation, Variance-Covariance, and Monte Carlo VaR.
- Evaluate VaR model performance using the Kupiec test.
- Construct an optimal portfolio using Multi-Objective Optimization.
- Compare portfolio optimization results based on risk and return.

## Tools & Technologies

- R
- RStudio
- Yahoo Finance data
- `quantmod`
- Portfolio optimization and statistical analysis packages

## Methodology

1. Collect historical stock price data for JII constituents from January 2021 to December 2025.
2. Calculate monthly log returns using adjusted closing prices.
3. Conduct descriptive statistics and statistical tests.
4. Estimate VaR at a 95% confidence level using:
   - Historical Simulation
