# Sharia Stock Portfolio Optimization Using Multi-Objective Optimization (MOO) and Value at Risk (VaR)

**Quantitative Data Analysis Portfolio Project | R & RStudio**

## Project Overview

This project focuses on constructing an optimal Sharia stock portfolio using Multi-Objective Optimization (MOO) and evaluating portfolio risk using several Value at Risk (VaR) models.

The study uses stocks listed in the Jakarta Islamic Index (JII) during the 2021–2025 period. The analysis explores the relationship between portfolio return and risk, compares different VaR estimation methods, and evaluates model performance through Kupiec backtesting.

## Objectives

- Analyze historical performance of Sharia stocks listed in JII.
- Construct an optimal portfolio using Multi-Objective Optimization.
- Estimate portfolio risk using different VaR approaches.
- Compare Historical Simulation, Variance-Covariance, and Monte Carlo VaR.
- Evaluate VaR model performance using the Kupiec Proportion of Failures (POF) test.

## Tools & Technologies

- **Programming Language:** R
- **Development Environment:** RStudio
- **Data Source:** Yahoo Finance
- **Data Collection:** quantmod
- **Analysis:** Statistical Analysis, Portfolio Optimization, Risk Measurement
- **Methodology:** Multi-Objective Optimization (MOO), Value at Risk (VaR), Kupiec Backtesting

## Dataset Overview

- **Index:** Jakarta Islamic Index (JII)
- **Study Period:** 2021–2025
- **Initial Stock Constituents:** 52 stocks
- **Selected Stocks:** 23 stocks
- **Final Portfolio Candidates:** 7 stocks
- **Return Frequency:** Monthly log returns
- **Number of Monthly Observations:** 59

## Methodology

### 1. Data Collection and Preparation
- Collect historical adjusted closing prices of JII constituent stocks from Yahoo Finance.
- Select stocks based on their frequency of appearance in JII constituents.
- Calculate monthly log returns.

### 2. Stock Selection
- Apply stock selection criteria based on positive expected returns.
- Conduct the Jarque-Bera normality test.
- Identify eligible stocks for portfolio construction.

### 3. Multi-Objective Optimization
- Construct portfolios by considering return and risk objectives.
- Generate 100 Pareto solutions using different objective-function weights.
- Select the optimal portfolio based on the maximum Sharpe Ratio.

### 4. Value at Risk Estimation

Estimate portfolio risk at a 95% confidence level using:

- Historical Simulation
- Variance-Covariance
- Monte Carlo Simulation

### 5. Backtesting
- Evaluate VaR model performance using the Kupiec Proportion of Failures (POF) test.

## Optimal Portfolio Results

The optimal portfolio consists of the following stock allocations:

| Stock | Portfolio Weight |
|---|---:|
| AKRA | 31.49% |
| INDF | 31.34% |
| PGAS | 20.08% |
| TLKM | 10.85% |
| UNTR | 3.99% |
| ANTM | 2.27% |
| ICBP | 0.00% |

### Portfolio Performance

| Metric | Result |
|---|---:|
| Expected Monthly Return | 0.011539 |
| Portfolio Standard Deviation | 0.040863 |
| Sharpe Ratio | 0.282377 |
| Optimal Lambda | 0.222222 |

## Project Outputs

- Historical stock price data
- Monthly stock return data
- Portfolio optimization results
- Pareto frontier analysis
- VaR estimation results
- Kupiec backtesting results
- Data visualizations and analytical outputs

## Repository Structure

```text
JII-portfolio-optimization-MOO-VaR/
├── data/
├── scripts/
├── output/
├── report/
└── README.md
```

## Disclaimer

This project was developed for academic research and portfolio development purposes. The analysis is based on historical stock market data and does not constitute investment advice.

## Author

**Wilma Tri Andayani**

Quantitative Data Analysis Portfolio Project
