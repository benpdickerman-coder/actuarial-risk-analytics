# Actuarial Risk Analytics

An actuarial research project investigating automobile insurance claim frequency, claim severity, premium pricing, and portfolio risk using statistical modeling in R.

## Live Interactive Application

[Launch Actuarial Risk Analytics](https://01a23396-b5b4-4f86-3a91-26eeeaa2416f.share.connect.posit.cloud/)

## Research Overview

The project utilizes historical French motor third-party liability insurance data containing 677,991 policy records and 26,444 recorded claims.

## Methodology

- Poisson and negative binomial frequency regression
- Gamma and lognormal severity modeling
- Combined limited-loss and excess-loss severity estimation
- Out-of-sample model validation
- Insurance premium estimation
- Monte Carlo portfolio simulation
- Value at Risk and Expected Shortfall
- Excess-of-loss reinsurance analysis

## Key Findings

- Negative binomial regression achieved the lowest out-of-sample negative log-likelihood among the frequency models evaluated.
- The combined pricing model achieved an aggregate prediction bias of approximately +0.66% across 135,599 held-out policies.
- Simulated excess-of-loss reinsurance reduced portfolio loss standard deviation by approximately 81.7% under the selected research assumptions.
- Extreme claims and residual overdispersion remain important modeling limitations.

## Interactive Dashboard

The Shiny application provides four analytical sections:

1. Individual insurance premium estimation
2. Out-of-sample model validation
3. Portfolio risk and reinsurance simulation
4. Research methodology and limitations

## Technologies

R, RStudio, Shiny, ggplot2, MASS, and CASdatasets.

## Data Source

French Motor Third-Party Liability datasets (freMTPL2freq and freMTPL2sev), available through the CASdatasets R package.

[Dataset documentation](https://dutangc.github.io/CASdatasets/reference/freMTPL.html)

## Reproducing the Analysis

1. Download the repository and open it in RStudio.
2. Install the required packages: CASdatasets, tidyverse, MASS, and Shiny.
3. Set the working directory to the repository folder.
4. Run the research script:

```r
source("01_data_exploration.R")
```

This generates the fitted model objects, validation results, and simulation inputs.

5. Launch the interactive application:

```r
shiny::runApp()
```

CASdatasets installation instructions are available at:
https://dutangc.github.io/CASdatasets/

## Research Paper

In development.

## Author

Ben Dickerman  
Mathematics, Arizona State University


