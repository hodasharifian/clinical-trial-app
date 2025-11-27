# Clinical Trial Sample Size Estimator    

This repository contains a single-file R Shiny application designed to estimate the required sample size for clinical trials across three common statistical endpoint types: Continuous, Binary (Proportions), and Time-to-Event (Survival).

## 🌍 Live Application

Click the link below to use the application immediately—no installation required:

[**Launch the Sample Size Estimator Here!**](https://hodasharifian.shinyapps.io/clinical-trial-sample-size-estimator/)

## 🚀 Getting Started

This application requires R and the Shiny framework, along with a few common statistical packages.

### Prerequisites

You need to have R installed. Then, open R or RStudio and run the following commands to install the required libraries:

```

install.packages(c("shiny", "pwr", "dplyr", "ggplot2"))

```

### Running the Application (Local Setup)

1. Clone this repository to your local machine.

2. Open the `app.R` file in RStudio.

3. Click the **Run App** button in the top-right corner of the RStudio editor pane.

Alternatively, you can run the app directly from the R console:

```

# Ensure you are in the directory containing app.R

shiny::runApp("app.R")

```

## ✨ Features

The estimator provides sample size calculations and visualization for three statistical models:

| Endpoint Type | Calculation Method | Key Inputs | 
 | ----- | ----- | ----- | 
| **Continuous Outcomes** | Two-Sample T-Test | Control Mean ($\mu_1$), Treatment Mean ($\mu_2$), Pooled Standard Deviation ($\sigma$) | 
| **Binary Outcomes** | Two-Proportions Test | Control Proportion ($p_1$), Treatment Proportion ($p_2$) | 
| **Time-to-Event** | Log-Rank Test (based on Events) | Target Hazard Ratio (HR), Proportion of Subjects with Event ($P_{\text{events}}$) | 

### Power Curve Visualization

For all endpoint types, a **Power Curve** is generated to visualize the relationship between total sample size (N) and achievable statistical power, holding other parameters constant. This helps assess the robustness and sensitivity of the study design assumptions.

### Key Statistical Parameters

* **Significance Level (**$\alpha$**):** The probability of a Type I error (false positive).

* **Target Power (**$1 - \beta$**):** The probability of a Type II error (false negative).

* **Group Size Ratio (**$k$**):** The ratio of the sample size in group 2 to group 1 ($n_2 / n_1$).

## 🛠️ Implementation Details

* **Language:** R

* **Framework:** Shiny

* **Packages:** `shiny`, `pwr` (for iterative sample size calculation), `dplyr`, **`ggplot2`** (for visualizations).

* **Math Rendering:** Uses `withMathJax()` and explicit `\(\dots\)` delimiters to ensure reliable inline rendering of LaTeX symbols ($\mu$, $\sigma$, $\beta$, etc.) in dynamic UI elements.

## 📝 License

This project is licensed under the MIT License - see the LICENSE file for details.