# Coding Sample: Staggered Adoption Estimators in R
**Applicant:** Ameeque  
**Method:** Borusyak, Jaravel, and Spiess (2024) Imputation Estimator  

## Overview
This repository contains an R script simulating the identification strategy for my research proposal: *"The Generational Shift: Dynamic Effects of Educational Infrastructure in Mexico and Brazil."*

Because the raw IPUMS census microdata is restricted-access, this script generates a simulated dataset with the same structure (municipalities, birth cohorts, and staggered school opening dates) to demonstrate the code pipeline.

## Contents
1. **run_analysis.R**: The main script.
   - Simulates municipality-level school rollouts.
   - Constructs treatment exposure based on birth cohort.
   - Runs the BJS (2024) estimator (`didimputation` package).
   - Exports an event study plot.
2. **bjs_event_study.png**: The output graph showing parallel pre-trends and positive treatment effects.

## How to Run
1. Open `run_analysis.R` in RStudio.
2. Ensure packages `tidyverse`, `didimputation`, and `fixest` are installed.
3. Run the script.