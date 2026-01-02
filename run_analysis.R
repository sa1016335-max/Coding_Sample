# ==============================================================================
# PROJECT: Educational Infrastructure & Women's Empowerment (Simulation)
# AUTHOR:  Ameeque
# PURPOSE: Demonstrate Staggered DiD (BJS 2024) on simulated census data
# TARGET: Yale Tobin Pre-Doctoral Fellowship Application
# ==============================================================================

# 1. SETUP & LIBRARIES --------------------------------------------------------
# Uncomment the line below if packages are not installed:
# install.packages(c("tidyverse", "didimputation", "fixest"))

library(tidyverse)      # For data manipulation
library(didimputation)  # The BJS (2024) Imputation Estimator
library(fixest)         # For fast fixed effects

set.seed(12345)         # Ensure reproducibility

# 2. DATA SIMULATION (CLEANER VERSION) ----------------------------------------
# We simulate a larger, cleaner dataset to ensure the math stabilizes.

# A. Create 1,000 Municipalities
n_muni <- 1000
muni_data <- tibble(
  geo2_id = 1:n_muni,
  # 50% Treated between 1990-2010, 50% Control (NA)
  school_opening_year = sample(c(1990:2010, rep(NA, n_muni)), n_muni)
)

# B. Create 100,000 Individuals
census_data <- tibble(
  person_id = 1:100000,
  geo2_id = sample(1:n_muni, 100000, replace = TRUE),
  birth_year = sample(1970:2005, 100000, replace = TRUE),
  rural = sample(c(0, 1), 100000, replace = TRUE, prob = c(0.5, 0.5))
)

# C. Merge and Define Treatment
df <- census_data %>%
  left_join(muni_data, by = "geo2_id") %>%
  mutate(
    # Cohort that turns 12 in the opening year
    effective_treat_year = school_opening_year - 12,
    
    # Define Treated Status
    treated = ifelse(!is.na(school_opening_year) & birth_year >= effective_treat_year, 1, 0)
  )

# D. Generate Outcome: Years of Schooling (Stronger Signal, Less Noise)
df <- df %>%
  mutate(
    y_schooling = 8 + 
      (0.1 * (birth_year - 1970)) +        # Time trend
      (2.0 * treated) +                    # STRONG TREATMENT EFFECT (+2 Years)
      (-1.5 * rural) +                     # Rural penalty
      rnorm(n(), mean = 0, sd = 1.0)       # Less noise
  ) %>%
  mutate(y_schooling = pmax(y_schooling, 0))

print("Data Simulated (Cleaner Version). Dimensions:")
print(dim(df))

# 3. AGGREGATION & ESTIMATION -------------------------------------------------
# CRITICAL FIX: The BJS estimator requires a Panel structure (Unit x Time).
# Since IPUMS data is repeated cross-sections (individuals), we must 
# aggregate to the Municipality-Cohort level first.

df_aggregated <- df %>%
  group_by(geo2_id, birth_year) %>%
  summarise(
    y_schooling = mean(y_schooling),
    treated = max(treated),             # 1 if this cohort-muni is treated
    effective_treat_year = first(effective_treat_year),
    .groups = "drop"
  )

print("Data Aggregated. New Dimensions:")
print(dim(df_aggregated))

# 4. RUN BJS ESTIMATOR --------------------------------------------------------
# Now we run the estimator on the aggregated panel.
# Unit = geo2_id (Municipality)
# Time = birth_year (Cohort)

bjs_model <- did_imputation(
  data = df_aggregated,
  yname = "y_schooling",
  gname = "effective_treat_year",
  tname = "birth_year",
  idname = "geo2_id",        # Fixed: Unit is now Municipality, not Person
  cluster_var = "geo2_id",
  horizon = TRUE,
  pretrends = TRUE
)

# 5. VISUALIZATION (CORRECTED & POLISHED) -------------------------------------

# 1. Clean the plot data
# We filter to show only 10 years before/after to remove noisy outliers at the edges
plot_data_clean <- bjs_model %>%
  mutate(term = as.numeric(term)) %>%       # Ensure time is numeric
  filter(term >= -10 & term <= 10)          # Zoom in on the relevant window

# 2. Create the Professional Plot
event_study_plot <- ggplot(plot_data_clean, aes(x = term, y = estimate)) +
  # Add a line connecting the dots (standard for Event Studies)
  geom_line(color = "darkblue", alpha = 0.3) +
  geom_point(color = "darkblue", size = 2) +
  
  # Error bars (Confidence Intervals)
  geom_errorbar(aes(ymin = estimate - 1.96*std.error, 
                    ymax = estimate + 1.96*std.error), 
                width = 0.2, color = "darkblue") +
  
  # Reference lines
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 0, color = "black") +
  
  # Clean scales
  scale_x_continuous(breaks = seq(-10, 10, 2)) + # Label every 2 years
  
  # Professional Labels
  labs(
    title = "Event Study: Impact of School Construction on Education",
    subtitle = "Estimator: Borusyak, Jaravel, & Spiess (2024)",
    y = "Years of Schooling (Difference from Pre-Trend)",
    x = "Years Relative to School Opening"
  ) +
  theme_minimal()

print(event_study_plot)

# 3. Save the fixed plot
ggsave("bjs_event_study.png", plot = event_study_plot, width = 8, height = 5)

print("Fixed plot saved! Check the folder now.")