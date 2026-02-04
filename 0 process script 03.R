# ==============================================================================
# Script Name: Process Script 0725 (Refined)
# Description: Modeling and Visualization of Fagus sylvatica Distribution
# ==============================================================================

# 1. INITIALIZATION ------------------------------------------------------------

# Clear environment
rm(list = ls())

# Set working directory
setwd("~/000 Masterarbeit USB copy")

# Directory containing .rds model files
model_dir <- "~/000 Masterarbeit USB copy/models/the newest models"

# Load packages using pacman for efficient management
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  mgcv, terra, raster, sf, tidyverse, ggspatial, viridis,
  broom, MASS, rpart, corrplot, ROCR, performance,
  rpart.plot, caret, DHARMa, mgcViz, ggnewscale, gt
)

# 2. DATA LOADING & PREPROCESSING ---------------------------------------------

# Load main dataset (GeoPackage)
df9 <- st_read("data/df9.gpkg")
df9 <- as.data.frame(df9)

# Prepare dataset for CART (Classification and Regression Trees)
# Removing spatial and redundant variables not used in the tree
df9_for_cart <- dplyr::select(df9, -c("geom", "overlap", "elev", "bio7"))

# Load Fagus sylvatica distribution shapefile
fagus.sylvatica.shp <- st_read("data/Fagus_sylvatica/Fagus_sylvatica_plg_0.shp")

# 3. MODEL MANAGEMENT ----------------------------------------------------------

# List all .rds files in the model directory
model_files <- list.files(model_dir, pattern = "\\.rds$", full.names = TRUE)

# Automatically load models and assign them to the global environment
# tools::file_path_sans_ext removes the ".rds" extension for variable naming
model_names <- tools::file_path_sans_ext(basename(model_files))

for(i in seq_along(model_files)) {
  assign(model_names[i], readRDS(model_files[i]), envir = .GlobalEnv)
}

# Standardize model names for downstream analysis
# (Ensure these variables exist in your model_dir)
gam_a <- gam_a18
gam_b <- gam_h4
gam_c <- gam_i4
gam_d <- gam_f17

# Clean up temporary assignment variables
rm(gam_a18, gam_h4, gam_i4, gam_f17)

# 4. PREDICTIONS & SPATIAL ANALYSIS --------------------------------------------

# Convert data frame back to spatial object (sf) for mapping
df9.sf <- st_as_sf(df9)

# Generate predictions from GAMs (Generalized Additive Models)
# type = "response" returns probabilities (0 to 1) for binomial families
df9.sf$predicted.a <- predict(gam_a, newdata = df9.sf, type = "response")
df9.sf$predicted.b <- predict(gam_b, newdata = df9.sf, type = "response")
df9.sf$predicted.c <- predict(gam_c, newdata = df9.sf, type = "response")
df9.sf$predicted.d <- predict(gam_d, newdata = df9.sf, type = "response")

# Generate predictions from CART model
# [ , 2] extracts the probability of the "presence" class
df9.sf$predicted.cart <- predict(cart_full_4, newdata = df9.sf, type = "prob")[, 2]

# Calculate prediction certainty
# abs(p - 0.5) * 2 rescales 0.5 (max uncertainty) to 0, and 0/1 to 1 (certainty)
df9.sf$certainty <- abs(df9.sf$predicted.cart - 0.5) * 2

# Add coordinate columns for specific plotting needs
# st_coordinates(.) extracts the numeric X and Y from the geometry column
df9.sf <- df9.sf %>%
  mutate(
    x = st_coordinates(.)[, 1],
    y = st_coordinates(.)[, 2]
  )

# 5. VISUALIZATION -------------------------------------------------------------

# Distribution Map: Observed Presence/Absence
ggplot(df9.sf) +
  geom_sf(aes(color = as.factor(overlap)), size = 1) +
  scale_color_manual(
    values = c("0" = "orange", "1" = "black"),
    labels = c("Absent", "Present"),
    name = "Observation"
  ) +
  theme_minimal() +
  labs(title = "Fagus sylvatica Observed Distribution", x = "Longitude", y = "Latitude")

# Predicted Probability Map
ggplot(df9.sf) +
  geom_sf(aes(fill = predicted.cart), color = NA) +
  scale_fill_gradient(low = "grey90", high = "black", name = "P(Presence)") +
  theme_minimal() +
  labs(title = "Predicted Probability (CART Model)")

# 6. MODEL DIAGNOSTICS ---------------------------------------------------------

# Concurvity Analysis
# Rare Function: Identifies "multi-collinearity" for smooth terms in GAMs.
# High values (>0.8) suggest variables might be explaining the same variance.
conc_results <- concurvity(gam_a, full = TRUE)

# GAM Check
# Rare Function: Provides residual diagnostics and checks if basis dimensions (k) 
# are large enough for the smooth terms.
gam.check(gam_a)

# Partial Effect Plots
# Visualizes the contribution of each variable to the model prediction.
# trans = plogis converts the logit scale back to probability scale.
plot(gam_a, pages = 1, trans = plogis, shift = coef(gam_a)[1], seWithMean = TRUE)

# 7. UTILITY FUNCTIONS ---------------------------------------------------------

# Function to compare model performance metrics
compare_models <- function(model1, model2) {
  list(
    formula_match = identical(formula(model1), formula(model2)),
    aic_match     = AIC(model1) == AIC(model2),
    bic_match     = BIC(model1) == BIC(model2),
    fitted_match  = all.equal(fitted(model1), fitted(model2), tolerance = 1e-6)
  )
}