# =====================================================
# Generalized Linear Models for Diversity and Carbon
# =====================================================

# -----------------------------
# Load packages
# -----------------------------
library(readxl)
library(stats)

# (Optional, for Simpson beta regression)
# install.packages("betareg")
# library(betareg)

# -----------------------------
# Read data from Excel
# -----------------------------
# Expected columns:
# Plot | Shannon | Simpson | Carbon | Disturbance

getwd()        # check current working directory
setwd("F:/MSc in Global Forestry/Preparing Global Forestry Fieldwork/R codes")   # Windows example


file_path <- "GLM_Overall.xlsx"
data <- read_excel(file_path)

# -----------------------------
# Inspect data
# -----------------------------
str(data)
summary(data)

# -----------------------------
# GLM 1: Shannon diversity
# -----------------------------
glm_shannon <- glm(
  Shannon ~ Disturbance,
  data = data,
  family = gaussian(link = "identity")
)

summary(glm_shannon)

# -----------------------------
# GLM 2: Simpson diversity index (1 - D)
# -----------------------------
# Option A: Gaussian (most common in ecology)

glm_simpson <- glm(
  Simpson ~ Disturbance,
  data = data,
  family = gaussian(link = "identity")
)

summary(glm_simpson)

# Option B: Beta regression (use if Simpson strictly between 0 and 1)
# glm_simpson <- betareg(
#   Simpson ~ Disturbance,
#   data = data
# )
# summary(glm_simpson)

# -----------------------------
# GLM 3: Above-ground carbon stock
# -----------------------------
# Option A: Gaussian
glm_carbon <- glm(
  Carbon ~ Disturbance,
  data = data,
  family = gaussian(link = "identity")
)

# Option B (recommended for skewed data): Gamma + log link
# glm_carbon <- glm(
#   Carbon ~ Disturbance,
#   data = data,
#   family = Gamma(link = "log")
# )

summary(glm_carbon)

# -----------------------------
# Model diagnostics
# -----------------------------
par(mfrow = c(2, 2))
plot(glm_shannon)

par(mfrow = c(2, 2))
plot(glm_simpson)

par(mfrow = c(2, 2))
plot(glm_carbon)

# -----------------------------
# Extract coefficients
# -----------------------------
coef_shannon <- summary(glm_shannon)$coefficients
coef_simpson <- summary(glm_simpson)$coefficients
coef_carbon  <- summary(glm_carbon)$coefficients

coef_shannon
coef_simpson
coef_carbon



# =====================================================
# End of script
# =====================================================
