# =====================================================
# GLMs and Effect Plots for Diversity and Carbon
# =====================================================

# -----------------------------
# Load packages
# -----------------------------
library(readxl)
library(ggplot2)
library(ggeffects)

# -----------------------------
# Set working directory & read data
# -----------------------------
setwd("F:/MSc in Global Forestry/Preparing Global Forestry Fieldwork/R codes")

data <- read_excel("GLM_Grouped.xlsx")

# -----------------------------
# Data preparation
# -----------------------------
data$ForestType <- factor(data$ForestType, levels = c("LCF", "HCF"))

# -----------------------------
# Fit GLMs
# -----------------------------
glm_shannon <- glm(Shannon ~ Disturbance * ForestType,
                   data = data,
                   family = gaussian())

glm_simpson <- glm(Simpson ~ Disturbance * ForestType,
                   data = data,
                   family = gaussian())

glm_carbon  <- glm(Carbon ~ Disturbance * ForestType,
                   data = data,
                   family = Gamma(link = "log"))

# -----------------------------
# Extract coefficients
# -----------------------------
coef_list <- list(
  Shannon = summary(glm_shannon)$coefficients,
  Simpson = summary(glm_simpson)$coefficients,
  Carbon  = summary(glm_carbon)$coefficients
)

# -----------------------------
# Function to create p-value labels
# -----------------------------
make_label <- function(coef) {
  paste0(
    "Disturbance: p = ", signif(coef["Disturbance", 4], 3), "\n",
    "Forest type: p = ", signif(coef["ForestTypeHCF", 4], 3), "\n",
    "Interaction: p = ", signif(coef["Disturbance:ForestTypeHCF", 4], 3)
  )
}

labels <- lapply(coef_list, make_label)

# -----------------------------
# Function to plot GLM effects
# -----------------------------
plot_glm <- function(model, response_label, title_text, p_label) {
  
  pred <- ggpredict(model, terms = c("Disturbance", "ForestType"))
  
  ggplot(pred, aes(x = x, y = predicted, color = group)) +
    geom_line(size = 1.2) +
    geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group),
                alpha = 0.2, color = NA) +
    annotate("text",
             x = Inf, y = Inf,
             label = p_label,
             hjust = 1.1, vjust = 1.2,
             size = 4) +
    labs(
      x = "Disturbance index",
      y = response_label,
      color = "Forest type",
      fill = "Forest type",
      title = title_text
    ) +
    theme_classic()
}

# -----------------------------
# Generate plots
# -----------------------------
plot_glm(glm_shannon,
         "Shannon diversity index",
         "Effect of disturbance on Shannon diversity",
         labels$Shannon)

plot_glm(glm_simpson,
         "Simpson's diversity index (1 - D)",
         "Effect of disturbance on Simpson diversity",
         labels$Simpson)

plot_glm(glm_carbon,
         "Above-ground carbon stock",
         "Effect of disturbance on above-ground carbon stock",
         labels$Carbon)

# =====================================================
# End of script
# =====================================================



library(patchwork)

p_shannon <- plot_glm(
  glm_shannon,
  "Shannon diversity index",
  "Shannon diversity",
  labels$Shannon
)

p_simpson <- plot_glm(
  glm_simpson,
  "Simpson's diversity index (1 - D)",
  "Simpson diversity",
  labels$Simpson
)

p_carbon <- plot_glm(
  glm_carbon,
  "Above-ground carbon stock",
  "Carbon stock",
  labels$Carbon
)


p_shannon + p_simpson + p_carbon


(p_shannon + p_simpson + p_carbon) +
  plot_annotation(tag_levels = "A")

