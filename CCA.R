library(vegan)
library(readxl)
library(ggplot2)
library(grid)  # for arrow()

# -----------------------------
# Extract scores (as before)
# -----------------------------
sites <- as.data.frame(scores(cca_model, display = "sites", scaling = 2))
sites$Plot <- rownames(sites)

species <- as.data.frame(scores(cca_model, display = "species", scaling = 2))
species$Species <- rownames(species)

env <- as.data.frame(scores(cca_model, display = "bp", scaling = 2))
env$Variable <- rownames(env)

# -----------------------------
# Stretch environmental arrows
# -----------------------------
stretch_factor <- 2.5  # change this to make arrows longer

env$CCA1 <- env$CCA1 * stretch_factor
env$CCA2 <- env$CCA2 * stretch_factor

# -----------------------------
# Plot
# -----------------------------
cca_plot <- ggplot() +
  
  # Sites
  geom_point(data = sites,
             aes(x = CCA1, y = CCA2),
             colour = "grey40",
             size = 2) +
  
  # Species
  geom_text(data = species,
            aes(x = CCA1, y = CCA2, label = Species),
            colour = "blue",
            size = 3,
            alpha = 0.8) +
  
  # Environmental arrows (stretched)
  geom_segment(data = env,
               aes(x = 0, y = 0, xend = CCA1, yend = CCA2),
               arrow = arrow(length = unit(0.3, "cm")),
               colour = "red",
               linewidth = 1.2) +
  
  # Environmental labels
  geom_text(data = env,
            aes(x = CCA1, y = CCA2, label = Variable),
            colour = "red",
            fontface = "bold",
            size = 3.5,
            hjust = 1.1) +
  
  theme_classic() +
  labs(
    title = "Canonical Correspondence Analysis (CCA)",
    subtitle = "Species / Functional traits vs disturbance variables",
    x = "CCA1",
    y = "CCA2"
  )

# Display
print(cca_plot)

# Save high-resolution
ggsave("CCA_high_quality_biplot_stretched.png", plot = cca_plot,
       width = 8, height = 6, dpi = 300)
