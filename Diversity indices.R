library(readxl)
getwd()        # check current working directory
setwd("F:/MSc in Global Forestry/Preparing Global Forestry Fieldwork/R codes")   # Windows example


# -----------------------------
# Read Excel file
# -----------------------------
file_path <- "Species_Abundance_Richness.xlsx"
df <- read_excel(file_path)

# Remove species column
counts_matrix <- as.data.frame(df[ , -1])

# -----------------------------
# Diversity functions
# -----------------------------
shannon_diversity <- function(counts) {
  total <- sum(counts)
  if (total == 0) return(0)
  
  p <- counts / total
  p <- p[p > 0]
  
  -sum(p * log(p))
}

simpson_diversity <- function(counts) {
  total <- sum(counts)
  if (total == 0) return(0)
  
  p <- counts / total
  sum(p^2)
}

# -----------------------------
# Calculate diversity per plot
# -----------------------------
results <- data.frame(
  Plot = colnames(counts_matrix),
  Shannon = apply(counts_matrix, 2, shannon_diversity),
  Simpson_D = apply(counts_matrix, 2, simpson_diversity),
  Simpson_1_D = 1 - apply(counts_matrix, 2, simpson_diversity)
)

# -----------------------------
# View results
# -----------------------------
print(results)


write.csv(results, "plot_diversity_results.csv", row.names = FALSE)
