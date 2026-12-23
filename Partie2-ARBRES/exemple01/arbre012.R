# ============================================================
# Data Mining with R Language
# Part B - Regression tree: housing affordability
# Dataset: accessibilit-economica-alloggi-26-paesi-1975-2025.csv
# 
# Objective:
# Display a tree in text and graph form to estimate
# affordability_proxy by country and year.
# 
# Note:
# country and year are used as explanatory variables.
# Price and income indices are not used as
# predictors, to avoid directly using components
# that may be part of the affordability_proxy calculation.
# ============================================================

# 1. Load required packages into a user library
bibliotheque_perso <- file.path(path.expand("~"), "R", "library")
if (!dir.exists(bibliotheque_perso)) {
  dir.create(bibliotheque_perso, recursive = TRUE, showWarnings = FALSE)
}
.libPaths(c(bibliotheque_perso, .libPaths()))

if (!requireNamespace("rpart", quietly = TRUE)) {
  install.packages("rpart", lib = bibliotheque_perso,
                   repos = "https://cloud.r-project.org")
}
if (!requireNamespace("rpart.plot", quietly = TRUE)) {
  install.packages("rpart.plot", lib = bibliotheque_perso,
                   repos = "https://cloud.r-project.org")
}

library(rpart)
library(rpart.plot)

# 2. Import the CSV file
fichier_csv <- "data012.csv"
if (!file.exists(fichier_csv)) {
  fichier_csv <- file.choose()
}
donnees_brutes <- read.csv(
  fichier_csv,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# 3. Quickly explore the data
cat("\n========== DATASET DESCRIPTION ==========\n")
cat("Initial dimensions:", nrow(donnees_brutes), "rows and",
    ncol(donnees_brutes), "columns\n")
cat("\nFirst observations:\n")
print(head(donnees_brutes))
cat("\nStructure:\n")
str(donnees_brutes)

# 4. Select and prepare the variables
colonnes <- c("country", "year", "affordability_proxy")
if (!all(colonnes %in% names(donnees_brutes))) {
  stop("The CSV must contain the columns country, year, and affordability_proxy.")
}

donnees <- donnees_brutes[, colonnes]
donnees$country <- as.factor(donnees$country)
donnees$year <- as.numeric(donnees$year)
donnees$affordability_proxy <- as.numeric(donnees$affordability_proxy)

cat("\nMissing values before cleaning:\n")
print(colSums(is.na(donnees)))

donnees <- na.omit(donnees)

cat("\nDimensions after cleaning:", nrow(donnees), "rows and",
    ncol(donnees), "columns\n")
cat("Number of countries:", nlevels(droplevels(donnees$country)), "\n")
cat("Period covered:", min(donnees$year), "-", max(donnees$year), "\n")
cat("\nSummary of affordability_proxy:\n")
print(summary(donnees$affordability_proxy))

# 5. Build the regression tree
# The target is numeric, so method = "anova".
# cp = 0 avoids applying a complexity threshold to stop splits.
# This script does not explicitly call prune().
arbre_accessibilite <- rpart(
  affordability_proxy ~ country + year,
  data = donnees,
  method = "anova",
  control = rpart.control(
    cp = 0,
    minsplit = 40,
    maxdepth = 4
  )
)

# 6. Display the text representation in the console
cat("\n========== TEXT REPRESENTATION OF THE TREE ==========\n")
sortie_arbre <- capture.output(print(arbre_accessibilite))
cat(paste(sortie_arbre, collapse = "\n"), "\n")

cat("\n========== COMPLEXITY PARAMETER TABLE ==========\n")
sortie_complexite <- capture.output(printcp(arbre_accessibilite))
cat(paste(sortie_complexite, collapse = "\n"), "\n")

texte_arbre <- c(
  "REGRESSION TREE - HOUSING AFFORDABILITY",
  "Dataset: accessibilit-economica-26-paesi-1975-2025.csv",
  "Target variable: affordability_proxy",
  "Explanatory variables: country and year",
  "",
  "Text representation:",
  sortie_arbre,
  "",
  "Complexity parameter table:",
  sortie_complexite
)

# 7. Format long labels for the plot only.
# Full country names remain unchanged in the tree and text output.
# Long lists are simply wrapped across multiple lines.
formater_etiquettes <- function(x, labs, digits, varlen, faclen) {
  labs <- gsub(",", ", ", labs, fixed = TRUE)

  for (i in seq_along(labs)) {
    labs[i] <- paste(
      strwrap(labs[i], width = 34),
      collapse = "\n"
    )
  }

  labs
}

# Function to display the tree with a suitable font and wrapped labels.
dessiner_arbre <- function() {
  rpart.plot(
    arbre_accessibilite,
    type = 2,
    fallen.leaves = TRUE,
    digits = 2,
    main = "Regression Tree - Housing Affordability",
    extra = 101,
    split.fun = formater_etiquettes,
    cex = 0.72,
    split.cex = 0.72,
    tweak = 0.95,
    clip.right.labs = TRUE
  )
}

cat("\n========== GRAPHICAL REPRESENTATION ==========\n")

# Open a wider window when the script is run interactively.
if (interactive()) {
  try(grDevices::dev.new(width = 14, height = 9, pointsize = 10),
      silent = TRUE)
}

dessiner_arbre()

# Allow time to review both representations before saving.
if (interactive()) {
  invisible(readline(
    prompt = paste0(
      "\nReview the text representation and the plot. ",
      "Press Enter to save the files.\n"
    )
  ))
}

# 8. Save the representations after displaying them.
writeLines(
  texte_arbre,
  "arbre_accessibilite_texte.txt",
  useBytes = TRUE
)

# Large image for zooming while preserving readability.
png(
  "arbre_accessibilite_logement.png",
  width = 3600,
  height = 2400,
  res = 240,
  pointsize = 12
)
dessiner_arbre()
dev.off()

cat("\nSaved representations:\n")
cat("- arbre_accessibilite_texte.txt: text representation\n")
cat("- arbre_accessibilite_logement.png: high-resolution graphical representation\n")
cat("\nEnd of program.\n")

