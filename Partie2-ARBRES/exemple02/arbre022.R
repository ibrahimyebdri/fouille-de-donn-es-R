# ============================================================
# Data Mining with R Language
# Part B - Classification tree: Dengue dataset
# Objective: classify the NoYes variable (0 or 1)
# Text and graphical output, as in arbre012.R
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
fichier_csv <- "data022.csv"
if (!file.exists(fichier_csv)) {
  fichier_csv <- file.choose()
}

donnees_brutes <- read.csv(
  fichier_csv,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# 3. Quickly explore the data
cat("\n========== DENGUE DATASET DESCRIPTION ==========\n")
cat("Loaded file:", fichier_csv, "\n")
cat("Initial dimensions:", nrow(donnees_brutes), "rows and",
    ncol(donnees_brutes), "columns\n")
cat("\nFirst observations:\n")
print(head(donnees_brutes))
cat("\nStructure:\n")
str(donnees_brutes)
cat("\nMissing values before cleaning:\n")
print(colSums(is.na(donnees_brutes)))

# 4. Select and prepare the variables
colonnes <- c(
  "humid", "humid90", "temp", "temp90",
  "h10pix", "h10pix90", "trees", "trees90",
  "NoYes", "Xmin", "Xmax", "Ymin", "Ymax"
)

if (!all(colonnes %in% names(donnees_brutes))) {
  stop(paste(
    "The CSV must contain the columns:",
    paste(colonnes, collapse = ", ")
  ))
}

donnees <- donnees_brutes[, colonnes, drop = FALSE]

# Convert variables to numeric and handle non-finite values
for (variable in colonnes) {
  donnees[[variable]] <- suppressWarnings(as.numeric(donnees[[variable]]))
  donnees[[variable]][!is.finite(donnees[[variable]])] <- NA
}

cat("\nMissing values in selected variables:\n")
print(colSums(is.na(donnees)))

donnees <- na.omit(donnees)

if (nrow(donnees) < 2) {
  stop("Not enough valid rows after cleaning.")
}
if (!all(donnees$NoYes %in% c(0, 1))) {
  stop("The NoYes variable must contain only the values 0 and 1.")
}
donnees$NoYes <- factor(donnees$NoYes, levels = c(0, 1))
donnees$NoYes <- droplevels(donnees$NoYes)
if (nlevels(donnees$NoYes) < 2) {
  stop("The NoYes variable must contain both classes, 0 and 1, after cleaning.")
}

cat("\nDimensions after cleaning:", nrow(donnees), "rows and",
    ncol(donnees), "columns\n")
cat("Distribution of NoYes (0 / 1):\n")
print(table(donnees$NoYes))
cat("\nStatistical summary:\n")
print(summary(donnees))

# 5. Split the data into training (80%) and test (20%) sets
# Stratified sampling in base R: no caret dependency.
set.seed(123)
indices_par_classe <- split(seq_len(nrow(donnees)), donnees$NoYes)
indices_train <- unlist(lapply(indices_par_classe, function(indices) {
  n_train <- floor(0.80 * length(indices))
  if (length(indices) >= 2) {
    n_train <- max(1, min(n_train, length(indices) - 1))
  }
  sample(indices, size = n_train)
}), use.names = FALSE)

train <- donnees[indices_train, , drop = FALSE]
test <- donnees[-indices_train, , drop = FALSE]
if (nrow(test) == 0) {
  stop("The test set is empty.")
}

cat("\n========== DATA SPLIT ==========\n")
cat("Training observations:", nrow(train), "\n")
cat("Test observations:", nrow(test), "\n")
cat("Class distribution in the training set:\n")
print(table(train$NoYes))
cat("Class distribution in the test set:\n")
print(table(test$NoYes))

# 6. Build the classification tree
arbre_dengue <- rpart(
  NoYes ~ ., 
  data = train,
  method = "class",
  control = rpart.control(
    cp = 0.01,
    minsplit = 20,
    maxdepth = 5
  )
)

# 7. Display the text representation in the console, as in arbre012.R
cat("\n========== TEXT REPRESENTATION OF THE TREE ==========\n")
sortie_arbre <- capture.output(print(arbre_dengue))
cat(paste(sortie_arbre, collapse = "\n"), "\n")

cat("\n========== COMPLEXITY PARAMETER TABLE ==========\n")
sortie_complexite <- capture.output(printcp(arbre_dengue))
cat(paste(sortie_complexite, collapse = "\n"), "\n")

texte_arbre <- c(
  "CLASSIFICATION TREE - DENGUE DATASET",
  "Target variable: NoYes (classes 0 and 1)",
  paste("Explanatory variables:", paste(setdiff(colonnes, "NoYes"), collapse = ", ")),
  "",
  "Text representation:",
  sortie_arbre,
  "",
  "Complexity parameter table:",
  sortie_complexite
)

# 8. Function to plot the tree
# It is reused to display the tree and save a PNG image.
dessiner_arbre <- function() {
  rpart.plot(
    arbre_dengue,
    type = 2,
    fallen.leaves = TRUE,
    digits = 2,
    main = "Classification Tree - Dengue Dataset",
    extra = 104,
    cex = 0.75,
    tweak = 0.95,
    clip.right.labs = TRUE
  )
}

cat("\n========== GRAPHICAL REPRESENTATION ==========\n")

# Open a larger plotting window in interactive mode, as in arbre012.R
if (interactive()) {
  try(grDevices::dev.new(width = 14, height = 9, pointsize = 10),
      silent = TRUE)
}

dessiner_arbre()

# IMPORTANT: leave the plot visible before continuing.
# In the interactive R console, press Enter after reviewing the tree.
if (interactive()) {
  invisible(readline(
    prompt = paste0(
      "\nReview the text representation in the terminal and the plot. ",
      "Press Enter to save the files and display the evaluation.\n"
    )
  ))
}

# 9. Save the representations after displaying them
writeLines(
  texte_arbre,
  "arbre_dengue_texte.txt",
  useBytes = TRUE
)

png(
  "arbre_dengue.png",
  width = 3600,
  height = 2400,
  res = 240,
  pointsize = 12
)
dessiner_arbre()
dev.off()

cat("\nSaved representations:\n")
cat("- arbre_dengue_texte.txt: text representation\n")
cat("- arbre_dengue.png: high-resolution graphical representation\n")

# 10. Make predictions on the test set
predictions <- predict(arbre_dengue, newdata = test, type = "class")
predictions <- factor(predictions, levels = levels(donnees$NoYes))
reels <- factor(test$NoYes, levels = levels(donnees$NoYes))

# 11. Display the confusion matrix in the terminal
matrice_confusion <- table(Predicted = predictions, Actual = reels)
cat("\n========== CONFUSION MATRIX ==========\n")
print(matrice_confusion)

# 12. Calculate per-class metrics in base R
classes <- levels(donnees$NoYes)
metriques <- data.frame(
  Class = classes,
  Precision = NA_real_,
  Recall = NA_real_,
  F1_Score = NA_real_,
  Support = as.numeric(table(reels)[classes]),
  stringsAsFactors = FALSE
)

for (i in seq_along(classes)) {
  classe <- classes[i]
  TP <- matrice_confusion[classe, classe]
  FP <- sum(matrice_confusion[classe, ]) - TP
  FN <- sum(matrice_confusion[, classe]) - TP

  metriques$Precision[i] <- if ((TP + FP) > 0) TP / (TP + FP) else NA_real_
  metriques$Recall[i] <- if ((TP + FN) > 0) TP / (TP + FN) else NA_real_

  somme_pr <- metriques$Precision[i] + metriques$Recall[i]
  metriques$F1_Score[i] <- if (is.finite(somme_pr) && somme_pr > 0) {
    2 * metriques$Precision[i] * metriques$Recall[i] / somme_pr
  } else {
    NA_real_
  }
}

accuracy <- sum(diag(matrice_confusion)) / sum(matrice_confusion)
total <- sum(matrice_confusion)
accord_observe <- accuracy
accord_attendu <- sum(rowSums(matrice_confusion) *
                       colSums(matrice_confusion)) / (total^2)
kappa <- if (is.finite(accord_attendu) && (1 - accord_attendu) != 0) {
  (accord_observe - accord_attendu) / (1 - accord_attendu)
} else {
  NA_real_
}

precision_macro <- if (all(is.na(metriques$Precision))) NA_real_ else
  mean(metriques$Precision, na.rm = TRUE)
recall_macro <- if (all(is.na(metriques$Recall))) NA_real_ else
  mean(metriques$Recall, na.rm = TRUE)
f1_macro <- if (all(is.na(metriques$F1_Score))) NA_real_ else
  mean(metriques$F1_Score, na.rm = TRUE)

cat("\n========== PER-CLASS METRICS ==========\n")
print(metriques, row.names = FALSE)

cat("\n========== OVERALL METRICS ==========\n")
cat(sprintf("Accuracy          : %.4f (%.2f%%)\n", accuracy, 100 * accuracy))
cat(sprintf("Macro precision   : %.4f\n", precision_macro))
cat(sprintf("Macro recall      : %.4f\n", recall_macro))
cat(sprintf("F1-score macro    : %.4f\n", f1_macro))
cat(sprintf("Cohen's kappa    : %.4f\n", kappa))

# 13. Export predictions and metrics
resultats <- data.frame(
  NoYes_Reel = reels,
  NoYes_Predit = predictions
)
write.csv(
  resultats,
  "predictions_dengue.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

indicateurs <- data.frame(
  Dataset = "Dengue",
  Training_observations = nrow(train),
  Test_observations = nrow(test),
  Accuracy = round(accuracy, 4),
  Precision_macro = round(precision_macro, 4),
  Recall_macro = round(recall_macro, 4),
  F1_Score_macro = round(f1_macro, 4),
  Kappa = round(kappa, 4)
)
write.csv(
  indicateurs,
  "indicateurs_dengue.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\n========== END OF PROGRAM ==========\n")
cat("Saved files:\n")
cat("- arbre_dengue.png\n")
cat("- arbre_dengue_texte.txt\n")
cat("- predictions_dengue.csv\n")
cat("- indicateurs_dengue.csv\n")

