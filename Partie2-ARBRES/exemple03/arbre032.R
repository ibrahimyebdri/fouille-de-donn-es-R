# ============================================================
# Data Mining with R Language
# Part B - Classification tree: cyberattack detection
# Objectif : classifier les flux reseau (Benign vs Attaques)
# ============================================================

# 1. Load the required libraries
# This script uses only rpart and rpart.plot as external packages.
# caret is replaced with base R functions to avoid its many dependencies.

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
fichier_csv <- "data032.csv"
if (!file.exists(fichier_csv)) {
  fichier_csv <- file.choose()
}
trafic <- read.csv(
  fichier_csv,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

cat("\n========== CYBERSECURITY DATASET DESCRIPTION ==========\n")
cat("Initial dimensions:", nrow(trafic), "rows and", ncol(trafic), "columns\n")
cat("\nFirst observations:\n")
print(head(trafic))
cat("\nStructure du jeu de donnees :\n")
str(trafic)

# 3. Select and clean the variables
colonnes <- c(
  "Flow.Duration",
  "Total.Fwd.Packets",
  "Flow.Bytes.s",
  "Packet.Length.Mean",
  "Label"
)

if (!all(colonnes %in% names(trafic))) {
  stop(paste(
    "The CSV must contain the columns:",
    paste(colonnes, collapse = ", ")
  ))
}

donnees <- trafic[, colonnes, drop = FALSE]
donnees$Label <- as.factor(donnees$Label)
donnees$Flow.Duration <- suppressWarnings(as.numeric(donnees$Flow.Duration))
donnees$Total.Fwd.Packets <- suppressWarnings(as.numeric(donnees$Total.Fwd.Packets))
donnees$Flow.Bytes.s <- suppressWarnings(as.numeric(donnees$Flow.Bytes.s))
donnees$Packet.Length.Mean <- suppressWarnings(as.numeric(donnees$Packet.Length.Mean))

# Replace infinite values with NA, then remove incomplete rows
variables_numeriques <- c(
  "Flow.Duration",
  "Total.Fwd.Packets",
  "Flow.Bytes.s",
  "Packet.Length.Mean"
)
for (variable in variables_numeriques) {
  donnees[[variable]][!is.finite(donnees[[variable]])] <- NA
}
donnees <- na.omit(donnees)
donnees$Label <- droplevels(donnees$Label)

if (nrow(donnees) < 2) {
  stop("Not enough valid rows after cleaning.")
}
if (nlevels(donnees$Label) < 2) {
  stop("La colonne Label doit contenir au moins deux classes apres nettoyage.")
}

cat("\nDimensions after cleaning:", nrow(donnees), "rows and", ncol(donnees), "columns\n")
cat("Detected classes:", paste(levels(donnees$Label), collapse = ", "), "\n")

# 4. Split the data into training (80%) and test (20%) sets
# Sample each class separately without using caret.
set.seed(123)

indices_par_classe <- split(seq_len(nrow(donnees)), donnees$Label)
indices_train <- unlist(
  lapply(indices_par_classe, function(indices) {
    n_train <- floor(0.80 * length(indices))
    # For a class with at least two rows, keep
    # at least one observation in each set when possible.
    if (length(indices) >= 2) {
      n_train <- max(1, min(n_train, length(indices) - 1))
    } else {
      n_train <- length(indices)
    }
    sample(indices, size = n_train)
  }),
  use.names = FALSE
)

train <- donnees[indices_train, , drop = FALSE]
test <- donnees[-indices_train, , drop = FALSE]

if (nrow(test) == 0) {
  stop("No observations in the test set. Add data.")
}

cat("\nTraining observations:", nrow(train), "\n")
cat("Nombre d'observations de test :", nrow(test), "\n")

# 5. Train the classification tree
arbre_cyber <- rpart(
  Label ~ Flow.Duration + Total.Fwd.Packets + Flow.Bytes.s + Packet.Length.Mean,
  data = train,
  method = "class",
  control = rpart.control(cp = 0.01, minsplit = 4, maxdepth = 4)
)

# 6. Text representation
cat("\n========== TEXT REPRESENTATION OF THE TREE ==========\n")
sortie_arbre <- capture.output(print(arbre_cyber))
sortie_complexite <- capture.output(printcp(arbre_cyber))
cat(paste(sortie_arbre, collapse = "\n"), "\n")
cat("\n========== COMPLEXITY PARAMETERS ==========\n")
cat(paste(sortie_complexite, collapse = "\n"), "\n")

texte_arbre <- c(
  "CLASSIFICATION TREE - CYBERATTACK DETECTION (CICIDS2017)",
  paste("Explanatory variables:", paste(variables_numeriques, collapse = ", ")),
  paste("Target variable: Label (", paste(levels(donnees$Label), collapse = ", "), ")"),
  "",
  "Tree representation:",
  sortie_arbre,
  "",
  "Complexity parameter table:",
  sortie_complexite
)

# 7. Graphical representation
cat("\n========== GRAPHICAL REPRESENTATION ==========\n")
rpart.plot(
  arbre_cyber,
  type = 4,
  extra = 104,
  fallen.leaves = TRUE,
  main = "Classification Tree - IDS Intrusion Detection"
)

# 8. Save the representations
writeLines(texte_arbre, "arbre_cybersecurity_texte.txt", useBytes = TRUE)

png(
  "arbre_cybersecurity.png",
  width = 1600,
  height = 1100,
  res = 150
)
rpart.plot(
  arbre_cyber,
  type = 4,
  extra = 104,
  fallen.leaves = TRUE,
  main = "Classification Tree - IDS Intrusion Detection"
)
dev.off()

# 9. Evaluate on the test set
predictions <- predict(arbre_cyber, newdata = test, type = "class")
predictions <- factor(predictions, levels = levels(donnees$Label))
reels <- factor(test$Label, levels = levels(donnees$Label))
matrice_confusion <- table(Predicted = predictions, Actual = reels)

cat("\n========== CONFUSION MATRIX ==========\n")
print(matrice_confusion)

# Calculate per-class metrics in base R
classes <- levels(donnees$Label)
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

# Calculate Cohen's kappa without caret
total <- sum(matrice_confusion)
accord_observe <- accuracy
accord_attendu <- if (total > 0) {
  sum(rowSums(matrice_confusion) * colSums(matrice_confusion)) / (total^2)
} else {
  NA_real_
}
kappa <- if (is.finite(accord_attendu) && (1 - accord_attendu) != 0) {
  (accord_observe - accord_attendu) / (1 - accord_attendu)
} else {
  NA_real_
}

precision_macro <- mean(metriques$Precision, na.rm = TRUE)
recall_macro <- mean(metriques$Recall, na.rm = TRUE)
f1_macro <- mean(metriques$F1_Score, na.rm = TRUE)

cat("\n========== PER-CLASS METRICS ==========\n")
print(metriques)
cat("\nAccuracy:", round(accuracy, 4), "\n")
cat("Macro precision:", round(precision_macro, 4), "\n")
cat("Macro recall:", round(recall_macro, 4), "\n")
cat("Macro F1 score:", round(f1_macro, 4), "\n")
cat("Cohen's kappa:", round(kappa, 4), "\n")

# 10. Export predictions and metrics
resultats <- data.frame(
  Flow_Duration = test$Flow.Duration,
  Total_Fwd_Packets = test$Total.Fwd.Packets,
  Flow_Bytes_s = test$Flow.Bytes.s,
  Packet_Length_Mean = test$Packet.Length.Mean,
  Label_Reel = reels,
  Label_Predit = predictions
)
write.csv(
  resultats,
  "predictions_cybersecurity.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

indicateurs <- data.frame(
  Dataset = "CICIDS2017_Cybersecurity",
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
  "indicateurs_cybersecurity.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\n========== END OF SCRIPT ==========\n")
cat("Saved files:\n")
cat("- arbre_cybersecurity.png\n")
cat("- arbre_cybersecurity_texte.txt\n")
cat("- predictions_cybersecurity.csv\n")
cat("- indicateurs_cybersecurity.csv\n")

