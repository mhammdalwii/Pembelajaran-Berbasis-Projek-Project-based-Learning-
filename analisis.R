# ==============================================================================
# FINAL ASSIGNMENT - ALGORITMA KECERDASAN BUATAN
# Nama : Muhammad Alwi
# NIM  : D082261023
# Topik: Logistic Regression dan K-Means Clustering
# ==============================================================================

# 1. Membaca dataset dari file CSV
dataA <- read.csv("datasetA.csv")
dataB <- read.csv("datasetB.csv")

# ------------------------------------------------------------------------------
# TASK 1 - LOGISTIC REGRESSION (DATASET A)
# ------------------------------------------------------------------------------
# Model: z = -6 + 0.1*X1 + 0.05*X2
dataA$z <- -6 + 0.1 * dataA$X1 + 0.05 * dataA$X2
dataA$P <- round(1 / (1 + exp(-dataA$z)), 4)

# Prediksi dengan threshold 0.5 dan 0.7
dataA$Pred_05 <- ifelse(dataA$P >= 0.5, 1, 0)
dataA$Pred_07 <- ifelse(dataA$P >= 0.7, 1, 0)

cat("=== HASIL LOGISTIC REGRESSION (DATASET A) ===\n")
print(dataA)

# Hitung TP, TN, FP, FN, dan Accuracy untuk Threshold 0.5
tp_05 <- sum(dataA$Aktual == 1 & dataA$Pred_05 == 1)
tn_05 <- sum(dataA$Aktual == 0 & dataA$Pred_05 == 0)
fp_05 <- sum(dataA$Aktual == 0 & dataA$Pred_05 == 1)
fn_05 <- sum(dataA$Aktual == 1 & dataA$Pred_05 == 0)
acc_05 <- (tp_05 + tn_05) / nrow(dataA)

# Hitung TP, TN, FP, FN, dan Accuracy untuk Threshold 0.7
tp_07 <- sum(dataA$Aktual == 1 & dataA$Pred_07 == 1)
tn_07 <- sum(dataA$Aktual == 0 & dataA$Pred_07 == 0)
fp_07 <- sum(dataA$Aktual == 0 & dataA$Pred_07 == 1)
fn_07 <- sum(dataA$Aktual == 1 & dataA$Pred_07 == 0)
acc_07 <- (tp_07 + tn_07) / nrow(dataA)

# Confusion Matrix
cm_05 <- table(Aktual = factor(dataA$Aktual, levels = c(1, 0)),
               Prediksi = factor(dataA$Pred_05, levels = c(1, 0)))
cm_07 <- table(Aktual = factor(dataA$Aktual, levels = c(1, 0)),
               Prediksi = factor(dataA$Pred_07, levels = c(1, 0)))

cat("\n=== CONFUSION MATRIX (THRESHOLD 0.5) ===\n")
print(cm_05)

cat("\n=== CONFUSION MATRIX (THRESHOLD 0.7) ===\n")
print(cm_07)

# Tabel Perbandingan Threshold 0.5 vs 0.7 (Task 4)
perbandingan <- data.frame(
  Kondisi = c("Threshold 0.5", "Threshold 0.7"),
  TP = c(tp_05, tp_07),
  TN = c(tn_05, tn_07),
  FP = c(fp_05, fp_07),
  FN = c(fn_05, fn_07),
  Accuracy_Persen = c(round(acc_05 * 100, 1), round(acc_07 * 100, 1))
)

cat("\n=== PERBANDINGAN THRESHOLD 0.5 VS 0.7 ===\n")
print(perbandingan)

berubah <- dataA$Mahasiswa[dataA$Pred_05 != dataA$Pred_07]
cat("\nMahasiswa yang berubah prediksi (0.5 -> 0.7):", paste(berubah, collapse = ", "), "\n")

# ------------------------------------------------------------------------------
# VISUALISASI 1: PROBABILITAS LOGISTIC REGRESSION (M1 - M8)
# ------------------------------------------------------------------------------
png("plot_probabilitas_lr.png", width = 950, height = 600, res = 120)

warna_bar <- ifelse(dataA$Aktual == 1, "#2B6CB0", "#A0AEC0")
bp <- barplot(dataA$P,
              names.arg = dataA$Mahasiswa,
              col = warna_bar,
              ylim = c(0, 1.15),
              xlab = "Mahasiswa",
              ylab = "Probabilitas P(Y = 1 | X)",
              main = "Probabilitas Kelulusan Logistic Regression (Threshold 0.5 vs 0.7)")

grid(nx = NA, ny = NULL)
abline(h = 0.5, col = "#DD6B20", lwd = 2, lty = 2) # Garis threshold 0.5
abline(h = 0.7, col = "#E53E3E", lwd = 2, lty = 2) # Garis threshold 0.7

# Label angka probabilitas di atas tiap batang
text(bp, dataA$P + 0.04, labels = sprintf("%.4f", dataA$P), cex = 0.85, font = 2)

legend("topleft",
       legend = c("Aktual = 1 (Lulus)", "Aktual = 0 (Tidak Lulus)",
                  "Threshold 0.5", "Threshold 0.7"),
       fill = c("#2B6CB0", "#A0AEC0", NA, NA),
       border = c("black", "black", NA, NA),
       col = c(NA, NA, "#DD6B20", "#E53E3E"),
       lty = c(NA, NA, 2, 2),
       lwd = c(NA, NA, 2, 2),
       bty = "o", bg = "white", cex = 0.85)

dev.off()

# ------------------------------------------------------------------------------
# VISUALISASI 2: PERBANDINGAN PERFORMA THRESHOLD 0.5 VS 0.7
# ------------------------------------------------------------------------------
png("plot_perbandingan_threshold.png", width = 950, height = 550, res = 120)
par(mfrow = c(1, 2)) # Bagi layar jadi 2 grafik berdampingan

# Grafik kiri: Perbandingan TP, TN, FP, FN
mat_metrik <- rbind(
  "Threshold 0.5" = c(tp_05, tn_05, fp_05, fn_05),
  "Threshold 0.7" = c(tp_07, tn_07, fp_07, fn_07)
)
colnames(mat_metrik) <- c("TP", "TN", "FP", "FN")

bp1 <- barplot(mat_metrik,
               beside = TRUE,
               col = c("#ED8936", "#2B6CB0"),
               ylim = c(0, 5),
               ylab = "Jumlah Mahasiswa",
               main = "Perbandingan TP, TN, FP, FN")
text(bp1, mat_metrik + 0.25, labels = mat_metrik, cex = 0.9, font = 2)
legend("topright", legend = c("Threshold 0.5", "Threshold 0.7"),
       fill = c("#ED8936", "#2B6CB0"), bty = "o", bg = "white", cex = 0.85)

# Grafik kanan: Perbandingan Accuracy (%)
acc_vec <- c(acc_05 * 100, acc_07 * 100)
bp2 <- barplot(acc_vec,
               names.arg = c("Threshold 0.5", "Threshold 0.7"),
               col = c("#ED8936", "#2B6CB0"),
               ylim = c(0, 105),
               ylab = "Accuracy (%)",
               main = "Perbandingan Accuracy")
text(bp2, acc_vec + 4, labels = paste0(acc_vec, "%"), cex = 1.0, font = 2)

dev.off()

# ------------------------------------------------------------------------------
# TASK 2 - K-MEANS CLUSTERING (DATASET B)
# ------------------------------------------------------------------------------
centroid_awal <- matrix(c(2, 1,
                          7, 7), nrow = 2, byrow = TRUE)

hasil <- kmeans(dataB[, c("X1", "X2")], centers = centroid_awal)

cat("\n=== HASIL K-MEANS CLUSTERING (DATASET B) ===\n")
names(hasil$cluster) <- dataB$Mahasiswa
cat("hasil$cluster:\n")
print(hasil$cluster)

cat("\nhasil$centers:\n")
print(round(hasil$centers, 2))

# ------------------------------------------------------------------------------
# VISUALISASI 3: SCATTER PLOT K-MEANS CLUSTERING
# ------------------------------------------------------------------------------
png("kmeans_plot.png", width = 900, height = 650, res = 120)

warna <- ifelse(hasil$cluster == 1, "#2B6CB0", "#E53E3E")
plot(dataB$X1, dataB$X2,
     col = warna,
     pch = 19,
     cex = 1.8,
     xlim = c(0, 10),
     ylim = c(0, 10),
     xlab = "Jam Belajar (X1)",
     ylab = "Jam Praktikum (X2)",
     main = "Hasil K-Means Clustering Aktivitas Belajar (K = 2)")

grid()
text(dataB$X1, dataB$X2, labels = dataB$Mahasiswa, pos = 3, cex = 1.0, font = 2)
points(hasil$centers[, 1], hasil$centers[, 2],
       col = "black", pch = 8, cex = 2.2, lwd = 2)

legend("topleft",
       legend = c("Cluster 1 (Aktivitas Rendah)", "Cluster 2 (Aktivitas Tinggi)", "Centroid Akhir"),
       col = c("#2B6CB0", "#E53E3E", "black"),
       pch = c(19, 19, 8),
       bty = "o", bg = "white")

dev.off()

cat("\nSelesai! 3 gambar berhasil disimpan: plot_probabilitas_lr.png, plot_perbandingan_threshold.png, kmeans_plot.png\n")