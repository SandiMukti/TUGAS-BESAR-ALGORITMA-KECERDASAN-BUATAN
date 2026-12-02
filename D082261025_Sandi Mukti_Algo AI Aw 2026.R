# ==============================================================================
# Tugas Proyek: Logistic Regression dan K-Means Clustering
# Nama  : Sandi Mukti Lahambu
# NIM   : D082261025
# Prodi : Magister (S2) Teknik Informatika - Universitas Hasanuddin
# ==============================================================================
# Catatan:
# 1. Script ini hanya menggunakan fungsi bawaan Base R (tanpa paket tambahan).
# 2. Sebelum menjalankan di RStudio, pastikan Working Directory diarahkan ke
#    folder tempat file .R dan .CSV ini disimpan:
#    Menu Session -> Set Working Directory -> To Source File Location
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. MEMBACA FILE DATA (.CSV)
# ------------------------------------------------------------------------------
file_a <- "D082261025_Sandi Mukti_Algo AI Aw 2026_DatasetA.csv"
file_b <- "D082261025_Sandi Mukti_Algo AI Aw 2026_DatasetB.csv"

if (!file.exists(file_a) || !file.exists(file_b)) {
  stop("File CSV tidak ditemukan. Arahkan Working Directory ke folder file ini.")
}

data_a <- read.csv(file_a, stringsAsFactors = FALSE)
data_b <- read.csv(file_b, stringsAsFactors = FALSE)

cat("======================================================================\n")
cat("TASK 1: ANALISIS LOGISTIC REGRESSION (DATASET A)\n")
cat("======================================================================\n")

# Model Logistic Regression yang ditentukan pada soal:
# z = -6 + 0.1 * X1 + 0.05 * X2
# P(Y = 1 | X) = 1 / (1 + exp(-z))

data_a$z <- -6 + 0.1 * data_a$Jam_Belajar + 0.05 * data_a$Kehadiran
data_a$Probabilitas <- 1 / (1 + exp(-data_a$z))

# Verifikasi kesesuaian dengan fungsi bawaan R plogis()
selisih_plogis <- max(abs(data_a$Probabilitas - plogis(data_a$z)))
cat(sprintf("Selisih maksimum rumus manual vs plogis() di R: %.2e\n\n", selisih_plogis))

# Klasifikasi dengan threshold awal 0.5 dan threshold baru 0.7
data_a$Pred_05 <- ifelse(data_a$Probabilitas >= 0.5, 1, 0)
data_a$Pred_07 <- ifelse(data_a$Probabilitas >= 0.7, 1, 0)
data_a$Status_Perubahan <- ifelse(data_a$Pred_05 != data_a$Pred_07, "Berubah", "Tetap")

# Tampilkan tabel hasil lengkap
hasil_t1 <- data.frame(
  Mahasiswa    = data_a$Mahasiswa,
  X1_Jam       = data_a$Jam_Belajar,
  X2_Kehadiran = data_a$Kehadiran,
  Aktual_Y     = data_a$Aktual,
  z            = round(data_a$z, 2),
  Probabilitas = round(data_a$Probabilitas, 4),
  Pred_05      = data_a$Pred_05,
  Pred_07      = data_a$Pred_07,
  Perubahan    = data_a$Status_Perubahan
)
print(hasil_t1, row.names = FALSE)

# Fungsi pembantu untuk evaluasi confusion matrix dan metrik klasifikasi
evaluasi_klasifikasi <- function(aktual, prediksi) {
  cm <- table(
    Aktual   = factor(aktual, levels = c(0, 1)),
    Prediksi = factor(prediksi, levels = c(0, 1))
  )
  tn <- cm["0", "0"]
  fp <- cm["0", "1"]
  fn <- cm["1", "0"]
  tp <- cm["1", "1"]
  acc  <- (tp + tn) / sum(cm)
  prec <- ifelse((tp + fp) > 0, tp / (tp + fp), NA)
  rec  <- ifelse((tp + fn) > 0, tp / (tp + fn), NA)
  list(cm = cm, TP = tp, TN = tn, FP = fp, FN = fn,
       Accuracy = acc, Precision = prec, Recall = rec)
}

eval_05 <- evaluasi_klasifikasi(data_a$Aktual, data_a$Pred_05)
eval_07 <- evaluasi_klasifikasi(data_a$Aktual, data_a$Pred_07)

cat("\n--- Confusion Matrix (Threshold = 0.5) ---\n")
print(eval_05$cm)
cat(sprintf("Accuracy  = %.2f%% (%d/%d)\n", eval_05$Accuracy * 100, eval_05$TP + eval_05$TN, nrow(data_a)))
cat(sprintf("Precision = %.2f%% | Recall = %.2f%%\n", eval_05$Precision * 100, eval_05$Recall * 100))

cat("\n--- Mahasiswa dengan Perubahan Prediksi (Threshold 0.5 -> 0.7) ---\n")
berubah <- data_a$Mahasiswa[data_a$Pred_05 != data_a$Pred_07]
cat("Mahasiswa berubah:", paste(berubah, collapse = ", "), "\n")

cat("\n--- Confusion Matrix (Threshold = 0.7) ---\n")
print(eval_07$cm)
cat(sprintf("Accuracy  = %.2f%% (%d/%d)\n", eval_07$Accuracy * 100, eval_07$TP + eval_07$TN, nrow(data_a)))
cat(sprintf("Precision = %.2f%% | Recall = %.2f%%\n", eval_07$Precision * 100, eval_07$Recall * 100))

# Simpan grafik probabilitas Logistic Regression (untuk Task 1 & Task 4)
png("plot_logistic_probabilitas.png", width = 1600, height = 950, res = 200)
par(mar = c(5, 4.8, 3.8, 1.5))
warna_bar <- ifelse(data_a$Aktual == 1, "#1F6F8B", "#C86D51")
bp <- barplot(
  data_a$Probabilitas,
  names.arg = data_a$Mahasiswa,
  ylim = c(0, 1.24),
  col = warna_bar,
  border = NA,
  ylab = "Probabilitas P(Y = 1 | X)",
  xlab = "Mahasiswa",
  main = "Probabilitas Penyelesaian Program dan Perbandingan Threshold (0.5 vs 0.7)"
)
grid(nx = NA, ny = NULL, col = "#E0E0E0", lty = 3)
abline(h = 0.5, col = "#2B2D42", lwd = 2, lty = 2)
abline(h = 0.7, col = "#8D2B2B", lwd = 2, lty = 4)
text(bp, data_a$Probabilitas + 0.04,
     labels = sprintf("%.4f", data_a$Probabilitas),
     cex = 0.85, font = 2, col = "#222222")
legend("topleft",
       legend = c("Aktual Y = 1 (Selesai)", "Aktual Y = 0 (Tidak Selesai)",
                  "Threshold 0.5", "Threshold 0.7"),
       pch = c(15, 15, NA, NA),
       pt.cex = c(1.6, 1.6, NA, NA),
       lty = c(NA, NA, 2, 4),
       lwd = c(NA, NA, 2, 2),
       col = c("#1F6F8B", "#C86D51", "#2B2D42", "#8D2B2B"),
       bty = "n", cex = 0.85, ncol = 2)
dev.off()

# ------------------------------------------------------------------------------
# TASK 2: ANALISIS K-MEANS CLUSTERING (DATASET B)
# ------------------------------------------------------------------------------
cat("\n======================================================================\n")
cat("TASK 2: ANALISIS K-MEANS CLUSTERING (DATASET B)\n")
cat("======================================================================\n")

jarak_euclidean <- function(x1, x2, c1, c2) {
  sqrt((x1 - c1)^2 + (x2 - c2)^2)
}

# Iterasi 1: Centroid awal C1 = (2, 1) dan C2 = (7, 7)
c1_init <- c(2, 1)
c2_init <- c(7, 7)

d1_iter1 <- jarak_euclidean(data_b$Jam_Belajar, data_b$Jam_Praktikum, c1_init[1], c1_init[2])
d2_iter1 <- jarak_euclidean(data_b$Jam_Belajar, data_b$Jam_Praktikum, c2_init[1], c2_init[2])
cl_iter1 <- ifelse(d1_iter1 <= d2_iter1, 1, 2)

# Hitung centroid baru dari rata-rata anggota masing-masing cluster
c1_baru <- colMeans(data_b[cl_iter1 == 1, c("Jam_Belajar", "Jam_Praktikum")])
c2_baru <- colMeans(data_b[cl_iter1 == 2, c("Jam_Belajar", "Jam_Praktikum")])

# Iterasi 2: Hitung ulang jarak ke centroid baru
d1_iter2 <- jarak_euclidean(data_b$Jam_Belajar, data_b$Jam_Praktikum, c1_baru[1], c1_baru[2])
d2_iter2 <- jarak_euclidean(data_b$Jam_Belajar, data_b$Jam_Praktikum, c2_baru[1], c2_baru[2])
cl_iter2 <- ifelse(d1_iter2 <= d2_iter2, 1, 2)

tabel_kmeans <- data.frame(
  Mahasiswa = data_b$Mahasiswa,
  X1_Belajar = data_b$Jam_Belajar,
  X2_Praktikum = data_b$Jam_Praktikum,
  d_C1_Iter1 = round(d1_iter1, 4),
  d_C2_Iter1 = round(d2_iter1, 4),
  Cluster_Iter1 = cl_iter1,
  d_C1_Iter2 = round(d1_iter2, 4),
  d_C2_Iter2 = round(d2_iter2, 4),
  Cluster_Iter2 = cl_iter2
)
print(tabel_kmeans, row.names = FALSE)

cat(sprintf("\nCentroid baru C1 = (%.4f, %.4f)\n", c1_baru[1], c1_baru[2]))
cat(sprintf("Centroid baru C2 = (%.4f, %.4f)\n", c2_baru[1], c2_baru[2]))
cat("Apakah ada mahasiswa berpindah cluster pada Iterasi 2?:",
    ifelse(all(cl_iter1 == cl_iter2), "TIDAK (sudah konvergen)", "YA"), "\n")

# Implementasi menggunakan fungsi bawaan R kmeans()
centroid_awal <- matrix(c(2, 1, 7, 7), nrow = 2, byrow = TRUE)
colnames(centroid_awal) <- c("Jam_Belajar", "Jam_Praktikum")
fitur_b <- data_b[, c("Jam_Belajar", "Jam_Praktikum")]

km_r <- kmeans(fitur_b, centers = centroid_awal)

cat("\n--- Hasil fungsi bawaan kmeans() di R ---\n")
print(data.frame(Mahasiswa = data_b$Mahasiswa, Cluster_R = km_r$cluster), row.names = FALSE)
cat("\nCentroid akhir versi kmeans() di R:\n")
print(round(km_r$centers, 4))
cat("Kesesuaian anggota cluster manual vs kmeans() R:",
    ifelse(all(cl_iter2 == km_r$cluster), "IDENTIK 100%", "BERBEDA"), "\n")

# Simpan grafik K-Means Clustering (Task 2)
png("plot_kmeans_clustering.png", width = 1500, height = 1000, res = 200)
par(mar = c(5, 4.8, 3.8, 1.5))
warna_cl <- ifelse(km_r$cluster == 1, "#D17A22", "#1B6B93")
simbol_cl <- ifelse(km_r$cluster == 1, 16, 17)

plot(
  data_b$Jam_Belajar, data_b$Jam_Praktikum,
  xlim = c(0.5, 9.5), ylim = c(0, 9.5),
  pch = simbol_cl, col = warna_cl, cex = 2.0,
  xlab = "Jam Belajar per Minggu (X1)",
  ylab = "Jam Praktikum per Minggu (X2)",
  main = "Hasil Pengelompokan K-Means Clustering Mahasiswa (K = 2)"
)
grid(col = "#DCDCDC", lty = 3)

# Label nama mahasiswa (A sampai F)
text(data_b$Jam_Belajar, data_b$Jam_Praktikum,
     labels = paste0(data_b$Mahasiswa, " (", data_b$Jam_Belajar, ",", data_b$Jam_Praktikum, ")"),
     pos = c(2, 3, 1, 1, 3, 4), cex = 0.85, font = 2, col = "#222222")

# Centroid akhir
points(km_r$centers[, 1], km_r$centers[, 2],
       pch = 8, col = "#8D2B2B", cex = 2.2, lwd = 2.2)
text(km_r$centers[, 1], km_r$centers[, 2],
     labels = c("Centroid C1 (2.33, 1.33)", "Centroid C2 (7.33, 7.33)"),
     pos = c(4, 2), offset = 1.0, cex = 0.82, col = "#8D2B2B", font = 2)

legend("topleft",
       legend = c("Cluster 1: Aktivitas Rendah (A, B, C)",
                  "Cluster 2: Aktivitas Tinggi (D, E, F)",
                  "Centroid Akhir"),
       pch = c(16, 17, 8),
       col = c("#D17A22", "#1B6B93", "#8D2B2B"),
       pt.cex = c(1.4, 1.4, 1.5),
       bty = "n", cex = 0.88)
dev.off()

# ------------------------------------------------------------------------------
# TASK 4: EKSPERIMEN SEDERHANA (PERBANDINGAN THRESHOLD 0.5 vs 0.7)
# ------------------------------------------------------------------------------
cat("\n======================================================================\n")
cat("TASK 4: RINGKASAN EKSPERIMEN THRESHOLD (0.5 vs 0.7)\n")
cat("======================================================================\n")

ringkasan_eksperimen <- data.frame(
  Kondisi   = c("Awal (Threshold 0.5)", "Perubahan (Threshold 0.7)"),
  TP        = c(eval_05$TP, eval_07$TP),
  TN        = c(eval_05$TN, eval_07$TN),
  FP        = c(eval_05$FP, eval_07$FP),
  FN        = c(eval_05$FN, eval_07$FN),
  Accuracy  = sprintf("%.2f%%", c(eval_05$Accuracy, eval_07$Accuracy) * 100),
  Precision = sprintf("%.2f%%", c(eval_05$Precision, eval_07$Precision) * 100),
  Recall    = sprintf("%.2f%%", c(eval_05$Recall, eval_07$Recall) * 100)
)
print(ringkasan_eksperimen, row.names = FALSE)

cat("\nGrafik berhasil disimpan sebagai:\n")
cat(" - plot_logistic_probabilitas.png\n")
cat(" - plot_kmeans_clustering.png\n")
