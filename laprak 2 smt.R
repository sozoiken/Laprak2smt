# ------------------------------------------------------------------------------
# BAGIAN A: Pengecekan Data Outlier & Uji Multikolinearitas
# ------------------------------------------------------------------------------
# Membaca data
Sayur <- read.csv("D:\\Praktikum smt smester 5\\Data No 1.csv", sep=";", header=TRUE)
Sayur
#Pengecekan Missing Data
summary(Sayur)

# cek data outlier multivariat menggunakan metode Adjusted Mahalanobis Distance
Sayur.num <- Sayur[, 2:7]

library(MVN)

outlier_cek<- mvn(Sayur.num, multivariate_outlier_method = "adj",
                  show_new_data = TRUE)
plot(outlier_cek, diagnostic = "multivariate", type = "qq")
## data outlier dapat dibuang (opsional)
#karena datanya cuma sedikit maka tidak dibuang

library(car)
attach(Sayur)

# Uji VIF untuk setiap variabel sebagai response bergantian
vif1 <- vif(lm(Bawang.Merah ~ Bawang.Putih + Kentang + Kembang.Kol + Bayam + Cabai.Besar))
vif2 <- vif(lm(Bawang.Putih ~ Bawang.Merah + Kentang + Kembang.Kol + Bayam + Cabai.Besar))
vif3 <- vif(lm(Kentang ~ Bawang.Merah + Bawang.Putih + Kembang.Kol + Bayam + Cabai.Besar))
vif4 <- vif(lm(Kembang.Kol ~ Bawang.Merah + Bawang.Putih + Kentang + Bayam + Cabai.Besar))
vif5 <- vif(lm(Bayam ~ Bawang.Merah + Bawang.Putih + Kentang + Kembang.Kol + Cabai.Besar))
vif6 <- vif(lm(Cabai.Besar ~ Bawang.Merah + Bawang.Putih + Kentang + Kembang.Kol + Bayam))

vif1; vif2; vif3; vif4; vif5; vif6

# ==============================================
# BAGIAN B: ANALISIS CLUSTER HIRARKI METODE WARD
# ==============================================

# Data hanya variabel numerik
Sayur.num <- Sayur[, 2:7]
# Analisis Kluster Hirarki Metode Ward
metode_ward <- hclust(dist(scale(Sayur.num)), method = "ward.D")

# Plot dendrogram
# 4. Plot Dendrogram
plot(metode_ward, 
     labels = Sayur$Provinsi, 
     main = "Dendrogram Metode Ward (Produksi Sayuran)",
     xlab = "Provinsi", ylab = "Jarak",
     cex = 0.6, hang = -1)

# ------------------------------------------------------------------------------
# BAGIAN C: Pengelompokan Provinsi (Cutting Tree)
# ------------------------------------------------------------------------------
# Menentukan batas klaster (4 klaster)
rect.hclust(metode_ward, 3,border="red")

# Menyimpan hasil klaster ke dalam variabel
anggota <- cutree(metode_ward, 3)

# Menggabungkan cluster ke tabel asli
hasil_klaster <- data.frame(Sayur, anggota)
hasil_klaster

library(writexl)

write_xlsx(hasil_klaster, "D:\\Praktikum smt smester 5\\hasil_klaster_sayuran.xlsx")

# soal 2

# ============================================================
#  SOAL 2 – ANALISIS PCA PRODUKSI SAYURAN 2024
#  Final Version (siap pakai)
# ============================================================

# 1. INPUT DATA
data2 <- read.csv("D:\\Praktikum smt smester 5\\DATA no 2.csv",
                  sep = ";", header = TRUE)

# Ambil hanya variabel numerik (kolom 2–12)
Sayur <- data2[, 2:12]

# ============================================================
# 2. CEK DATA MISSING
summary(Sayur)

# ============================================================
# 3. CEK OUTLIER MULTIVARIAT (Adjusted Mahalanobis)
library(MVN)

outlier_cek <- mvn(Sayur,
                   multivariate_outlier_method = "adj",
                   show_new_data = TRUE)

plot(outlier_cek, diagnostic = "multivariate", type = "qq")

# Catatan untuk laporan:
# Praktikan perlu menjelaskan apakah outlier dihapus atau tidak.
# Soal tidak mewajibkan penghapusan → cukup uraikan alasannya.

# ============================================================
# 4. UJI KELAYAKAN PCA (OPSIONAL SESUAI REFERENSI)
library(psych)
KMO(Sayur)

# Bartlett
library(REdaS)
bart_spher(Sayur)

# Analisis Komponen Utama (PCA)
## Menentukan banyak faktor yang terbentuk
R <- cor(Sayur)
eigen<- eigen(R)
eigen$values
### jml komponen utama yg terbentuk dilihat dari banyak nilai eigen value > 1
### 2 komponen yang terbentuk

# ============================================================
# 5. PCA (principal component analysis)
pcadata <- princomp(Sayur, cor = TRUE, score = TRUE)

summary(pcadata)      # eigenvalue, proporsi varians
loadings(pcadata)     # nilai loading

# ============================================================
# 6. PERSAMAAN LINEAR KOMPONEN UTAMA (PC1 & PC2)
L <- loadings(pcadata)          # matriks loading
vars <- rownames(L)             # nama variabel

# Fungsi otomatis pembuat persamaan PC
buat_PC <- function(pc){
  koef <- round(L[, pc], 3)
  paste0("PC", pc, " = ",
         paste0(koef, " * ", vars, collapse = " + "))
}

# Cetak persamaan
cat(buat_PC(1), "\n\n")
cat(buat_PC(2), "\n\n")

# ============================================================
# 7. NILAI BARU KOMPONEN UTAMA (Menggunakan nama praktikan)
# ============================================================

# Ambil skor PC1 dan PC2
PC_scores <- as.data.frame(pcadata$scores[, 1:2])

# Ganti nama kolom sesuai ketentuan soal
colnames(PC_scores) <- c("Syofian_PC1", "Syofian_PC2")

# Gabungkan dengan nama provinsi
hasil_PCA <- cbind(Provinsi = data2$Provinsi, PC_scores)
hasil_PCA
# ============================================================
# 8. MEMBUAT INTERPRETASI (Produksi Tinggi / Produksi Rendah)
interpretasi_produksi <- function(x) {
  data.frame(
    Syofian_PC1 = x[1],
    Syofian_PC2 = x[2],
    Keterangan = ifelse(x[1] > 0, "Produksi Tinggi", "Produksi Rendah")
  )
}
hasil_interpretasi <- apply(PC_scores[,1:2], 1, interpretasi_produksi)

# ubah jadi data.frame yang rapi
hasil_interpretasi <- do.call(rbind, hasil_interpretasi)

# ambil 5 baris pertama
hasil_interpretasi[1:10, ]

# ============================================================
# 9. VISUALISASI PCA (opsional untuk laporan)
library(factoextra)

fviz_pca_var(pcadata,
             col.var = "contrib",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE)


