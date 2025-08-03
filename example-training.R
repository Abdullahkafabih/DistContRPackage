library(DistCont)
#cek fungsi apa saja yng tersedia
ls("package:DistCont")


# PDF nilai tunggal
dnorm_manual(0)
dnorm(0)

# PDF beberapa nilai
dnorm_manual(c(-2, -1, 0, 1, 2))


# Dengan mean dan sd berbeda
dnorm_manual(5, mean = 5, sd = 2)  # PDF di mean

# CDF nilai tunggal
pnorm_manual(0)  # P(X ≤ 0) untuk normal standar


# CDF beberapa nilai
pnorm_manual(c(-1.96, -1, 0, 1, 1.96))

# Dengan mean dan sd berbeda
pnorm_manual(6, mean = 5, sd = 2)  # P(X ≤ 6) untuk N(5,4)

set.seed(123)
# Generate 10 angka acak normal standar
rnorm_manual(10)

# Generate 1000 angka dengan mean 10 dan sd 3
sim_normal <- rnorm_manual(1000, mean = 10, sd = 3)
sim_normal
# Visualisasi
hist(sim_normal, breaks = 30, prob = TRUE, main = "Simulasi Distribusi Normal",
     xlab = "Nilai", col = "lightblue")
curve(dnorm_manual(x, mean = 10, sd = 3), add = TRUE, col = "red", lwd = 2)

# PDF nilai tunggal
dexp_manual(1)  # PDF di x=1 untuk rate=1


# PDF beberapa nilai
dexp_manual(c(0, 0.5, 1, 2, 3))

# Dengan rate berbeda
dexp_manual(2, rate = 0.5)  # PDF di x=2 untuk rate=0.5



# CDF nilai tunggal
pexp_manual(1)  # P(X ≤ 1) untuk rate=1
# [1] 0.6321206

# CDF beberapa nilai
pexp_manual(c(0, 0.5, 1, 2, 3))
# [1] 0.0000000 0.3934693 0.6321206 0.8646647 0.9502129

# Dengan rate berbeda
pexp_manual(2, rate = 0.5)  # P(X ≤ 2) untuk rate=0.5
# [1] 0.6321206


set.seed(123)
# Generate 10 angka acak eksponensial rate=1
rexp_manual(10)
# [1] 0.2875775 1.4089769 1.9813399 0.9881504 2.1726117 0.6684868 0.9400145
# [8] 1.6998443 3.2607398 1.4662838

# Generate 1000 angka dengan rate=0.5
sim_exp <- rexp_manual(1000, rate = 0.5)

# Visualisasi
hist(sim_exp, breaks = 30, prob = TRUE, main = "Simulasi Distribusi Eksponensial",
     xlab = "Nilai", col = "lightgreen", xlim = c(0, 10))
curve(dexp_manual(x, rate = 0.5), add = TRUE, col = "blue", lwd = 2)


# Bandingkan PDF normal
dnorm_manual(0.5)

dnorm(0.5)


# Bandingkan CDF eksponensial
pexp_manual(1.2, rate = 1.5)

pexp(1.2, rate = 1.5)


# Simulasi data normal
set.seed(123)
data_normal <- rnorm_manual(500, mean = 50, sd = 10)

# Hitung proporsi data antara 40 dan 60
prop <- mean(data_normal >= 40 & data_normal <= 60)
prop
# [1] 0.688

# Bandingkan dengan probabilitas teoritis
pnorm_manual(60, mean = 50, sd = 10) - pnorm_manual(40, mean = 50, sd = 10)
# [1] 0.6826895

# Simulasi waktu kedatangan eksponensial
set.seed(123)
waktu_kedatangan <- rexp_manual(100, rate = 0.1)  # Rata-rata 10 menit

# Hitung probabilitas menunggu > 15 menit
mean(waktu_kedatangan > 15)
# [1] 0.22
1 - pexp_manual(15, rate = 0.1)  # Teoritis
# [1] 0.2231302

# Plot PDF normal
x <- seq(-4, 4, length.out = 100)
pdf_values <- dnorm_manual(x)
plot(x, pdf_values, type = "l", lwd = 2, col = "blue",
     main = "PDF Distribusi Normal Standar",
     xlab = "x", ylab = "Density")

# Plot CDF normal
cdf_values <- pnorm_manual(x)
plot(x, cdf_values, type = "l", lwd = 2, col = "red",
     main = "CDF Distribusi Normal Standar",
     xlab = "x", ylab = "Probability")
#celk apakah fungsi sudah terdaftar
ls("package:DistCont")
# Cek deskripsi package
packageDescription("DistCont")
help("DistCont")


rnorm_manual(100,mean=5,sd=4)


set.seed(123)


# Parameter
n <- 50        # jumlah pelanggan
rate <- 0.5    # 1 pelanggan per 2 menit

# Simulasikan waktu antar kedatangan
interarrival_times <- rexp_manual(n, rate = rate)
interarrival_times



library(DistCont)  # Paket kamu sendiri

set.seed(123)
n <- 50
rate <- 1/3  # 1 pelanggan tiap 3 menit

# Simulasi data waktu antar kedatangan
interarrival <- rexp_manual(n, rate)

# Waktu kedatangan kumulatif
arrival <- cumsum(interarrival)

# Probabilitas pelanggan datang dalam <= 2 menit
prob_2_menit <- pexp_manual(2, rate)
cat("P(Pelanggan datang dalam ≤ 2 menit):", round(prob_2_menit, 4), "\n")

# Data untuk kurva density dan CDF
x_vals <- seq(0, 10, length.out = 200)
density_vals <- dexp_manual(x_vals, rate)
cdf_vals <- pexp_manual(x_vals, rate)

# Plotting
par(mfrow = c(1, 2))

plot(x_vals, density_vals, type = "l", col = "blue", lwd = 2,
     main = "Fungsi Kepadatan Eksponensial", ylab = "Density", xlab = "x")
abline(v = 2, col = "red", lty = 2)

plot(x_vals, cdf_vals, type = "l", col = "darkgreen", lwd = 2,
     main = "Fungsi Distribusi Kumulatif", ylab = "CDF", xlab = "x")
abline(h = prob_2_menit, col = "red", lty = 2)
abline(v = 2, col = "red", lty = 2)


