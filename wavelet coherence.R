library(biwavelet)

library(readxl)
df <- read_excel("researc wavelet coherence.xlsx")
View(df)

install.packages("dplyr")
library(dplyr)


library(readxl)
library(dplyr)
library(biwavelet)
library(lubridate)

# 2) Rapikan nama kolom biar gampang dipakai
df <- df %>%
  rename(
    date  = Tanggal,
    ihsg  = IHSG,
    sp500 = `S&P500`,
    epu   = `EPU_AS_Three Component Index`,
    gpr   = GPR_US
  ) %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

# 3) Buang NA (kalau ada)
df2 <- df %>% select(date, ihsg, sp500, epu, gpr) %>% na.omit()

# 4) Bikin matriks input wtc: kolom 1 = time index, kolom 2 = series
n  <- nrow(df2)
t_ihsg <- cbind(1:n, df2$ihsg)
t_epu  <- cbind(1:n, df2$epu)
t_gpr  <- cbind(1:n, df2$gpr)
t_sp   <- cbind(1:n, df2$sp500)

# 5) Fungsi plot biar rapi + sumbu waktu pakai tahun
plot_wtc <- function(t1, t2, main_title, dates_vec, nrands = 200) {
  w <- wtc(t1, t2, nrands = nrands)
  
  par(oma = c(0, 0, 0, 1), mar = c(5, 4, 4, 5) + 0.1)
  plot(w,
       plot.phase = TRUE,
       lty.coi = 1, col.coi = "grey", lwd.coi = 2,
       lwd.sig = 2, arrow.lwd = 0.03, arrow.len = 0.12,
       ylab = "Period", xlab = "Time", plot.cb = TRUE,
       main = main_title, xaxt = "n")
  
  # tick tiap 12 bulan (karena data bulanan)
  tick_every <- 12
  at_ticks   <- seq(1, n, by = tick_every)
  lab_ticks  <- format(dates_vec[at_ticks], "%Y")
  
  axis(1, at = at_ticks, labels = lab_ticks)
  abline(v = at_ticks, col = "brown", lty = 1, lwd = 0.8)
  
  return(w)
}

# 6) Jalankan: IHSG vs EPU
wtc_IHSG_EPU <- plot_wtc(
  t1 = t_ihsg,
  t2 = t_epu,
  main_title = "IHSG vs EPU (Wavelet Coherence)",
  dates_vec = df2$date,
  nrands = 200
)

# 7) Jalankan: IHSG vs GPR
wtc_IHSG_GPR <- plot_wtc(
  t1 = t_ihsg,
  t2 = t_gpr,
  main_title = "IHSG vs GPR (Wavelet Coherence)",
  dates_vec = df2$date,
  nrands = 200
)

# 8) (Opsional) IHSG vs S&P500
wtc_IHSG_SP500 <- plot_wtc(
  t1 = t_ihsg,
  t2 = t_sp,
  main_title = "IHSG vs S&P500 (Wavelet Coherence)",
  dates_vec = df2$date,
  nrands = 200
)


##Save picture
png("IHSG_vs_SP500_WTC.png", width = 1200, height = 800, res = 150)

plot_wtc(
  t1 = t_ihsg,
  t2 = t_sp,
  main_title = "IHSG vs S&P500 (Wavelet Coherence)",
  dates_vec = df2$date,
  nrands = 200
)

dev.off()

