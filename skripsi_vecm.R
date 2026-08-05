# Install dan load library yang dibutuhkan
{
library(dplyr)
library(readxl)
library(lubridate)
library(vars)
library(urca)
library(tseries)
library(strucchange)
library(ggplot2)
library(dplyr)
library(zoo)
library(forecast)
library(lmtest)
library(readr)
library(remotes)
library(COINT)
library(tsDyn)
library(zoo)
library(cointReg)
library(highcharter)
library(tidyverse)
library(xts)
library(mbreaks)
}
# ============================================================
# LANGKAH 1: Load data dari Excel
# Sesuaikan nama file dan sheet sesuai file kamu
# ============================================================
Confused <- read_excel("D:/College/SKRIPSI/Confused.xlsx", 
                       sheet = "UjiCoba3")
View(Confused)

#--- 4. Statistika Deskriptif ---
emas <- Confused$GOLD
minyak <- Confused$BRENT
ihsg <- Confused$IHSG
tsemas<- ts(emas)
tsminyak<-ts(minyak)
tsihsg <-ts(ihsg)

highchart(type = "stock") %>%
  hc_title(text = "Harga Emas Dunia (XAU/USD)") %>%
  hc_add_series(data_xts_Emas, name = "USD/Troy oz", type = "line") %>%
  hc_colors(c("#FFD700"))

highchart(type = "stock") %>%
  hc_title(text = "Harga Minyak WTI") %>%
  hc_add_series(data_xts_Minyak, name = "USD/Barrel", type = "line") %>%
  hc_colors(c("#1E90FF"))

#--- 5. Stasioneritas ---
BoxCox.lambda(tsemas)
BoxCox.lambda(tsminyak)
BoxCox.lambda(tsihsg)
transihsg <- log(tsihsg)
transemas <- log(tsemas)

BoxCox.lambda(transihsg)
boxcox(transihsg~1)
BoxCox.lambda(transemas)
tremas <- 1/transemas
BoxCox.lambda(tremas)

adf.test(tremas,k=1)
adf.test(tsminyak,k=1)
adf.test(transihsg,k=1)

diffemas <- diff(tremas)
diffminyak <- diff(tsminyak)
diffihsg <- diff(transihsg)

adf.test(diffemas,k=1)
adf.test(diffminyak,k=1)
adf.test(diffihsg,k=1)

setuji <- data.frame(diffemas,diffminyak)

supF <- dotest('diffemas', 'diffminyak', data = setuji,m=1,prewhit=1)
print(supF)
supF$cv_supF
supF$cv_Dmax
supF$UDmax
sequence <- doseqtests('diffemas', 'diffminyak', data = setuji,m=5,prewhit=1)
sequence

bp <- breakpoints(diffemas~diffminyak,breaks = 5,h=0.15)

summary(bp)

#cadangan
{
fs_emas <- Fstats(emastest ~ minyaktest, from = 0.15, to = 0.85)
sctest(emastest~1, type = "Chow")

cat("\n=== 2. Structural Break Test: minyaktest (individual) ===\n")
fs_minyak <- Fstats(minyaktest ~ 1, from = 0.15, to = 0.85)
sctest(fs_minyak, type = "supF")

bpemas <- breakpoints(tsemas~tsminyak)
summary(bpemas)
plot(bpemas)
breakpoints(bpemas)

fm0 <- lm(tsemas ~ tsminyak)
fm1 <- lm(tsemas ~ breakfactor(bpemas, breaks = 2))
plot(tsemas)
lines(ts(fitted(fm0)),col="red")
lines(ts(fitted(fm1)),col="darkblue")
lines(bpemas)
ciemas <- confint(bpemas)
ciemas
lines(ciemas)

bpminyak <- breakpoints(tsminyak~1)
summary(bpminyak)
plot(bpminyak)
breakpoints(bpminyak)

h0 <- lm(tsminyak ~ 1)
h1 <- lm(tsminyak ~ breakfactor(bpminyak, breaks = 5))
plot(tsminyak)
lines(ts(fitted(h0)),col="red")
lines(ts(fitted(h1)),col="darkblue")
lines(bpminyak)
ciminyak <- confint(bpminyak)
ciminyak
lines(ciminyak)

bpihsg <- breakpoints(tsihsg~1)
summary(bpihsg)
plot(bpihsg)
breakpoints(bpihsg)

hm0 <- lm(tsihsg ~ 1)
hm1 <- lm(tsihsg ~ breakfactor(bpihsg, breaks = 4))
plot(tsihsg)
lines(ts(fitted(hm0)),col="red")
lines(ts(fitted(hm1)),col="darkblue")
lines(bpihsg)
ciihsg <- confint(bpihsg)
ciihsg
lines(ciihsg)
}

datauji <- data.frame(tsemas,tsminyak)

lag_select <- VARselect(datauji, lag.max = 7, type = "const")
cat("Kriteria pemilihan lag:\n")
print(lag_select$selection)
print(lag_select$criteria)
lag_optimal <- lag_select$selection["AIC(n)"]  # Gunakan AIC
cat("\n→ Lag optimal (AIC):", lag_optimal, "\n")

# ============================================================
# LANGKAH 4: UJI KOINTEGRASI JOHANSEN
# ============================================================
cat("\n============================================================\n")
cat("LANGKAH 4: UJI KOINTEGRASI JOHANSEN\n")
cat("H0: Tidak ada kointegrasi (r = 0)\n")
cat("Tolak H0 jika test statistic > critical value\n")
cat("============================================================\n\n")

# Uji trace
johansen_trace <- ca.jo(setuji, 
                        type  = "trace",    
                        ecdet = "const",    
                        K     = 3,
)

cat("--- UJI TRACE ---\n")
print(summary(johansen_trace))

# Uji eigenvalue
johansen_eigen <- ca.jo(setuji, 
                        type  = "eigen",    # Uji max eigenvalue
                        ecdet = "const",
                        K     = 3,
                        spec  = "longrun")

cat("\n--- UJI MAX EIGENVALUE ---\n")
print(summary(johansen_eigen))


# ============================================================
# kausalitas granger
# ============================================================
ujigranger <- VAR(setuji, p = 3, type = "const")
print(causality(ujigranger,"diffemas"))
print(causality(ujigranger,"diffminyak"))

granger2 <- VAR(datauji, p = 3, type = "const")
print(causality(granger2,"tsemas"))
print(causality(granger2,"tsminyak"))

modelVECM <- cajorls(johansen_trace, r = 1)
summary(modelVECM$rlm)


vecmx_model <- VECM(
  data       = datauji,   # endogenous variables (matrix/df)
  lag        = 5,                       # lags in differences (ECM lags)
  r          = 1,                       # cointegration rank
  include    = "const",                 # "none", "const", "trend", "both"
  exogen     = sbreak, # exogenous variable(s)
  estim      = "ML"                   # "2OLS" or "ML"
)
summary(vecmx_model)
vecmx_model$

ujiport <- serial.test(VAR(data_diff, p = 5, type = "const"),lags.pt = 6, type = "PT.adjusted")
ujiport

# Setelah estimasi VAR
library(vars)
model_var <- VAR(data, p = 2, type = "const")

# Portmanteau test
serial.test(model_var, lags.pt = 10, type = "PT.asymptotic")  # Box-Pierce
serial.test(model_var, lags.pt = 10, type = "PT.adjusted")    # Ljung-Box

serial.test(modelVECM, lags.bg = 5, type = "BG")
arch.test(model_vecm, lags.multi = 5, multivariate.only = TRUE)

variabel <- c("Harga_Emas", "Harga_Brent", "Harga_IHSG", "Harga_ER")
granger_results <- data.frame()

for (y in variabel) {
  for (x in variabel) {
    if (x != y) {
      gc_test <- causality(model_final, cause = x)$Granger
      granger_results <- rbind(granger_results, data.frame(
        Cause    = x,
        Effect   = y,
        F_stat   = round(gc_test$statistic, 4),
        p_value  = round(gc_test$p.value, 4),
        Sig      = ifelse(gc_test$p.value < 0.01,  "*** (1%)",
                          ifelse(gc_test$p.value < 0.05,  "**  (5%)",
                                 ifelse(gc_test$p.value < 0.10,  "*   (10%)", 
                                        "Tidak Signifikan")))
      ))
    }
  }
}

print(granger_results)

# Visualisasi Granger
cat("\n=== RINGKASAN KAUSALITAS ===\n")
sig_granger <- granger_results %>% filter(p_value < 0.05)
if (nrow(sig_granger) > 0) {
  for (i in 1:nrow(sig_granger)) {
    cat("✓", sig_granger$Cause[i], "→ menyebabkan →", sig_granger$Effect[i],
        "(p =", sig_granger$p_value[i], ")\n")
  }
} else {
  cat("Tidak ada hubungan kausalitas yang signifikan\n")
}
