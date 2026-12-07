# Library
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

# Load Data
Confused <- read_excel("D:/College/SKRIPSI/Confused.xlsx", 
                       sheet = "UjiCoba3")
View(Confused)

# Statistika Deskriptif
emas <- Confused$`XAU/USD`[c(1:148)]
minyak <- Confused$`Global Price BRENT FRED`[c(1:148)]
tanggal<-as.Date(Confused$Tanggal[c(1:148)])
tsemas<- ts(emas)
tsminyak<-ts(minyak)

data_xts_Emas <- xts(emas, order.by = tanggal)
data_xts_Minyak <- xts(minyak, order.by = tanggal)

highchart(type = "stock") %>%
  hc_title(text = "Harga Emas Dunia") %>%
  hc_add_series(data_xts_Emas, name = "USD/Troy Oz", type = "line") %>%
  hc_colors(c("#FFD700"))


highchart(type = "stock") %>%
  hc_title(text = "Harga Minyak BRENT") %>%
  hc_add_series(data_xts_Minyak, name = "USD/Barrel", type = "line") %>%
  hc_colors(c("#1E90FF"))

# Deteksi Titik Break
{
datauji <- data.frame(tsemas,tsminyak)
supF <- dotest('tsemas', 'tsminyak', data = datauji,m=5,prewhit = 0)
print(supF)
Fm <- 394.672
cv <- c(11.47, 9.75, 8.36,7.19,5.85)    
WDmax <- max((cv[1] / cv) * Fm)
print(WDmax)
sequence <- doseqtests('tsemas', 'tsminyak', data = datauji,m=5,prewhit=0)
print(sequence)

bp <- breakpoints(tsemas~tsminyak,breaks = 5,h=0.15)
summary(bp)

supF2 <- dotest('tsminyak', 'tsemas', data = datauji,m=5,prewhit = 0,eps1 = 0.15)
print(supF2)
Fm <- 60.076
cv <- c(11.47, 9.75, 8.36,7.19,5.85)    
WDmax <- max((cv[1] / cv) * Fm)
print(WDmax)
sequence2 <- doseqtests('tsminyak', 'tsemas', data = datauji,m=5,prewhit=0)
sequence2
bp2 <- breakpoints(tsminyak~tsemas,breaks = 3,h=0.15)
summary(bp2)
}

#cadangan break
{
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
  
  bpminyak <- breakpoints(tsminyak~tsemas)
  summary(bpminyak)
  plot(bpminyak)
  breakpoints(bpminyak)
  
  h0 <- lm(tsminyak ~ tsemas)
  h1 <- lm(tsminyak ~ breakfactor(bpminyak, breaks = 5))
  plot(tsminyak)
  lines(ts(fitted(h0)),col="red")
  lines(ts(fitted(h1)),col="darkblue")
  lines(bpemas)
  ciminyak <- confint(bpminyak)
  ciminyak
  lines(ciminyak)
}
{ fs_emas <- Fstats(tsemas ~ tsminyak, from = 0.15, to = 0.85)
  sctest(tsemas~1, type = "Chow")
  
  cat("\n=== 2. Structural Break Test: tsminyak (individual) ===\n")
  fs_minyak <- Fstats(tsminyak ~ 1, from = 0.15, to = 0.85)
  sctest(fs_minyak, type = "supF")
  }

# Stasioneritas
{
  BoxCox.lambda(tsemas)
  BoxCox.lambda(tsminyak)

  transemas <- log(tsemas)
  BoxCox.lambda(transemas)
  tremas <- 1/transemas
  BoxCox.lambda(tremas)
  
  adf.test(tremas,k=1)
}
{
  adf.test(tsemas,k=0)
  adf.test(tsminyak,k=0)
  diffemas <- diff(tsemas)
  diffminyak <- diff(tsminyak)
  adf.test(diffemas,k=0)
  adf.test(diffminyak,k=0)
}
setuji <- data.frame(diffemas,diffminyak)
{
  supF3 <- dotest('diffemas', 'diffminyak', data = setuji,m=5,prewhit = 0)
  print(supF3)
  Fm3 <- 17.153
  cv3 <- c(11.47, 9.75, 8.36,7.19,5.85)    
  WDmax3 <- max((cv3[1] / cv3) * Fm3)
  print(WDmax3)
  sequence3 <- doseqtests('diffemas', 'diffminyak', data = setuji,m=5,prewhit=0)
  print(sequence3)
  
  bp3 <- breakpoints(diffemas~diffminyak,breaks = 5,h=0.15)
  summary(bp3)
  
  supF4 <- dotest('diffminyak', 'diffemas', data = setuji,m=5,prewhit = 0)
  print(supF4)
  Fm <- 17.357
  cv <- c(11.47, 9.75, 8.36,7.19,5.85)    
  WDmax <- max((cv[1] / cv) * Fm)
  print(WDmax)
  sequence4 <- doseqtests('diffminyak', 'diffemas', data = setuji,m=5,prewhit=0)
  sequence4
  
  bp4 <- breakpoints(diffminyak~diffemas,breaks = 5,h=0.15)
  summary(bp4)
}


lag_select <- VARselect(datauji, lag.max = 7, type = "const")
print(lag_select$selection)
print(lag_select$criteria)
lag_optimal <- lag_select$selection["AIC(n)"]  
lag_optimal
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
                        K     = 2,
                        spec  = "longrun")

cat("\n--- UJI MAX EIGENVALUE ---\n")
print(summary(johansen_eigen))


# ============================================================
# kausalitas granger
# ============================================================
ujigranger <- VAR(setuji, p = 3, type = "const")
print(causality(ujigranger,"diffemas"))
print(causality(ujigranger,"diffminyak"))

vecm_model <- VECM(
  data       = setuji,   
  lag        = 3,         
  r          = 1,         
  include    = "const",   
  estim      = "ML"    
)
summary(vecm_model)

vecm_lev<-vec2var(johansen_trace)

sisaan <- residuals(vecm_model)
  
  
ujiport <- serial.test(VAR(sisaan, p = 3, type = "const"),
                       lags.pt = 16, type = "PT.adjusted")
ujiport

JB <- normality.test(vecm_lev)
JB 

# Sub sampel model
emas_sub1 <- ts(tsemas[c(1:72)]) ; plot(emas_sub1)
emas_sub2 <- ts(tsemas[c(73:125)]) ; plot(emas_sub2)
emas_sub3 <- ts(tsemas[c(126:148)]) ; plot(emas_sub3)

minyak_sub1 <- ts(tsminyak[c(1:72)]) ; plot(minyak_sub1)
minyak_sub2 <- ts(tsminyak[c(73:125)]) ; plot(minyak_sub2)
minyak_sub3 <- ts(tsminyak[c(126:148)]) ; plot(minyak_sub3)

#Sub sampel 1
adf.test(emas_sub1,k=1)
adf.test(minyak_sub1,k=1)
emas_d1 <- diff(emas_sub1)
minyak_d1 <-diff(minyak_sub1)
adf.test(emas_d1,k=1)
adf.test(minyak_d1,k=1)

subsampel1<-data.frame(emas_d1,minyak_d1)

VARselect(subsampel1, lag.max = 7, type = "const")

johan_sub1 <- ca.jo(subsampel1, 
                        type  = "trace",    
                        ecdet = "const",    
                        K     = 5,
)
print(summary(johan_sub1))

granger_sub1 <- VAR(subsampel1, p = 5, type = "const")
print(causality(granger_sub1,"emas_d1"))
print(causality(granger_sub1,"minyak_d1"))

vecm_sub1 <- VECM(
  data       = subsampel1,   
  lag        = 5,         
  r          = 1,         
  include    = "const",   
  estim      = "ML"    
)
summary(vecm_sub1)
vecm_lev_sub1<-vec2var(johan_sub1)
sisaan_sub1 <- residuals(vecm_sub1)

port_sub1 <- serial.test(VAR(sisaan_sub1, p = 5, type = "const"),
                       lags.pt = 16, type = "PT.adjusted")
port_sub1

JB_sub1 <- normality.test(vecm_lev_sub1)
JB_sub1 

#sub sampel 2
adf.test(emas_sub2,k=1)
adf.test(minyak_sub2,k=1)
d_emas2 <- diff(emas_sub2)
d_minyak2 <-diff(minyak_sub2)
adf.test(d_emas2,k=1)
adf.test(d_minyak2,k=1)

subsampel2<-data.frame(d_emas2,d_minyak2)

VARselect(subsampel2, lag.max = 7, type = "const")

johan_sub2 <- ca.jo(subsampel2, 
                    type  = "trace",    
                    ecdet = "const",    
                    K     = 5,
)

print(summary(johan_sub2))

granger_sub2 <- VAR(subsampel2, p = 5, type = "const")
print(causality(granger_sub2,"d_emas2"))
print(causality(granger_sub2,"d_minyak2"))

vecm_sub2 <- VECM(
  data       = subsampel2,   
  lag        = 5,         
  r          = 1,         
  include    = "const",   
  estim      = "ML"    
)
summary(vecm_sub2)
vecm_lev_sub2<-vec2var(johan_sub2)
sisaan_sub2 <- residuals(vecm_sub2)

port_sub2 <- serial.test(VAR(sisaan_sub2, p = 2, type = "const"),
                         lags.pt = 16, type = "PT.adjusted")
port_sub2

JB_sub2 <- normality.test(vecm_lev_sub2)
JB_sub2 

#sub sampel 3
adf.test(emas_sub3,k=1)
adf.test(minyak_sub3,k=1)
d_emas3 <- diff(emas_sub3)
d_minyak3 <-diff(minyak_sub3)
adf.test(d_emas3,k=1)
adf.test(d_minyak3,k=1)
d2_minyak3 <-diff(minyak_sub3)
adf.test(d2_minyak3)

subsampel3<-data.frame(d_emas3,d_minyak3)

VARselect(subsampel3, lag.max = 7, type = "const")

johan_sub3 <- ca.jo(subsampel3, 
                    type  = "trace",    
                    ecdet = "const",    
                    K     = 2,
)

print(summary(johan_sub3))

granger_sub3 <- VAR(subsampel3, p = 2, type = "const")
print(causality(granger_sub3,"d_emas3"))
print(causality(granger_sub3,"d_minyak3"))

vecm_sub3 <- VECM(
  data       = subsampel3,   
  lag        = 2,         
  r          = 1,         
  include    = "const",   
  estim      = "ML"    
)
summary(vecm_sub3)
vecm_lev_sub3<-vec2var(johan_sub3)
sisaan_sub3 <- residuals(vecm_sub3)

port_sub3 <- serial.test(VAR(sisaan_sub3, p = 2, type = "const"),
                         lags.pt = 16, type = "PT.adjusted")
port_sub3

JB_sub3 <- normality.test(vecm_lev_sub3)
JB_sub3 
