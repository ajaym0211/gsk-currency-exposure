install.packages("readxl")
install.packages("dplyr")
install.packages("lmtest")
install.packages("sandwich")
install.packages("car") 
install.packages("tseries")
install.packages("strucchange")


library(readxl)
library(dplyr)
library(lmtest)    
library(sandwich) 
library(car) 
library(tseries)
library(strucchange)

FDA_AM <- read.csv("/Users/Ajay/Library/CloudStorage/OneDrive-Queen\'sUniversityBelfast/Financial\ Data\ Analytics/FDA9008.csv") 

FDA_AM$Date_AM <- as.Date(FDA_AM$Dates, format = "%d-%m-%Y")
FDA_AM <- FDA_AM %>% arrange(Date_AM) 

summary(FDA_AM)

# GSK & FTSE
FDA_AM$rGSK_AM  <- c(NA, 100 * diff(log(FDA_AM$GSK_PX_LAST)))
FDA_AM$rFTSE_AM <- c(NA, 100 * diff(log(FDA_AM$FTSE_PX_LAST)))

# FX returns
FDA_AM$rGBPUSD_AM <- c(NA, 100 * diff(log(FDA_AM$GBPUSD_PX_LAST)))
FDA_AM$rGBPEUR_AM <- c(NA, 100 * diff(log(FDA_AM$GBPEUR_PX_LAST)))
FDA_AM$rGBPCNY_AM <- c(NA, 100 * diff(log(FDA_AM$GBPCNY_PX_LAST)))
FDA_AM$rGBPJPY_AM <- c(NA, 100 * diff(log(FDA_AM$GBPJPY_PX_LAST)))
FDA_AM$rGBPINR_AM <- c(NA, 100 * diff(log(FDA_AM$GBPINR_PX_LAST)))
FDA_AM$rGBPAUD_AM <- c(NA, 100 * diff(log(FDA_AM$GBPAUD_PX_LAST)))
FDA_AM$rGBPCAD_AM <- c(NA, 100 * diff(log(FDA_AM$GBPCAD_PX_LAST)))
FDA_AM$rGBPBRL_AM <- c(NA, 100 * diff(log(FDA_AM$GBPBRL_PX_LAST)))
FDA_AM$rGBPZAR_AM <- c(NA, 100 * diff(log(FDA_AM$GBPZAR_PX_LAST)))
FDA_AM$rGBPKRW_AM <- c(NA, 100 * diff(log(FDA_AM$GBPKRW_PX_LAST))) 

FDA_AM <- FDA_AM %>%
  mutate(
    rf_daily_AM = UK_RISK_FREE_RATE_PX_LAST / 252,
    exGSK_AM  = rGSK_AM  - rf_daily_AM,
    exFTSE_AM = rFTSE_AM - rf_daily_AM
  ) %>%
  na.omit()


fx_model_AM <- lm(
  exGSK_AM ~ exFTSE_AM +
    rGBPUSD_AM + rGBPEUR_AM + rGBPCNY_AM + rGBPJPY_AM +
    rGBPINR_AM + rGBPAUD_AM + rGBPCAD_AM + rGBPBRL_AM +
    rGBPZAR_AM + rGBPKRW_AM,
  data = FDA_AM
)

summary(fx_model_AM) 

#Breusch–Pagan Test (Heteroscedasticity)

bp_test_AM <- bptest(fx_model_AM)
bp_test_AM

# VIF Test (Multicollinearity)

vif_AM <- vif(fx_model_AM)
vif_AM


#Autocorrelation tests
# Durbin–Watson
# Breusch–Godfrey (higher-order autocorrelation)

dw_test_AM <- dwtest(fx_model_AM)
dw_test_AM

bg_test_AM <- bgtest(fx_model_AM, order = 5)  # 5 lags (you can change)
bg_test_AM


# Normality tests
# Shapiro–Wilk
# Jarque–Bera

resid_AM <- residuals(fx_model_AM)

shapiro_test_AM <- shapiro.test(resid_AM)     # better for smaller samples
shapiro_test_AM

jb_test_AM <- jarque.bera.test(resid_AM)
jb_test_AM


#RESET Test (Functional Form Test)

reset_AM <- resettest(fx_model_AM, power = 2:3)  # includes squared & cubed fitted values
reset_AM


#Robust Standard Errors (HC1)

robust_HC1_AM <- coeftest(fx_model_AM, vcov = vcovHC(fx_model_AM, type = "HC1"))
robust_HC1_AM


#Newey–West Standard Errors

nw_AM <- coeftest(fx_model_AM,
                  vcov = NeweyWest(fx_model_AM,
                                   lag = 5,       # number of lags (you can adjust)
                                   prewhite = FALSE,
                                   adjust = TRUE))
nw_AM


#Structural break (Chow test at 2020-01-01)

break_date_AM  <- as.Date("2020-01-01")
break_index_AM <- which(FDA_AM$Date_AM == break_date_AM)[1]

#Check if the date exists in the sample
break_index_AM

chow_test_AM <- sctest(fx_model_AM, type = "Chow", point = break_index_AM)
chow_test_AM


#BREAKPOINTS (Unknown break dates)

bp_model_AM <- breakpoints(
  exGSK_AM ~ exFTSE_AM +
    rGBPUSD_AM + rGBPEUR_AM + rGBPCNY_AM + rGBPJPY_AM +
    rGBPINR_AM + rGBPAUD_AM + rGBPCAD_AM + rGBPBRL_AM +
    rGBPZAR_AM + rGBPKRW_AM,
  data = FDA_AM
)

summary(bp_model_AM)
plot(bp_model_AM)           # number of breaks vs BIC
plot(fitted(bp_model_AM))   # optional: fitted values by regime


# Residual Diagnostic Plots
# 1. Histogram of residuals
# 2. Q-Q plot
# 3. Residuals vs Fitted
# 4. Residuals vs Market Return (exFTSE_AM)

par(mfrow = c(2, 2))

# 1) Histogram
hist(resid_AM,
     breaks = 30,
     main   = "Histogram of Residuals",
     xlab   = "Residuals")

# 2) Q-Q plot
qqnorm(resid_AM,
       main = "Q-Q Plot of Residuals")
qqline(resid_AM, col = "red")

# 3) Residuals vs Fitted
plot(fitted(fx_model_AM), resid_AM,
     xlab = "Fitted Values",
     ylab = "Residuals",
     main = "Residuals vs Fitted")
abline(h = 0, lty = 2)

# 4) Residuals vs Market Return
plot(FDA_AM$exFTSE_AM, resid_AM,
     xlab = "FTSE Excess Return",
     ylab = "Residuals",
     main = "Residuals vs FTSE Excess Return")
abline(h = 0, lty = 2)

par(mfrow = c(1, 1))  # reset layout


#Dummy Variable Model (Pre/Post-2020)

FDA_AM <- FDA_AM %>%
  mutate(
    post2020 = ifelse(Date_AM >= as.Date("2020-01-01"), 1, 0)
  )

dummy_model_AM <- lm(
  exGSK_AM ~ exFTSE_AM +
    rGBPUSD_AM + rGBPEUR_AM + rGBPCNY_AM + rGBPJPY_AM +
    rGBPINR_AM + rGBPAUD_AM + rGBPCAD_AM + rGBPBRL_AM +
    rGBPZAR_AM + rGBPKRW_AM +
    post2020,               # shift in intercept after 2020
  data = FDA_AM
)

summary(dummy_model_AM)

# (If your guide wants interaction terms, you could extend to:
# exGSK_AM ~ (exFTSE_AM + ... + rGBPKRW_AM) * post2020 )


#Recursive Estimation (Coefficient Stability)

rec_cusum_AM <- efp(
  exGSK_AM ~ exFTSE_AM +
    rGBPUSD_AM + rGBPEUR_AM + rGBPCNY_AM + rGBPJPY_AM +
    rGBPINR_AM + rGBPAUD_AM + rGBPCAD_AM + rGBPBRL_AM +
    rGBPZAR_AM + rGBPKRW_AM,
  data = FDA_AM,
  type = "Rec-CUSUM"
)

plot(rec_cusum_AM,
     main = "Recursive CUSUM Test – Coefficient Stability")





