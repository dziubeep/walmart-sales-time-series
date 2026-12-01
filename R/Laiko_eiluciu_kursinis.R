library(forecast)
library(tseries)
library(lmtest)
library(seasonal)
# DUOMENU PARUOSIMAS
# Skriptas paleidziamas is repozitorijos saknies (pvz. Rscript R/Laiko_eiluciu_kursinis.R).
# Duomenis (sales_train_evaluation.csv ir calendar.csv) atsisiuskite is Kaggle M5 konkurso
# ir idekite i aplanka data/ (zr. README.md).
rezultatu_dir <- "results"
dir.create(rezultatu_dir, showWarnings = FALSE)
sales <- read.csv("data/sales_train_evaluation.csv", sep = ",", header = TRUE)
calendar <- read.csv("data/calendar.csv", sep = ",", header = TRUE)

# agreguojame pardavimus kiekvienai dienai
daily_sales <- colSums(sales[, 7:ncol(sales)], na.rm = TRUE)
daily_sales_df <- data.frame(d = names(daily_sales), total_sales = as.numeric(daily_sales))

# prijungiame kalendoriu, kad gautume metus ir menesius
tmp <- merge(daily_sales_df, calendar[, c("d", "year", "month")], by = "d")
monthly_sales_df <- aggregate(total_sales ~ year + month, data = tmp, sum)
monthly_sales_df <- monthly_sales_df[order(monthly_sales_df$year, monthly_sales_df$month), ]

# Pasaliname nepilnus men (2011-01 ir 2016-05)
monthly_sales_df <- subset(monthly_sales_df, !(year == 2011 & month == 1) & !(year == 2016 & month == 5))
monthly_sales_df
# sukuriame laiko eilute ir jos logaritmuota versija
y_ts <- ts(monthly_sales_df$total_sales, start = c(2011, 2), frequency = 12)
ly_ts <- log(y_ts)
plot(y_ts)

# 1 grafikas. Pradinė ir logaritmuota eilutė 
png(file.path(rezultatu_dir, "01_Pradiniai_Duomenys.png"), width = 800, height = 600, res = 100)
par(mfrow=c(2,1))
plot(y_ts, type = "l", col = "blue", main = "Mėnesiniai pardavimai (Pradinė eilutė)", ylab = "Kiekis")
plot(ly_ts, type = "l", col = "red", main = "Logaritmuoti mėnesiniai pardavimai", ylab = "Log(Kiekis)")
par(mfrow=c(1,1))
dev.off()

# issiskirianciu tasku tikrinimas (t=22)
t <- seq_along(y_ts)
o <- ifelse(t == 22, 1, 0)
isskirtis_testas <- lm(y_ts ~ t + I(t^2) + I(t^3) + o)
summary(isskirtis_testas)
# Isvada: 
# Ivertinus kubinį augimo trenda, kintamasis o tampa statistiskai nereiksmingas (p > 0.05)

# MODELIS 1: Adityvus modelis

t <- seq_along(y_ts)
model_1_trend <- lm(y_ts ~ t + I(t^2) + I(t^3))
summary(model_1_trend)

trendas_1 <- fitted(model_1_trend)
trendas_1_ts <- ts(trendas_1, start = start(y_ts), frequency = frequency(y_ts))

model_1_betrend <- y_ts - trendas_1_ts
# 2 grafikas. 1 modelio trendas 
png(file.path(rezultatu_dir, "02_Mod1_trendas.png"), width = 800, height = 500, res = 100)
plot(y_ts, type = "l", main = "1-ojo modelio trendas")
lines(trendas_1_ts, col = "blue", lwd = 2)
dev.off()

# 3 grafikas. 1 modelis be trendo
png(file.path(rezultatu_dir, "03_Mod1_Betrendo.png"), width = 800, height = 500, res = 100)
plot(model_1_betrend, main="Eilutė pašalinus trendą")
dev.off()

# sezonine komponente
n <- length(y_ts)
p <- 12
s <- factor(rep(1:p, length.out = n))
P <- model.matrix(model_1_betrend ~ 0 + s)
P <- data.frame(model_1_betrend, P)

model_1_sez <- lm(model_1_betrend ~ 0 + ., data = P)
summary(model_1_sez)
sez1 <- fitted(model_1_sez)
ts.plot(sez1)
model_1_be_sez <- model_1_betrend - sez1

# 4 grafikas. 1 modelio sezoniskumas
png(file.path(rezultatu_dir, "04_Mod1_Sezoniskumas.png"), width = 800, height = 500, res = 100)
ts.plot(model_1_be_sez, model_1_betrend, col = c("black", "blue"), main="Laiko eilutės sezoniškumas", type = "l")
legend("topright", legend = c("Eilutė be sezono", "Eilutė su sezonu"), col=c("black", "blue"), lty=1)
dev.off()

# Stacionarumas, ACF ir PACF (liekanoms)
adf.test(model_1_be_sez) # isvada: stacionari

# 5 grafikas. 1 modelio ACF ir PACF
png(file.path(rezultatu_dir, "05_Mod1_ACF_PACF.png"), width = 800, height = 400, res = 100)
par(mfrow = c(1, 2))
acf(model_1_be_sez)
pacf(model_1_be_sez)
par(mfrow = c(1, 1))
dev.off()

# Is ACF ir PACF grafiku buvo nustatytas AR(1,0) modelis
mod1_arma <- arma(model_1_be_sez, order = c(1,0))
summary(mod1_arma)

# modelis tinkamas. sudarome modelio lygti:
# X_t = -1376.4256 + 0.3847*X_t-1 + e_t

# Istraukiame ARMA liekanas be NA 
e1_ar1 <- na.omit(mod1_arma$residuals)
e1_ar1
# 6 grafikas. 1 modelio liekanų ACF
png(file.path(rezultatu_dir, "06_Mod1_liekanu_ACF.png"), width = 800, height = 500, res = 100)
acf(e1_ar1, main="ARMA(1,0) liekanų ACF")
dev.off()

shapiro.test(e1_ar1)
Box.test(e1_ar1, type = "Ljung-Box", lag = 12)

# auto.arima patikrinimui
# mod1_auto_arima <- auto.arima(model_1_be_sez)
# summary(mod1_auto_arima)

# e1_auto_arima <- residuals(mod1_auto_arima)
# acf(e1_auto_arima, main="auto.arima liekanų ACF")
# shapiro.test(e1_auto_arima)
# Box.test(e1_auto_arima, type = "Ljung-Box", lag = 12)

# modelio pritaikytos reikšmės ir MAPE
fit1_random_arma <- as.numeric(model_1_be_sez - mod1_arma$residuals)
fit1_arma <- as.numeric(fitted(model_1_trend)) + as.numeric(fitted(model_1_sez)) + fit1_random_arma
na_val <- !is.na(fit1_arma)
MAPE_mod1 <- mean(abs((as.numeric(y_ts)[na_val] - as.numeric(fit1_arma)[na_val]) / as.numeric(y_ts)[na_val])) * 100
MAPE_mod1

#  MAPE AUTO.ARIMA modeliui
# fit1_random_auto <- fitted(mod1_auto_arima)
# fit1_auto <- fitted(model_1_trend) + fitted(model_1_sez) + fit1_random_auto

# MAPE_mod1_auto <- mean(abs((as.numeric(y_ts) - as.numeric(fit1_auto)) / as.numeric(y_ts))) * 100
# MAPE_mod1_auto

# MODELIS 2: BOX-JENKINS
adf.test(y_ts)

# Atliekame pirmaji diferencijavima (sezonini)
y_ts_temp1 <- diff(y_ts, lag = 12, differences = 1)

# Atliekame antraji diferencijavima (paprastaji)
y_ts_diff <- diff(y_ts_temp1, differences = 1) #galutine diferencijuota eilute
adf.test(y_ts_diff)

# 7 grafikas. 2 modelio diferencijuotos eilutės ACF ir PACF
png(file.path(rezultatu_dir, "07_Mod2_dif_ACF_PACF.png"), width = 800, height = 400, res = 100)
par(mfrow = c(1, 2))
acf(y_ts_diff)
pacf(y_ts_diff)
par(mfrow = c(1, 1))
dev.off()

mod2_arima4 <- Arima(y_ts, order = c(0, 1, 4), seasonal = c(0, 1, 0), include.mean = FALSE)
summary(mod2_arima4)
# MA(4)
# modelis tinkamas. sudarome modelio lygti:
# X_t' = e_t-0.3296*e_t-1 + 0.1925*e_t-2 + 0.4720*e_t-3 - 0.4270*e_t-4
e2_ma4 <- na.omit(mod2_arima4$residuals)
# Istraukiame liekanas ir tinkamas (fitted) reiksmes
fit2_arma_final <- fitted(mod2_arima4) 

# 8 grafikas. 2 modelio liekanų ACF
png(file.path(rezultatu_dir, "08_Mod2_Liekanu_ACF.png"), width = 800, height = 500, res = 100)
acf(e2_ma4, main="Arima(0,1,4) liekanų ACF")
dev.off()

shapiro.test(e2_ma4)
Box.test(e2_ma4, type = "Ljung-Box", lag = 12)
# sis ARMA(0,4) modelis, pritaikytas diferencijuotai laiko eilutei, tenkina visas pagrindines Box-Jenkins diagnostikos prielaidas
# MAPE skaiciavimas 
na_val2 <- !is.na(fit2_arma_final)
MAPE_mod2 <- mean(abs((as.numeric(y_ts)[na_val2] - as.numeric(fit2_arma_final)[na_val2]) / as.numeric(y_ts)[na_val2])) * 100
MAPE_mod2

# AUTO.ARIMA modelis
# mod2_auto_arima <- auto.arima(y_ts_diff)
# summary(mod2_auto_arima)
# e2_auto_arima <- residuals(mod2_auto_arima)
# fit2_auto_final <- fitted(mod2_auto_arima)

# acf(e2_auto_arima)
# shapiro.test(e2_auto_arima)
# Box.test(e2_auto_arima, type = "Ljung-Box", lag = 12)
# MAPE skaičiavimas ARIMA modeliui
# na_val2_auto <- !is.na(fit2_arma_final)
# MAPE_mod2_auto <- mean(abs((as.numeric(y_ts)[na_val2_auto] - as.numeric(fit2_auto_final)[na_val2_auto]) / as.numeric(y_ts)[na_val2_auto])) * 100
# MAPE_mod2_auto


# MODELIS 3: Multipilaktyvus
t_log <- seq_along(ly_ts)
model_3_trend <- lm(ly_ts ~ t_log + I(t_log^2) + I(t_log^3))
summary(model_3_trend)
trendas_3 <- fitted(model_3_trend)
trendas_3_ts <- ts(trendas_3, start = start(ly_ts), frequency = frequency(ly_ts))

# 9 grafikas. 3 modelio trendas
png(file.path(rezultatu_dir, "09_Mod3_Trendas_log.png"), width = 800, height = 500, res = 100)
plot(ly_ts, type = "l", main = "Modelis 3: Trendo ivertinimas (log)")
lines(trendas_3_ts, col = "red", lwd = 2)
dev.off()

model_3_betrend <- ly_ts - trendas_3

# 10 grafikas. 3 modelis be trendo
png(file.path(rezultatu_dir, "10_Mod3_Betrendo_log.png"), width = 800, height = 500, res = 100)
plot(model_3_betrend, main="Logaritmuota eilutė pašalinus trendą")
dev.off()

n_log <- length(ly_ts)
s_log <- factor(rep(1:12, length.out = n_log))
P_log <- model.matrix(model_3_betrend ~ 0 + s_log)
P_log <- data.frame(model_3_betrend, P_log)
model_3_seas <- lm(model_3_betrend ~ 0 + ., data = P_log)
summary(model_3_seas)
sez_3 <- fitted(model_3_seas)
model_3_resid <- model_3_betrend - sez_3

# 11 grafikas. 3 modelio liekanos
png(file.path(rezultatu_dir, "11_Mod3_liekanos.png"), width = 800, height = 500, res = 100)
ts.plot(model_3_resid, model_3_betrend, col = c("black", "blue"), main="Laiko eilutės sezoniškumas", type = "l")
legend("topright", legend = c("Eilutė be sezono", "Eilutė su sezonu"), col=c("black", "blue"), lty=1)
dev.off()

adf.test(model_3_resid)

# 12 grafikas. 3 modelio ACF ir PACF
png(file.path(rezultatu_dir, "12_Mod3_ACF_PACF.png"), width = 800, height = 400, res = 100)
par(mfrow = c(1, 2))
acf(model_3_resid)
pacf(model_3_resid)
par(mfrow = c(1, 1))
dev.off()

mod3_ar1 <- arma(model_3_resid, order = c(4,0))
summary(mod3_ar1)
# modelio lygtis
# X_t = -0.0001742 + 0.3587*X_t-1 + 0.0129*X_t-2 + 0.3507*X_t-3 - 0.3838*X_t-4+ e_t
e3_ar1 <- na.omit(mod3_ar1$residuals)

# 13 grafikas. 3 modelio liekanų ACF
png(file.path(rezultatu_dir, "13_Mod3_liekanu_ACF.png"), width = 800, height = 500, res = 100)
acf(e3_ar1, main="Mod3 ARMA(4,0) liekanų ACF")
dev.off()

shapiro.test(e3_ar1)
Box.test(e3_ar1, type = "Ljung-Box", lag = 12)
# Auto.arima
# mod3_auto_arima <- auto.arima(model_3_resid)
# summary(mod3_auto_arima)
# e3_auto_arima <- residuals(mod3_auto_arima)
# acf(e3_auto_arima)
# shapiro.test(e3_auto_arima)
# Box.test(e3_auto_arima, type = "Ljung-Box", lag = 12)

# MAPE skaiciavimas ARMA ir AUTO.ARIMA modeliams
# arma
fit3_random_arma <- as.numeric(model_3_resid - mod3_ar1$residuals)
fit3_log_scale <- trendas_3 + sez_3 + fit3_random_arma
# Naudojame exp() funkciją, kad logaritmuota eilute paverstume atgal i originalia
fit3_original_scale <- exp(fit3_log_scale)

na_val3 <- !is.na(fit3_original_scale)
MAPE_mod3 <- mean(abs((as.numeric(y_ts)[na_val3] - as.numeric(fit3_original_scale)[na_val3]) / as.numeric(y_ts)[na_val3])) * 100
MAPE_mod3

# AUTO.ARIMA
# fit3_random_auto <- fitted(mod3_auto_arima)
# fit3_auto_log_scale <- trendas_3 + sez_3 + fit3_random_auto
# fit3_auto_original_scale <- exp(fit3_auto_log_scale)
# na_val3_auto <- !is.na(fit3_auto_original_scale)
# MAPE_mod3_auto <- mean(abs((as.numeric(y_ts)[na_val3_auto] - as.numeric(fit3_auto_original_scale)[na_val3_auto]) / as.numeric(y_ts)[na_val3_auto])) * 100
# MAPE_mod3_auto

# MODELIS 4: Multiplikatyvus BOX-JENKINS
adf.test(ly_ts)

# pirmasis diferencijavimas (sezoninis)
ly_ts_temp1_ <- diff(ly_ts, lag = 12, differences = 1)

# antrasis diferencijavimas 
ly_ts_diff<- diff(ly_ts_temp1_, differences = 1) #galutine diferencijuota eilute
adf.test(ly_ts_diff)

# 14 grafikas. 4 modelio diferencijuotos log ACF ir PACF
png(file.path(rezultatu_dir, "14_Mod4_dif_Log_ACF_PACF.png"), width = 800, height = 400, res = 100)
par(mfrow = c(1, 2))
acf(ly_ts_diff)
pacf(ly_ts_diff)
par(mfrow = c(1, 1))
dev.off()

mod4_arima <- Arima(ly_ts, order = c(0, 1, 4), seasonal = list(order = c(0, 1, 0), period = 12), include.mean = FALSE)
summary(mod4_arima)

# modelio lygtis
# X'_t = -0.3146*e_t-1 + 0.2169*e_t-2 + 0.4459*e_t-3 - 0.3940*e_t-4 + e_t
e4_ma4 <- na.omit(mod4_arima$residuals)

# 15 grafikas. 4 modelio liekanų ACF
png(file.path(rezultatu_dir, "15_Mod4_liekanu_ACF.png"), width = 800, height = 500, res = 100)
acf(e4_ma4, main="Mod4 Arima(0,1,4) liekanų ACF")
dev.off()

shapiro.test(e4_ma4)
Box.test(e4_ma4, type = "Ljung-Box", lag = 12)
# Auto.arima
# mod4_auto_arima <- auto.arima(ly_ts)
# summary(mod4_auto_arima)
# e4_auto_arima <- residuals(mod4_auto_arima)
# acf(e4_auto_arima)
# shapiro.test(e4_auto_arima)
# Box.test(e4_auto_arima, type = "Ljung-Box", lag = 12)

# MAPE skaiciavimas
# Arima
fit4_log <- fitted(mod4_arima)
fit4_original <- exp(fit4_log)
# Skaičiuojame MAPE su pradine eilute (y_ts)
na_val4 <- !is.na(fit4_original)
MAPE_mod4 <- mean(abs((as.numeric(y_ts)[na_val4] - as.numeric(fit4_original)[na_val4]) / as.numeric(y_ts)[na_val4])) * 100
MAPE_mod4

# AUTO.ARIMA
# mod4_auto <- auto.arima(ly_ts)
# summary(mod4_auto)
# fit4_auto_log <- fitted(mod4_auto)
# Graziname i originalia skale
# fit4_auto <- exp(fit4_auto_log)
# Skaičiuojame MAPE
# na_val4_auto <- !is.na(fit4_auto)
# MAPE_mod4_auto <- mean(abs((as.numeric(y_ts)[na_val4_auto] - as.numeric(fit4_auto)[na_val4_auto]) / as.numeric(y_ts)[na_val4_auto])) * 100
# MAPE_mod4_auto


# MODELIS 5: ARIMA-X13
mod5_x13 <- seas(y_ts)
summary(mod5_x13)
if (interactive()) view(mod5_x13) # interaktyvi X-13 perziura (tik RStudio / R konsoleje)

e5_x13 <- residuals(mod5_x13)

# 16 Ggrafikas. 5 modelio liekanų ACF
png(file.path(rezultatu_dir, "16_Mod5_X13_liekanu_ACF.png"), width = 800, height = 500, res = 100)
acf(e5_x13, main="ARIMA-X13 liekanų ACF")
dev.off()

shapiro.test(e5_x13)
Box.test(e5_x13, type = "Ljung-Box", lag = 12)
MAPE_mod5_x13 <- mean(abs(e5_x13 / y_ts), na.rm = TRUE) * 100
AIC_mod5_x13 <- summary(mod5_x13)$aic
# DIAGNOSTIKOS LENTELE
modeliu_lentele <- data.frame(
  Modelis = c(
    "1. Adityvus AR (1)",
    "2. Adityvus Arima (0,1,4)",
    "3. Multiplikatyvus AR (4,0)",
    "4. Multiplikatyvus Arima (0,1,4)",
    "5. ARIMA-X13"
  ),
  MAPE = c(MAPE_mod1, MAPE_mod2, MAPE_mod3, MAPE_mod4, MAPE_mod5_x13),
  Shapiro_Wilk_p = c(
    shapiro.test(e1_ar1)$p.value,
    shapiro.test(e2_ma4)$p.value,
    shapiro.test(e3_ar1)$p.value,
    shapiro.test(e4_ma4)$p.value,
    shapiro.test(e5_x13)$p.value
  ),
  Ljung_Box_p = c(
    Box.test(e1_ar1, type = "Ljung-Box", lag = 12)$p.value,
    Box.test(e2_ma4, type = "Ljung-Box", lag = 12)$p.value,
    Box.test(e3_ar1, type = "Ljung-Box", lag = 12)$p.value,
    Box.test(e4_ma4, type = "Ljung-Box", lag = 12)$p.value,
    Box.test(e5_x13, type = "Ljung-Box", lag = 12)$p.value
  ),
  AIC = c(
    summary(mod1_arma)$aic,
    AIC(mod2_arima4),
    summary(mod3_ar1)$aic,
    AIC(mod4_arima),
    summary(mod5_x13)$aic
  )
)
print(modeliu_lentele)

# Geriausio modelio (3. Multiplikatyvus AR(4)) prognoze (12 men)
h <- 12 
n_log <- length(ly_ts)

# Trendo prognoze
t_ateities <- seq(n_log + 1, n_log + h)
prognoze_trend_log <- predict(model_3_trend, newdata = data.frame(t_log = t_ateities))

# Sezoniškumo prognoze
s_ateities <- factor(rep(1:12, length.out = n_log + h)[(n_log + 1):(n_log + h)], levels = 1:12)
# Generuojame ateities dummy kintamuosius ir dauginame is įvertintų modelio koeficientu
P_ateities <- model.matrix(~ 0 + s_ateities)
prognoze_sez_log <- as.numeric(P_ateities %*% coef(model_3_seas))

# liekanų AR(4) prognoze naudojant 'forecast' paketą
# Perdarome liekanų modelį su Arima() funkcija, kuri turi  suderinamumą su prognozemis
# include.mean = FALSE, nes liekan vidurkis yra 0 
mod3_ar4_forecast <- Arima(model_3_resid, order = c(4, 0, 0), include.mean = FALSE)

# Dabar galime  naudoti forecast() funkcija
prognoze_arma <- forecast(mod3_ar4_forecast, h = 12)
prognoze_resid_log <- as.numeric(prognoze_arma$mean)

# Komponenciu apjungimas
prognoze_log_total <- prognoze_trend_log + prognoze_sez_log + prognoze_resid_log

# transformacija į originalią Walmart pardavimų skale
prognoze_orig <- exp(prognoze_log_total)


# grafiko braizymas
png(file.path(rezultatu_dir, "17_Geriausio_Mod3_Prognoze.png"), width = 900, height = 600, res = 100)

laikas_pabaiga <- end(y_ts)
prognoze_ts <- ts(prognoze_orig, start = laikas_pabaiga + c(0, 1), frequency = 12)
# Braizome pradinius duomenis ir prijungiame prognoze
ts.plot(y_ts, prognoze_ts, 
        col = c("black", "blue"), 
        lwd = c(1, 2),
        main = "Multiplikatyvaus dekompozicijos modelio su AR(4) prognozė (12 mėn.)",
        ylab = "Pardavimų kiekis", 
        xlab = "Laikas")

legend("topleft", 
       legend = c("Istoriniai duomenys", "Prognozė"), 
       col = c("black", "blue"), 
       lty = c(1, 1), 
       lwd = c(1, 2),
       bty = "n")
dev.off()
