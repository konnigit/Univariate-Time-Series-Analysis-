rm(list = ls())
graphics.off()
library(tidyverse)
library(urca)
library(forecast)
library(lubridate)
library(dplyr)
setwd("C:/Users/konra/Documents/hí/hí - ár 2/Heildahagrannsóknir/Skil1")
data <- read.csv("skilaverk1.csv", sep = ",")
data <- data %>%
mutate(timabil = ym(gsub("M", "", timabil)), 
    laun_vh = log(laun_vh)
  ) %>%
select(timabil, laun_vh)

# Plottum tímaröðina
data %>%
  ggplot(aes(timabil, laun_vh)) + 
  geom_line() + theme_bw() +
  xlab("Tími") +
  ylab("Logri af staðgreiðsluskyldum launagreiðslum") +
  scale_x_date(date_breaks = "3 year", date_labels = "%Y")

# Sjáum að það er leitni í tímaröðinni, þannig að tímaröðin er ekki sístæð
# En skoðum hvort tímaröð sé sístæð með ADF prófi
# Setjum type = trend, þar sem það er leitni í tímaröðinni
df1 <- ur.df(data$laun_vh, type = "trend", lags = 12)
plot(df1)
# Leifarliður virðist ekki vera WN,
#línurnar í ACF og PACF fara út fyrir öryggisbil
summary(df1)
# H0: pi = delta = rho = 0, það sé einingarót og það er ekki fasti og það er ekki leitni
# Höfnum ekki H0, þs prófstærð er minni höfnunargildi

# Tökum fyrsta mismun
difflaun_vh <- diff(data$laun_vh)
plot(difflaun_vh, type = "l")
# Könnum hvort aftur H0
df11 <- ur.df(difflaun_vh, type = "none", lags = 12)
plot(df11)
summary(df11)
# H0 er um einingarót 
# Höfnum H0, þs prófstærð(-2.13) < höfnunargildi(-1.95)
# Ályktum því að tímaröð við fyrsta mismun sé sístæð
# I(1)

# Plottum ACF og PACF við fyrsta mismun
par(mfrow = c(2, 1))
acf(difflaun_vh)
pacf(difflaun_vh)
par(mfrow = c(1, 1))
# óljóst hvaða líkan er best þs þau deyja út hægt

# Skoðum ARIMA(p, 1, q) líkön
# Reiknum AIC og BIC til að finna besta viðegandi líkan

# AIC
for (i in 0:2) {
  for (j in 0:2) {
    tmp <- Arima(data$laun_vh, order = c(i, 1, j))
    print(paste("ARIMA(", i, ", ", 1, ", ", j, ") - AIC: ", round(AIC(tmp), 4),
                sep = ""))
  }
}
rm(i, j, tmp)
# AIC velur ARIMA(2, 1, 1), þar er lægsta AIC

# BIC
for (i in 0:2) {
  for (j in 0:2) {
    tmp <- Arima(data$laun_vh, order = c(i, 1, j))
    print(paste("ARIMA(", i, ", ", 1, ", ", j, ") - BIC: ", BIC(tmp), sep = ""))
  }
}
rm(i, j, tmp)

# AIC og BIC velja ARIMA(2, 1, 1), þar eru lægstu AIC og BIC gildin

# Notumst við ARIMA(2, 1, 1)
mod.ARIMA211 <- arima(data$laun_vh, order = c(2, 1, 1))
print(mod.ARIMA211)
# Skoðum leifarliði líkansins með ACF og PACF
par(mfrow = c(2,1))
acf(mod.ARIMA211$residuals)
pacf(mod.ARIMA211$residuals)
par(mfrow = c(1, 1))
# Sjáum að það er sjálffylgni í líkaninu, þurfum að endurhugsa líkanið
# Það eru árstíðarsveiflur og þurfum því að árstíðarleiðréttagögnin
data <- 
  data %>% 
  mutate(
    m1 = if_else(month(timabil) == 1, 1, 0), 
    m2 = if_else(month(timabil) == 2, 1, 0), 
    m3 = if_else(month(timabil) == 3, 1, 0), 
    m4 = if_else(month(timabil) == 4, 1, 0), 
    m5 = if_else(month(timabil) == 5, 1, 0), 
    m6 = if_else(month(timabil) == 6, 1, 0), 
    m7 = if_else(month(timabil) == 7, 1, 0), 
    m8 = if_else(month(timabil) == 8, 1, 0), 
    m9 = if_else(month(timabil) == 9, 1, 0), 
    m10 = if_else(month(timabil) == 10, 1, 0), 
    m11 = if_else(month(timabil) == 11, 1, 0)
  )

# Reiknum aftur AIC
for (i in 0:2) {
  for (j in 0:2) {
    tmp <- Arima(data$laun_vh, order = c(i, 1, j), xreg = as.matrix(data[, 3:13]))
    print(paste("ARIMA(", i, ", ", 1, ", ", j, ") - AIC: ", round(AIC(tmp), 4),
                sep = ""))
  }
}
rm(i, j, tmp)

# Reiknum aftur fyrir BIC
for (i in 0:2) {
  for (j in 0:2) {
    tmp <- Arima(data$laun_vh, order = c(i, 1, j), xreg = as.matrix(data[, 3:13]))
    print(paste("ARIMA(", i, ", ", 1, ", ", j, ") - BIC: ", BIC(tmp), sep = ""))
  }
}
rm(i, j, tmp)

# AIC og BIC gefa okkur ARIMA(1, 1, 2)
mod.ARIMA112 <- arima(data$laun_vh, order = c(1, 1, 2), xreg = as.matrix(data[, 3:13]))
print(mod.ARIMA112)

# Skoðum leifarliði með ACF og PACF
par(mfrow = c(2,1))
acf(mod.ARIMA112$residuals)
pacf(mod.ARIMA112$residuals)
par(mfrow = c(1, 1))
# Sjáum að við höfum bara eina töf og því ekki marktæk sjálffylgni

# Gerum Ljung-Box test, H0 er að það sé engin sjálffylgni
Box.test(mod.ARIMA112$residuals, lag = 12, type = "Ljung-Box", fitdf = 1)
# Sjáum að p-gildi er hátt
# Höfnum ekki núlltilgátunni, og getum því ályktað að það sé engin sjálffylgni

# Skoðum hvort leifarliður sé normaldreifður með Q-Q prófum
qqnorm(mod.ARIMA112$residuals)
qqline(mod.ARIMA112$residuals, col = "red")
# Punktamat fylgir dreifingunni, þannig leifarliður er normaldreifður

# Leifarliður er WN

data$laun_vh.fit <- as.vector(fitted(mod.ARIMA112))

# Skoðum mátgæði líkansins
# Finnum R^2
SS_res <- sum((data$laun_vh - data$laun_vh.fit)^2)
SS_tot <- sum((data$laun_vh - mean(data$laun_vh.fit))^2)
# R^2 er því
rsq <- 1 - (SS_res / SS_tot)
rmse <- sqrt(mean((data$laun_vh - data$laun_vh.fit)^2))
mae <- mean(abs(data$laun_vh - data$laun_vh.fit))

# Setjum upp töflu
library(knitr)
library(kableExtra)
#Notum þetta tvennt
mod.ARIMA112
se <- sqrt(diag(mod.ARIMA112$var.coef))
#Setjum hana upp
table_data <- data.frame(
  Stiki = c("ϕ", "θ_1", "θ_2", "Mælikvarði á Mátgæði", "R²", "RMSE", "MAE"),
  Mat = c(
    round(mod.ARIMA112$coef["ar1"], 3),
    round(mod.ARIMA112$coef["ma1"], 3),
    round(mod.ARIMA112$coef["ma2"], 3),
    "Gildi",
    round(rsq, 3),
    round(rmse, 3),
    round(mae, 3)
  ),
  Staðalskekkja = c(
    round(se["ar1"], 3),
    round(se["ma1"], 3),
    round(se["ma2"], 3),
    "", "", "", ""
  )
)
# Gerum hana flotta til að savea
taflaARIMA112 <- kable(table_data, caption = "Líkan: ARIMA(1, 1, 2)", col.names = c("Stiki", "Mat", "Staðalskekkja"), 
      format = "html") %>%
  kable_styling(full_width = FALSE, bootstrap_options = c("striped", "hover", "condensed")) %>%
  row_spec(4, bold = TRUE)
# save
save_kable(taflaARIMA112, file = "tables/taflaARIMA112.html")

# Búum til spá 

# Skiptum gögnum
data.train <- data[1:194, ]
data.test <- data[195:200, ]
data.train$laun_vh.fit <- data.test$laun_vh.fit <- NULL

# Byggjum spánna á train gögnum
mod.train <- Arima(data.train$laun_vh, order = c(1, 1, 2),  xreg = as.matrix(data.train[, 3:13]))
# Spáum 
fcst <- forecast(mod.train, xreg = as.matrix(data.test[, 3:13]))
as.vector(fcst$mean)
# Reiknum muninn á raunverulegu og spánni
fcst.error <- data.test$laun_vh - as.vector(fcst$mean)
fcst.error
# Breytum í level, til að fá auðlesari spá
fcst.level <- exp(as.vector(fcst$mean))
data.test$laun_vh.level <- exp(data.test$laun_vh)
fcst.error.level <- data.test$laun_vh.level - fcst.level
# Skoðum leveled spá 
fcst.level
fcst.error.level
# Ræðum spá

# Reiknum spágæði
spá.rmse <- sqrt(mean((fcst.error)^2))
spá.mae <- mean(abs(fcst.error))


# Búum til töflu með spágæðunum og spánni
table_data2 <- data.frame(
  Spágæði = c(
    "RMSE",
    "MAE",
    "", "", "", ""
    ),
  Gildi = c(
    round(spá.rmse, 3),
    round(spá.mae, 3),
    "", "", "", ""
    ), 
  Raunveruleg = round(
    c(
    data.test$laun_vh.level[1],
    data.test$laun_vh.level[2],
    data.test$laun_vh.level[3],
    data.test$laun_vh.level[4],
    data.test$laun_vh.level[5],
    data.test$laun_vh.level[6]
      ), 3
    ),
  Spá = round(
    c(
    fcst.level[1],
    fcst.level[2],
    fcst.level[3],
    fcst.level[4],
    fcst.level[5],
    fcst.level[6]
    ),3
    ), 
  Spábil = round(
    c(
    fcst.error.level[1],
    fcst.error.level[2],
    fcst.error.level[3],
    fcst.error.level[4],
    fcst.error.level[5],
    fcst.error.level[6]
    ), 2)
)
# Gerum hana flotta
taflaspá <- kable(table_data2, caption = "Spágæði: ARIMA(1, 1, 2)", col.names = c("Spágæði", "Gildi", "Raunveruleg", "Spá", "Spábil"), 
                       format = "html") %>%
  kable_styling(full_width = FALSE, bootstrap_options = c("striped", "hover", "condensed")) %>%
  column_spec(1, bold = TRUE)
# save
save_kable(taflaspá, file = "tables/taflaspá.html")

