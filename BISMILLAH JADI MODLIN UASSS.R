install.packages(c("readr","car","lmtest","ggplot2","MASS", "Metrics", "caret", "olsrr"))
library(car)
library(lmtest)
library(ggplot2)
library(MASS)
library(Metrics)
data <- read.csv("C:/Users/Lenovo/Downloads/df_clean.csv")
data
str(data)
colnames(data)
names(data) <- c(
  "Jenis_Kelamin",
  "Usia",
  "Desain1","Desain2","Desain3",
  "Harga1","Harga2","Harga3",
  "Kreativitas1","Kreativitas2","Kreativitas3",
  "Tampilan1","Tampilan2","Tampilan3",
  "MinatBeli"
)

X1 <- data$Jenis_Kelamin

X2 <- rowMeans(data[, c("Desain1","Desain2","Desain3")], na.rm = TRUE)

X3 <- rowMeans(data[, c("Harga1","Harga2","Harga3")], na.rm = TRUE)

X4 <- rowMeans(data[, c("Kreativitas1","Kreativitas2","Kreativitas3")], na.rm = TRUE)

X5 <- rowMeans(data[, c("Tampilan1","Tampilan2","Tampilan3")], na.rm = TRUE)

Y <- data$MinatBeli

data_regresi <- data.frame(Y, X1, X2, X3, X4, X5)
head(data_regresi)


# MODEL 1 FULL MODEL
model1 <- lm(Y ~ X1 + X2 + X3 + X4 + X5,
             data = data_regresi)
summary(model1)

#Uji Asumsi Regresi Model 1 Menggunakan Shapiro
shapiro.test(residuals(model1))
qqnorm(residuals(model1))
qqline(residuals(model1))
hist(residuals(model1),
     breaks=20,
     col="skyblue",
     main="Histogram Residual")

library(car)
vif(model1)
# Prediksi model
pred <- predict(model1)

# Hitung RMSE
rmse(actual = data$MinatBeli, predicted = pred)
# Model Backward Elimination
bptest(model1)

plot(model1, which = 4)
model2 <- step(model1,
               direction = "backward")
summary(model2)

library(car)

vif(model2)
# Uji Asumsi Model 2 (Backward Elimination) Menggunakan shapiro
shapiro.test(residuals(model2))

qqnorm(residuals(model2))
qqline(residuals(model2))
summary(model2)

pred2 <- predict(model2)

# Hitung RMSE
rmse(actual = data$MinatBeli, predicted = pred2)

#Bandingkan Model 1 dan Model 2
anova(model1, model2)
AIC(model1, model2)
BIC(model1, model2)

summary(model1)$adj.r.squared
summary(model2)$adj.r.squared

# Model 3 (Polinomial)
model3 <- lm(Y ~ X1 + X2 + I(X2^2) + X3 + I(X3^3) + X4 + I(X4^3)+ X5 + I(X5^3),
             data = data_regresi)
summary(model3)

shapiro.test(residuals(model3))

qqnorm(residuals(model3))
qqline(residuals(model3))
summary(model3)

pred3 <- predict(model3)

# Hitung RMSE
rmse(actual = data$MinatBeli, predicted = pred3)

anova(model2, model3)
AIC(model2, model3)
BIC(model2, model3)

summary(model2)$adj.r.squared
summary(model3)$adj.r.squared


