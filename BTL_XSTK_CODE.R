## 1. TIEN XU LY SO LIEU

# Doc du lieu
# Dat file data.csv cung thu muc lam viec (setwd) voi file code nay
data_3dp <- read.csv("data.csv", header = TRUE)

# Xem 8 dong dau tien
head(data_3dp, 8)

# Kiem tra cau truc du lieu
str(data_3dp)
dim(data_3dp)


# Lam sach du lieu (Chon cac bien can phan tich)
new_3dp <- data_3dp[, c(
  "layer_height", "wall_thickness", "infill_density",
  "infill_pattern", "nozzle_temperature", "bed_temperature",
  "print_speed", "material", "fan_speed", "tension_strenght"
)]

head(new_3dp, 8)


## 2. KIEM TRA DU LIEU KHUYET

# Cai dat va nap thu vien questionr
if (!requireNamespace("questionr", quietly = TRUE)) {
  install.packages("questionr")
}

library(questionr)

# Thong ke du lieu khuyet
freq.na(new_3dp)


## 3. KIEM TRA NGOAI LAI

# Boxplot cua bien tension_strenght
boxplot(new_3dp$tension_strenght,
        main = "Boxplot of tension_strenght",
        ylab = "tension_strenght",
        col = "cadetblue3")

# Ve boxplot cac bien dinh luong
par(mfrow = c(2, 4))

boxplot(new_3dp$layer_height,
        main = "Layer Height")

boxplot(new_3dp$wall_thickness,
        main = "Wall Thickness")

boxplot(new_3dp$infill_density,
        main = "Infill Density")

boxplot(new_3dp$nozzle_temperature,
        main = "Nozzle Temperature")

boxplot(new_3dp$bed_temperature,
        main = "Bed Temperature")

boxplot(new_3dp$print_speed,
        main = "Print Speed")

boxplot(new_3dp$fan_speed,
        main = "Fan Speed")

par(mfrow = c(1, 1))

# Thong ke tan so Print Speed
table(new_3dp$print_speed, useNA = "ifany")


## 4. THONG KE MO TA

# Ham thong ke mo ta
desc_func <- function(x) {
  c(
    n = length(x),
    xtb = mean(x),
    sd = sd(x),
    med = median(x),
    Q1 = unname(quantile(x, probs = 0.25)),
    Q3 = unname(quantile(x, probs = 0.75)),
    GTNN = min(x),
    GTLN = max(x)
  )
}

# Chon cac bien dinh luong
cont_data <- new_3dp[, c(
  "layer_height",
  "wall_thickness",
  "infill_density",
  "nozzle_temperature",
  "bed_temperature",
  "print_speed",
  "fan_speed",
  "tension_strenght"
)]

# Kiem tra kieu du lieu
sapply(cont_data, class)

# Thong ke mo ta cho tung bien
apply(cont_data, 2, desc_func)

# Thong ke tan so cac bien dinh tinh
table(new_3dp$infill_pattern, useNA = "ifany")

table(new_3dp$material, useNA = "ifany")

#Ve do thi Histogram
hist(new_3dp$tension_strenght,
     xlab="Tension_strenght",
     main="Histogram of Tension_strenght",
     col="cadetblue3",
     labels = TRUE,
     ylim=c(0,15))

#Ve do thi Boxplot
boxplot(tension_strenght~infill_pattern,data=new_3dp,
        main="Tension_strenght for Infill_pattern Boxplot",
        col=c("aquamarine2","antiquewhite2"))

boxplot(tension_strenght~material,data=new_3dp,
        main="Tension_strenght for Material Boxplot",
        col=c("azure3","bisque3"))

#Ve do thi phan tan
par(mfrow=c(2,4)) #In ket qua do thi theo ma tran.

plot(new_3dp$layer_height,new_3dp$tension_strenght,
     xlab="Layer_height",
     ylab="Tension_strenght",
     main="Tension_strenght and Layer_height",
     col="brown3",
     pch=1) #Chon ky hieu diem tren do thi

plot(new_3dp$wall_thickness,new_3dp$tension_strenght,
     xlab="Wall_thickness",
     ylab="Tension_strenght",
     main="Tension_strenght and Wall_thickness",
     col="blue2",
     pch=1) 

plot(new_3dp$infill_density,new_3dp$tension_strenght,
     xlab="Infill_density",
     ylab="Tension_strenght",
     main="Tension_strenght and Infill_density",
     col="cornsilk4",
     pch=1)

plot(new_3dp$nozzle_temperature,new_3dp$tension_strenght,
     xlab="Nozzle_temperature",
     ylab="Tension_strenght",
     main="Tension_strenght and Nozzle_temperature",
     col="darkolivegreen",
     pch=1)

plot(new_3dp$bed_temperature,new_3dp$tension_strenght,
     xlab="Bed_temperature",
     ylab="Tension_strenght",
     main="Tension_strenght and Bed_temperature",
     col="lightsteelblue4",
     pch=1)

plot(new_3dp$print_speed,new_3dp$tension_strenght,
     xlab="Print_speed",
     ylab="Tension_strenght",
     main="Tension_strenght and Print_speed",
     col="maroon",
     pch=1)

plot(new_3dp$fan_speed,new_3dp$tension_strenght,
     xlab="Fan_speed",
     ylab="Tension_strenght",
     main="Tension_strenght and Fan_speed",
     col="orangered",
     pch=1)

par(mfrow=c(1,1)) #Tra lai kieu hien thi ban dau

#Ve do thi tuong quan
library(corrplot)
corrplot(cor(cont_data), #Tao ma tran voi du lieu la cont_data
         method="color", #He so tuong quan duoc bieu dien bang so "number"
         addCoef.col = TRUE, #In ket qua len cac o
         number.cex = 0.7,
         type = "upper") #Chi hien thi nua tren

##KIEM DINH 1 MAU

n <- length(new_3dp$tension_strenght)
xtb <- mean(new_3dp$tension_strenght)
s <- sd(new_3dp$tension_strenght)
data.frame(n, xtb, s)

qqnorm(new_3dp$tension_strenght)
qqline(new_3dp$tension_strenght)

shapiro.test(new_3dp$tension_strenght)

mu0 <- 18
alpha <- 0.01
t_qs <- (xtb - mu0) / (s / sqrt(n))
t_crit <- qt(p = alpha/2, df = n - 1, lower.tail = FALSE)
data.frame(t_qs, t_crit)

t.test(new_3dp$tension_strenght, mu = 18, alternative = "two.sided", conf.level = 0.99)


##KIEM DINH 2 MAU

grid_data <- subset(new_3dp, infill_pattern=="grid")
qqnorm(grid_data$tension_strenght)
qqline(grid_data$tension_strenght)
shapiro.test(grid_data$tension_strenght)

honey_data <- subset(new_3dp, infill_pattern=="honeycomb")
qqnorm(honey_data$tension_strenght)
qqline(honey_data$tension_strenght)
shapiro.test(honey_data$tension_strenght)

var.test(tension_strenght ~ infill_pattern, data=new_3dp)
t.test(tension_strenght ~ infill_pattern, data=new_3dp, var.equal=T)

##ANOVA

# 1. Cai dat va nap thu vien

packages <- c("dplyr", "ggplot2", "effectsize", "car")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
  library(p, character.only = TRUE)
}


##################################################
## 2. TAO BIEN PHAN NHOM
##################################################

# Tao dataframe
df <- new_3dp

# Chuan hoa ten bien do ben keo
if ("tension_strenght" %in% names(df)) {
  names(df)[names(df) == "tension_strenght"] <-
    "tension_strength"
}

# Phan nhom toc do in
# Cham: < 50
# Trung binh: 50 - 80
# Nhanh: > 80

df$speed_group <- cut(
  df$print_speed,
  breaks = c(-Inf, 50, 80, Inf),
  labels = c("Cham", "Trung_binh", "Nhanh"),
  right = FALSE
)

# Chuyen bien do ben keo
df$tension <- df$tension_strength


##################################################
## 3. THONG KE MO TA
##################################################

df %>%
  group_by(speed_group) %>%
  summarise(
    N = sum(!is.na(tension)),
    Trung_binh = mean(tension, na.rm = TRUE),
    Do_lech_chuan = sd(tension, na.rm = TRUE),
    .groups = "drop"
  )


##################################################
## 4. BOXPLOT
##################################################

ggplot(
  df,
  aes(x = speed_group, y = tension, fill = speed_group)
) +
  geom_boxplot(na.rm = TRUE) +
  labs(
    title = "Phan bo Do ben keo theo Nhom toc do in",
    x = "Nhom toc do in",
    y = "Do ben keo (MPa)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


##################################################
## 5. KIEM TRA PHAN PHOI CHUAN
##################################################

# Shapiro-Wilk theo tung nhom

for (g in levels(df$speed_group)) {
  
  x <- na.omit(df$tension[df$speed_group == g])
  
  if (length(x) >= 3 &&
      length(x) <= 5000 &&
      length(unique(x)) > 1) {
    
    cat("\nNhom:", g, "\n")
    print(shapiro.test(x))
    
  } else {
    cat("\nNhom:", g, ": Khong du dieu kien Shapiro-Wilk\n")
  }
}


##################################################
## 6. XAY DUNG MO HINH ANOVA
##################################################

model <- aov(
  tension ~ speed_group,
  data = df
)

summary(model)


##################################################
## 7. Q-Q PLOT CUA PHAN DU
##################################################

qqnorm(
  residuals(model),
  main = "Q-Q Plot cua Phan du (ANOVA)"
)

qqline(
  residuals(model),
  col = "red",
  lwd = 2
)


##################################################
## 8. KIEM TRA DONG NHAT PHUONG SAI
##################################################

leveneTest(
  tension ~ speed_group,
  data = df
)


##################################################
## 9. EFFECT SIZE
##################################################

eta_squared(model)


##HOI QUY TUYEN TINH BOI

# 1. Cai dat va nap thu vien

packages <- c("dplyr", "ggplot2", "effectsize", "car")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
  library(p, character.only = TRUE)
}

# 2. Mo hinh
model_1 <- lm(tension_strenght ~ layer_height + wall_thickness +
                infill_density + infill_pattern + nozzle_temperature +
                bed_temperature + print_speed + material, data = new_3dp)
summary(model_1)
model_2 <- lm(tension_strenght ~ layer_height + wall_thickness +
                 infill_density + nozzle_temperature + bed_temperature +
                 material, data = new_3dp)
summary(model_2)
vif(model_2)
model_3 <- lm(tension_strenght ~ layer_height + wall_thickness +
                 infill_density + material, data = new_3dp)
summary(model_3)
vif(model_3)
par(mfrow = c(2, 2))
plot(model_3)
par(mfrow = c(1, 1))
shapiro.test(model_3$residuals)
t.test(model_3$residuals)
library(lmtest)
bptest(model_3)
dwtest(model_3)

#Mo hinh Random Forest
#Huan luyen mo hinh
if (!requireNamespace("randomForest", quietly = TRUE)) {
  install.packages("randomForest")
}
library(randomForest)
set.seed(123) # co dinh ket qua de moi lan chay cho cung RMSE, R2
rf_model <- randomForest(tension_strenght ~ layer_height + wall_thickness + infill_density + 
                           infill_pattern + nozzle_temperature + bed_temperature + 
                           print_speed + material, 
                         data = new_3dp, 
                         importance = TRUE)

#Tao bien rf_dubao de du bao tension_strenght dua tren mo hinh rf_model
rf_dubao <- predict(rf_model, newdata = new_3dp)

#Kiem tra muc do anh huong cua cac bien
importance(rf_model)
varImpPlot(rf_model)

#Tao bang de ve do thi
plot_data <- data.frame(
  actual = new_3dp$tension_strenght,
  predicted = rf_dubao)
#head(plot_data,10)

#Ve do thi
par(mfrow=c(1,1))
plot(plot_data$actual, plot_data$predicted, 
     xlab = "Thuc te", ylab = "Du doan", 
     main = "So sanh thuc te va du doan",
     pch = 19, col = "blue")
abline(a = 0, b = 1, col = "red", lwd = 2)

rmse <- sqrt(mean((plot_data$actual - plot_data$predicted)^2))
SSE <- sum((plot_data$actual - plot_data$predicted)^2)
SST <- sum((plot_data$actual - mean(plot_data$actual))^2)
r_squared <- 1 -SSE / SST
print(rmse)
print(r_squared)
