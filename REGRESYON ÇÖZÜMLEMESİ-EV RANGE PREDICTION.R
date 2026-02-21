#EV RANGE PREDICTION CODES
install.packages("corrplot")
library(corrplot)
if(!require("moments")) { install.packages("moments") }
library(moments)
install.packages("car")
library(car)
install.packages("lmtest")
library(lmtest)
install.packages("sandwich")
library(sandwich)
if(!require("MASS")) { install.packages("MASS") }
library(MASS)

ev <- read.csv(file.choose(), sep=";", stringsAsFactors=FALSE)

str(ev)
head(ev)
summary(ev)
colnames(ev)

#Gerekli Sütunlar
my_data_big <- ev[, c("range_km",               # Y (Hedef)
                      "battery_capacity_kWh",   # X1
                      "top_speed_kmh",          # X2
                      "acceleration_0_100_s",   # X3
                      "torque_nm",              # X4
                      "length_mm",              # X5 (Uzunluk)
                      "width_mm",               # X6 (Genişlik)
                      "height_mm",              # X7 (Yükseklik)
                      "towing_capacity_kg",     # X8 (Çekme Kap.-römork)
                      "seats",                  # X9 (Koltuk Sayısı)
                      "drivetrain",             # X10 Kategorik-1 (Çekiş)
                      "car_body_type",          # X11 Kategorik-2 (Kasa Tipi)
                      "weight_kg")]             # X12 (Ağırlık)

#NA İşlemleri
#towing_capacity_kg yani çekme kapasitesindeki boşluklar sıfır yani yok demek
my_data_big$towing_capacity_kg[is.na(my_data_big$towing_capacity_kg)] <- 0

#Kategorik Değişken Dönüşümü 
my_data_big$drivetrain    <- as.factor(my_data_big$drivetrain)
my_data_big$car_body_type <- as.factor(my_data_big$car_body_type)
#dummy variable R otomatik yapıcak model kurma kısmında.


#NA kontrolü ve temizleme
sum(is.na(my_data_big))
my_data_big <- na.omit(my_data_big)
sum(is.na(my_data_big))

#Tanımlayıcı İstatistikler
summary(my_data_big) 

#Hedef Değişkenin Dağılımı
shapiro.test(my_data_big$range_km) #normal dağılmıyor dedi grafik kontrolünde normal başka test uygula

data_column<-my_data_big$range_km
ks.test(data_column, "pnorm", mean = mean(data_column), sd = sd(data_column)) #normal dağılıyor

#Hedef Değişkenin Grafik Kontrolü
par(mfrow=c(1,3))
hist(my_data_big$range_km,main="Menzil Histogramı")
boxplot(my_data_big$range_km, 
        horizontal=TRUE, 
        main="Menzil Aykırı Değerler", 
        col="orange")
qqnorm(my_data_big$range_km);qqline(my_data_big$range_km)
par(mfrow=c(1,1))


aykiri_degerler <- boxplot(my_data_big$range_km,plot=FALSE)$out #outlier yok

#Sürekli Değişkenlerin Histogramları
par(mfrow=c(3,4))
hist(my_data_big$range_km, main="Menzil")
hist(my_data_big$battery_capacity_kWh,main="Batarya")
hist(my_data_big$top_speed_kmh,main="Hız")
hist(my_data_big$acceleration_0_100_s, main="Hızlanma")
hist(my_data_big$torque_nm,main="Tork")
hist(my_data_big$length_mm, main="Uzunluk")
hist(my_data_big$width_mm,main="Genişlik")
hist(my_data_big$height_mm,main="Yükseklik")
hist(my_data_big$towing_capacity_kg, main="Çekme Kap.")
hist(my_data_big$weight_kg, main="Ağırlık")
par(mfrow=c(1,1))

#Sürekli Değişkenlerin Boxplotları
par(mfrow=c(3,4))
boxplot(my_data_big$range_km,horizontal=TRUE, main="Menzil")
boxplot(my_data_big$battery_capacity_kWh,horizontal=TRUE, main="Batarya")
boxplot(my_data_big$top_speed_kmh,horizontal=TRUE, main="Hız")
boxplot(my_data_big$acceleration_0_100_s,horizontal=TRUE, main="Hızlanma")
boxplot(my_data_big$torque_nm,horizontal=TRUE, main="Tork")
boxplot(my_data_big$length_mm,horizontal=TRUE, main="Uzunluk")
boxplot(my_data_big$width_mm,horizontal=TRUE, main="Genişlik")
boxplot(my_data_big$height_mm, horizontal=TRUE, main="Yükseklik")
boxplot(my_data_big$towing_capacity_kg, horizontal=TRUE, main="Çekme Kap.")
boxplot(my_data_big$weight_kg,horizontal=TRUE, main="Ağırlık")
par(mfrow=c(1,1))


#Bağımsız Değişkenlerin Skewnessları 
skewness(my_data_big$battery_capacity_kWh)
skewness(my_data_big$top_speed_kmh)
skewness(my_data_big$acceleration_0_100_s)
skewness(my_data_big$torque_nm)
skewness(my_data_big$length_mm)
skewness(my_data_big$width_mm)
skewness(my_data_big$height_mm)
skewness(my_data_big$towing_capacity_kg)
skewness(my_data_big$seats)
skewness(my_data_big$weight_kg)

#scatter plot
pairs(my_data_big, pch = 19, col='red', lower.panel = NULL)

#Korelasyon Matrisi
numeric_data <- my_data_big[, sapply(my_data_big, is.numeric)]
cor_matrix <- cor(numeric_data)
corrplot(cor_matrix)


#Tüm Değişkenlerin Dahil Olduğu Model 
model <- lm(range_km ~ ., data = my_data_big)
summary(model) #anlamsız değişkenler var 
anova(model)
vif(model)

#hataları standartlaştırma
standard_residuals <- rstandard(model)
studentized_residuals<-rstudent(model)

#-3 +3 sınırını aşanlar
aykiri_indexler1<- which(abs(standard_residuals) > 3)
aykiri_indexler1
aykiri_indexler2<-which(abs(studentized_residuals) > 3)
aykiri_indexler2

#temizlenmemiş verideki 190 195 217 218 459   <-- ÜST SATIR aykırı değerler -+3 st den sapmıştır.
nrow(my_data_big) #471
# Eğer aykırı değer varsa sil, yoksa devam et
if(length(aykiri_indexler1) > 0){
  print(paste("Silinen Satırlar:", paste(aykiri_indexler1, collapse=", ")))
  my_data_big <- my_data_big[-aykiri_indexler1, ]
} else {
  print("Aykırı değer bulunamadı, silme yapılmadı.")
}
nrow(my_data_big) #466 oldu

#modelı tekrardan kur (outlierlar çıktı) TEMİZLENMİŞ
model_n<-lm(range_km~.,data = my_data_big)
summary(model_n)
shapiro.test(model_n$residuals)
vif(model_n)

#Değişken Seçim Yöntemleri

#1-Stepwise Yöntemi

if(!require("olsrr")) { install.packages("olsrr") }
library(olsrr)
stepwise_sonuc <- ols_step_both_p(model_n, pent = 0.05, prem = 0.1)
stepwise_sonuc

stepwise_model1<- lm(range_km ~ battery_capacity_kWh + weight_kg + height_mm + 
                      towing_capacity_kg + drivetrain + top_speed_kmh + 
                      car_body_type, data = my_data_big)
summary(stepwise_model1)
vif(stepwise_model1) #çoklu bağlantı sorunu
shapiro.test(stepwise_model1$residuals) #sağlanmadı
bptest(stepwise_model1) #sağlanmadı

stepwise_model2<-lm(range_km ~ battery_capacity_kWh + height_mm + 
                      towing_capacity_kg + drivetrain + top_speed_kmh + 
                      car_body_type, data = my_data_big)
summary(stepwise_model2) 
vif(stepwise_model2) #çoklu bağlantı sorunu biraz 
shapiro.test(stepwise_model2$residuals) #sağlanmadı
bptest(stepwise_model2) #sağlanmadı

stepwise_model3 <- lm(range_km ~ battery_capacity_kWh + towing_capacity_kg + 
                        drivetrain + top_speed_kmh + car_body_type, 
                      data = my_data_big)
summary(stepwise_model3)
vif(stepwise_model3) #çoklu bağlantı sorunu yok
shapiro.test(stepwise_model3$residuals) #sağlanmadı
bptest(stepwise_model3) #sağlanmadı 
#STEPWISE MODEL3 umut vaadediyor gerekli dönüşümlerle düzelebilir.


#Log Dönüşümlü Stepwise Model 
log_range <- log(my_data_big$range_km)
stepwise_model_log <- lm(log_range~ battery_capacity_kWh + towing_capacity_kg + 
                           drivetrain + top_speed_kmh + car_body_type, 
                         data = my_data_big)
summary(stepwise_model_log)
vif(stepwise_model_log)  
shapiro.test(stepwise_model_log$residuals) # normallik sağlanmıyor
bptest(stepwise_model_log) #sabit varyanslılık varsayımı sağlanmıyor
#KARAR:model şu anki haliyle geçersiz

#Karekök Dönüşümlü Stepwise Model
my_data_big$sqrt_range <- sqrt(my_data_big$range_km)
stepwise_model_sqrt <- lm(sqrt_range ~ battery_capacity_kWh + towing_capacity_kg + 
                            drivetrain + car_body_type + top_speed_kmh, 
                          data = my_data_big)
vif(stepwise_model_sqrt)
summary(stepwise_model_sqrt) 
shapiro.test(stepwise_model_sqrt$residuals) #normallik varsayımı sağlanıyor
bptest(stepwise_model_sqrt) #sabit varyanslılık sağlanmıyor
#KARAR:model şu anki haliyle geçersiz

#Ağırlıklı En Küçük Kareler (Weighted Least Squares) model 
hatalar <- residuals(stepwise_model3)
agirliklar <- 1 / lm(abs(hatalar) ~ fitted(stepwise_model3))$fitted.values^2
stepwise_model_wls <- lm(range_km ~ battery_capacity_kWh + towing_capacity_kg + 
                           drivetrain + car_body_type + top_speed_kmh, 
                         data = my_data_big, weights = agirliklar)
summary(stepwise_model_wls)
shapiro.test(stepwise_model_wls$residuals) #normallik varsayımı sağlanmıyor
bptest(stepwise_model_wls) #sabit varyanslılık sağlanıyor


stepwise_model_fav <- lm(range_km ~ battery_capacity_kWh + towing_capacity_kg + 
                           drivetrain +  car_body_type+torque_nm, 
                         data = my_data_big) #torku modele aldık top speed çıktı
vif(stepwise_model_fav) #sorun yok
summary(stepwise_model_fav) 
shapiro.test(stepwise_model_fav$residuals) #p-val=0.659 artıklar normal dağılıyor varsayım sağlandı
bptest(stepwise_model_fav) #sabit varyanslılık varsayımı sağlanmadı

par(mfrow=c(2,2))
plot(stepwise_model_fav)
par(mfrow=c(1,1))

#Model umut vaadediyor dönüşüm uyguluyoruz;

#Log Dönüşümlü model
log_range <- log(my_data_big$range_km)
model_log<-lm(log_range~ battery_capacity_kWh + towing_capacity_kg + 
                drivetrain +  car_body_type+torque_nm, 
              data = my_data_big)

vif(model_log)
summary(model_log)
shapiro.test(model_log$residuals) #p-val 0.013 normallik sağlanmadı
bptest(model_log) #sağlanmadı
#KARAR: model geçersiz

#Karekök Dönüşümlü model
my_data_big$sqrt_range <- sqrt(my_data_big$range_km)
model_sqrt <- lm(sqrt_range ~ battery_capacity_kWh + towing_capacity_kg + 
                   drivetrain + car_body_type + torque_nm, 
                 data = my_data_big)
vif(model_sqrt)
summary(model_sqrt) 
shapiro.test(model_sqrt$residuals) #p-val 0.427 normallik varsayımı sağlanıyor
bptest(model_sqrt)  #sağlanmadı 
#KARAR:model geçersiz


#Box-Cox Dönüşümlü Model
bc_final <- boxcox(stepwise_model_fav, plotit = TRUE)
lambda_final <- bc_final$x[which.max(bc_final$y)]
my_data_big$range_boxcox_final <- (my_data_big$range_km ^ lambda_final - 1) / lambda_final
model_boxcox_final <- lm(range_boxcox_final ~ battery_capacity_kWh + towing_capacity_kg + 
                           drivetrain + car_body_type + torque_nm, 
                         data = my_data_big)
summary(model_boxcox_final)
shapiro.test(residuals(model_boxcox_final)) #normallik varsayımı sağlandı
bptest(model_boxcox_final) #sabit varyanslılık sağlanmadı
#KARAR:model geçersiz


#Ağırlıklı En Küçük Kareler (Weighted Least Squares) model ****
hatalar <- residuals(stepwise_model_fav)
agirliklar <- 1 / lm(abs(hatalar) ~ fitted(stepwise_model_fav))$fitted.values^2
model_wls <- lm(range_km ~ battery_capacity_kWh + towing_capacity_kg + 
                  drivetrain + car_body_type + torque_nm, 
                data = my_data_big, weights = agirliklar)
summary(model_wls) #r2->0.866
vif(model_wls)
shapiro.test(model_wls$residuals) #p-val 0.6468 normallik varsayımı sağlanıyor
bptest(model_wls) #p-val 1 çıktı sabit varyanslılık sağlandı
#artıkların homojenliği testi:
set.seed(42) 
my_data_big <- my_data_big[sample(nrow(my_data_big)), ] #sırayı karıştırdık veri setindeki
durbinWatsonTest(model_wls) #artıkların homojenliği varsayımı sağlandı
#KARAR:model GEÇERLİ-> NİHAİ MODEL****


#2-All Possible Best Subsets
numeric_cols <- sapply(my_data_big, is.numeric)
model_sayisal <- lm(range_km ~ ., data = my_data_big[, numeric_cols])
best_subset <- ols_step_best_subset(model_sayisal)
head(best_subset, 10) #cp=p ,Radj en yüksek ve AIC SBIC en düşük olan 8 değişkenli modeldir. 


model_best_subset <- lm(range_km ~ battery_capacity_kWh +weight_kg+length_mm + height_mm +
                          towing_capacity_kg + torque_nm +  top_speed_kmh + seats,data = my_data_big)
vif(model_best_subset)
summary(model_best_subset)

#weight vifi çok yüksek modelden atıldı,length p value su >0.05 anlamsız modelden attım  
model_best_subset2<-lm(range_km ~ battery_capacity_kWh + height_mm +
                         towing_capacity_kg + torque_nm +  top_speed_kmh + seats,data = my_data_big) 

vif(model_best_subset2) 
summary(model_best_subset2) #lengthte anlamsızdı o yüzden modelden attık
anova(model_best_subset2)
shapiro.test(model_best_subset2$residuals) #normallik varsayımı sağlanmadı
bptest(model_best_subset2) #sabit varyanslılık sağlanmadı 

#varsayımlar sağlanmadı dönüşüm uyguluyorum,

#best subset modeli için WLS dönüşümü
hatalar_best <- abs(residuals(model_best_subset2))

agirlik_modeli <- lm(hatalar_best ~ fitted(model_best_subset2))
agirliklar_best <- 1 / (agirlik_modeli$fitted.values^2)

model_best_wls <- lm(range_km ~ battery_capacity_kWh + height_mm + 
                       towing_capacity_kg + torque_nm + top_speed_kmh + seats,
                     data = my_data_big, weights = agirliklar_best)
summary(model_best_wls)
vif(model_best_wls)
shapiro.test(weighted.residuals(model_best_wls)) #sağlanmadı
bptest(model_best_wls) #sağlandı 


#best subset modeli için Log Dönüşümü
model_alt_log <- lm(log(range_km) ~ battery_capacity_kWh + height_mm + 
                      towing_capacity_kg + torque_nm + top_speed_kmh + seats,
                    data = my_data_big)
summary(model_alt_log)
shapiro.test(residuals(model_alt_log)) #sağlanmadı
bptest(model_alt_log) #sağlanmadı

#best subset2 için Box-Cox dönüşümü
bc_alt <- boxcox(model_best_subset2, plotit = TRUE)
en_iyi_lambda <- bc_alt$x[which.max(bc_alt$y)]
#dönüşüm Formülü: (y^lambda - 1) / lambda
my_data_big$range_boxcox_alt <- (my_data_big$range_km ^ en_iyi_lambda - 1) / en_iyi_lambda

model_boxcox_alt <- lm(range_boxcox_alt ~ battery_capacity_kWh + height_mm + 
                         towing_capacity_kg + torque_nm + top_speed_kmh + seats,
                       data = my_data_big)
shapiro.test(residuals(model_boxcox_alt)) #sağlanmadı
bptest(model_boxcox_alt)#sağlanmadı

#ÖZETLE->best subsetten anladık ki kategorik değişkenlerin modeldeki etkisi önemli


#3-Backward Selection Yöntemi 

backward_sonuc <- ols_step_backward_p( model_n, prem = 0.10)
backward_sonuc
#model kurulmadı çünkü stepwise_model1 ile aynı sonuç 

#4-Forward Selection Yöntemi

forward_sonuc <- ols_step_forward_p(model_n,pent = 0.05)
forward_sonuc

model_forward1 <- lm(range_km~battery_capacity_kWh+ weight_kg+ height_mm  +towing_capacity_kg 
                     +torque_nm + drivetrain+top_speed_kmh +car_body_type ,data=my_data_big)
vif(model_forward1) #çoklu bağlantı sorunu var
summary(model_forward1)
shapiro.test(residuals(model_forward1))#sağlandı 
bptest(model_forward1)#sağlanmadı

model_forward2 <-  lm(range_km~battery_capacity_kWh+ height_mm  +towing_capacity_kg +
                        torque_nm + drivetrain+top_speed_kmh,data=my_data_big)
vif(model_forward2)
summary(model_forward2)
shapiro.test(model_forward2$residuals) #normal dağılmıyor
bptest(model_forward2)#sağlanmadı

model_forward3 <-  lm(range_km~battery_capacity_kWh+ height_mm  +towing_capacity_kg 
                      + drivetrain+top_speed_kmh+car_body_type,data=my_data_big)
vif(model_forward3)
summary(model_forward3)
shapiro.test(model_forward3$residuals) #normal dağılmıyor
bptest(model_forward3) #sağlanmadı


#Ayrı yöntemlerden ve manuel yaptıklarımız arasından en uygun "alternatif 3 model" seçildi
# Aday 1: Backward / Stepwise (Tork YOK)
model_aday1 <- stepwise_model1 

# Aday 2: Forward (Tork VAR ama VIF yüksek)
model_aday2 <- model_forward1

# Aday 3: Manuel Seçim (Bizim Favorimiz - Tork VAR, VIF Temiz)
model_aday3 <- model_wls

# 2. Metrikleri Hesaplayan "Akıllı" Fonksiyon
# --------------------------------------------------------------------
ozet_cikar_pro <- function(model) {
  s <- summary(model)
  
  # A) RMSE (Eğitim Hatası) Hesabı
  rmse_val <- sqrt(mean(residuals(model)^2))
  
  # B) Varsayım Testleri (Hata verirse NA dönsün)
  p_shapiro <- tryCatch(shapiro.test(residuals(model))$p.value, error=function(e) NA)
  p_bptest  <- tryCatch(bptest(model)$p.value, error=function(e) NA)
  
  # C) VIF Hesabı (Kategorik Değişken Önlemi!)
  vif_vals <- tryCatch(vif(model), error=function(e) NA)
  max_vif <- NA
  
  if (!all(is.na(vif_vals))) {
    if (is.matrix(vif_vals)) {
      # Eğer kategorik değişken varsa VIF matris döner (GVIF).
      # Standart VIF ile kıyaslamak için son sütunun karesini alırız.
      # (GVIF^(1/(2*Df)))^2 yaklaşık olarak VIF'e denktir.
      max_vif <- max(vif_vals[, ncol(vif_vals)]^2)
    } else {
      # Sadece sayısal değişken varsa direkt vektör döner
      max_vif <- max(vif_vals)
    }
  }
  
  # Çıktı Vektörü
  c(
    "Adj. R-Squared"      = round(s$adj.r.squared, 4),
    "RMSE (Hata)"         = round(rmse_val, 2),
    "Normallik (Shapiro)" = round(p_shapiro, 3),
    "Varyans (BP Test)"   = round(p_bptest, 3),
    "Max VIF Değeri"      = round(max_vif, 1)
  )
}

# 3. CBIND ile Yan Yana Koyma (Büyük Karşılaşma)
# --------------------------------------------------------------------
karsilastirma_tablosu <- cbind(
  " Stepwise/Backward " = ozet_cikar_pro(model_aday1),
  "  Forward "    = ozet_cikar_pro(model_aday2),
  "  Manuel "  = ozet_cikar_pro(model_aday3)
)

("--- ALTERNATİF MODELLERİN KARŞILAŞTIRMASI ---")
(karsilastirma_tablosu) 

#model wls ile devam etmeye karar verdik

residualPlots(model_wls, 
              type = "rstudent", # Studentized artıklar (daha hassas)
              layout = c(2,3),   # Grafikleri 2 satır 3 sütun diz
              main = "Bağımsız Değişkenler vs. Artıklar") 
#eğrisel gözüken var batarya kapasitesi toek ve towing capacity!!! 


# Polinom Model (Kareli Terim Eklenmiş)
model_poly <- lm(range_km ~ battery_capacity_kWh + I(battery_capacity_kWh^2) + 
                   towing_capacity_kg + drivetrain + car_body_type + torque_nm, 
                 data = my_data_big, 
                 weights = agirliklar)

summary(model_poly)
anova(model_wls, model_poly)
dev.off()
residualPlots(model_poly, 
              type = "rstudent", # Studentized artıklar (daha hassas)
              layout = c(3,3),   # Grafikleri 2 satır 3 sütun diz
              main = "Bağımsız Değişkenler vs. Artıklar") 

model_poly_final <- lm(range_km ~ battery_capacity_kWh + I(battery_capacity_kWh^2) + 
                         towing_capacity_kg + I(towing_capacity_kg^2) + 
                         torque_nm + I(torque_nm^2) + 
                         drivetrain + car_body_type, 
                       data = my_data_big, 
                       weights = agirliklar) #eğrisellik giderme

summary(model_poly_final)
shapiro.test(residuals(model_poly_final)) #başarılı
bptest(model_poly_final) #başarılı 
durbinWatsonTest(model_poly_final) #başarılı
residualPlots(model_poly_final, 
              type = "rstudent", # Studentized artıklar (daha hassas)
              layout = c(3,3),   # Grafikleri 2 satır 3 sütun diz
              main = "Bağımsız Değişkenler vs. Artıklar") 

#normallik varsayımı grafiği
std_hatalar <- rstudent(model_poly_final)
par(mfrow=c(1,2)) 
qqnorm(std_hatalar, 
       main = "Normal Q-Q Plot", 
       xlab = "Teorik Kantiller", ylab = "Standartlaştırılmış Artıklar",
       col = "black", pch = 19) 
qqline(std_hatalar, col = "red", lwd = 2) 
hist(std_hatalar, 
     freq = FALSE, 
     main = "Hataların Dağılımı (Histogram)", 
     xlab = "Artıklar", 
     col = "cyan")
par(mfrow=c(1,1))


#Train Test ile overfitting kontrolü yaptık
set.seed(123)
train_index <- sample(1:nrow(my_data_big), 0.8 * nrow(my_data_big))
train_data <- my_data_big[train_index, ]
test_data  <- my_data_big[-train_index, ]


model_basit <- lm(range_km ~ battery_capacity_kWh + I(battery_capacity_kWh^2) + 
                    towing_capacity_kg + torque_nm + drivetrain + car_body_type, 
                  data = train_data)

model_karmasik <- lm(range_km ~ battery_capacity_kWh + I(battery_capacity_kWh^2) + 
                       towing_capacity_kg + I(towing_capacity_kg^2) + 
                       torque_nm + I(torque_nm^2) + 
                       drivetrain + car_body_type, 
                     data = train_data)

pred_basit <- predict(model_basit, test_data)
pred_karmasik <- predict(model_karmasik, test_data)

rmse_basit <- sqrt(mean((test_data$range_km - pred_basit)^2))
rmse_karmasik <- sqrt(mean((test_data$range_km - pred_karmasik)^2))

paste("Basit Model Hata (RMSE):", round(rmse_basit, 2))
paste("Karmaşık Model Hata (RMSE):", round(rmse_karmasik, 2)) #overfitting yapmıyor



#  LEVERAGE VE ETKİN GÖZLEM ANALİZİ 

leverage_degerleri <- hatvalues(model_poly_final)
n <- nobs(model_poly_final)
p <- length(coef(model_poly_final))

# Kritik Eşik Değeri Hesabı (2*p / n)
kritik_h <- (2 * p) / n 
print(paste("Kritik Kaldıraç Değeri:", round(kritik_h, 4)))


par(mfrow=c(1,1))
plot(leverage_degerleri,
     type = "h",
     ylab = "Leverage (hii)",
     xlab = "Gözlem Index",
     main = "model_poly_final - Kaldıraç Değerleri")

abline(h = kritik_h, col = "red", lty = 2)
text(x = 1:n, 
     y = leverage_degerleri, 
     labels = ifelse(leverage_degerleri > kritik_h, names(leverage_degerleri), ""), 
     pos = 3, cex = 0.7, col = "red")

# Yüksek Kaldıraçlı Gözlemlerin Tespiti
yuksek_kaldirac_index <- which(leverage_degerleri > kritik_h)

# Analiz Tablosu (Leverage vs Rstudent)
analiz_tablosu <- data.frame(
  Gozlem_No = yuksek_kaldirac_index,
  Arac_Modeli = row.names(my_data_big)[yuksek_kaldirac_index],
  Kaldirac_Degeri = round(leverage_degerleri[yuksek_kaldirac_index], 3),
  Hata_Rstudent = round(rstudent(model_poly_final)[yuksek_kaldirac_index], 3),
  Durum = ifelse(abs(rstudent(model_poly_final)[yuksek_kaldirac_index]) > 3, "KOTU (Bozucu)", "IYI (Guclendirici)")
)
("--- YÜKSEK KALDIRAÇLI GÖZLEMLER TABLOSU ---")
analiz_tablosu



standardized.resid.poly <- model_poly_final$residuals / sqrt(var(model_poly_final$residuals))
plot(model_poly_final$fitted.values, standardized.resid.poly,
     main = "Artıklar vs Tahmin Değerleri",
     xlab = "Tahmin (Fitted)", ylab = "Standartlaştırılmış Artıklar")
abline(h=0, col="red", lty=2)


#COOK'S DISTANCE 

# 1. Cook Mesafelerini Hesapla
cooks_final <- cooks.distance(model_poly_final)

# 2. Kritik Eşik Değerini Belirle (4/n kuralı)
kritik_cook_final <- 4 / n
cat("Kritik Cook Eşik Değeri (4/n):", kritik_cook_final, "\n")

# 3. Grafik Çizimi 
plot(cooks_final, 
     type = "h",  
     main = "model_poly_final: Cook's Distance Analizi", 
     ylab = "Cook's Distance (Etki Miktarı)",
     xlab = "Gözlem Numarası (Index)",
     col = "darkgray")

# Kritik eşik çizgisini ekledik 
abline(h = kritik_cook_final, col = "red", lty = 2, lwd = 2)

text(x = 1:n, 
     y = cooks_final, 
     labels = ifelse(cooks_final > kritik_cook_final, names(cooks_final), ""), 
     pos = 3,       
     cex = 0.7,    
     col = "blue")
etkin_gozlemler_final <- which(cooks_final > kritik_cook_final)

if(length(etkin_gozlemler_final) > 0){
  print("Dikkat! Aşağıdaki gözlemler eşik değerini aştı (Etkin Gözlemler):")
  print(etkin_gozlemler_final)
} else {
  print("Tebrikler! Eşik değeri aşan (modeli bozan) etkin gözlem bulunamadı.")
}
dev.off()

# --- NORMALLİK KONTROLLERİ ---
par(mfrow=c(2,2))
plot(model_poly_final)
qqnorm(standardized.resid.poly, main="Normal Q-Q Plot"); qqline(standardized.resid.poly, col="red")
hist(model_poly_final$residuals, main="Artıkların Histogramı", xlab="Artıklar", col="lightblue")
par(mfrow=c(1,1))


# Etki Grafiği (Influence Plot - car paketi gerekir)
if(require("car")) {
  influencePlot(model_poly_final, 
                main="Etki Grafiği (Influence Plot)",
                sub="Daire büyüklüğü Cook Uzaklığını gösterir")
}

#Güven Aralıkları
guven_araliklari <- confint(model_poly_final, level = 0.95)
guven_araliklari


#TOGG T10F yeni gözlem için; katalogda 623 yazıyor BAŞARILI
togg_t10f <- data.frame(
  battery_capacity_kWh =  88.5,
  towing_capacity_kg   = 0,      
  drivetrain           = "RWD",  # Arkadan İtiş (Rear Wheel Drive)
  car_body_type        = "Sedan",  # Kasa Tipi
  torque_nm            =350    # 160 kW motorun torku
)

togg_guven<- confint(model_poly_final, newdata = togg_t10f, interval = "confidence", level = 0.95)
togg_guven

togg_predict <- predict(model_poly_final, newdata = togg_t10f, interval = "confidence", level = 0.95)
togg_predict
