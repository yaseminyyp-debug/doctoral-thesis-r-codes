install.packages("readxl")  # Excel dosyası okumak için
install.packages("mirt")
install.packages(c("readxl", "dplyr", "stringr", "TAM", "GDINA"))
library(readxl)
library(mirt)
library(readxl); library(dplyr); library(stringr)
library(TAM);    library(GDINA)
# 1. Veriyi oku
veri <- read_excel("C:/Users/yasem/Downloads/7A10.xls")
# 2. ID sütununu çıkar
veri1<- veri[, -1]
library(dplyr)

library(psych)

# 1. Toplam test puanını oluştur
veri1$Toplam <- rowSums(veri1, na.rm = TRUE)


# 2. Betimsel istatistikleri hesapla
test_desc <- psych::describe(veri1$Toplam)

# 3. Daha okunur tablo biçimi (Türkçe adlarla ama İngilizce karakterle)
test_summary <- data.frame(
  Ortalama   = round(test_desc$mean, 3),
  SS          = round(test_desc$sd, 3),
  Min         = test_desc$min,
  Max         = test_desc$max,
  Medyan      = test_desc$median,
  Carpiklik   = round(test_desc$skew, 3),
  Basiklik    = round(test_desc$kurtosis, 3)
)

test_summary
# 4. Maddeleri sayısal formata çevir

veri1 <- veri1 %>%
  mutate(across(everything(), as.numeric))

# 5. Cronbach alfa için Toplam puan sütununu çıkar

veri_alpha <- veri1[, !colnames(veri1) %in% "Toplam"]

# 6. Klasik Test Teorisine göre güvenirlik: Cronbach Alfa

alpha_sonuc <- psych::alpha(veri_alpha)

# 7. Sonucu görüntüle

alpha_sonuc

# 8. Sadece alfa katsayısı

alpha_sonuc$total$raw_alpha


# RASCH MODELİ
veri1 <- veri1[, !colnames(veri1) %in% "Toplam"]
rasch_model <- tam.mml(resp = veri1, irtmodel = "Rasch")
itemfit_rasch <- tam.fit(rasch_model)
itemfit_rasch$itemfit
pf <- TAM::tam.personfit(rasch_model)
head(pf)        # sütun adlarına bakmak için
summary(pf)     # özet (varsa)


modelfit_rasch <- tam.modelfit(rasch_model)
modelfit_rasch


# Yetenek tahminleri
theta <- tam.wle(rasch_model)$theta
theta_rasch <- data.frame(Yetenek = theta)
# Test bilgi fonksiyonu: theta = -3 ile +3
theta_grid <- seq(-3, 3, by = 0.01)

bilgi_16 <- TAM::IRT.informationCurves(
  rasch_model,
  theta = theta_grid
)

# Maksimum bilgi ve bu bilginin elde edildiği theta
max_bilgi <- max(bilgi_16$test_info_curve)
theta_max <- theta_grid[which.max(bilgi_16$test_info_curve)]

max_bilgi
theta_max

# Grafik
png(
  "Sekil_4_6_Test_Bilgi_Fonksiyonu.png",
  width = 12,
  height = 10,
  units = "cm",
  res = 600
)

plot(
  theta_grid,
  bilgi_16$test_info_curve,
  type = "l",
  lwd = 2,
  col = "blue",
  xlab = expression(theta),
  ylab = "Bilgi",
  xlim = c(-3, 3),
  main = ""
)

dev.off()
getwd()

# Q matrisini oku
Q <- read_excel("C:/Users/yasem/Downloads/7AQ.xlsx",col_names = TRUE)
Q <- as.matrix(Q)
veri1 <- veri1[, !colnames(veri1) %in% "Toplam"]
library(GDINA)

## G-DINA modeli kur
gdina_fit <- GDINA(dat = as.matrix(veri1), Q = Q, verbose = 0)
print(paste("Veri Matrisi Madde Sayısı (Sütun):", ncol(veri1)))
print(paste("Q Matrisi Madde Sayısı (Satır):", nrow(Q)))
dim(gdina_fit$posterior)
mastery_probs <- personparm(gdina_fit, what = "mp")
dim(mastery_probs)
head(mastery_probs)
eap_skills <- personparm(gdina_fit, what = "EAP")
head(eap_skills)
dim(eap_skills)
## Sonuçları birleştir
gdina_out <- cbind(mastery_probs, eap_skills)

## İlk satırlara göz at
head(gdina_out)

## 0) EAP'i 0/1 sınıflara çevir
eap_cls <- as.data.frame((as.matrix(eap_skills) >= 0.5) + 0L)
theta   <- as.numeric(theta_rasch$Yetenek)

# RASCH YETENEK PUANLARI İLE G-DINA 0/1 USTALIK SINIFLAMALARI
# Nokta-çift serili (Point-Biserial) korelasyon

# A1, A2 ve A3 için korelasyon katsayıları
rpb_A1 <- cor(theta, eap_cls$A1, method = "pearson")
rpb_A2 <- cor(theta, eap_cls$A2, method = "pearson")
rpb_A3 <- cor(theta, eap_cls$A3, method = "pearson")

# Korelasyon katsayılarını birlikte göster
round(c(
  A1 = rpb_A1,
  A2 = rpb_A2,
  A3 = rpb_A3
), 3)

# Korelasyonların anlamlılık testleri ve %95 güven aralıkları
cor.test(theta, eap_cls$A1, method = "pearson")
cor.test(theta, eap_cls$A2, method = "pearson")
cor.test(theta, eap_cls$A3, method = "pearson")


# RASCH SÜREKLİ YETENEK PUANLARI İLE
# G-DINA USTALIK OLASILIKLARI ARASINDA
# SPEARMAN SIRA FARKLARI KORELASYONU

# G-DINA ustalık olasılıklarını veri çerçevesine dönüştür
mp <- as.data.frame(mastery_probs)

# A1, A2 ve A3 için Spearman korelasyon katsayıları
rho_A1 <- cor(theta, mp$A1, method = "spearman")
rho_A2 <- cor(theta, mp$A2, method = "spearman")
rho_A3 <- cor(theta, mp$A3, method = "spearman")

# Korelasyon katsayılarını birlikte göster
round(c(
  A1 = rho_A1,
  A2 = rho_A2,
  A3 = rho_A3
), 3)

# A1, A2 ve A3 için anlamlılık testleri
# exact = FALSE: bağlı sıralamalar (ties) bulunabileceği için
cor.test(theta, mp$A1, method = "spearman", exact = FALSE)
cor.test(theta, mp$A2, method = "spearman", exact = FALSE)
cor.test(theta, mp$A3, method = "spearman", exact = FALSE)

# ============================================================
# A1, A2, A3 DEĞİŞKENLERİNİN EŞLEŞMESİNİ KONTROL ET
# ============================================================

# 1. Nesnelerin sütun adlarını kontrol et
cat("mastery_probs sütun adları:\n")
print(colnames(mastery_probs))

cat("\neap_skills sütun adları:\n")
print(colnames(eap_skills))

cat("\neap_cls sütun adları:\n")
print(colnames(eap_cls))


# 2. İlk 10 öğrenci için değerleri yan yana göster
kontrol <- data.frame(
  MP_A1  = mastery_probs[, "A1"],
  EAP_A1 = eap_skills[, "A1"],
  CLS_A1 = eap_cls$A1,
  
  MP_A2  = mastery_probs[, "A2"],
  EAP_A2 = eap_skills[, "A2"],
  CLS_A2 = eap_cls$A2,
  
  MP_A3  = mastery_probs[, "A3"],
  EAP_A3 = eap_skills[, "A3"],
  CLS_A3 = eap_cls$A3
)

head(kontrol, 10)


# 3. mastery_probs >= .50 ile eap_cls gerçekten aynı mı?
cat("\nMP >= .50 ile eap_cls eşleşme oranları:\n")

print(c(
  A1 = mean((mastery_probs[, "A1"] >= 0.5) == eap_cls$A1),
  A2 = mean((mastery_probs[, "A2"] >= 0.5) == eap_cls$A2),
  A3 = mean((mastery_probs[, "A3"] >= 0.5) == eap_cls$A3)
))


# 4. mastery_probs ile eap_skills arasındaki korelasyonları kontrol et
cat("\nmastery_probs ile eap_skills korelasyonları:\n")

print(c(
  A1 = cor(mastery_probs[, "A1"], eap_skills[, "A1"]),
  A2 = cor(mastery_probs[, "A2"], eap_skills[, "A2"]),
  A3 = cor(mastery_probs[, "A3"], eap_skills[, "A3"])
))


# 5. Rasch theta ile mastery_probs korelasyon matrisi
# Sadece aynı isimli becerilere değil TÜM çapraz eşleşmelere bakıyoruz
cat("\nRasch theta ile mastery_probs Spearman korelasyonları:\n")

print(c(
  A1 = cor(theta, mastery_probs[, "A1"], method = "spearman"),
  A2 = cor(theta, mastery_probs[, "A2"], method = "spearman"),
  A3 = cor(theta, mastery_probs[, "A3"], method = "spearman")
))


# 6. G-DINA ustalık olasılıklarının betimsel istatistikleri
cat("\nUstalık olasılıklarının özetleri:\n")

print(summary(as.data.frame(mastery_probs)))


# 7. Her beceride 0/1 sınıflarının frekansları
cat("\neap_cls sınıf frekansları:\n")

print(table(eap_cls$A1))
print(table(eap_cls$A2))
print(table(eap_cls$A3))


# ============================================================
# A1'DE NEGATİF SPEARMAN KORELASYONUNUN KAYNAĞINI İNCELE
# ============================================================

# A1 için analiz veri seti
A1_kontrol <- data.frame(
  theta = theta,
  A1_olasilik = mastery_probs[, "A1"],
  A1_sinif = eap_cls$A1
)

# 1. A1 = 0 grubunda Spearman korelasyonu
cat("A1 = 0 grubunda theta - ustalık olasılığı Spearman:\n")
print(
  cor.test(
    A1_kontrol$theta[A1_kontrol$A1_sinif == 0],
    A1_kontrol$A1_olasilik[A1_kontrol$A1_sinif == 0],
    method = "spearman",
    exact = FALSE
  )
)

# 2. A1 = 1 grubunda Spearman korelasyonu
cat("\nA1 = 1 grubunda theta - ustalık olasılığı Spearman:\n")
print(
  cor.test(
    A1_kontrol$theta[A1_kontrol$A1_sinif == 1],
    A1_kontrol$A1_olasilik[A1_kontrol$A1_sinif == 1],
    method = "spearman",
    exact = FALSE
  )
)

# 3. A1 = 0 ve A1 = 1 gruplarının ortalama Rasch theta değerleri
cat("\nA1 sınıflarına göre Rasch theta ortalamaları:\n")
print(
  aggregate(theta ~ A1_sinif, data = A1_kontrol, mean)
)

# 4. A1 sınıflarına göre Rasch theta medyanları
cat("\nA1 sınıflarına göre Rasch theta medyanları:\n")
print(
  aggregate(theta ~ A1_sinif, data = A1_kontrol, median)
)

# 5. A1 sınıflarına göre ustalık olasılığı ortalamaları
cat("\nA1 sınıflarına göre ustalık olasılığı ortalamaları:\n")
print(
  aggregate(A1_olasilik ~ A1_sinif, data = A1_kontrol, mean)
)

# 6. A1 olasılığı ile theta'nın saçılım grafiği
plot(
  theta,
  mastery_probs[, "A1"],
  xlab = "Rasch theta",
  ylab = "G-DINA A1 Ustalık Olasılığı",
  main = "Rasch theta - A1 Ustalık Olasılığı",
  pch = 16,
  cex = 0.4
)

# .50 sınıflama eşiğini göster
abline(h = 0.50, lty = 2)

# LOWESS eğrisi ekle
lines(
  lowess(theta, mastery_probs[, "A1"]),
  lwd = 2
)




# G-DINA sınıflama doğruluğu ve tutarlılığı(güvenirlik kanıtı)
ca_sonuc <- CA(gdina_fit)

# Sonucu görüntüle
ca_sonuc

# Çıktıdaki nesne adlarını kontrol et
names(ca_sonuc)
str(ca_sonuc)

ca_sonuc$CCM

str(ca_sonuc$CCM)
packageVersion("GDINA")
?CA

## theta_rasch$Yetenek  ve  mastery_probs (A1, A2, A3) scatter plot çizimi

mp    <- as.data.frame(mastery_probs)  # A1, A2, A3 sütunları

par(mfrow = c(1, 3))  # 3 grafiği yan yana çiz

# A1
plot(theta, mp$A1,
     xlab = "Rasch θ (Tüm Test)",
     ylab = "G-DINA Ustalık Olasılığı (A1)",
     main = "A1: θ vs P(Ustalık)",
     pch = 16, cex = 0.4)

# A2
plot(theta, mp$A2,
     xlab = "Rasch θ (Tüm Test)",
     ylab = "G-DINA Ustalık Olasılığı (A2)",
     main = "A2: θ vs P(Ustalık)",
     pch = 16, cex = 0.4)

# A3
plot(theta, mp$A3,
     xlab = "Rasch θ (Tüm Test)",
     ylab = "G-DINA Ustalık Olasılığı (A3)",
     main = "A3: θ vs P(Ustalık)",
     pch = 16, cex = 0.4)


## PEARSON KORELASYON BAKILACAK 1. G-DINA ustalık olasılıklarını (A1, A2, A3) al
mp <- as.data.frame(personparm(gdina_fit, what = "mp"))
# gerekirse: colnames(mp) <- c("A1","A2","A3")


## 2. Rasch yetenek vektörü (16 maddelik test)
theta_rasch_vec <- as.numeric(theta_rasch$Yetenek)

## 3. Logit dönüşümü için fonksiyon (0 ve 1'lere küçük düzeltme)
logit_fun <- function(p){
  eps <- 1e-6
  p[p <= 0] <- eps
  p[p >= 1] <- 1 - eps
  log(p / (1 - p))
}

## 4. A1, A2, A3 için logit değerlerini hesapla
mp_logit <- as.data.frame(lapply(mp, logit_fun))
# kolon adları yine A1, A2, A3 olacak

## 5. Pearson korelasyonlarını hesapla (Rasch θ ile logit(p))
cor_A1 <- cor(theta_rasch_vec, mp_logit$A1, method = "pearson")
cor_A2 <- cor(theta_rasch_vec, mp_logit$A2, method = "pearson")
cor_A3 <- cor(theta_rasch_vec, mp_logit$A3, method = "pearson")

round(cbind(
  A1 = cor_A1,
  A2 = cor_A2,
  A3 = cor_A3
), 3)
cor.test(theta_rasch_vec, mp_logit$A1, method = "pearson")

cor.test(theta_rasch_vec, mp_logit$A2, method = "pearson")
lapply(mp_logit, function(x)
  cor.test(theta_rasch_vec, x, method = "pearson"))

## --- RASCH: b (madde zorlukları) güvenli çıkarım ---

get_b_rasch <- function(mod){
  if ("item" %in% names(mod) && "xsi.item" %in% colnames(mod$item)) {
    out <- mod$item[, c("item","xsi.item")]
    colnames(out) <- c("Madde","b_Rasch")
    return(out)
  }
  if ("xsi" %in% names(mod)) {
    xs <- as.data.frame(mod$xsi)
    nm <- colnames(xs)
    labcol <- nm[grepl("label", nm, ignore.case = TRUE)][1]
    valcol <- nm[grepl("^xsi$|est|value", nm, ignore.case = TRUE)][1]
    if (!is.na(labcol) && !is.na(valcol)) {
      keep <- grepl("^q\\d+_Cat1$", xs[[labcol]])
      out <- xs[keep, c(labcol, valcol)]
      colnames(out) <- c("Madde","b_Rasch")
      out$Madde <- sub("_Cat1$", "", out$Madde)
      return(out)
    }
  }
  stop("Rasch b değerleri çıkarılamadı: Beklenen alanlar bulunamadı.")
}

b_tbl <- get_b_rasch(rasch_model)

gs_mat <- GDINA::itemparm(gdina_fit, what = "gs")

if ("g" %in% colnames(gs_mat) && "s" %in% colnames(gs_mat)) {
  gs_tbl <- data.frame(
    Madde = rownames(gs_mat), 
    g_GDINA = gs_mat[, "g"],
    s_GDINA = gs_mat[, "s"],
    row.names = NULL
  )
} else {
  g_col <- colnames(gs_mat)[grepl("^g", colnames(gs_mat), ignore.case = TRUE)][1]
  s_col <- colnames(gs_mat)[grepl("^s", colnames(gs_mat), ignore.case = TRUE)][1]
  
  if (!is.na(g_col) && !is.na(s_col)) {
    gs_tbl <- data.frame(
      Madde = rownames(gs_mat), 
      g_GDINA = gs_mat[, g_col],
      s_GDINA = gs_mat[, s_col],
      row.names = NULL
    )
  } else {
    stop("GDINA itemparm çıktısında g (tahmin) veya s (kayma) parametre sütunları bulunamadı.")
  }
}

gs_tbl$Madde <- gsub("Item\\s", "q", gs_tbl$Madde)

param_tab <- merge(b_tbl, gs_tbl, by = "Madde", all = TRUE)

param_tab <- param_tab[grepl("^q\\d+$", param_tab$Madde), ]

param_tab <- param_tab[order(as.numeric(sub("^q", "", param_tab$Madde))), ]

param_tab

# param_tab tablosundaki sayısal sütunları yuvarlama
param_tab_yuvarlanmis <- param_tab %>%
  mutate(
    b_Rasch = round(b_Rasch, 2),
    g_GDINA = round(g_GDINA, 2),
    s_GDINA = round(s_GDINA, 2)
  )

# Yuvarlanmış çıktıyı görüntüleme
param_tab_yuvarlanmis
## 1–3) Her öznitelik için:
##     (1) lojistik regresyon: y ~ theta
##     (2) θ* = -α/β (P=0.50)
##     (3) θ >= θ*  → 0/1
get_cut <- function(y, theta){
  fit <- glm(y ~ theta, family = binomial())
  co  <- coef(fit)
  theta_star <- -unname(co[1]) / unname(co[2])            # (2)
  theta_bin  <- as.integer(theta >= theta_star)            # (3)
  list(theta_star = theta_star, theta_bin = theta_bin)
}

res <- lapply(eap_cls, get_cut, theta = theta)

## θ* değerleri (her attribute için)
theta_star_vec <- sapply(res, `[[`, "theta_star")

## θ’ların 0/1 dönüşümü (her attribute için)
theta_bin_by_attr <- as.data.frame(lapply(res, `[[`, "theta_bin"))
colnames(theta_bin_by_attr) <- paste0("ThetaBin_", colnames(eap_cls))

## Hızlı bakış:
theta_star_vec
head(theta_bin_by_attr)

## --- A2 alt test: Rasch + lojistik kesme (θ*) ---
idx_A2   <- c(1,2,3,15,16)
veri_A2  <- as.matrix(veri1[, idx_A2])

fit_rasch_A2 <- TAM::tam.mml(resp = veri_A2, irtmodel = "Rasch")
theta_A2     <- as.numeric(TAM::tam.wle(fit_rasch_A2)$theta)

y_A2 <- as.integer(eap_cls$A2)  # GDINA'dan A2 0/1 (eşik=0.5)

fit_log_A2     <- glm(y_A2 ~ theta_A2, family = binomial())
b               <- coef(fit_log_A2)
theta_star_A2   <- -unname(b[1]) / unname(b[2])
theta_bin_A2    <- as.integer(theta_A2 >= theta_star_A2)

theta_star_A2
head(theta_bin_A2)
# MADDE VE KİŞİ UYUM İSTATİSTİKLERİ
fit_item_A2 <- TAM::tam.fit(fit_rasch_A2)

fit_item_A2$itemfit
personfit_A2 <- TAM::tam.personfit(fit_rasch_A2)

head(personfit_A2)


ozet_kisi <- data.frame(
  Istatistik = c("Min", "1. Çeyrek", "Ortalama",
                 "Medyan", "3. Çeyrek", "Maksimum"),
  
  `Infit MNSQ` = c(
    min(personfit_A2$infitPerson, na.rm = TRUE),
    quantile(personfit_A2$infitPerson, .25, na.rm = TRUE),
    mean(personfit_A2$infitPerson, na.rm = TRUE),
    median(personfit_A2$infitPerson, na.rm = TRUE),
    quantile(personfit_A2$infitPerson, .75, na.rm = TRUE),
    max(personfit_A2$infitPerson, na.rm = TRUE)
  ),
  
  `Infit t` = c(
    min(personfit_A2$infitPerson_t, na.rm = TRUE),
    quantile(personfit_A2$infitPerson_t, .25, na.rm = TRUE),
    mean(personfit_A2$infitPerson_t, na.rm = TRUE),
    median(personfit_A2$infitPerson_t, na.rm = TRUE),
    quantile(personfit_A2$infitPerson_t, .75, na.rm = TRUE),
    max(personfit_A2$infitPerson_t, na.rm = TRUE)
  ),
  
  `Outfit MNSQ` = c(
    min(personfit_A2$outfitPerson, na.rm = TRUE),
    quantile(personfit_A2$outfitPerson, .25, na.rm = TRUE),
    mean(personfit_A2$outfitPerson, na.rm = TRUE),
    median(personfit_A2$outfitPerson, na.rm = TRUE),
    quantile(personfit_A2$outfitPerson, .75, na.rm = TRUE),
    max(personfit_A2$outfitPerson, na.rm = TRUE)
  ),
  
  `Outfit t` = c(
    min(personfit_A2$outfitPerson_t, na.rm = TRUE),
    quantile(personfit_A2$outfitPerson_t, .25, na.rm = TRUE),
    mean(personfit_A2$outfitPerson_t, na.rm = TRUE),
    median(personfit_A2$outfitPerson_t, na.rm = TRUE),
    quantile(personfit_A2$outfitPerson_t, .75, na.rm = TRUE),
    max(personfit_A2$outfitPerson_t, na.rm = TRUE)
  )
)

round(ozet_kisi[, -1], 2)
ozet_kisi


# table(RASCH=theta_bin_A2, GDINA=y_A2)

# --- 3. A2 alt test Rasch yetenek puanı İLE GDINA A2_logit arasında pearson ---
# --- 1. G-DINA A2 ustalık olasılıklarını al ---
# 1) G-DINA A2 ustalık olasılıkları
mp <- GDINA::personparm(gdina_fit, what = "mp")
p_A2 <- as.numeric(mp[, "A2"])

# 2) Güvenli logit fonksiyonu (0 ve 1'i sıkıştırarak)
safe_logit <- function(p){
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)  # 0 ve 1'i kes
  log(p / (1 - p))
}

logit_A2 <- safe_logit(p_A2)

# 3) A2 alt test Rasch yetenekleri
theta_A2_vec <- as.numeric(export_df$RASCH_A2_Theta)

# 4) Pearson korelasyonu
cor_A2_RaschA2 <- cor(theta_A2_vec, logit_A2,
                      method = "pearson",
                      use    = "complete.obs")

round(cor_A2_RaschA2, 3)
# 1. G-DINA A2 ustalık olasılıkları
mp <- GDINA::personparm(gdina_fit, what = "mp")
p_A2 <- as.numeric(mp[, "A2"])

# 2. Güvenli logit dönüşümü
safe_logit <- function(p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  log(p / (1 - p))
}

logit_A2 <- safe_logit(p_A2)

# 3. A2 alt test Rasch yetenek puanları
theta_A2_vec <- theta_A2

# 4. Pearson korelasyonu
cor.test(
  theta_A2_vec,
  logit_A2,
  method = "pearson"
)

# 5. Saçılım grafiği
plot(
  theta_A2_vec,
  p_A2,
  pch = 16,
  col = rgb(0, 0, 1, 0.4),
  xlab = "Rasch A2 Yetenek (Theta)",
  ylab = "G-DINA A2 Ustalık Olasılığı",
  main = "Rasch A2 Yetenek ile G-DINA A2 Ustalık Olasılığı"
)


# 1. G-DINA A2 ustalık olasılıkları
p_A2 <- as.numeric(mp[, "A2"])   # mp zaten: personparm(gdina_fit, "mp")

# 2. Scatter Plot
plot(theta_A2_vec, p_A2,
     pch = 16,
     col = rgb(0, 0, 1, 0.4),
     xlab = "Rasch A2 Yetenek (Theta)",
     ylab = "G-DINA A2 Ustalık Olasılığı",
     main = "Rasch A2 Yetenek vs G-DINA A2 Mastery Probability")

# 3. LOWESS eğrisi
lines(lowess(theta_A2_vec, p_A2), col = "red", lwd = 2)


export_df <- data.frame(
  GDINA_A2 = as.integer(eap_cls$A2),
  RASCH_A2_Theta = as.numeric(theta_A2),
  RASCH_A2_Class = as.integer(theta_bin_A2)
)

export_df$Group <- with(
  export_df,
  ifelse(
    GDINA_A2 == 0 & RASCH_A2_Class == 0, "G0R0",
    ifelse(
      GDINA_A2 == 1 & RASCH_A2_Class == 1, "G1R1",
      ifelse(
        GDINA_A2 == 0 & RASCH_A2_Class == 1, "G0R1",
        "G1R0"
      )
    )
  )
)

export_df$Group <- factor(
  export_df$Group,
  levels = c("G0R0", "G0R1", "G1R0", "G1R1")
)

# ANOVA TESTİ
export_df$Group <- with(export_df,
                        ifelse(GDINA_A2 == 0 & RASCH_A2_Class == 0, "G0R0",   # uyumlu - usta değil
                               ifelse(GDINA_A2 == 1 & RASCH_A2_Class == 1, "G1R1",   # uyumlu - usta
                                      ifelse(GDINA_A2 == 0 & RASCH_A2_Class == 1, "G0R1",   # uyumsuz
                                             "G1R0"))))                                      # uyumsuz


export_df$Group <- factor(export_df$Group,
                          levels = c("G0R0","G0R1","G1R0","G1R1"))
table(export_df$Group)

theta_A2 = export_df$RASCH_A2_Theta

anova_model <- aov(RASCH_A2_Theta ~ Group, data = export_df)
summary(anova_model)

if (!requireNamespace("effectsize", quietly = TRUE)) install.packages("effectsize")
library(effectsize)

eta_squared(anova_model)

TukeyHSD(anova_model)

aggregate(RASCH_A2_Theta ~ Group, data = export_df, mean)
aggregate(RASCH_A2_Theta ~ Group, data = export_df, sd)

library(ggplot2)

ggplot(export_df, aes(x = Group, y = RASCH_A2_Theta)) +
  geom_boxplot(fill="skyblue") +
  theme_minimal() +
  labs(
    title="Rasch A2 Yetenek Puanlarının GDINA-Rasch Uyum Gruplarına Göre Dağılımı",
    x="Sınıflama Grubu",
    y="Rasch A2 Theta"
  )




# ============================================================
# A2 RASCH ALT TEST YETENEK PUANLARI İLE
# G-DINA A2 0/1 USTALIK SINIFLAMASI ARASINDA
# NOKTA-ÇİFT SERİLİ KORELASYON
# ============================================================

# Nokta-çift serili korelasyon katsayısı
rpb_A2_alt <- cor(
  theta_A2,
  eap_cls$A2,
  method = "pearson"
)

# Korelasyon katsayısını göster
round(rpb_A2_alt, 3)

# Anlamlılık testi ve %95 güven aralığı
cor.test(
  theta_A2,
  eap_cls$A2,
  method = "pearson"
)


# ============================================================
# A2 RASCH ALT TEST SÜREKLİ YETENEK PUANLARI İLE
# G-DINA A2 USTALIK OLASILIKLARI ARASINDA
# SPEARMAN KORELASYONU
# ============================================================

# Spearman korelasyon katsayısı
rho_A2_alt_mp <- cor(
  theta_A2,
  mastery_probs[, "A2"],
  method = "spearman"
)

# Korelasyon katsayısını göster
round(rho_A2_alt_mp, 3)

# Anlamlılık testi
cor.test(
  theta_A2,
  mastery_probs[, "A2"],
  method = "spearman",
  exact = FALSE
)

### --- A2 ALT TESTİ: RASCH ANALİZ PAKET KODU ---

library(TAM)
library(mirt)        # Q3 için
library(psych)
library(eRm)         # Wright map için

# 1. Veri seçimi (A2 maddeleri: 1,2,3,15,16)
idx_A2   <- c(1,2,3,15,16)
veri_A2  <- as.matrix(veri1[, idx_A2])

# 2. Rasch modeli
fit_rasch_A2 <- TAM::tam.mml(resp = veri_A2, irtmodel = "Rasch")

# 3. Madde zorluk parametreleri
# Madde zorluk tablosunu doğru yoldan al
x <- as.data.frame(fit_rasch_A2$xsi)
lbl <- if ("xsi.label" %in% names(x)) x[["xsi.label"]] else rownames(x)
item_par_A2 <- data.frame(
  Madde = lbl,
  b     = round(x[["xsi"]], 3),
  SE    = round(x[["se.xsi"]], 3),
  row.names = NULL
)
item_par_A2

# 4. Güvenirlik
EAP_rel_A2 <- fit_rasch_A2$EAP.rel
EAP_rel_A2
WLE_rel_A2 <- TAM::tam.wle(fit_rasch_A2)$WLE.rel
WLE_rel_A2
library(eRm)
wle_obj   <- TAM::tam.wle(fit_rasch_A2)
theta_hat <- as.numeric(wle_obj$theta)
se_theta  <- as.numeric(wle_obj$errorWLE)

var_theta <- stats::var(theta_hat, na.rm = TRUE)
PSI_form  <- (var_theta - mean(se_theta^2, na.rm = TRUE)) / var_theta
PSI_form

# Ayrım ve strata
G_person      <- sqrt( PSI_form / (1 - PSI_form) )
Strata_person <- (4 * G_person + 1) / 3
c(PSI = PSI_form, Separation = G_person, Strata = Strata_person)



# 5. Item Fit
itemfit_A2 <- TAM::tam.fit(fit_rasch_A2)

# Sadece gerekli sütunları alalım
itemfit_tab_A2 <- itemfit_A2$itemfit[, c("parameter", "Infit", "Infit_t", "Outfit", "Outfit_t")]
itemfit_tab_A2

pf_A2 <- TAM::tam.personfit(fit_rasch_A2)
pf_summary_A2 <- summary(pf_A2)
pf_misfit_rate <- mean(pf_A2$infitPerson > 1.4)
pf_summary_A2
# 7. Yerel Bağımsızlık – Q3
mod_mirt_A2 <- mirt(veri_A2, 1)
Q3_A2 <- residuals(mod_mirt_A2, type="Q3")
MADaQ3_A2 <- mean(Q3_A2[lower.tri(Q3_A2)])
maxQ3_A2 <- max(Q3_A2[lower.tri(Q3_A2)])

# 8. Test Information Function (TIF)
theta_grid <- seq(-4, 4, length=200)
info_A2 <- TAM::IRT.informationCurves(fit_rasch_A2, Theta = cbind(theta_grid))

# 9. Wright Map (Person–Item Map)
# plotPImap(RaschModel(veri_A2))   # İstersek açılacak – yoruma hazır


### --- ÇIKTILAR ---

cat("\n--- MADDE PARAMETRELERİ (A2) ---\n")
print(item_par_A2)

cat("\n--- GÜVENİRLİK ---\n")
cat("EAP Reliability:", EAP_rel_A2, "\n")
cat("WLE Reliability:", WLE_rel_A2, "\n")
cat("PSI (Person Separation Index):", PSI_A2, "\n")

cat("\n--- ITEM FIT (A2) ---\n")
print(itemfit_tab_A2)

cat("\n--- PERSON FIT (A2) ---\n")
print(pf_summary_A2)
cat("\nMisfit oranı (Infit > 1.4):", round(pf_misfit_rate*100, 2), "%\n")

cat("\n--- YEREL BAĞIMSIZLIK (Q3) ---\n")
cat("MADaQ3:", round(MADaQ3_A2, 3), "\n")
cat("Max Q3:", round(maxQ3_A2, 3), "\n")

cat("\n--- NOT ---\n")
cat("A2 alt testinde madde sayısı az olduğu için tek boyutluluk testi sınırlı yorumlanmalıdır.\n")

x

# A2 Sınıflama Tutarsızlık Heatmap’i
install.packages("pheatmap")
library(pheatmap)
library(dplyr)
#--- 1. A2 maddelerini seç ---
a2_items <- c("q1","q2","q3","q15","q16")
veri_A2mat <- veri1[, a2_items]

# --- 2. Sınıflama farklarını belirle ---
# GDINA_A2 = 0/1
# RASCH_A2_Class = 0/1
export_df$Mismatch_A2 <- ifelse(export_df$GDINA_A2 != export_df$RASCH_A2_Class, 1, 0)

# --- 3. Yalnızca tutarsız sınıflanan öğrencileri filtrele ---
idx_mismatch <- which(export_df$Mismatch_A2 == 1)

heat_data <- veri_A2mat[idx_mismatch, ]

# --- 4. Heatmap oluşturmak için veriyi matris olarak hazırla ---
heat_matrix <- as.matrix(heat_data)
install.packages("pheatmap")
library(pheatmap)

pheatmap(
  heat_matrix,
  cluster_rows = TRUE,
  cluster_cols = TRUE,
  color = colorRampPalette(c("blue", "grey"))(100),
  main = "A2 Sınıflama Tutarsızlığı Gösteren Öğrencilerin Madde Yanıt Örüntüsü",
  fontsize_row = 6
)
#MADDE BAZLI LOJİSTİK REGRESYON
#1) Tutarsızlık değişkeni oluştur
export_df$Mismatch <- ifelse(export_df$GDINA_A2 != export_df$RASCH_A2_Class, 1, 0)
names(export_df)

## --- 1) Madde verisini ve sınıflama verisini birleştir ---
# veri1 = q1–q16 madde yanıtları (senin önceki kodundan geliyor)
# export_df = GDINA, Rasch, MIRT sınıflamaları ve Mismatch değişkeni

full_df <- cbind(veri1, export_df)


## --- 2) A2 için tutarsızlık değişkeni oluştur ---
full_df$Mismatch_A2 <- ifelse(full_df$GDINA_A2 != full_df$RASCH_A2_Class, 1, 0)


## --- 3) Madde isimlerini belirle ---
item_cols <- paste0("q", 1:16)


## --- 4) Lojistik regresyon formülünü oluştur ---
formula_str <- paste("Mismatch_A2 ~", paste(item_cols, collapse = " + "))


## --- 5) Modeli kur ---
model_A2 <- glm(
  as.formula(formula_str),
  data = full_df,
  family = binomial
)


## --- 6) Sonuçların Özeti ---
summary(model_A2)


## --- 7) Odds Ratio'ların hesaplanması ---
odds_ratios <- exp(coef(model_A2))
odds_ratios

#A2 sınıflama tutarsızlığında A1 ve A3 yüklemelerinin etkisini test etmek
# --- 1) Madde kümelerini tanımla ---
A2_only  <- c("q1","q2","q3","q15","q16")
A2_A3    <- c("q8","q10","q11","q12")
A1_A2_A3 <- c("q13","q14")
# --- Madde seti skor fonksiyonu ---
compute_score <- function(df, items){
  rowMeans(df[, items], na.rm = TRUE)
}

# --- Skorları hesapla ---
veri1$A2_only_score   <- compute_score(veri1, A2_only)
veri1$A2_A3_score     <- compute_score(veri1, A2_A3)
veri1$A1_A2_A3_score  <- compute_score(veri1, A1_A2_A3)

# --- Tutarsızlık değişkenini ekle ---
veri1$Mismatch_A2 <- export_df$Mismatch_A2

# --- Lojistik model ---
model_mdim <- glm(Mismatch_A2 ~ A2_only_score + A2_A3_score + A1_A2_A3_score,
                  family = binomial, data = veri1)
summary(model_mdim)
exp(coef(model_mdim))
round(exp(cbind(OR = coef(model_mdim), confint(model_mdim))), 3)

library(mirt)

#  MIRT model tanımı (madde POZİSYONLARINA göre)
model <- mirt.model('
F1 = 4-8
F2 = 1-3,14-16
F3 = 9-13
')

# Modeli uydur (telafi edici, 2PL)
fit_mirt_3d <- mirt(
  data     = veri1,     # sütun sırası q1..q16 ise bu aralıklar doğrudur
  model    = model,
  itemtype = "2PL",
  method   = "EM"
)

# EAP yetenek kestirimleri
theta_3d <- as.data.frame(fscores(fit_mirt_3d, method = "EAP"))
colnames(theta_3d) <- c("Theta_F1","Theta_F2","Theta_F3")

head(theta_3d)



# ============================================================
# MIRT SÜREKLİ YETENEK PUANLARI İLE
# G-DINA USTALIK OLASILIKLARI ARASINDA
# SPEARMAN KORELASYONU
# ============================================================

# A1: MIRT F1 - G-DINA A1
rho_MIRT_A1 <- cor(
  theta_3d$Theta_F1,
  mastery_probs[, "A1"],
  method = "spearman"
)

# A2: MIRT F2 - G-DINA A2
rho_MIRT_A2 <- cor(
  theta_3d$Theta_F2,
  mastery_probs[, "A2"],
  method = "spearman"
)

# A3: MIRT F3 - G-DINA A3
rho_MIRT_A3 <- cor(
  theta_3d$Theta_F3,
  mastery_probs[, "A3"],
  method = "spearman"
)

# Korelasyon katsayılarını birlikte göster
round(c(
  A1 = rho_MIRT_A1,
  A2 = rho_MIRT_A2,
  A3 = rho_MIRT_A3
), 3)

# Anlamlılık testleri
cor.test(
  theta_3d$Theta_F1,
  mastery_probs[, "A1"],
  method = "spearman",
  exact = FALSE
)

cor.test(
  theta_3d$Theta_F2,
  mastery_probs[, "A2"],
  method = "spearman",
  exact = FALSE
)

cor.test(
  theta_3d$Theta_F3,
  mastery_probs[, "A3"],
  method = "spearman",
  exact = FALSE
)
# ============================================================
# MIRT F1 - G-DINA A1 NEGATİF SPEARMAN İLİŞKİSİNİN
# KAYNAĞINI İNCELE
# ============================================================

# A1 için kontrol veri seti
MIRT_A1_kontrol <- data.frame(
  Theta_F1    = theta_3d$Theta_F1,
  A1_olasilik = mastery_probs[, "A1"],
  A1_sinif    = eap_cls$A1
)

# ------------------------------------------------------------
# 1. A1 = 0 grubunda MIRT F1 ile A1 ustalık olasılığı
#    arasındaki Spearman korelasyonu
# ------------------------------------------------------------

cat("A1 = 0 grubunda MIRT F1 - A1 ustalık olasılığı Spearman:\n")

print(
  cor.test(
    MIRT_A1_kontrol$Theta_F1[MIRT_A1_kontrol$A1_sinif == 0],
    MIRT_A1_kontrol$A1_olasilik[MIRT_A1_kontrol$A1_sinif == 0],
    method = "spearman",
    exact = FALSE
  )
)

# ------------------------------------------------------------
# 2. A1 = 1 grubunda MIRT F1 ile A1 ustalık olasılığı
#    arasındaki Spearman korelasyonu
# ------------------------------------------------------------

cat("\nA1 = 1 grubunda MIRT F1 - A1 ustalık olasılığı Spearman:\n")

print(
  cor.test(
    MIRT_A1_kontrol$Theta_F1[MIRT_A1_kontrol$A1_sinif == 1],
    MIRT_A1_kontrol$A1_olasilik[MIRT_A1_kontrol$A1_sinif == 1],
    method = "spearman",
    exact = FALSE
  )
)

# ------------------------------------------------------------
# 3. A1 = 0 ve A1 = 1 gruplarının MIRT F1 ortalamaları
# ------------------------------------------------------------

cat("\nA1 sınıflarına göre MIRT F1 ortalamaları:\n")

print(
  aggregate(
    Theta_F1 ~ A1_sinif,
    data = MIRT_A1_kontrol,
    mean
  )
)

# ------------------------------------------------------------
# 4. A1 = 0 ve A1 = 1 gruplarının MIRT F1 medyanları
# ------------------------------------------------------------

cat("\nA1 sınıflarına göre MIRT F1 medyanları:\n")

print(
  aggregate(
    Theta_F1 ~ A1_sinif,
    data = MIRT_A1_kontrol,
    median
  )
)

# ------------------------------------------------------------
# 5. A1 sınıflarına göre ustalık olasılığı ortalamaları
# ------------------------------------------------------------

cat("\nA1 sınıflarına göre ustalık olasılığı ortalamaları:\n")

print(
  aggregate(
    A1_olasilik ~ A1_sinif,
    data = MIRT_A1_kontrol,
    mean
  )
)

# ------------------------------------------------------------
# 6. A1 sınıflarındaki öğrenci sayıları
# ------------------------------------------------------------

cat("\nA1 sınıf frekansları:\n")

print(
  table(MIRT_A1_kontrol$A1_sinif)
)

# ------------------------------------------------------------
# 7. MIRT F1 ile G-DINA A1 ustalık olasılığı saçılım grafiği
# ------------------------------------------------------------

plot(
  theta_3d$Theta_F1,
  mastery_probs[, "A1"],
  xlab = "MIRT F1 Yetenek Puanı",
  ylab = "G-DINA A1 Ustalık Olasılığı",
  main = "MIRT F1 - G-DINA A1 Ustalık Olasılığı",
  pch = 16,
  cex = 0.4
)

# .50 ustalık sınıflama eşiği
abline(h = 0.50, lty = 2)

# LOWESS eğrisi
lines(
  lowess(
    theta_3d$Theta_F1,
    mastery_probs[, "A1"]
  ),
  lwd = 2
)

# ============================================================
# MIRT SÜREKLİ YETENEK PUANLARI İLE
# G-DINA 0/1 USTALIK SINIFLAMALARI ARASINDA
# NOKTA-ÇİFT SERİLİ (POINT-BISERIAL) KORELASYON
# ============================================================

# F1 - A1
rpb_MIRT_A1 <- cor(
  theta_3d$Theta_F1,
  eap_cls$A1,
  method = "pearson"
)

# F2 - A2
rpb_MIRT_A2 <- cor(
  theta_3d$Theta_F2,
  eap_cls$A2,
  method = "pearson"
)

# F3 - A3
rpb_MIRT_A3 <- cor(
  theta_3d$Theta_F3,
  eap_cls$A3,
  method = "pearson"
)

# Korelasyon katsayılarını birlikte göster
round(c(
  A1 = rpb_MIRT_A1,
  A2 = rpb_MIRT_A2,
  A3 = rpb_MIRT_A3
), 3)

# Anlamlılık testleri ve %95 güven aralıkları
cor.test(
  theta_3d$Theta_F1,
  eap_cls$A1,
  method = "pearson"
)

cor.test(
  theta_3d$Theta_F2,
  eap_cls$A2,
  method = "pearson"
)

cor.test(
  theta_3d$Theta_F3,
  eap_cls$A3,
  method = "pearson"
)






# ==========================================
# GÜVENİRLİK HESAPLAMA
# ==========================================

# 1. EMPİRİK GÜVENİRLİK (Önerilen Yöntem - Çok boyutlu modeller için en güvenilir)
# ==========================================

fs <- fscores(fit_mirt_3d, full.scores = TRUE, full.scores.SE = TRUE)

nf <- extract.mirt(fit_mirt_3d, "nfact")  # 3 boyut
Empirical_Reliability <- numeric(nf)

for (d in 1:nf) {
  # Faktör skorları (ilk 3 sütun: F1, F2, F3)
  scores <- fs[, d]
  
  # Standart hatalar (sonraki 3 sütun: SE_F1, SE_F2, SE_F3)
  se <- fs[, nf + d]
  
  # Empirical güvenirlik formülü: ρ = σ²_θ / (σ²_θ + E(SE²))
  var_scores <- var(scores, na.rm = TRUE)
  mean_se2 <- mean(se^2, na.rm = TRUE)
  
  Empirical_Reliability[d] <- var_scores / (var_scores + mean_se2)
}

names(Empirical_Reliability) <- c("F1", "F2", "F3")
Empirical_Reliability

library(mirt)

# ==========================================
# MARJİNAL GÜVENİRLİK - DOĞRU FORMÜL
# ==========================================

theta_vals <- seq(-4, 4, length.out = 61)
nitems <- extract.mirt(fit_mirt_3d, "nitems")
nf <- extract.mirt(fit_mirt_3d, "nfact")

Marginal_Reliability <- numeric(nf)
params <- coef(fit_mirt_3d, simplify = TRUE)$items

# Faktör skorları varyansı
fscores_mat <- fscores(fit_mirt_3d)
theta_variances <- apply(fscores_mat, 2, var)

for (d in 1:nf) {
  
  info_total <- numeric(length(theta_vals))
  
  for (i in 1:nitems) {
    a_vec <- params[i, 1:nf]
    d_par <- params[i, "d"]
    a_d <- a_vec[d]
    
    for (t in seq_along(theta_vals)) {
      theta <- theta_vals[t]
      theta_vec <- rep(0, nf)
      theta_vec[d] <- theta
      
      z <- sum(a_vec * theta_vec) + d_par
      p <- 1 / (1 + exp(-z))
      
      info_total[t] <- info_total[t] + (a_d^2) * p * (1 - p)
    }
  }
  
  sem2 <- 1 / info_total
  
  weights <- dnorm(theta_vals)
  weights <- weights / sum(weights)
  
  expected_sem2 <- sum(sem2 * weights)
  var_theta <- theta_variances[d]
  
  # !! DOĞRU FORMÜL !!
  # Marjinal güvenirlik = Var(θ) / (Var(θ) + E(SEM²))
  Marginal_Reliability[d] <- var_theta / (var_theta + expected_sem2)
  
  cat("\nBoyut", d, ":\n")
  cat("  E(SEM²):", round(expected_sem2, 4), "\n")
  cat("  Var(θ):", round(var_theta, 4), "\n")
  cat("  Marjinal Güvenirlik:", round(Marginal_Reliability[d], 4), "\n")
}

names(Marginal_Reliability) <- c("F1", "F2", "F3")
Marginal_Reliability
cat("\n════════════════════════════════════════\n")
cat("       GÜVENIRLIK SONUÇLARI\n")
cat("════════════════════════════════════════\n\n")

cat("Empirical Reliability:\n")
print(round(Empirical_Reliability, 3))

cat("\nMarginal Reliability:\n")
print(round(Marginal_Reliability, 3))

cat("\n════════════════════════════════════════\n")
cat("KARŞILAŞTIRMA\n")
cat("════════════════════════════════════════\n\n")

sonuc <- data.frame(
  Boyut = c("F1", "F2", "F3"),
  Maddeler = c("q4-8", "q1-3,14-16", "q9-13"),
  N = c(5, 6, 5),
  Empirical = round(Empirical_Reliability, 3),
  Marginal = round(Marginal_Reliability, 3)
)

print(sonuc, row.names = FALSE)

cat("\n════════════════════════════════════════\n")
cat("YORUM\n")
cat("════════════════════════════════════════\n")
cat("• Empirical reliability KULLANILMALI (çok boyutlu için standart)\n")
cat("• Marginal reliability düşük çünkü:\n")
cat("  - Bazı maddelerin faktör yükleri çok zayıf (q1=0.146, q13=0.100)\n")
cat("  - Test bilgisi yetersiz\n")
cat("\n")
cat("Güvenirlik Yorumu:\n")
cat("  F1: 0.543 - Kabul edilebilir\n")
cat("  F2: 0.468 - Zayıf (daha fazla madde gerekli)\n")
cat("  F3: 0.331 - Çok zayıf (ciddi iyileştirme gerekli)\n")
cat("\n")
cat("ÖNERİLER:\n")
cat("1. F2 ve F3 için daha fazla madde ekleyin\n")
cat("2. Zayıf yüklü maddeleri (q1, q13) çıkarmayı düşünün\n")
cat("3. Model yapısını gözden geçirin (2 boyut deneyin)\n")
cat("════════════════════════════════════════\n")




## --- MIRT yetenekleri vs G-DINA ustalık olasılıkları (A1–A3) SCATTERPLOT ---
par(mfrow = c(1,3))

plot(theta_3d$Theta_F1, mp[,"A1"],
     xlab = "MIRT Theta_F1 (A1)",
     ylab = "G-DINA A1 Ustalık Olasılığı",
     main = "A1: MIRT θ vs P(Ustalık)",
     pch = 16, cex = 0.4)

plot(theta_3d$Theta_F2, mp[,"A2"],
     xlab = "MIRT Theta_F2 (A2)",
     ylab = "G-DINA A2 Ustalık Olasılığı",
     main = "A2: MIRT θ vs P(Ustalık)",
     pch = 16, cex = 0.4)

plot(theta_3d$Theta_F3, mp[,"A3"],
     xlab = "MIRT Theta_F3 (A3)",
     ylab = "G-DINA A3 Ustalık Olasılığı",
     main = "A3: MIRT θ vs P(Ustalık)",
     pch = 16, cex = 0.4)

par(mfrow = c(1,1))














## --- 1. G-DINA ustalık olasılıkları (mp) ve MIRT yetenekleri (theta_3d) hazır varsayılıyor ---
## mp: personparm(gdina_fit, what = "mp") çıktısı (A1, A2, A3 sütunlu)
## theta_3d: data.frame(Theta_F1, Theta_F2, Theta_F3)

# Güvenli logit fonksiyonu (0 ve 1 için küçük düzeltme ile)
logit <- function(p, eps = 1e-6){
  p <- pmin(pmax(p, eps), 1 - eps)
  log(p / (1 - p))
}

# A1, A2, A3 için logit(ustalık olasılığı)
logit_A1 <- logit(mp[, "A1"])
logit_A2 <- logit(mp[, "A2"])
logit_A3 <- logit(mp[, "A3"])

# MIRT faktörlerini vektör haline getir
th_F1 <- as.numeric(theta_3d$Theta_F1)   # A1 ile eşleştirilen faktör
th_F2 <- as.numeric(theta_3d$Theta_F2)   # A2
th_F3 <- as.numeric(theta_3d$Theta_F3)   # A3

# --- 2. Pearson korelasyonlarını hesapla ---
cor_MIRT_GDINA <- c(
  A1 = cor(th_F1, logit_A1, use = "complete.obs", method = "pearson"),
  A2 = cor(th_F2, logit_A2, use = "complete.obs", method = "pearson"),
  A3 = cor(th_F3, logit_A3, use = "complete.obs", method = "pearson")
)

round(cor_MIRT_GDINA, 3)

# A1
cor.test(th_F1, logit_A1, method = "pearson")

# A2
cor.test(th_F2, logit_A2, method = "pearson")

# A3
cor.test(th_F3, logit_A3, method = "pearson")

## --- MIRT yeteneklerine göre lojistik kesme noktası (θ*) ve 0/1 sınıflama ---

## Önkoşul: theta_3d (Theta_F1, Theta_F2, Theta_F3) ve eap_cls (A1,A2,A3) hazır olmalı
stopifnot(exists("theta_3d"), exists("eap_cls"))

## 1) MIRT faktörleriyle attribute eşlemesi
attr_factor_map <- list(
  A1 = as.numeric(theta_3d$Theta_F1),
  A2 = as.numeric(theta_3d$Theta_F2),
  A3 = as.numeric(theta_3d$Theta_F3)
)

## 2) Lojistik regresyon fonksiyonu (Rasch ile karışmaması için farklı isimler)
get_cut_mirt <- function(y, th){
  fit <- glm(y ~ th, family = binomial())
  b   <- coef(fit)
  cut_mirt <- -unname(b[1]) / unname(b[2])     # P=0.50 eşik (MIRT)
  bin_mirt <- as.integer(th >= cut_mirt)
  list(cut = cut_mirt, bin = bin_mirt)
}

## 3) Yalnızca eşleşen attribute'lar (A1, A2, A3)
attrs <- intersect(colnames(eap_cls), names(attr_factor_map))
if (length(attrs) == 0) stop("Attribute adları eşleşmedi. eap_cls sütunları: ",
                             paste(colnames(eap_cls), collapse = ", "))

## 4) Her attribute için kesim ve 0/1 sınıflama
res_mirt <- lapply(attrs, function(a) get_cut_mirt(eap_cls[[a]], attr_factor_map[[a]]))
names(res_mirt) <- attrs

cut_vec_mirt <- sapply(res_mirt, function(z) z$cut)
theta_bin_by_attr_mirt <- setNames(
  as.data.frame(lapply(res_mirt, `[[`, "bin")),
  paste0("ThetaBin_", attrs)
)

## 5) Özet tablo
cut_tbl_mirt <- data.frame(
  Attribute = attrs,
  Cut_MIRT  = round(as.numeric(cut_vec_mirt), 3)
)

head(theta_bin_by_attr_mirt)
cut_tbl_mirt


## KARŞILAŞTIRMA İÇİN Paketler
if (!requireNamespace("irr", quietly = TRUE)) install.packages("irr")
if (!requireNamespace("psych", quietly = TRUE)) install.packages("psych")
library(irr); library(psych)

## Ortak attribute’lar
attrs <- intersect(c("A1","A2","A3"), colnames(eap_cls))

## Kısa metrik fonksiyonu
metrics <- function(ref, pred){
  d <- data.frame(ref = factor(ref, levels=c(0,1)),
                  pred= factor(pred,levels=c(0,1)))
  acc   <- mean(ref == pred, na.rm = TRUE)
  kap   <- suppressMessages(kappa2(d)$value)
  phi_v <- suppressWarnings(as.numeric(phi(table(ref, pred))))
  c(Accuracy = round(acc,3), Kappa = round(kap,3), Phi = round(phi_v,3))
}

## Sonuçları topla: GDINA (referans) vs RASCH ve vs MIRT
res <- do.call(rbind, lapply(attrs, function(a){
  g <- as.integer(eap_cls[[a]])
  rows <- list()
  if (exists("theta_bin_by_attr")) {
    r <- as.integer(theta_bin_by_attr[[paste0("ThetaBin_", a)]])
    rows$RASCH <- metrics(g, r)
  }
  if (exists("theta_bin_by_attr_mirt")) {
    m <- as.integer(theta_bin_by_attr_mirt[[paste0("ThetaBin_", a)]])
    rows$MIRT  <- metrics(g, m)
  }
  do.call(rbind, lapply(names(rows), function(meth){
    data.frame(Method = meth, Attribute = a, t(rows[[meth]]), row.names = NULL)
  }))
}))

res







## --- Tek Dosyaya Dışa Aktarım: G-DINA (ref) + Rasch 0/1 + MIRT 0/1 ---

# Önkoşullar: eap_cls (A1,A2,A3), ve mümkünse theta_bin_by_attr, theta_bin_by_attr_mirt
stopifnot(exists("eap_cls"))
N <- nrow(eap_cls)

# 1) ID sütunu (varsa veri'nin ilk sütunu; yoksa 1:N)
if (exists("veri") && ncol(veri) >= 1) {
  ID <- tryCatch(veri[[1]], error = function(e) NULL)
  if (is.null(ID) || length(ID) != N) ID <- seq_len(N)
} else {
  ID <- seq_len(N)
}

# 2) Hedef attribute seti
attrs <- intersect(c("A1","A2","A3"), colnames(eap_cls))
if (length(attrs) == 0) stop("eap_cls içinde A1/A2/A3 bulunamadı.")

# 3) G-DINA referansı (0/1)
gdina_ref <- setNames(as.data.frame(eap_cls[, attrs, drop = FALSE]),
                      paste0("GDINA_", attrs))

# 4) Rasch 0/1 (varsa)
rasch_pred <- NULL
if (exists("theta_bin_by_attr")) {
  want_rasch <- paste0("ThetaBin_", attrs)
  have_rasch <- intersect(colnames(theta_bin_by_attr), want_rasch)
  if (length(have_rasch)) {
    rasch_pred <- setNames(theta_bin_by_attr[, have_rasch, drop = FALSE],
                           sub("^ThetaBin_", "RASCH_", have_rasch))
  }
}

# 5) MIRT 0/1 (varsa)
mirt_pred <- NULL
if (exists("theta_bin_by_attr_mirt")) {
  want_mirt <- paste0("ThetaBin_", attrs)
  have_mirt <- intersect(colnames(theta_bin_by_attr_mirt), want_mirt)
  if (length(have_mirt)) {
    mirt_pred <- setNames(theta_bin_by_attr_mirt[, have_mirt, drop = FALSE],
                          sub("^ThetaBin_", "MIRT_", have_mirt))
  }
}

# 6) Ana tablo (mevcut olan sütunları birleştir)
export_df <- data.frame(ID = ID, gdina_ref, check.names = FALSE)
if (!is.null(rasch_pred)) export_df <- cbind(export_df, rasch_pred)
if (!is.null(mirt_pred))  export_df <- cbind(export_df, mirt_pred)

# 7) Kaydet (çalışma dizinine)
write.csv(export_df, "comparison_inputs.csv", row.names = FALSE)
saveRDS(export_df, "comparison_inputs.rds")

# 8) (İsteğe bağlı) Kesme noktaları: ayrı bir dosya
cuts_list <- list()
if (exists("theta_star_vec")) {
  nm <- intersect(names(theta_star_vec), attrs)
  if (length(nm)) cuts_list <- c(cuts_list, setNames(as.list(theta_star_vec[nm]),
                                                     paste0("Cut_RASCH_", nm)))
}
if (exists("cut_tbl_mirt")) {
  mt <- cut_tbl_mirt; rownames(mt) <- mt$Attribute
  nm <- intersect(mt$Attribute, attrs)
  if (length(nm)) cuts_list <- c(cuts_list, setNames(as.list(mt[nm, "Cut_MIRT"]),
                                                     paste0("Cut_MIRT_", nm)))
}
if (length(cuts_list)) {
  cuts_df <- as.data.frame(cuts_list, check.names = FALSE)
  write.csv(cuts_df, "comparison_cuts.csv", row.names = FALSE)
  saveRDS(cuts_df, "comparison_cuts.rds")
}
getwd()
list.files(pattern = "comparison_")
View(export_df)

## --- RASCH_A2_Theta sütununu export_df'e ekle ve dosyaları güncelle ---
stopifnot(exists("export_df"), exists("theta_A2"), length(theta_A2) == N)

export_df$RASCH_A2_Theta <- as.numeric(theta_A2)

## (İsteğe bağlı) A2 için 0/1 sınıfı da ekle:
if (exists("theta_star_A2")) {
  export_df$RASCH_A2_Class <- as.integer(theta_A2 >= theta_star_A2)
}

# Güncel kaydet
write.csv(export_df, "comparison_inputs.csv", row.names = FALSE)
saveRDS(export_df, "comparison_inputs.rds")

# Kontrol
tail(names(export_df))

# Rasch_A2 yetenekleri ile GDINA A2 sınıfı point biserial korelasyonu
cor_raschA2_gdinaA2 <- cor(export_df$RASCH_A2_Theta, 
                           export_df$GDINA_A2, 
                           method = "pearson")
round(cor_raschA2_gdinaA2, 3)

library(psych)

# A2 için Phi korelasyonu (GDINA vs Rasch_A2_Class)
phi_A2 <- psych::phi(table(export_df$GDINA_A2,
                           export_df$RASCH_A2_Class))

round(phi_A2, 3)
library(irr)     # kappa2 için
library(psych)   # phi için

# A2 için GDINA sınıfı ve Rasch sınıfı
g <- export_df$GDINA_A2
r <- export_df$RASCH_A2_Class

# 1) Accuracy (uyum yüzdesi)
accuracy_A2 <- mean(g == r)

# 2) Cohen's Kappa
kappa_A2 <- kappa2(data.frame(g, r))$value

# 3) Phi korelasyonu
phi_A2 <- psych::phi(table(g, r))

# Sonuçları yuvarla ve tablo olarak ver
A2_results <- data.frame(
  Accuracy = round(accuracy_A2, 3),
  Kappa    = round(kappa_A2, 3),
  Phi      = round(phi_A2, 3)
)

A2_results

library(TAM) # Gerekli olan TAM paketi

# --- 1. Model Nesnelerinin Kontrolü  ---
# 16 maddelik Rasch Modeli
if (!exists("rasch_model")) {
  stop("HATA: 'rasch_model' nesnesi bulunamadı. Lütfen Rasch modelini çalıştırın (tam.mml).")
}

# 5 maddelik A2 Alt Test Rasch Modeli
if (!exists("fit_rasch_A2")) {
  stop("HATA: 'fit_rasch_A2' nesnesi bulunamadı. Lütfen A2 alt test Rasch modelini çalıştırın.")
}

# Theta Grid'i Yeniden Oluşturma (Kararlılık için)
theta_grid <- seq(-4, 4, length = 200)
Theta <- cbind(theta_grid)


# ==========================================================
## 1. 16 Maddelik Test Bilgi Fonksiyonu (TIF)
# ==========================================================
Theta <- seq(-3, 3, length.out = 121)

info_16m <- IRT.informationCurves(rasch_model, Theta = Theta)

plot(
  info_16m$theta,
  info_16m$test_info,
  type = "l",
  lwd = 2,
  col = "#1f77b4",
  xlim = c(-3, 3),
  xlab = expression(theta),
  ylab = "Bilgi",
  main = "16 Madde - Test Bilgi Fonksiyonu (TIF)"
)

abline(h = 0, v = 0, lty = 2, col = "gray")

text(
  -2.8,
  max(info_16m$test_info) * 0.9,
  paste("Max Bilgi:", round(max(info_16m$test_info), 2)),
  pos = 4
)
dev.off()
windows()
plot(
  info_16m$theta,
  info_16m$test_info,
  type = "l",
  lwd = 2,
  col = "#1f77b4",
  xlim = c(-3, 3),
  xlab = expression(theta),
  ylab = "Bilgi",
  main = "16 Madde - Test Bilgi Fonksiyonu (TIF)"
)

abline(h = 0, v = 0, lty = 2, col = "gray")
# Gerekli nesneler: fit_rasch_A2, Theta

# ==========================================================
## 2. 5 Maddelik A2 Alt Test Bilgi Fonksiyonları (TIF ve IIF)
# ==========================================================

# A2 alt test modelinin bilgi eğrilerini yeniden hesapla (Madde Bilgilerini Dahil Et)
# NOT: items = TRUE parametresi ile IIF'leri almaya çalışıyoruz.
info_A2_curves <- IRT.informationCurves(fit_rasch_A2, Theta = Theta, items = TRUE)

### A) A2 Alt Test TIF (5 Madde)
plot(info_A2_curves$theta, info_A2_curves$test_info, type="l", lwd=2, col="#d62728",
     xlab=expression(theta), ylab="Bilgi",
     main="A2 Alt Test (5 Madde) - Test Bilgi Fonksiyonu (TIF)",
     xlim=c(-4, 4)) # X eksenini manuel zorlama
abline(h = 0, v = 0, lty = 2, col = "gray")
# 1. Grafik dosyasını başlat ve KAYIT YOLUNU BELİRLE
# Dosya adı: A2_TIF_Kaydedildi.png
# Kayıt Yeri: C:/Users/yasem/OneDrive/Belgeler

# NOT: Bu yolun sizin sisteminizde doğru 'Belgeler' klasörünü temsil ettiğinden emin olun.
# Yanlış olursa hata alırsınız.
png(filename = "C:/Users/yasem/OneDrive/Belgeler/A2_TIF_Kaydedildi.png", 
    width = 800, 
    height = 600, 
    units = "px",
    res = 100) 

# 2. GRAFİĞİ ÇİZEN KOD (PNG dosyasına çizilir)
# info_A2_curves ve Theta'nın tanımlı olduğunu varsayıyoruz.

plot(info_A2_curves$theta, info_A2_curves$test_info, type="l", lwd=2, col="#d62728",
     xlab=expression(theta), 
     ylab="Bilgi",
     main="A2 Alt Test (5 Madde) - Test Bilgi Fonksiyonu (TIF)",
     xlim=c(-4, 4)) 
abline(h = 0, v = 0, lty = 2, col = "gray")
# Max bilgi metnini de ekleyelim
text(-3, max(info_A2_curves$test_info, na.rm=TRUE) * 0.9, 
     paste("Max Bilgi:", round(max(info_A2_curves$test_info, na.rm=TRUE), 2)), 
     pos = 4)

# 3. Grafik cihazını kapat ve KAYDET (BU KOMUT ÇOK ÖNEMLİDİR)
dev.off() 

message("Grafik başarıyla 'C:/Users/yasem/OneDrive/Belgeler' klasörüne 'A2_TIF_Kaydedildi.png' adıyla kaydedilmiştir.")

### B) A2 Alt Test Madde Bilgi Fonksiyonları (IIF) - HATASIZ VE GÜVENİLİR VERSİYON

# X limitini tanımla
xlim_val <- c(-4, 4)

# Y limitini güvenli bir şekilde hesapla
max_info_A2 <- max(info_A2_curves$item_info, na.rm = TRUE)
if (is.infinite(max_info_A2) || is.na(max_info_A2) || max_info_A2 <= 0) {
  message("UYARI: item_info boş veya NA içeriyor. Y ekseni 0.3 olarak ayarlandı.")
  max_y <- 0.3 # Manuel güvenli limit
} else {
  max_y <- max_info_A2
}

# item_info nesnesinin geçerliliğini kontrol et
if (!is.null(info_A2_curves$item_info) && ncol(info_A2_curves$item_info) > 0) {
  
  num_items_A2 <- ncol(info_A2_curves$item_info)
  item_colors <- c("#2ca02c", "#ff7f0e", "#17becf", "#9467bd", "#8c564b") 
  
  # Grafiği Başlat
  plot(info_A2_curves$theta, info_A2_curves$item_info[, 1], type="l", lwd=2, 
       col=item_colors[1], xlab=expression(theta), ylab="Bilgi",
       main="A2 Alt Test (5 Madde) - Madde Bilgi Fonksiyonları (IIF)",
       xlim=xlim_val, ylim=c(0, max_y), 
       sub=paste("Maddeler:", paste(colnames(fit_rasch_A2$resp), collapse = ", "))) 
  
  # Kalan maddeleri ekle
  if (num_items_A2 > 1) {
    for (i in 2:num_items_A2) {
      lines(info_A2_curves$theta, info_A2_curves$item_info[, i], lwd=2, col=item_colors[i])
    }
  }
  
  # Lejant ve diğer ayarlar
  item_names_A2 <- colnames(fit_rasch_A2$resp)
  legend("topright", legend = item_names_A2, col = item_colors[1:num_items_A2], 
         lty = 1, lwd = 2, cex = 0.8)
  abline(h = 0, v = 0, lty = 2, col = "gray")
} else {
  # Eğer IIF çizimi hala başarısız olursa, alternatif plot yöntemini deneyelim
  message("HATA: IRT.informationCurves ile IIF çizimi başarısız oldu. Alternatif yöntem deneniyor...")
  tryCatch({
    plot(fit_rasch_A2, what = "IIC", theta = Theta[,1], ask = FALSE)
    title(main="A2 Alt Test (5 Madde) - Madde Bilgi Fonksiyonları (IIF) [Alternatif Yöntem]")
  }, error = function(e) {
    message(paste("Alternatif IIF çizimi de başarısız oldu. Hata:", e$message))
  })
}

# ==========================================================
## 3. Ek: TIF Karşılaştırması
# ==========================================================
plot(info_16m$theta, info_16m$test_info, type="l", lwd=2, col="#1f77b4",
     xlab=expression(theta), ylab="Bilgi", 
     ylim = c(0, max(info_16m$test_info, info_A2_curves$test_info, na.rm=TRUE)),
     main="Test Bilgi Fonksiyonu (TIF) Karşılaştırması",
     xlim=c(-4, 4))

lines(info_A2_curves$theta, info_A2_curves$test_info, lwd=2, col="#d62728")

legend("topright", legend = c("Tüm Test (16 Madde)", "A2 Alt Test (5 Madde)"), 
       col = c("#1f77b4", "#d62728"), lty = 1, lwd = 2)
abline(h = 0, v = 0, lty = 2, col = "gray")
# 1. Grafik dosyasını başlat ve ÇALIŞMA DİZİNİNE KAYDET
png(filename = "TIF_KARSILASTIRMA_FINAL.png", 
    width = 900, 
    height = 600, 
    units = "px",
    res = 100) 

# 2. GRAFİĞİ ÇİZEN KOD (TÜM TÜRKÇE KARAKTERLER DÜZELTİLDİ)
plot(info_16m$theta, info_16m$test_info, type="l", lwd=2, col="#1f77b4",
     xlab=expression(theta), 
     ylab="Bilgi", # Basit Türkçe karakterler sorun çıkarmayabilir
     ylim = c(0, max(info_16m$test_info, info_A2_curves$test_info, na.rm=TRUE)),
     main="Test Bilgi Fonksiyonu (TIF) Karsilastirmasi", # Başlık basitleştirildi
     xlim=c(-4, 4))

lines(info_A2_curves$theta, info_A2_curves$test_info, lwd=2, col="#d62728")

# LEJANT DÜZELTİLDİ: TÜM ÖZEL HARFLER KALDIRILDI
legend("topright", 
       legend = c("Tum Test (16 Madde)", "A2 Alt Test (5 Madde)"), # Tum yerine Tum yazıldı
       col = c("#1f77b4", "#d62728"), lty = 1, lwd = 2)
abline(h = 0, v = 0, lty = 2, col = "gray")

# 3. Grafik cihazını kapat ve KAYDET
dev.off() 

message(paste("Grafik başarıyla kaydedilmiştir. Dosya adı: TIF_KARSILASTIRMA_FINAL.png"))
message(paste("Dosya konumu: ", getwd()))



---
  library(mirt) # Gerekli paket

# --- 1. A2 Alt Test Verisini Hazırla (Önceki kodunuzdan geldi) ---
# idx_A2  <- c(1,2,3,15,16)
# veri_A2 <- as.matrix(veri1[, idx_A2]) 
# *Not: Bu değişkenler önceki kodunuzda zaten oluşturulmuştur.*

# --- 2. A2 Alt Testini mirt ile yeniden tahmin et (Rasch Modeli) ---
# mirt'te Rasch (1PL), sadece zorluk parametresinin (d) tahmin edilmesini sağlar.
# a1 (ayrımcılık) parametresi 1.0'da sabitlenir.
fit_rasch_A2_mirt <- mirt(
  data = as.data.frame(veri_A2), 
  model = 1, # Tek boyutlu
  itemtype = "Rasch", # Rasch modeli (1PL)
  technical = list(NCYCLES = 2000) # Yakınsama sorunlarını önlemek için
)

# --- 3. Madde Bilgi Fonksiyonlarını (IIF) Çizdirme ---
# mirt'te IIF çizimi için itemplot() kullanılır.

# Yeni bir plot penceresi aç (İsteğe bağlı)
# dev.new() 

# Madde isimlerini vektör olarak al
item_names_A2_mirt <- colnames(fit_rasch_A2_mirt@Data$data)

library(mirt) # Zaten yüklü

# Madde isimlerini al
item_names_A2_mirt <- colnames(fit_rasch_A2_mirt@Data$data)
num_items <- length(item_names_A2_mirt)

# IIF'leri tek bir grafikte birleştirmek için temel çizimi yap
# Tek tek tüm maddelerin IIF'lerini çizdirme
# itemplot varsayılan olarak TIF'i değil, seçilen maddenin IIF'ini çizer.

# 1. İlk maddeyi çiz (Grafik penceresini başlatır)
itemplot(fit_rasch_A2_mirt, 
         item = item_names_A2_mirt[1], 
         type = 'info', 
         main = "A2 Alt Test (5 Madde) - Madde Bilgi Fonksiyonları (IIF) [mirt]",
         col = "#2ca02c", # Renk 1
         lwd = 2,
         plot = TRUE, # Çizimi başlat
         auto.key = FALSE # Henüz lejant ekleme
)

# 2. Kalan maddeleri aynı grafiğe ekle (overlay)
item_colors <- c("#ff7f0e", "#17becf", "#9467bd", "#8c564b") # Kalan 4 renk
if (num_items > 1) {
  for (i in 2:num_items) {
    # 'add = TRUE' ile aynı grafiğe ekliyoruz
    itemplot(fit_rasch_A2_mirt, 
             item = item_names_A2_mirt[i], 
             type = 'info', 
             col = item_colors[i-1], # Renkleri sırayla kullan
             lwd = 2,
             add = TRUE)
  }
}

# 3. Lejantı Manuel Ekle
legend("topright", 
       legend = item_names_A2_mirt, 
       col = c("#2ca02c", item_colors), 
       lty = 1, lwd = 2, cex = 0.8)

# 4. Abline ekleme
abline(v = 0, lty = 2, col = "gray")


# A2 alt testi için mirt modelinden madde parametrelerini çıkar
mirt_params <- coef(fit_rasch_A2_mirt, simplify = TRUE)

# Rasch modelinde d parametresi zorluğu temsil eder
zorluklar_A2 <- mirt_params$items[, "d"]

print("A2 Alt Testi Madde Zorlukları (d parametresi):")
print(zorluklar_A2)

library(mirt) 

# --- 1. IIF'yi Hesaplama Fonksiyonu ---
# Rasch (1PL) modeli için IIF'yi hesaplar (a=1.0, c=0, g=0)
calculate_rasch_iif <- function(theta_grid, zorluk) {
  # 1. P(theta) = 1 / (1 + exp(-(theta - zorluk)))
  P_theta <- 1 / (1 + exp(-(theta_grid - zorluk)))
  
  # 2. IIF = P(theta) * (1 - P(theta))
  IIF <- P_theta * (1 - P_theta)
  return(IIF)
}

# --- 2. Grafik Düzenini Ayarla ---
par(mfrow = c(2, 3)) 
par(mar = c(4, 4, 3, 1)) 

# --- 3. IIF'leri Hesapla ve Çizdirme Döngüsü ---
for (item_name in item_names_A2_mirt) {
  
  zorluk <- zorluklar_A2[item_name]
  
  # IIF verilerini manuel olarak hesapla
  # Theta, önceki kodda oluşturulan theta_grid'den gelir.
  iif_values <- calculate_rasch_iif(theta_grid, zorluk) 
  
  # Yeni alt grafiği başlat: X ve Y limitlerini zorla
  plot(theta_grid, iif_values, type = 'l', 
       xlab = expression(theta), 
       ylab = "Bilgi",
       main = paste("IIF - Madde:", item_name),
       xlim = c(-4, 4), 
       ylim = c(0, 0.3),
       col = "blue", 
       lwd = 2)
  
  # Zorluk (kırmızı) ve Theta=0 (gri) çizgilerini ekle
  abline(v = zorluk, lty = 3, col = "red") 
  abline(v = 0, lty = 2, col = "gray") 
  
  # Her maddenin zorluk değerini grafiğe yaz
  text(x = zorluk + 0.1, y = 0.28, 
       labels = paste("d =", round(zorluk, 2)), 
       col = "red", cex = 0.7, pos = 4)
}

# --- 4. Grafik Düzenini Sıfırla ---
par(mfrow = c(1, 1))
par(mar = c(5, 4, 4, 2) + 0.1)

dev.new()
# --- IIF'yi Hesaplama Fonksiyonu ---
calculate_rasch_iif <- function(theta_grid, zorluk) {
  P_theta <- 1 / (1 + exp(-(theta_grid - zorluk)))
  IIF <- P_theta * (1 - P_theta)
  return(IIF)
}

# --- Grafik Düzenini Ayarla (Lütfen bu komutu R'da SİZ YAZIN) ---
# KOPYALAMAYIN: Parantezleri ve virgülleri kendiniz yazın.
par(mfrow = c(2, 3)) 
par(mar = c(4, 4, 3, 1)) 

# --- IIF'leri Hesapla ve Çizdirme Döngüsü ---
for (item_name in item_names_A2_mirt) {
  
  zorluk <- zorluklar_A2[item_name]
  
  # IIF verilerini hesapla
  iif_values <- calculate_rasch_iif(theta_grid, zorluk) 
  
  # Yeni alt grafiği başlat
  plot(theta_grid, iif_values, type = 'l', 
       xlab = expression(theta), 
       ylab = "Bilgi",
       main = paste("IIF - Madde:", item_name),
       xlim = c(-4, 4), 
       ylim = c(0, 0.3),
       col = "blue", 
       lwd = 2)
  
  # Çizgileri ve metni ekle
  abline(v = zorluk, lty = 3, col = "red") 
  abline(v = 0, lty = 2, col = "gray") 
  text(x = zorluk + 0.1, y = 0.28, 
       labels = paste("d =", round(zorluk, 2)), 
       col = "red", cex = 0.7, pos = 4)
}

# Grafik Düzenini R Studio'da Sıfırla
par(mfrow = c(1, 1))
par(mar = c(5, 4, 4, 2) + 0.1)
  ### B) A2 Alt Test Madde Bilgi Fonksiyonları (IIF)
  num_items_A2 <- ncol(info_A2_curves$item_info)
item_colors <- c("#2ca02c", "#ff7f0e", "#17becf", "#9467bd", "#8c564b") # 5 madde için renk paleti

# Grafiği Başlat
plot(info_A2_curves$theta, info_A2_curves$item_info[, 1], type="l", lwd=2, 
     col=item_colors[1], xlab=expression(theta), ylab="Bilgi",
     main="A2 Alt Test (5 Madde) - Madde Bilgi Fonksiyonları (IIF)",
     ylim=c(0, max(info_A2_curves$item_info)),
     sub=paste("Maddeler:", paste(colnames(fit_rasch_A2$resp), collapse = ", "))) 
# info_A2_curves nesnesinin yapısını kontrol et
str(info_A2_curves)

# item_info matrisinin ilk birkaç satırını kontrol et
head(info_A2_curves$item_info)

# item_info matrisinde NA değer olup olmadığını kontrol et
any(is.na(info_A2_curves$item_info))



# Kalan maddeleri ekle
for (i in 2:num_items_A2) {
  lines(info_A2_curves$theta, info_A2_curves$item_info[, i], lwd=2, col=item_colors[i])
}

# Lejant
item_names_A2 <- colnames(fit_rasch_A2$resp) # Madde isimleri
legend("topright", legend = item_names_A2, col = item_colors[1:num_items_A2], 
       lty = 1, lwd = 2, cex = 0.8)
abline(h = 0, v = 0, lty = 2, col = "gray")


# ==========================================================
## 3. Ek: TIF Karşılaştırması (16 Madde vs A2 Alt Test)
# ==========================================================
plot(info_16m$theta, info_16m$test_info, type="l", lwd=2, col="#1f77b4",
     xlab=expression(theta), ylab="Bilgi", 
     ylim = c(0, max(info_16m$test_info, info_A2_curves$test_info)),
     main="Test Bilgi Fonksiyonu (TIF) Karşılaştırması")

lines(info_A2_curves$theta, info_A2_curves$test_info, lwd=2, col="#d62728")

legend("topright", legend = c("Tüm Test (16 Madde)", "A2 Alt Test (5 Madde)"), 
       col = c("#1f77b4", "#d62728"), lty = 1, lwd = 2)





















library(irr); library(psych)

# Kısa fonksiyon
metrics <- function(ref, pred){
  ref  <- factor(ref, levels=c(0,1))
  pred <- factor(pred, levels=c(0,1))
  tb   <- table(pred, ref)
  acc  <- mean(ref == pred)
  kap  <- suppressMessages(kappa2(data.frame(ref, pred))$value)
  phi_ <- suppressWarnings(psych::phi(tb))
  data.frame(Accuracy=round(acc,3), Kappa=round(kap,3), Phi=round(phi_,3))
}

# GDINA (referans) ile Rasch ve MIRT karşılaştırmaları doğru sınıflama (Accuracy), Kappa ve Phi korelasyonu
library(irr)
library(psych)
## --- Karşılaştırma metrikleri için paketler ---
if (!requireNamespace("irr", quietly = TRUE)) install.packages("irr")
if (!requireNamespace("psych", quietly = TRUE)) install.packages("psych")
library(irr); library(psych)

attrs <- c("A1","A2","A3")
cmp_all <- do.call(rbind, lapply(attrs, function(a){
  rbind(
    data.frame(Attribute=a, Method="RASCH",
               metrics(export_df[[paste0("GDINA_", a)]],
                       export_df[[paste0("RASCH_", a)]])),
    data.frame(Attribute=a, Method="MIRT",
               metrics(export_df[[paste0("GDINA_", a)]],
                       export_df[[paste0("MIRT_", a)]]))
  )
}))
cmp_all


library(psych)
library(officer)
library(flextable)
# 1) systemfonts paketini bellekten kaldır
detach("package:systemfonts", unload = TRUE)

# 2) Güncelle
install.packages("systemfonts", dependencies = TRUE)

# 3) Yeniden yükle
library(systemfonts)

# 4) flextable'ı yükle
install.packages("flextable")
library(flextable)


# 1) Phi korelasyonlarını hesapla
attrs <- c("A1","A2","A3")

phi_tbl <- do.call(rbind, lapply(attrs, function(a){
  g  <- psych::phi(table(export_df[[paste0("GDINA_", a)]],
                         export_df[[paste0("RASCH_", a)]]))
  m  <- psych::phi(table(export_df[[paste0("GDINA_", a)]],
                         export_df[[paste0("MIRT_", a)]]))
  rm <- psych::phi(table(export_df[[paste0("RASCH_", a)]],
                         export_df[[paste0("MIRT_", a)]]))
  data.frame(Attribute=a,
             Phi_GDINA_RASCH=round(g,3),
             Phi_GDINA_MIRT=round(m,3),
             Phi_RASCH_MIRT=round(rm,3))
}))

phi_tbl

# Her attribute için çapraz tablolar
attrs <- c("A1","A2","A3")

for (a in attrs) {
  cat("\n=== Cross Table:", a, "===\n")
  
  cat("\nGDINA vs RASCH\n")
  print(table(GDINA = export_df[[paste0("GDINA_", a)]],
              RASCH  = export_df[[paste0("RASCH_", a)]]))
  
  cat("\nGDINA vs MIRT\n")
  print(table(GDINA = export_df[[paste0("GDINA_", a)]],
              MIRT   = export_df[[paste0("MIRT_", a)]]))
  
  cat("\nRASCH vs MIRT\n")
  print(table(RASCH = export_df[[paste0("RASCH_", a)]],
              MIRT  = export_df[[paste0("MIRT_", a)]]))
  
  cat("\n----------------------------\n")
}


# --- Sadece A2 için: GDINA_A2 vs Rasch_A2_Class ---
cat("\n=== Cross Table: A2 (Alt Test Rasch) ===\n")

print(
  table(
    GDINA_A2 = export_df$GDINA_A2,
    Rasch_A2 = export_df$RASCH_A2_Class
  )
)


















## === EK: Confusion sayımları + Overall Agreement (export_df'ten) ===
stopifnot(exists("export_df"))

# Hangi attribute’lar ve yöntemler var?
attrs   <- sub("^GDINA_", "", grep("^GDINA_", names(export_df), value = TRUE))
methods <- intersect(c("RASCH","MIRT"),
                     unique(sub("_.*", "", grep("^(RASCH|MIRT)_", names(export_df), value = TRUE))))

# Kısa özet satırı (tablo değil, metin)
summary_line <- function(pred, ref, pred_name, ref_name){
  pred <- factor(pred, levels = c(0,1)); ref <- factor(ref, levels = c(0,1))
  tb <- table(pred, ref)
  if (nrow(tb) < 2) tb <- rbind(tb, c(0,0))
  if (ncol(tb) < 2) tb <- cbind(tb, c(0,0))
  TN <- as.integer(tb[1,1]); FP <- as.integer(tb[1,2])
  FN <- as.integer(tb[2,1]); TP <- as.integer(tb[2,2])
  acc <- round((TP + TN) / sum(tb), 3)
  cat(sprintf("%s vs %s — TN=%d, FP=%d, FN=%d, TP=%d — Overall Agreement=%.3f\n",
              pred_name, ref_name, TN, FP, FN, TP, acc))
  invisible(list(TN=TN, FP=FP, FN=FN, TP=TP, Accuracy=acc))
}

## 1) Attribute bazında metin çıktı
for (a in attrs) {
  ref <- export_df[[paste0("GDINA_", a)]]
  for (m in methods) {
    pred <- export_df[[paste0(m, "_", a)]]
    summary_line(pred, ref,
                 pred_name = paste0(m, "_", a),
                 ref_name  = paste0("GDINA_", a))
  }
}

## 2) Yöntem bazında genel (tüm attribute’lar birleşik) accuracy metni
overall_acc <- lapply(methods, function(m){
  ref_all  <- unlist(lapply(attrs, function(a) export_df[[paste0("GDINA_", a)]]))
  pred_all <- unlist(lapply(attrs, function(a) export_df[[paste0(m, "_", a)]]))
  pred_all <- factor(pred_all, levels = c(0,1)); ref_all <- factor(ref_all, levels = c(0,1))
  tb <- table(pred_all, ref_all)
  if (nrow(tb) < 2) tb <- rbind(tb, c(0,0))
  if (ncol(tb) < 2) tb <- cbind(tb, c(0,0))
  acc <- round((tb[1,1] + tb[2,2]) / sum(tb), 3)
  cat(sprintf("OVERALL %s vs GDINA_(A1–A3) — Overall Agreement=%.3f\n", m, acc))
  data.frame(Method = m, Overall_Accuracy = acc)
})
overall_acc <- do.call(rbind, overall_acc)
## === Nihai Sürüm (tam istediğin görsel gibi) ===
for (a in attrs) {
  for (m in methods) {
    ref  <- export_df[[paste0("GDINA_", a)]]
    pred <- export_df[[paste0(m, "_", a)]]
    cat("\n", m, "_", a, " vs GDINA_", a, "\n", sep = "")
    tab <- table(paste0(m, ":" , pred),
                 paste0("GDINA:", ref))
    print(tab)
  }
}



## === Cohen's Kappa (attribute bazında ve genel) ===
if (!requireNamespace("irr", quietly = TRUE)) install.packages("irr")
library(irr)

# Yardımcı: tek kappa hesapla
kappa_val <- function(ref, pred){
  d <- data.frame(ref = factor(ref, levels = c(0,1)),
                  pred= factor(pred,levels = c(0,1)))
  round(kappa2(d)$value, 3)
}

## 1) Attribute bazında Kappa tablosu
kappa_by_attr <- do.call(rbind, lapply(attrs, function(a){
  ref <- export_df[[paste0("GDINA_", a)]]
  do.call(rbind, lapply(methods, function(m){
    pred <- export_df[[paste0(m, "_", a)]]
    data.frame(Method = m, Attribute = a,
               Kappa = kappa_val(ref, pred),
               row.names = NULL)
  }))
}))

print(kappa_by_attr, row.names = FALSE)

## 2) Genel (A1–A3 birleşik) Kappa tablosu
kappa_overall <- do.call(rbind, lapply(methods, function(m){
  ref_all  <- unlist(lapply(attrs, function(a) export_df[[paste0("GDINA_", a)]]))
  pred_all <- unlist(lapply(attrs, function(a) export_df[[paste0(m, "_", a)]]))
  data.frame(Method = m,
             Overall_Kappa = kappa_val(ref_all, pred_all),
             row.names = NULL)
}))

print(kappa_overall, row.names = FALSE)

## === Phi Korelasyonu (attribute bazında ve genel) ===
if (!requireNamespace("psych", quietly = TRUE)) install.packages("psych")
library(psych)

# Yardımcı: tek phi hesapla
phi_val <- function(ref, pred){
  tb <- table(factor(pred, levels = c(0,1)),
              factor(ref,  levels = c(0,1)))
  round(psych::phi(tb), 3)
}

## 1) Attribute bazında Phi tablosu
phi_by_attr <- do.call(rbind, lapply(attrs, function(a){
  ref <- export_df[[paste0("GDINA_", a)]]
  do.call(rbind, lapply(methods, function(m){
    pred <- export_df[[paste0(m, "_", a)]]
    data.frame(Method = m, Attribute = a,
               Phi = phi_val(ref, pred),
               row.names = NULL)
  }))
}))

cat("\n=== Phi Korelasyonu (Attribute Bazında) ===\n")
print(phi_by_attr, row.names = FALSE)

## 2) Genel (A1–A3 birleşik) Phi tablosu
phi_overall <- do.call(rbind, lapply(methods, function(m){
  ref_all  <- unlist(lapply(attrs, function(a) export_df[[paste0("GDINA_", a)]]))
  pred_all <- unlist(lapply(attrs, function(a) export_df[[paste0(m, "_", a)]]))
  data.frame(Method = m,
             Overall_Phi = phi_val(ref_all, pred_all),
             row.names = NULL)
}))

cat("\n=== Phi Korelasyonu (Genel – A1–A3 Birleşik) ===\n")
print(phi_overall, row.names = FALSE)


## 2) tüm teste ait phi
phi_overall <- do.call(rbind, lapply(methods, function(m){
  ref_all  <- unlist(lapply(attrs, function(a) export_df[[paste0("GDINA_", a)]]))
  pred_all <- unlist(lapply(attrs, function(a) export_df[[paste0(m, "_", a)]]))
  data.frame(Method = m,
             Overall_Phi = phi_val(ref_all, pred_all))
}))
print(phi_overall, row.names = FALSE)



















# 1) Attribute-bazlı phi, marjinaller ve ağırlıklar
get_phi_block <- function(a, m){
  ref  <- export_df[[paste0("GDINA_", a)]]
  pred <- export_df[[paste0(m, "_", a)]]
  tb   <- table(factor(pred, levels = c(0,1)),
                factor(ref,  levels = c(0,1)))
  phi  <- psych::phi(tb)
  
  n    <- sum(tb)
  p_x  <- mean(pred)  # P(pred=1)
  p_y  <- mean(ref)   # P(ref=1)
  
  # Ağırlık: n * sd_x * sd_y = n * sqrt(p_x(1-p_x) * p_y(1-p_y))
  w    <- n * sqrt(p_x * (1 - p_x) * p_y * (1 - p_y))
  data.frame(Attribute = a, Method = m, Phi = phi, n = n, p_x = p_x, p_y = p_y, weight = w)
}

blk <- do.call(rbind, lapply(methods, function(m){
  do.call(rbind, lapply(attrs, function(a) get_phi_block(a, m)))
}))

# 2) Ağırlıklı ortalama phi
phi_weighted <- aggregate(cbind(Phi, weight) ~ Method, data = blk, 
                          FUN = function(z) c(sum = sum(z), dummy = NA))
# Küçük bir hile: aggregate çok kolon için kolay değil, o yüzden split ile daha açık yazalım:
phi_weighted <- do.call(rbind, lapply(split(blk, blk$Method), function(d){
  wphi <- sum(d$Phi * d$weight) / sum(d$weight)
  data.frame(Method = d$Method[1], Phi_weighted = wphi)
}))

# 3) Gerçek “overall” phi
phi_overall <- do.call(rbind, lapply(methods, function(m){
  ref_all  <- unlist(lapply(attrs, function(a) export_df[[paste0("GDINA_", a)]]))
  pred_all <- unlist(lapply(attrs, function(a) export_df[[paste0(m, "_", a)]]))
  data.frame(Method = m, Overall_Phi = phi_val(ref_all, pred_all))
}))

# 4) Basit (aritmetik) ortalama phi
phi_simple_mean <- aggregate(Phi ~ Method, data = blk, FUN = mean)

# 5) Hepsini yan yana
merge(merge(phi_overall, phi_weighted, by = "Method"), phi_simple_mean, by = "Method")
citation()
R.version.string
