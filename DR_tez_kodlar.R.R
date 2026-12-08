## =====================================================================
## TEZ ANALİZ KODLARI — REVİZE (Aralık 2026)
## Yasemin Yardım — G-DINA ile Rasch ve ÇBMTK sınıflamalarının karşılaştırılması
##
## Bu sürümde:
##  - Korelasyon analizleri (Pearson, nokta-çift serili, Spearman, saçılım
##    grafikleri) çıkarıldı. Phi, sınıflama uyumu ölçütü olarak kaldı.
##  - ANOVA: Levene + Welch ANOVA + Games-Howell (Tukey yerine).
##  - Alt test için koşullu güvenirlik (TIF'e dayalı) eklendi.
##  - Ek analizler en sonda ayrı bölümde (bölüm 12).
##  - Tekrarlanan ve hatalı kod parçaları temizlendi.
##  - v3: Q3, odds ratio ve güven aralıkları özgün koddaki hesapla aynı;
##    alt test için özgün mirt Q3 hesabı da korundu.
##
## Kod baştan sona sırayla çalıştırılmalıdır.
## =====================================================================

## ---- 0) Paketler ----------------------------------------------------
## İlk kez kullanılacaksa bir kez çalıştırın:
# install.packages(c("readxl","dplyr","psych","TAM","GDINA","mirt","irr",
#                    "car","rstatix","effectsize","ggplot2","pheatmap"))
library(readxl); library(dplyr); library(psych)
library(TAM); library(GDINA); library(mirt)
library(irr); library(car); library(rstatix); library(effectsize)
library(ggplot2); library(pheatmap)


## ---- 1) Veri, betimsel istatistikler, Cronbach alfa -------------------
veri  <- read_excel("C:/Users/yasem/Downloads/7A10.xls")
veri1 <- veri[, -1]                                   # ID sütunu çıkarıldı
veri1 <- veri1 %>% mutate(across(everything(), as.numeric))

Toplam <- rowSums(veri1, na.rm = TRUE)                # veri1'e sütun olarak EKLENMİYOR
test_desc <- psych::describe(Toplam)
test_summary <- data.frame(
  Ortalama  = round(test_desc$mean, 3), SS = round(test_desc$sd, 3),
  Min = test_desc$min, Max = test_desc$max, Medyan = test_desc$median,
  Carpiklik = round(test_desc$skew, 3), Basiklik = round(test_desc$kurtosis, 3)
)
test_summary

alpha_sonuc <- psych::alpha(veri1)
alpha_sonuc$total$raw_alpha                            # tezde 0.64

## Kişi uyum istatistikleri için özet fonksiyonu (Tablo 4.3 ve 4.13)
kisi_ozet <- function(pf){
  ozet1 <- function(x) c(Min = min(x, na.rm = TRUE),
                         `1. Çeyrek` = unname(quantile(x, .25, na.rm = TRUE)),
                         Ortalama = mean(x, na.rm = TRUE),
                         Medyan = median(x, na.rm = TRUE),
                         `3. Çeyrek` = unname(quantile(x, .75, na.rm = TRUE)),
                         Maksimum = max(x, na.rm = TRUE))
  round(sapply(pf[, c("infitPerson", "infitPerson_t",
                      "outfitPerson", "outfitPerson_t")], ozet1), 2)
}

## Artıkların temel bileşenler analizi (PCAR) ve yamaç grafiği
pcar <- function(fit, baslik){
  res <- TAM::IRT.residuals(fit)$stand_residuals
  ev  <- eigen(cor(res, use = "pairwise.complete.obs"))$values
  plot(ev, type = "b", pch = 16, xlab = "Artık bileşen", ylab = "Özdeğer",
       main = baslik)
  abline(h = 2, lty = 2)
  data.frame(Bilesen = seq_along(ev), Ozdeger = round(ev, 2),
             Varyans_yuzde = round(100 * ev / length(ev), 2))
}

## Yerel bağımsızlık: TAM düzeltilmiş Q3 (aQ3) — madde çiftleri ve MADaQ3
## (Tablo 4.1 ve 4.11 ile karşılaştırın: tezdeki değerler büyük ihtimalle bu matristen)
q3_ozet <- function(mf){
  Q3 <- mf$aQ3.matr
  ix <- which(lower.tri(Q3), arr.ind = TRUE)
  ciftler <- data.frame(Madde1 = colnames(Q3)[ix[, 2]],
                        Madde2 = colnames(Q3)[ix[, 1]],
                        aQ3    = round(abs(Q3[ix]), 2))
  list(ciftler = ciftler[order(-ciftler$aQ3), ],
       MADaQ3  = round(mean(abs(Q3[lower.tri(Q3)])), 3))   # MADaQ3 tanımı
}


## ---- 2) Rasch modeli — 16 maddelik test ------------------------------
rasch_model <- tam.mml(resp = veri1, irtmodel = "Rasch")

## Madde ve kişi uyumu (Tablo 4.12, 4.13)
itemfit_rasch <- tam.fit(rasch_model)
itemfit_rasch$itemfit[, c("parameter", "Infit", "Infit_t", "Outfit", "Outfit_t")]
pf <- TAM::tam.personfit(rasch_model)
kisi_ozet(pf)

## Tek boyutluluk: PCAR ve yamaç grafiği (Şekil 4.4)
pcar_16 <- pcar(rasch_model, "Matematik ön testi - artıkların yamaç grafiği")
pcar_16

## Yerel bağımsızlık: Q3 (Tablo 4.11)
modelfit_rasch <- tam.modelfit(rasch_model)
modelfit_rasch                                        # özgün koddaki çıktı
q3_16 <- q3_ozet(modelfit_rasch)
head(q3_16$ciftler, 10)                               # Tablo 4.11 (tezde m14–m16 0.20)
q3_16$MADaQ3

## Yetenek kestirimleri (WLE)
wle16       <- tam.wle(rasch_model)
theta       <- as.numeric(wle16$theta)
theta_rasch <- data.frame(Yetenek = theta)

## Testin genel güvenirliği (Tablo 4.14)
guv_16 <- c(Varyans = rasch_model$variance[1],
            EAP_rel = rasch_model$EAP.rel[1],
            WLE_rel = wle16$WLE.rel[1])
round(guv_16, 2)                                      # tezde 0.56 / 0.62 / 0.54

## Test bilgi fonksiyonu (Şekil 4.5)
theta_grid <- seq(-3, 3, by = 0.01)
bilgi_16   <- TAM::IRT.informationCurves(rasch_model, theta = theta_grid)
max(bilgi_16$test_info_curve); theta_grid[which.max(bilgi_16$test_info_curve)]

png("Sekil_4_6_Test_Bilgi_Fonksiyonu.png", width = 12, height = 10, units = "cm", res = 600)
plot(theta_grid, bilgi_16$test_info_curve, type = "l", lwd = 2, col = "blue",
     xlab = expression(theta), ylab = "Bilgi", xlim = c(-3, 3), main = "")
dev.off()


## ---- 3) G-DINA modeli ------------------------------------------------
Q <- read_excel("C:/Users/yasem/Downloads/7AQ.xlsx", col_names = TRUE)
Q <- as.matrix(Q)

gdina_fit     <- GDINA(dat = as.matrix(veri1), Q = Q, verbose = 0)
mastery_probs <- personparm(gdina_fit, what = "mp")
eap_skills    <- personparm(gdina_fit, what = "EAP")
eap_cls       <- as.data.frame((as.matrix(eap_skills) >= 0.5) + 0L)   # 0/1 sınıflar
sapply(eap_cls, table)

## Model-veri uyumu ve sınıflama doğruluğu (güvenirlik kanıtı)
gdina_mf <- GDINA::modelfit(gdina_fit); gdina_mf
ca_sonuc <- CA(gdina_fit);              ca_sonuc        # tezde test 0.50; A1 0.58, A2 0.92, A3 0.89

## Madde parametreleri: tahmin (g) ve kayma (s)
gs_mat <- GDINA::itemparm(gdina_fit, what = "gs")
gs_tbl <- data.frame(
  Madde   = gsub("Item\\s*", "q", rownames(gs_mat)),
  g_GDINA = gs_mat[, grep("^g", colnames(gs_mat), ignore.case = TRUE)[1]],
  s_GDINA = gs_mat[, grep("^s", colnames(gs_mat), ignore.case = TRUE)[1]],
  row.names = NULL
)


## ---- 4) Rasch 16 madde: lojistik regresyonla kesme noktaları ---------
## (1) G-DINA sınıfı ~ θ lojistik regresyonu; (2) θ* = -α/β (P = .50); (3) θ ≥ θ* → 1
get_cut <- function(y, theta){
  fit <- glm(y ~ theta, family = binomial())
  co  <- coef(fit)
  theta_star <- -unname(co[1]) / unname(co[2])
  list(theta_star = theta_star, theta_bin = as.integer(theta >= theta_star))
}

res <- lapply(eap_cls, get_cut, theta = theta)
theta_star_vec    <- sapply(res, `[[`, "theta_star")
theta_bin_by_attr <- as.data.frame(lapply(res, `[[`, "theta_bin"))
colnames(theta_bin_by_attr) <- paste0("ThetaBin_", colnames(eap_cls))
round(theta_star_vec, 2)                              # tezde 1.10 / 0.76 / 0.62


## ---- 5) Alt test (A2: q1, q2, q3, q15, q16) — Rasch modeli -----------
idx_A2  <- c(1, 2, 3, 15, 16)
veri_A2 <- as.matrix(veri1[, idx_A2])

fit_rasch_A2 <- TAM::tam.mml(resp = veri_A2, irtmodel = "Rasch")
wle5         <- TAM::tam.wle(fit_rasch_A2)
theta_A2     <- as.numeric(wle5$theta)

## Madde parametreleri
x <- as.data.frame(fit_rasch_A2$xsi)
item_par_A2 <- data.frame(Madde = rownames(x), b = round(x$xsi, 3),
                          SE = round(x$se.xsi, 3), row.names = NULL)
item_par_A2

## Tek boyutluluk: PCAR ve yamaç grafiği (Şekil 4.1)
pcar_A2 <- pcar(fit_rasch_A2, "Alt test - artıkların yamaç grafiği")
pcar_A2                                               # tezde ilk özdeğer 1.38 (%27.59)

## Yerel bağımsızlık: Q3 (Tablo 4.1)
## (a) TAM düzeltilmiş Q3 (16 maddelik testle aynı yöntem)
modelfit_A2 <- tam.modelfit(fit_rasch_A2)
q3_A2 <- q3_ozet(modelfit_A2)
q3_A2$ciftler; q3_A2$MADaQ3                           # tezde en yüksek 0.17 (m1–m15), MADaQ3 0.08
## (b) Özgün koddaki hesap (mirt ile), aynen korunmuştur
mod_mirt_A2 <- mirt(veri_A2, 1)
Q3_A2 <- residuals(mod_mirt_A2, type = "Q3")
MADaQ3_A2 <- mean(Q3_A2[lower.tri(Q3_A2)])
maxQ3_A2  <- max(Q3_A2[lower.tri(Q3_A2)])
round(c(MADaQ3 = MADaQ3_A2, maxQ3 = maxQ3_A2), 3)
## Tablo 4.1 (tezde m1–m15 0.17, MADaQ3 0.08) (a) ile mi (b) ile mi eşleşiyor, kontrol edin.

## Madde ve kişi uyumu (Tablo 4.2, 4.3)
fit_item_A2 <- TAM::tam.fit(fit_rasch_A2)
fit_item_A2$itemfit[, c("parameter", "Infit", "Infit_t", "Outfit", "Outfit_t")]
personfit_A2 <- TAM::tam.personfit(fit_rasch_A2)
kisi_ozet(personfit_A2)

## Alt testin genel güvenirliği (tezde RAPORLANMIYOR; yalnızca bilgi için)
c(EAP_rel = fit_rasch_A2$EAP.rel[1], WLE_rel = wle5$WLE.rel[1])

## Kesme noktası (θ*) ve 0/1 sınıflama
y_A2          <- as.integer(eap_cls$A2)
fit_log_A2    <- glm(y_A2 ~ theta_A2, family = binomial())
b             <- coef(fit_log_A2)
theta_star_A2 <- -unname(b[1]) / unname(b[2])
theta_bin_A2  <- as.integer(theta_A2 >= theta_star_A2)
round(theta_star_A2, 2)                               # tezde 1.05

## Test bilgi fonksiyonu ve koşullu güvenirlik (Şekil 4.2)
## Koşullu güvenirlik: ρ(θ) = I(θ) / (I(θ) + 1)
bilgi_A2 <- TAM::IRT.informationCurves(fit_rasch_A2, theta = theta_grid)
I_A2     <- bilgi_A2$test_info_curve
kos_guv  <- I_A2 / (I_A2 + 1)
kosullu_guvenirlik <- c(
  max_bilgi     = round(max(I_A2), 2),
  theta_max     = theta_grid[which.max(I_A2)],
  max_kos_guv   = round(max(kos_guv), 2),
  alt_sinir_.50 = min(theta_grid[kos_guv >= .50]),
  ust_sinir_.50 = max(theta_grid[kos_guv >= .50]),
  kesmede_guv   = round(kos_guv[which.min(abs(theta_grid - theta_star_A2))], 2)
)
kosullu_guvenirlik     # tezde: bilgi 1.22, θ≈0.72, ρ 0.55, aralık [−0.20, 1.64]

png("TIF_KARSILASTIRMA_FINAL.png", width = 900, height = 600, units = "px", res = 100)
plot(theta_grid, bilgi_16$test_info_curve, type = "l", lwd = 2, col = "#1f77b4",
     xlab = expression(theta), ylab = "Bilgi",
     ylim = c(0, max(bilgi_16$test_info_curve, I_A2)), main = "")
lines(theta_grid, I_A2, lwd = 2, col = "#d62728")
legend("topright", legend = c("Tum Test (16 Madde)", "A2 Alt Test (5 Madde)"),
       col = c("#1f77b4", "#d62728"), lty = 1, lwd = 2)
dev.off()


## ---- 6) ÇBMTK (telafi edici 2PL, maddeler arası basit yapı) ----------
## COV satırı yok: mirt boyutlar arası korelasyonları 0'a sabitler (bkz. bölüm 12.4)
model <- mirt.model('
F1 = 4-8
F2 = 1-3,14-16
F3 = 9-13
')
fit_mirt_3d <- mirt(data = as.data.frame(veri1), model = model,
                    itemtype = "2PL", method = "EM", verbose = FALSE)

theta_3d <- as.data.frame(fscores(fit_mirt_3d, method = "EAP"))
colnames(theta_3d) <- c("Theta_F1", "Theta_F2", "Theta_F3")

## Boyut güvenirlikleri (Tablo 4.18; tezde 0.54 / 0.47 / 0.33)
## (a) Ampirik güvenirlik
fs <- fscores(fit_mirt_3d, full.scores = TRUE, full.scores.SE = TRUE)
nf <- 3
Empirical_Reliability <- sapply(1:nf, function(d){
  v <- var(fs[, d]); v / (v + mean(fs[, nf + d]^2))
})
## (b) Marjinal güvenirlik (önceki kodla aynı hesap; döngü değişkeni
##     'theta' yerine 'th_t' yapıldı — eski kod Rasch θ'yı eziyordu)
theta_vals <- seq(-4, 4, length.out = 61)
params     <- coef(fit_mirt_3d, simplify = TRUE)$items
theta_variances <- apply(fscores(fit_mirt_3d), 2, var)
w_norm     <- dnorm(theta_vals) / sum(dnorm(theta_vals))
Marginal_Reliability <- sapply(1:nf, function(d){
  info_total <- sapply(theta_vals, function(th_t){
    tv <- rep(0, nf); tv[d] <- th_t
    p  <- 1 / (1 + exp(-(as.vector(params[, 1:nf] %*% tv) + params[, "d"])))
    sum(params[, d]^2 * p * (1 - p))
  })
  theta_variances[d] / (theta_variances[d] + sum((1 / info_total) * w_norm))
})
round(rbind(Empirical = Empirical_Reliability, Marginal = Marginal_Reliability), 3)
## Not: Tezdeki 0.54/0.47/0.33 hangi satırla eşleşiyorsa tez metnindeki
## adlandırma ("ampirik") ona göre kontrol edilmeli.

## Kesme noktaları ve 0/1 sınıflama (Tablo 4.19; tezde 1.11 / 0.64 / 0.60)
attr_factor_map <- list(A1 = theta_3d$Theta_F1, A2 = theta_3d$Theta_F2,
                        A3 = theta_3d$Theta_F3)
res_mirt <- lapply(names(attr_factor_map), function(a){
  r <- get_cut(eap_cls[[a]], attr_factor_map[[a]])
  list(cut = r$theta_star, bin = r$theta_bin)
})
names(res_mirt) <- names(attr_factor_map)
theta_bin_by_attr_mirt <- setNames(as.data.frame(lapply(res_mirt, `[[`, "bin")),
                                   paste0("ThetaBin_", names(res_mirt)))
cut_tbl_mirt <- data.frame(Attribute = names(res_mirt),
                           Cut_MIRT  = round(sapply(res_mirt, `[[`, "cut"), 3))
cut_tbl_mirt


## ---- 7) Tüm sınıflamaları tek tabloda topla --------------------------
attrs <- c("A1", "A2", "A3")
export_df <- data.frame(
  ID = veri[[1]],
  setNames(eap_cls[, attrs],                         paste0("GDINA_", attrs)),
  setNames(theta_bin_by_attr[, paste0("ThetaBin_", attrs)],      paste0("RASCH_", attrs)),
  setNames(theta_bin_by_attr_mirt[, paste0("ThetaBin_", attrs)], paste0("MIRT_", attrs)),
  RASCH_A2_Theta = theta_A2,
  RASCH_A2_Class = theta_bin_A2,
  check.names = FALSE
)
write.csv(export_df, "comparison_inputs.csv", row.names = FALSE)


## ---- 8) Sınıflama uyumu: % uyum, Cohen Kappa, Phi --------------------
metrics <- function(ref, pred){
  ref  <- factor(ref,  levels = c(0, 1))
  pred <- factor(pred, levels = c(0, 1))
  data.frame(Uyum  = round(mean(ref == pred), 3),
             Kappa = round(kappa2(data.frame(ref, pred))$value, 3),
             Phi   = round(psych::phi(table(pred, ref)), 3))
}

## 8.1 Alt test (Tablo 4.4) ve çapraz tablo (Tablo 4.5)
metrics(export_df$GDINA_A2, export_df$RASCH_A2_Class)
table(RASCH = export_df$RASCH_A2_Class, GDINA = export_df$GDINA_A2)

## 8.2 16 madde Rasch ve ÇBMTK (Tablo 4.16, 4.20) ve çapraz tablolar (4.17, 4.21)
cmp_all <- do.call(rbind, lapply(attrs, function(a) rbind(
  data.frame(Beceri = a, Model = "RASCH",
             metrics(export_df[[paste0("GDINA_", a)]], export_df[[paste0("RASCH_", a)]])),
  data.frame(Beceri = a, Model = "MIRT",
             metrics(export_df[[paste0("GDINA_", a)]], export_df[[paste0("MIRT_", a)]]))
)))
cmp_all

for (a in attrs) for (m in c("RASCH", "MIRT")) {
  cat("\n==", m, "-", a, "==\n")
  print(table(setNames(list(export_df[[paste0(m, "_", a)]],
                            export_df[[paste0("GDINA_", a)]]), c(m, "GDINA"))))
}


## ---- 9) Sınıflama gruplarının karşılaştırılması (Welch ANOVA) --------
export_df$Group <- factor(with(export_df, ifelse(
  GDINA_A2 == 0 & RASCH_A2_Class == 0, "G0R0", ifelse(
  GDINA_A2 == 1 & RASCH_A2_Class == 1, "G1R1", ifelse(
  GDINA_A2 == 0 & RASCH_A2_Class == 1, "G0R1", "G1R0")))),
  levels = c("G0R0", "G0R1", "G1R0", "G1R1"))

## 9.1 Grup betimselleri (Tablo 4.6)
export_df %>% group_by(Group) %>%
  summarise(n = n(), Ortalama = round(mean(RASCH_A2_Theta), 2),
            SS = round(sd(RASCH_A2_Theta), 2))

## 9.2 Varyansların homojenliği: Levene (medyan merkezli)
car::leveneTest(RASCH_A2_Theta ~ Group, data = export_df)

## 9.3 Welch ANOVA (varyanslar eşit varsayılmadan)
welch_sonuc <- oneway.test(RASCH_A2_Theta ~ Group, data = export_df, var.equal = FALSE)
welch_sonuc

## 9.4 Etki büyüklüğü (η²) — klasik ANOVA modelinden, betimsel amaçla
anova_model <- aov(RASCH_A2_Theta ~ Group, data = export_df)
effectsize::eta_squared(anova_model)

## 9.5 Çoklu karşılaştırma: Games-Howell (Tablo 4.7; Tukey yerine)
rstatix::games_howell_test(export_df, RASCH_A2_Theta ~ Group)

## 9.6 Kutu grafiği
ggplot(export_df, aes(x = Group, y = RASCH_A2_Theta)) +
  geom_boxplot(fill = "#9ecae1") + theme_minimal() +
  labs(x = "Sınıflama Grubu", y = "Rasch alt test θ")


## ---- 10) Farklı sınıflanan öğrencilerin yanıt örüntüsü (Şekil 4.3) ---
export_df$Mismatch_A2 <- as.integer(export_df$GDINA_A2 != export_df$RASCH_A2_Class)
heat_matrix <- as.matrix(veri1[export_df$Mismatch_A2 == 1, c("q1","q2","q3","q15","q16")])

## Soğuk renkli palet: 0 = yanlış (açık gri-mavi), 1 = doğru (koyu mavi)
pheatmap(heat_matrix, cluster_rows = TRUE, cluster_cols = TRUE,
         color = c("#E5ECF2", "#2B5C8A"), breaks = c(-0.5, 0.5, 1.5),
         legend_breaks = c(0, 1), legend_labels = c("Yanlış", "Doğru"),
         show_rownames = FALSE, border_color = NA, main = "",
         filename = "Sekil_4_3_Isi_Haritasi.png", width = 6, height = 8)


## ---- 11) Lojistik regresyon: madde ve madde kümeleri -----------------
item_cols <- paste0("q", 1:16)
full_df   <- cbind(veri1, export_df[, c("GDINA_A2", "RASCH_A2_Class", "Mismatch_A2")])

## 11.1 Madde düzeyinde (Tablo 4.8)
model_A2 <- glm(as.formula(paste("Mismatch_A2 ~", paste(item_cols, collapse = " + "))),
                data = full_df, family = binomial)
summary(model_A2)
odds_ratios <- exp(coef(model_A2))                    # özgün kod
round(odds_ratios, 2)

## 11.2 Madde kümeleri düzeyinde (Tablo 4.9)
A2_only  <- c("q1","q2","q3","q15","q16")
A2_A3    <- c("q8","q10","q11","q12")
A1_A2_A3 <- c("q13","q14")
kume_df <- data.frame(
  A2_only_score  = rowMeans(veri1[, A2_only]),
  A2_A3_score    = rowMeans(veri1[, A2_A3]),
  A1_A2_A3_score = rowMeans(veri1[, A1_A2_A3]),
  Mismatch_A2    = export_df$Mismatch_A2
)
model_mdim <- glm(Mismatch_A2 ~ A2_only_score + A2_A3_score + A1_A2_A3_score,
                  family = binomial, data = kume_df)
summary(model_mdim)
round(exp(cbind(OR = coef(model_mdim), confint(model_mdim))), 3)   # özgün kod

## 11.3 A2 maddelerinin b, g, s (ve δ = 1 − s − g) parametreleri (Tablo 4.10)
b_tbl <- data.frame(Madde = rasch_model$item$item, b_Rasch = rasch_model$item$xsi.item)
param_tab <- merge(b_tbl, gs_tbl, by = "Madde")
param_tab$delta_GDINA <- 1 - param_tab$s_GDINA - param_tab$g_GDINA
param_tab <- param_tab[order(as.numeric(sub("^q", "", param_tab$Madde))), ]
param_tab[, -1] <- round(param_tab[, -1], 2)
param_tab[param_tab$Madde %in% c(A2_only, A2_A3, A1_A2_A3), ]


## =====================================================================
## 12) EK ANALİZLER (teze girip girmeyeceğine sonuçlara göre karar verilecek)
## =====================================================================

## ---- 12.1 Kesme noktası çapraz geçerlemesi ---------------------------
## Örneklem 200 kez rastgele ikiye bölünür; θ* bir yarıda bulunur,
## diğer yarıda değiştirilmeden uygulanıp % uyum ve Kappa hesaplanır.
kappa_hesapla <- function(a, b){
  po <- mean(a == b); pa <- mean(a); pb <- mean(b)
  pe <- pa * pb + (1 - pa) * (1 - pb)
  c(uyum = po, kappa = (po - pe) / (1 - pe))
}
karsilastirmalar <- list(
  "Rasch 5 madde - A2" = list(theta_A2,          eap_cls$A2),
  "Rasch 16 - A1"      = list(theta,             eap_cls$A1),
  "Rasch 16 - A2"      = list(theta,             eap_cls$A2),
  "Rasch 16 - A3"      = list(theta,             eap_cls$A3),
  "ÇBMTK - A1"         = list(theta_3d$Theta_F1, eap_cls$A1),
  "ÇBMTK - A2"         = list(theta_3d$Theta_F2, eap_cls$A2),
  "ÇBMTK - A3"         = list(theta_3d$Theta_F3, eap_cls$A3)
)
set.seed(2026)
R_tekrar <- 200
n <- nrow(veri1)
capraz <- do.call(rbind, lapply(names(karsilastirmalar), function(ad){
  th <- karsilastirmalar[[ad]][[1]]; g <- karsilastirmalar[[ad]][[2]]
  kesme_tum <- get_cut(g, th)$theta_star
  tum <- kappa_hesapla(g, as.integer(th >= kesme_tum))
  k <- t(replicate(R_tekrar, {
    gel <- sample(n, floor(n / 2)); dog <- setdiff(seq_len(n), gel)
    kesme <- get_cut(g[gel], th[gel])$theta_star
    c(kesme = kesme, kappa_hesapla(g[dog], as.integer(th[dog] >= kesme)))
  }))
  data.frame(karsilastirma = ad,
             kesme_tum = round(kesme_tum, 2), kappa_tum = round(tum["kappa"], 3),
             kesme_ort = round(mean(k[, "kesme"]), 2),
             kappa_ort = round(mean(k[, "kappa"]), 3),
             kappa_min = round(min(k[, "kappa"]), 3),
             kappa_max = round(max(k[, "kappa"]), 3),
             uyum_ort  = round(mean(k[, "uyum"]), 3), row.names = NULL)
}))
capraz

## ---- 12.2 Gruplara göre alt testteki doğru sayısı ---------------------
## Farklı sınıflanan öğrencilerin kaç madde doğru yanıtladığı (betimsel)
table(Grup = export_df$Group, Dogru_sayisi = rowSums(veri_A2))

## ---- 12.3 Kesme noktası çevresindeki ölçme hatası ---------------------
## θ*'a uzaklığı 1 standart hatadan küçük olan öğrencilerin oranı
yakin <- abs(theta_A2 - theta_star_A2) < wle5$error
round(100 * mean(yakin), 1)                               # tüm örneklem (%)
round(100 * tapply(yakin, export_df$Group, mean), 1)      # gruplara göre (%)

## ---- 12.4 Boyutlar arası korelasyonların serbest bırakıldığı ÇBMTK ---
## Tezde COV 0'a sabit. Serbest bırakıldığında kovaryans matrisinin
## pozitif tanımlı olmadığı uyarısı alınıyor (tezde gerekçe olarak anılıyor).
model_cov <- mirt.model('
F1 = 4-8
F2 = 1-3,14-16
F3 = 9-13
COV = F1*F2*F3
')
fit_mirt_cov <- mirt(data = as.data.frame(veri1), model = model_cov,
                     itemtype = "2PL", method = "EM", verbose = FALSE)
round(coef(fit_mirt_cov, simplify = TRUE)$cov, 3)
anova(fit_mirt_3d, fit_mirt_cov)


## ---- Yazılım bilgisi --------------------------------------------------
R.version.string
packageVersion("TAM"); packageVersion("GDINA"); packageVersion("mirt")

writeLines(capture.output(
  cat("== 16 madde aQ3 ==\n"),      head(q3_16$ciftler, 10), q3_16$MADaQ3,
  cat("\n== Alt test aQ3 (TAM) ==\n"), q3_A2$ciftler, q3_A2$MADaQ3,
  cat("\n== Alt test Q3 (mirt, ozgun kod) ==\n"), round(Q3_A2, 3),
  round(c(MADaQ3 = MADaQ3_A2, maxQ3 = maxQ3_A2), 3),
  cat("\n== Madde OR ==\n"),         round(odds_ratios, 2),
  cat("\n== Kume OR ve GA ==\n"),
  round(exp(cbind(OR = coef(model_mdim), confint(model_mdim))), 3)
), "C:/Users/yasem/OneDrive/Belgeler/q3_kontrol.txt")
round(modelfit_rasch$aQ3.matr, 2)
