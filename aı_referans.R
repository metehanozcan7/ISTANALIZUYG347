# =====================================================================
# İST347 Dönem Ödevi - MASS::birthwt
# Bölüm A: HAZIRLIK (ödev teslimindeki hazirlik.R'nin içeriği)
# Bölüm B: Dört araştırma sorusuna yönelik analizler (keşif amaçlı)
#
# S1: Sigara içen / içmeyen annelerin bebeklerinin doğum ağırlığı farklı mı?
# S2: Doğum ağırlığı annenin ırkına göre farklı mı?
# S3: Anne ağırlığı - doğum ağırlığı ilişkisi doğrudan mı, başka etmenlere mi bağlı?
# S4: Risk etmeni sayısı ile doğum ağırlığı arasında ilişki var mı?
# =====================================================================

# Gerekli: dplyr, ggplot2, MASS. İsteğe bağlı: plotly, car, rstatix
library(dplyr)
library(ggplot2)
library(plotly)
library(car)
library(rstatix)
# ---------------------------------------------------------------------
# BÖLÜM A: HAZIRLIK
# ---------------------------------------------------------------------

# --- A1. Fonksiyonlar (hepsi stop() ile girdi denetimi yapar) --------

# Tukey kuralıyla aykırı aday satırları (indeks) döndürür
aykiri_bul <- function(x) {
  if (!is.numeric(x)) stop("x sayısal olmalıdır.")
  if (all(is.na(x))) stop("x'te en az bir geçerli değer olmalıdır.")
  q   <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  cag <- q[2] - q[1]
  which(x < q[1] - 1.5 * cag | x > q[2] + 1.5 * cag)
}

# Gruplara göre betimsel özet tablosu
grup_ozet <- function(veri, deger, grup) {
  if (!is.data.frame(veri)) stop("veri bir data.frame olmalıdır.")
  if (!all(c(deger, grup) %in% names(veri)))
    stop("deger ve grup, veri içindeki sütun adları olmalıdır.")
  if (!is.numeric(veri[[deger]])) stop("deger sütunu sayısal olmalıdır.")
  veri |>
    dplyr::group_by(.data[[grup]]) |>
    dplyr::summarise(
      n        = dplyr::n(),
      ortalama = round(mean(.data[[deger]]), 1),
      ss       = round(sd(.data[[deger]]), 1),
      ortanca  = round(median(.data[[deger]]), 1),
      cag      = round(IQR(.data[[deger]]), 1),
      min      = min(.data[[deger]]),
      maks     = max(.data[[deger]]),
      .groups  = "drop"
    )
}

# Cohen'in d'si (iki grup, havuzlanmış ss)
cohen_d_hesapla <- function(x, y) {
  if (!is.numeric(x) || !is.numeric(y)) stop("x ve y sayısal olmalıdır.")
  if (length(x) < 2 || length(y) < 2) stop("Her grupta en az 2 gözlem gerekir.")
  n1 <- length(x); n2 <- length(y)
  sp <- sqrt(((n1 - 1) * var(x) + (n2 - 1) * var(y)) / (n1 + n2 - 2))
  (mean(x) - mean(y)) / sp
}

# Çarpıklık (moment tabanlı)
carpiklik <- function(x) {
  if (!is.numeric(x)) stop("x sayısal olmalıdır.")
  x <- x[!is.na(x)]
  mean((x - mean(x))^3) / (mean((x - mean(x))^2))^1.5
}

# --- A2. Veriyi yükle ve hazırla -------------------------------------
ham_veri <- MASS::birthwt

veri <- ham_veri |>
  dplyr::select(low, age, lwt, race, smoke, ptl, ht, ui, bwt) |>
  dplyr::mutate(
    # Risk etmeni sayısı: ht/ui/smoke hâlâ 0-1 sayısalken hesaplanır
    risk_etmeni_sayisi = as.integer(smoke == 1) + as.integer(ht == 1) +
      as.integer(ui == 1) + as.integer(ptl > 0),
    
    smoke = factor(smoke, levels = c(0, 1), labels = c("İçmiyor", "İçiyor")),
    race  = factor(race,  levels = c(1, 2, 3), labels = c("Beyaz", "Siyah", "Diğer")),
    low   = factor(low,   levels = c(0, 1),
                   labels = c("2500 g ve üzeri", "2500 g altı")),
    ht    = factor(ht, levels = c(0, 1), labels = c("Yok", "Var")),
    ui    = factor(ui, levels = c(0, 1), labels = c("Yok", "Var")),
    ptl_var = factor(ptl > 0, levels = c(FALSE, TRUE),
                     labels = c("Yok", "Var")),
    
    lwt_kg     = lwt * 0.45359237,
    log_lwt_kg = log(lwt_kg),
    bdm        = ((bwt / 1000) / lwt_kg) * 10,
    
    # Risk sayısı 3 ve 4 çok az gözlemli olabilir; birleştirilmiş sıralı faktör
    risk_grup = factor(
      pmin(risk_etmeni_sayisi, 3),
      levels = 0:3,
      labels = c("0", "1", "2", "3 ve üzeri"),
      ordered = TRUE
    ),
    
    bwt_grup = cut(
      bwt,
      breaks = c(-Inf, 1500, 2000, 2500, 3000, 3500, 4000, 4500, Inf),
      labels = c("1500 g altı", "1500–1999 g", "2000–2499 g", "2500–2999 g",
                 "3000–3499 g", "3500–3999 g", "4000–4499 g", "4500 g ve üzeri"),
      right = FALSE, ordered_result = TRUE
    )
  ) |>
  dplyr::relocate(bwt_grup, .before = 1)

# --- A3. Eksik değer ve aykırı değer ---------------------------------
colSums(is.na(veri))   # birthwt'te eksik değer yoktur; gerekçe: silme/atama gerekmez

# Aykırı adaylar: bwt ve log(anne ağırlığı) (mantıksal bayrakla çıkarma güvenlidir)
idx_bwt <- aykiri_bul(veri$bwt)
idx_lwt <- aykiri_bul(veri$log_lwt_kg)
cikar   <- union(idx_bwt, idx_lwt)

veri[cikar, c("bwt", "lwt_kg", "log_lwt_kg", "smoke", "race")]

veri_temiz <- veri[!(seq_len(nrow(veri)) %in% cikar), ]
c(tum = nrow(veri), temiz = nrow(veri_temiz))

# ---------------------------------------------------------------------
# BÖLÜM B: ANALİZ
# ---------------------------------------------------------------------

# ===== B0. Genel bakış ================================================
dim(veri)
table(veri$smoke); table(veri$race); table(veri$ht); table(veri$ui)
table(veri$risk_etmeni_sayisi)
table(veri$risk_grup)

# Sayısal değişkenler özet tablosu
sayisal <- c("bwt", "lwt_kg", "age", "bdm")
data.frame(
  degisken = sayisal,
  ortalama = sapply(sayisal, \(v) mean(veri[[v]])),
  ss       = sapply(sayisal, \(v) sd(veri[[v]])),
  ortanca  = sapply(sayisal, \(v) median(veri[[v]])),
  cag      = sapply(sayisal, \(v) IQR(veri[[v]])),
  min      = sapply(sayisal, \(v) min(veri[[v]])),
  maks     = sapply(sayisal, \(v) max(veri[[v]])),
  carpiklik = sapply(sayisal, \(v) carpiklik(veri[[v]]))
) |> dplyr::mutate(dplyr::across(where(is.numeric), \(z) round(z, 2)))

# Kategorik frekans + yüzde
for (d in c("smoke", "race", "ht", "ui", "risk_grup")) {
  cat("\n", d, "\n"); print(cbind(n = table(veri[[d]]),
                                  yuzde = round(prop.table(table(veri[[d]])) * 100, 1)))
}

# ===== B1. Dağılım: histogram + normal eğri, Q-Q ======================
ggplot(veri_temiz, aes(bwt)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15,
                 fill = "lightblue", color = "white") +
  stat_function(fun = dnorm,
                args = list(mean = mean(veri_temiz$bwt), sd = sd(veri_temiz$bwt)),
                color = "darkred", linewidth = 1) +
  labs(title = "Doğum ağırlığı dağılımı", x = "Doğum ağırlığı (g)", y = "Yoğunluk") +
  theme_minimal()

ggplot(veri_temiz, aes(sample = bwt)) +
  stat_qq(color = "#4E79A7") + stat_qq_line(color = "darkred") +
  labs(title = "Doğum ağırlığı Q-Q grafiği",
       x = "Teorik kantiller", y = "Örneklem kantilleri (g)") +
  theme_minimal()

shapiro.test(veri_temiz$bwt)

# Anne ağırlığı: ham ve log histogram
par(mfrow = c(1, 2))
hist(veri$lwt_kg, breaks = 12, main = "Anne ağırlığı", xlab = "kg", col = "lightblue")
hist(veri$log_lwt_kg, breaks = 12, main = "Log anne ağırlığı", xlab = "ln(kg)", col = "lightgreen")
par(mfrow = c(1, 1))
c(carpiklik_ham = carpiklik(veri$lwt_kg), carpiklik_log = carpiklik(veri$log_lwt_kg))

# ===== B2. Ortalama, oran, bootstrap güven aralıkları =================
# Ortalama için %95 GA: formül
x  <- veri_temiz$bwt; n <- length(x)
xb <- mean(x); se <- sd(x) / sqrt(n)
c(alt = xb - qt(0.975, n - 1) * se, ust = xb + qt(0.975, n - 1) * se)
# t.test ile doğrulama
t.test(x)$conf.int

# Oran için GA: düşük doğum ağırlığı oranı
prop.test(sum(veri_temiz$low == "2500 g altı"), nrow(veri_temiz))
binom.test(sum(veri_temiz$low == "2500 g altı"), nrow(veri_temiz))

# Ortanca için bootstrap GA
set.seed(347)
boot_ort <- replicate(10000, median(sample(x, replace = TRUE)))
quantile(boot_ort, c(0.025, 0.975))
median(x)

# ===== S1. SİGARA ve DOĞUM AĞIRLIĞI ===================================
grup_ozet(veri_temiz, "bwt", "smoke")

ggplot(veri_temiz, aes(smoke, bwt, fill = smoke)) +
  geom_boxplot(alpha = 0.75, width = 0.5, outlier.color = "red") +
  geom_jitter(width = 0.12, alpha = 0.35, color = "gray25") +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3.5) +
  scale_fill_manual(values = c("İçmiyor" = "#4E79A7", "İçiyor" = "#E15759")) +
  labs(title = "Sigara kullanımına göre doğum ağırlığı",
       x = "Hamilelikte sigara kullanımı", y = "Doğum ağırlığı (g)") +
  theme_minimal() + theme(legend.position = "none")

# Varsayımlar
veri_temiz |>
  group_by(smoke) |>
  summarise(W = shapiro.test(bwt)$statistic, p = shapiro.test(bwt)$p.value)
var.test(bwt ~ smoke, data = veri_temiz)
if (requireNamespace("car", quietly = TRUE)) car::leveneTest(bwt ~ smoke, data = veri_temiz)

# Testler
t.test(bwt ~ smoke, data = veri_temiz, var.equal = FALSE)
wilcox.test(bwt ~ smoke, data = veri_temiz, conf.int = TRUE)
g_icmiyor <- veri_temiz$bwt[veri_temiz$smoke == "İçmiyor"]
g_iciyor  <- veri_temiz$bwt[veri_temiz$smoke == "İçiyor"]
round(cohen_d_hesapla(g_icmiyor, g_iciyor), 3)

# Duyarlılık: aykırılar çıkarılmadan (tüm veri)
t.test(bwt ~ smoke, data = veri)
round(cohen_d_hesapla(veri$bwt[veri$smoke == "İçmiyor"],
                      veri$bwt[veri$smoke == "İçiyor"]), 3)

# Kategorik: smoke x low
capraz <- table(veri_temiz$smoke, veri_temiz$low)
capraz
round(prop.table(capraz, 1) * 100, 1)
ki <- chisq.test(capraz); ki
ki$expected                       # beklenen frekanslar >= 5 mi?
fisher.test(capraz)
round(sqrt(as.numeric(ki$statistic) / (sum(capraz) * (min(dim(capraz)) - 1))), 3)

ggplot(veri_temiz, aes(smoke, fill = low)) +
  geom_bar(position = "fill", width = 0.55) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("2500 g ve üzeri" = "#59A14F", "2500 g altı" = "#E15759")) +
  labs(title = "Sigara kullanımına göre düşük doğum ağırlığı oranı",
       x = "Hamilelikte sigara kullanımı", y = "Yüzde", fill = "Doğum ağırlığı") +
  theme_minimal()

# ===== S2. IRK ve DOĞUM AĞIRLIĞI ======================================
grup_ozet(veri_temiz, "bwt", "race")

model_irk <- aov(bwt ~ race, data = veri_temiz)
summary(model_irk)
tb <- summary(model_irk)[[1]]
round(tb$`Sum Sq`[1] / sum(tb$`Sum Sq`), 4)       # eta-kare

# Varsayımlar
par(mfrow = c(2, 2)); plot(model_irk); par(mfrow = c(1, 1))
shapiro.test(residuals(model_irk))
bartlett.test(bwt ~ race, data = veri_temiz)
if (requireNamespace("car", quietly = TRUE)) car::leveneTest(bwt ~ race, data = veri_temiz)

# Welch ANOVA ve post-hoc
oneway.test(bwt ~ race, data = veri_temiz)
TukeyHSD(model_irk)
pairwise.t.test(veri_temiz$bwt, veri_temiz$race, p.adjust.method = "holm", pool.sd = FALSE)
if (requireNamespace("rstatix", quietly = TRUE)) {
  print(rstatix::games_howell_test(veri_temiz, bwt ~ race))
  print(rstatix::dunn_test(veri_temiz, bwt ~ race, p.adjust.method = "holm"))
}

# Parametrik olmayan
kruskal.test(bwt ~ race, data = veri_temiz)
pairwise.wilcox.test(veri_temiz$bwt, veri_temiz$race,
                     p.adjust.method = "holm", exact = FALSE)

# Ortalama ve %95 GA grafiği (Hmisc gerektirmeden)
ci_irk <- veri_temiz |>
  group_by(race) |>
  summarise(n = n(), ort = mean(bwt), se = sd(bwt) / sqrt(n),
            alt = ort - qt(0.975, n - 1) * se,
            ust = ort + qt(0.975, n - 1) * se, .groups = "drop")
ggplot(veri_temiz, aes(race, bwt, color = race)) +
  geom_hline(yintercept = mean(veri_temiz$bwt), linetype = "dashed") +
  geom_jitter(width = 0.18, alpha = 0.4) +
  geom_pointrange(data = ci_irk, aes(y = ort, ymin = alt, ymax = ust),
                  color = "black", linewidth = 0.9) +
  scale_color_manual(values = c("Beyaz" = "#4E79A7", "Siyah" = "#E15759", "Diğer" = "#59A14F")) +
  labs(title = "Irk gruplarına göre ortalama doğum ağırlığı ve %95 GA",
       x = "Annenin ırkı", y = "Doğum ağırlığı (g)") +
  theme_minimal() + theme(legend.position = "none")

# Irk x sigara karışıklığı: ırklar arası fark sigara oranından mı geliyor?
table(veri_temiz$race, veri_temiz$smoke)
round(prop.table(table(veri_temiz$race, veri_temiz$smoke), 1) * 100, 1)
summary(aov(bwt ~ race + smoke, data = veri_temiz))   # sigara kontrolü sonrası ırk etkisi

# ===== S3. ANNE AĞIRLIĞI ve DOĞUM AĞIRLIĞI =============================
# Doğrudan ilişki: serpilme + korelasyon
ggplot(veri_temiz, aes(lwt_kg, bwt)) +
  geom_point(aes(color = smoke), alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  labs(title = "Anne ağırlığı ve doğum ağırlığı",
       x = "Annenin hamilelik öncesi ağırlığı (kg)", y = "Doğum ağırlığı (g)",
       color = "Sigara") +
  theme_minimal()

cor.test(veri_temiz$lwt_kg, veri_temiz$bwt, method = "pearson")
cor.test(veri_temiz$lwt_kg, veri_temiz$bwt, method = "spearman", exact = FALSE)
cor.test(veri_temiz$log_lwt_kg, veri_temiz$bwt)

# Basit doğrusal regresyon
m1 <- lm(bwt ~ lwt_kg, data = veri_temiz)
summary(m1)
confint(m1)
par(mfrow = c(2, 2)); plot(m1); par(mfrow = c(1, 1))

# Seçilen x için GA (ortalama yanıt) ve kestirim aralığı (tek bebek)
yeni <- data.frame(lwt_kg = 60)
predict(m1, yeni, interval = "confidence")
predict(m1, yeni, interval = "prediction")

# Etkili gözlemler
cook <- cooks.distance(m1)
head(sort(cook, decreasing = TRUE), 5)
which(cook > 4 / nrow(veri_temiz))
m1_cooksuz <- lm(bwt ~ lwt_kg, data = veri_temiz[cook <= 4 / nrow(veri_temiz), ])
rbind(tum = coef(m1), cooks_cikarilmis = coef(m1_cooksuz))

# "Doğrudan mı, başka etmenlere mi bağlı?" -> düzeltilmiş modeller
m2 <- lm(bwt ~ lwt_kg + smoke + race + ht + ui + age + ptl_var, data = veri_temiz)
summary(m2)
confint(m2)
# lwt_kg katsayısı basit vs çok değişkenli
rbind(basit = coef(m1)["lwt_kg"], duzeltilmis = coef(m2)["lwt_kg"])
c(R2_basit = summary(m1)$r.squared, R2_cok = summary(m2)$r.squared,
  duz_R2_cok = summary(m2)$adj.r.squared)
anova(m1, m2)   # eklenen etmenler modeli anlamlı iyileştiriyor mu?
if (requireNamespace("car", quietly = TRUE)) car::vif(m2)

# Kısmi korelasyon (diğer etmenler sabitken): artıklar arası korelasyon
r_y <- resid(lm(bwt ~ smoke + race + ht + ui + age + ptl_var, data = veri_temiz))
r_x <- resid(lm(lwt_kg ~ smoke + race + ht + ui + age + ptl_var, data = veri_temiz))
cor.test(r_x, r_y)

# Anne ağırlığı ile diğer etmenlerin ilişkisi (aracı/karıştırıcı kontrolü)
summary(aov(lwt_kg ~ race, data = veri_temiz))
t.test(lwt_kg ~ ht, data = veri_temiz)

# ===== S4. RİSK ETMENİ SAYISI ve DOĞUM AĞIRLIĞI ========================
table(veri_temiz$risk_etmeni_sayisi)
grup_ozet(veri_temiz, "bwt", "risk_grup")

ggplot(veri_temiz, aes(risk_grup, bwt)) +
  geom_boxplot(fill = "lightblue", alpha = 0.7) +
  geom_jitter(width = 0.12, alpha = 0.35) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3.5, color = "darkred") +
  labs(title = "Risk etmeni sayısına göre doğum ağırlığı",
       x = "Risk etmeni sayısı", y = "Doğum ağırlığı (g)") +
  theme_minimal()

# Sıralı/sayısal ilişki
cor.test(veri_temiz$risk_etmeni_sayisi, veri_temiz$bwt, method = "spearman", exact = FALSE)
cor.test(veri_temiz$risk_etmeni_sayisi, veri_temiz$bwt, method = "pearson")

# Grup karşılaştırması
m_risk <- aov(bwt ~ risk_grup, data = veri_temiz)
summary(m_risk)
shapiro.test(residuals(m_risk))
bartlett.test(bwt ~ risk_grup, data = veri_temiz)
oneway.test(bwt ~ risk_grup, data = veri_temiz)
TukeyHSD(m_risk)
kruskal.test(bwt ~ risk_grup, data = veri_temiz)

# Doğrusal eğilim: her ek risk etmeninde ortalama kaç g değişiyor?
m_trend <- lm(bwt ~ risk_etmeni_sayisi, data = veri_temiz)
summary(m_trend); confint(m_trend)
par(mfrow = c(2, 2)); plot(m_trend); par(mfrow = c(1, 1))

# Doğrusallık kontrolü: sayısal terim vs faktör
anova(m_trend, lm(bwt ~ risk_grup, data = veri_temiz))

# Hangi bileşen sayıyı sürüklüyor? (tek tek etmenlerin katkısı)
m_bilesen <- lm(bwt ~ smoke + ht + ui + ptl_var, data = veri_temiz)
summary(m_bilesen); confint(m_bilesen)

# Etmenler arası örtüşme (aynı kişide birikiyor mu?)
table(veri_temiz$smoke, veri_temiz$ui)
table(veri_temiz$smoke, veri_temiz$ptl_var)

# ===== (İsteğe bağlı) plotly grafiği ==================================
if (requireNamespace("plotly", quietly = TRUE)) {
  p <- ggplot(veri_temiz, aes(lwt_kg, bwt, color = smoke,
                              text = paste("Yaş:", age, "<br>Irk:", race))) +
    geom_point(alpha = 0.7) +
    labs(x = "Anne ağırlığı (kg)", y = "Doğum ağırlığı (g)", color = "Sigara") +
    theme_minimal()
  plotly::ggplotly(p, tooltip = c("x", "y", "text"))
}