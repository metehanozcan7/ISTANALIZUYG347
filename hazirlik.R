#Veri tanıtımı: Veri kümemiz ABD’de Baystate Tıp Merkezi’nde (Springfield, 1986) doğan 189 bebeğin doğum ağırlığı ve annelerine
#ait risk etmenleri.
#Veri kümesi boyutu 189 gözlem 10 değişkenden oluşmaktadır.(Sayıları quartoya atarken satır içi kod kullanmayı unutmayalım)
#Değişkenler bwt=bebeği doğum ağırlığı gram , lwt=annenin hamilelik öncesi son ağırlığı pound , age=annenin yaşı
#smoke=anne sigara içiyor mu , race=Irk 1beyaz 2siyah 3diğer, low= bebek 2500 den hafif mi 0 hayır 1 evet
#ht=hiperoer tansşyon var mı 0 hayır 1 evet, ptl=erken doğum sayısı, ui=rahim hassasiyeti var mı 0 hayır 1 evet
#kendi atatığımız değişkenler bdm= (bebek ağırlığı / anne ağırlığı)*10 (sayı değerleri küçük olduğu için 10 ile çarptık)
#

library(dplyr)
library(ggplot2)

ham_veri <- MASS::birthwt

veri <- ham_veri |>
  dplyr::select(low, age, lwt, race, smoke, ptl, ht, ui, bwt) |>
  dplyr::mutate(
    smoke = factor(
      smoke,
      levels = c(0, 1),
      labels = c("İçmiyor", "İçiyor")
    ),
    
    race = factor(
      race,
      levels = c(1, 2, 3),
      labels = c("Beyaz", "Siyah", "Diğer")
    ),
    
    low = factor(
      low,
      levels = c(0, 1),
      labels = c("2500 g ve üzeri", "2500 g altı")
    ),
    
    lwt_kg = lwt * 0.45359237,
    
    bdm = ((bwt / 1000) / lwt_kg) * 10,
    
    bwt_grup = cut(
      bwt,
      breaks = c(
        -Inf, 1500, 2000, 2500, 3000,
        3500, 4000, 4500, Inf
      ),
      labels = c(
        "1500 g altı",
        "1500–1999 g",
        "2000–2499 g",
        "2500–2999 g",
        "3000–3499 g",
        "3500–3999 g",
        "4000–4499 g",
        "4500 g ve üzeri"
      ),
      right = FALSE,
      ordered_result = TRUE
    )
  ) |>
  dplyr::relocate(bwt_grup, .before = 1)

View(veri)
dim(veri)
colSums(is.na(veri))
table(veri$smoke)
table(veri$bwt_grup)


ortalama_agirlik <- function(agirliklar) {
  if (!is.numeric(agirliklar)) {
    stop("Doğum ağırlıkları sayısal olmalıdır.")
  }
  
  if (all(is.na(agirliklar))) {
    stop("Ortalama için en az bir geçerli doğum ağırlığı gerekir.")
  }
  
  round(mean(agirliklar, na.rm = TRUE), 1)
}

# Birinci kullanım: Sigara içmeyen annelerin bebekleri
ortalama_agirlik(veri$bwt[veri$smoke == "İçmiyor"])

# İkinci kullanım: Sigara içen annelerin bebekleri
ortalama_agirlik(veri$bwt[veri$smoke == "İçiyor"])

## Bebek ve annelerin kiloları oranları için ortalamalar
mean(veri$bwt)
mean(veri$lwt_kg)

##Bebek ağırlığı ve anne ağırlığı oranı değişkeni için gereken dönüştürmeler
## Degisken: bdm (baby divided by mother)
(mean(veri$bwt)/1000)/mean(veri$lwt_kg)*10

mean(veri$bdm, na.rm = TRUE)

#maks-min değerleri
head(sort(veri$bwt,decreasing=TRUE),20)
head(sort(veri$bwt),20)
head(sort(veri$lwt_kg,decreasing=TRUE),20)
head(sort(veri$lwt_kg),20)
head(sort(veri$age,decreasing=TRUE),20)
head(sort(veri$age),20)

veri <- veri |>
  dplyr::mutate(
    risk_etmeni_sayisi =
      as.integer(smoke == "İçiyor") +
      as.integer(ht == 1) +
      as.integer(ui == 1) +
      as.integer(ptl > 0)
  )
veri <- veri |>
  dplyr::mutate(
    ht = factor(
      ht,
      levels = c(0, 1),
      labels = c("Yok", "Var")
    ),
    ui = factor(
      ui,
      levels = c(0, 1),
      labels = c("Yok", "Var")
    )
  )
View(dplyr::select(
  veri, smoke, ht, ui, ptl, risk_etmeni_sayisi
))

table(factor(veri$risk_etmeni_sayisi, levels = 0:4))

ozet <- veri |>
  dplyr::group_by(risk_etmeni_sayisi) |>
  dplyr::summarise(
    ortalama_bwt = mean(bwt),
    bebek_sayisi = dplyr::n(),
    .groups = "drop"
  )

ggplot2::ggplot(
  ozet,
  ggplot2::aes(x = risk_etmeni_sayisi, y = ortalama_bwt)
) +
  ggplot2::geom_line(color = "steelblue", linewidth = 1) +
  ggplot2::geom_point(color = "steelblue", size = 3) +
  ggplot2::geom_text(
    ggplot2::aes(label = paste0("n = ", bebek_sayisi)),
    vjust = -1,
    size = 4
  ) +
  ggplot2::scale_x_continuous(
    breaks = sort(unique(ozet$risk_etmeni_sayisi))
  ) +
  ggplot2::scale_y_continuous(
    expand = ggplot2::expansion(mult = c(0.1, 0.2))
  ) +
  ggplot2::labs(
    title = "Risk etmeni sayısına göre ortalama doğum ağırlığı",
    x = "Risk etmeni sayısı",
    y = "Ortalama doğum ağırlığı (gram)"
  ) +
  ggplot2::theme_minimal()

table(veri$ht)
table(veri$ui)
table(factor(veri$risk_etmeni_sayisi, levels = 0:4))


##İki bağımsız örneklem karşılaştırması için t testi
cohen_d <- function(x, y) {
  if (!is.numeric(x) || !is.numeric(y)) stop("x ve y sayısal olmalıdır.")
  n1 <- length(x); n2 <- length(y)
  sp <- sqrt(((n1 - 1) * var(x) + (n2 - 1) * var(y)) / (n1 + n2 - 2))
  (mean(x) - mean(y)) / sp
}

# Anne yaşı veya doğum ağırlığında işaretlenen satırlar
cikarilacak <- union(
  aykiri_bul(veri$age),
  aykiri_bul(veri$bwt)
)

# Çıkarılacak kayıtları incele
veri[cikarilacak, ]

# Adaylar çıkarılmış ayrı tablo
veri_karsilastirma <- veri[
  !(seq_len(nrow(veri)) %in% cikarilacak),
]

# İki durumu karşılaştır
karsilastirma <- data.frame(
  durum = c("Tüm gözlemler", "Aykırı değer adayları çıkarılmış"),
  
  gozlem_sayisi = c(
    nrow(veri),
    nrow(veri_karsilastirma)
  ),
  
  ortalama_age = c(
    mean(veri$age),
    mean(veri_karsilastirma$age)
  ),
  
  varyans_age = c(
    var(veri$age),
    var(veri_karsilastirma$age)
  ),
  
  ortalama_bwt = c(
    mean(veri$bwt),
    mean(veri_karsilastirma$bwt)
  ),
  
  varyans_bwt = c(
    var(veri$bwt),
    var(veri_karsilastirma$bwt)
  ),
  
  korelasyon_age_bwt = c(
    cor(veri$age, veri$bwt),
    cor(veri_karsilastirma$age, veri_karsilastirma$bwt)
  )
)

View(karsilastirma)





# Tukey kuralıyla aykırı değer adaylarının satırlarını bul
aykiri_bul <- function(x) {
  q <- quantile(x, c(0.25, 0.75))
  cag <- q[2] - q[1]
  
  which(x < q[1] - 1.5 * cag | x > q[2] + 1.5 * cag)
}

# Anne ağırlığındaki adaylar
cikarilacak_lwt <- aykiri_bul(veri$lwt_kg)

# İşaretlenen kayıtları incele
veri[cikarilacak_lwt, ]

# Adaylar çıkarılmış ayrı tablo
veri_lwt_karsilastirma <- veri[
  !(seq_len(nrow(veri)) %in% cikarilacak_lwt),
]

# İki durumu karşılaştır
karsilastirma_lwt <- data.frame(
  durum = c("Tüm gözlemler", "Anne ağırlığı adayları çıkarılmış"),
  
  gozlem_sayisi = c(
    nrow(veri),
    nrow(veri_lwt_karsilastirma)
  ),
  
  ortalama_lwt_kg = c(
    mean(veri$lwt_kg),
    mean(veri_lwt_karsilastirma$lwt_kg)
  ),
  
  varyans_lwt_kg = c(
    var(veri$lwt_kg),
    var(veri_lwt_karsilastirma$lwt_kg)
  ),
  
  ortalama_bwt = c(
    mean(veri$bwt),
    mean(veri_lwt_karsilastirma$bwt)
  ),
  
  varyans_bwt = c(
    var(veri$bwt),
    var(veri_lwt_karsilastirma$bwt)
  ),
  
  korelasyon_lwt_bwt = c(
    cor(veri$lwt_kg, veri$bwt),
    cor(veri_lwt_karsilastirma$lwt_kg,
        veri_lwt_karsilastirma$bwt)
  )
)

View(karsilastirma_lwt)


veri <- veri |>
  dplyr::mutate(
    log_lwt_kg = log(lwt_kg)
  )

# Önce ve sonra histogramları
eski_ayar <- par(mfrow = c(1, 2))

hist(veri$lwt_kg,
     breaks = 12,
     main = "Anne ağırlığı",
     xlab = "Anne ağırlığı (kg)",
     ylab = "Frekans",
     col = "lightblue",
     border = "white")

hist(veri$log_lwt_kg,
     breaks = 12,
     main = "Logaritmik anne ağırlığı",
     xlab = "ln(Anne ağırlığı / 1 kg)",
     ylab = "Frekans",
     col = "lightgreen",
     border = "white")

par(eski_ayar)


# Tukey kuralıyla aykırı değer adaylarını bul
aykiri_bul <- function(x) {
  q <- quantile(x, c(0.25, 0.75))
  cag <- q[2] - q[1]
  
  which(x < q[1] - 1.5 * cag | x > q[2] + 1.5 * cag)
}

# Logaritmik değişken
veri$log_lwt_kg <- log(veri$lwt_kg)

# Dönüşüm öncesi ve sonrası aday sayıları
data.frame(
  degisken = c("Anne ağırlığı", "Logaritmik anne ağırlığı"),
  aykiri_aday_sayisi = c(
    length(aykiri_bul(veri$lwt_kg)),
    length(aykiri_bul(veri$log_lwt_kg))
  )
)

# Logaritma sonrası işaretlenen kayıtlar
veri[aykiri_bul(veri$log_lwt_kg), ]



# Tukey kuralı
aykiri_bul <- function(x) {
  q <- quantile(x, c(0.25, 0.75))
  cag <- q[2] - q[1]
  
  which(x < q[1] - 1.5 * cag | x > q[2] + 1.5 * cag)
}

# Doğal logaritma
veri$log_lwt_kg <- log(veri$lwt_kg)

# Logaritmik ölçekteki adaylar
aykiri_log <- aykiri_bul(veri$log_lwt_kg)

length(aykiri_log)
veri[aykiri_log, ]

# Adaylar çıkarılmış ayrı tablo
veri_log_karsilastirma <- veri[
  !(seq_len(nrow(veri)) %in% aykiri_log),
]

# Aynı dikey ölçekte kutu grafikleri
boxplot(
  list(
    "Tüm gözlemler" = veri$log_lwt_kg,
    "Adaylar çıkarılmış" = veri_log_karsilastirma$log_lwt_kg
  ),
  main = "Logaritmik anne ağırlığı",
  ylab = "ln(Anne ağırlığı / 1 kg)",
  col = c("lightblue", "lightgreen")
)

# Sayısal karşılaştırma
karsilastirma_log <- data.frame(
  durum = c("Tüm gözlemler", "Log ölçekteki adaylar çıkarılmış"),
  
  gozlem_sayisi = c(
    nrow(veri),
    nrow(veri_log_karsilastirma)
  ),
  
  ortalama_log_lwt = c(
    mean(veri$log_lwt_kg),
    mean(veri_log_karsilastirma$log_lwt_kg)
  ),
  
  varyans_log_lwt = c(
    var(veri$log_lwt_kg),
    var(veri_log_karsilastirma$log_lwt_kg)
  ),
  
  ortalama_bwt = c(
    mean(veri$bwt),
    mean(veri_log_karsilastirma$bwt)
  ),
  
  varyans_bwt = c(
    var(veri$bwt),
    var(veri_log_karsilastirma$bwt)
  ),
  
  korelasyon_log_lwt_bwt = c(
    cor(veri$log_lwt_kg, veri$bwt),
    cor(veri_log_karsilastirma$log_lwt_kg,
        veri_log_karsilastirma$bwt)
  )
)

View(karsilastirma_log)


#Bebek ağırlıkları için aykırı değer testi 

# 1) Tukey kuralı (mevcut aykiri_bul fonksiyonuyla)
aykiri_bwt_satir <- aykiri_bul(veri$bwt)

# Alt ve üst Tukey sınırları
q_bwt <- quantile(veri$bwt, c(0.25, 0.75))
cag_bwt <- q_bwt[2] - q_bwt[1]
alt_sinir_bwt <- q_bwt[1] - 1.5 * cag_bwt
ust_sinir_bwt <- q_bwt[2] + 1.5 * cag_bwt

c(alt_sinir = alt_sinir_bwt, ust_sinir = ust_sinir_bwt)

# İşaretlenen satırı inceleme (709 g olan bebek)
veri[aykiri_bwt_satir, ]

# 2) Z-değeri (|z| > 3 kontrolü) ile doğrulama
z_bwt <- as.numeric(scale(veri$bwt))
which(abs(z_bwt) > 3)
z_bwt[aykiri_bwt_satir] # Yaklaşık -3.07 çıkar (|z| > 3)

#aykırı değerlerin çıkartıldığı temiz veri 

aykiri_bwt <- aykiri_bul(veri$bwt)
aykiri_log_lwt <- aykiri_bul(veri$log_lwt_kg)

cikarilacak_ortak <- union(aykiri_bwt, aykiri_log_lwt)

length(cikarilacak_ortak)
veri[cikarilacak_ortak, c("bwt", "lwt_kg", "log_lwt_kg", "bdm")]

veri_temiz <- veri[-cikarilacak_ortak, ]

karsilastirma_ortak <- data.frame(
  durum = c("Tüm gözlemler", "bwt ve log_lwt_kg aykırıları çıkarılmış"),
  gozlem_sayisi = c(nrow(veri), nrow(veri_temiz)),
  ortalama_bwt = c(mean(veri$bwt), mean(veri_temiz$bwt)),
  ss_bwt = c(sd(veri$bwt), sd(veri_temiz$bwt)),
  ortalama_lwt = c(mean(veri$lwt_kg), mean(veri_temiz$lwt_kg)),
  korelasyon = c(
    cor(veri$log_lwt_kg, veri$bwt),
    cor(veri_temiz$log_lwt_kg, veri_temiz$bwt)
  )
)

View(karsilastirma_ortak)
View(veri_temiz)

# 1. GRUPLARA GÖRE BETİMSEL ÖZET
ozet_sigara <- veri_temiz |>
  dplyr::group_by(smoke) |>
  dplyr::summarise(
    n = dplyr::n(),
    ortalama = round(mean(bwt), 1),
    ss = round(sd(bwt), 1),
    ortanca = round(median(bwt), 1),
    cag = round(IQR(bwt), 1),
    min = min(bwt),
    maks = max(bwt),
    .groups = "drop"
  )

ozet_sigara


# 2. GRAFİKLER
# A) Sigara kullanımına göre doğum ağırlığı (Kutu + noktalar + ortalama)
ggplot2::ggplot(veri_temiz, ggplot2::aes(x = smoke, y = bwt, fill = smoke)) +
  ggplot2::geom_boxplot(alpha = 0.75, width = 0.5, outlier.color = "red") +
  ggplot2::geom_jitter(width = 0.12, alpha = 0.35, color = "gray25") +
  ggplot2::stat_summary(fun = mean, geom = "point", shape = 18, size = 3.5, color = "black") +
  ggplot2::scale_fill_manual(values = c("İçmiyor" = "#4E79A7", "İçiyor" = "#E15759")) +
  ggplot2::labs(
    title = "Sigara Kullanımına Göre Doğum Ağırlığı",
    x = "Hamilelikte Sigara Kullanımı",
    y = "Doğum Ağırlığı (gram)"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "none")

# B) Sigara kullanımı x Düşük doğum ağırlığı (< 2500 g) oranları
ggplot2::ggplot(veri_temiz, ggplot2::aes(x = smoke, fill = low)) +
  ggplot2::geom_bar(position = "fill", width = 0.55) +
  ggplot2::scale_y_continuous(labels = scales::percent) +
  ggplot2::scale_fill_manual(values = c("2500 g ve üzeri" = "#59A14F", "2500 g altı" = "#E15759")) +
  ggplot2::labs(
    title = "Sigara Kullanımına Göre Düşük Doğum Ağırlığı Oranları",
    x = "Hamilelikte Sigara Kullanımı",
    y = "Yüzde (%)",
    fill = "Doğum Ağırlığı"
  ) +
  ggplot2::theme_minimal()

# C) Gruplara göre Normal Q-Q grafiği (Normallik kontrolü)
ggplot2::ggplot(veri_temiz, ggplot2::aes(sample = bwt)) +
  ggplot2::stat_qq(color = "#4E79A7") +
  ggplot2::stat_qq_line(color = "darkred", linewidth = 0.8) +
  ggplot2::facet_wrap(~ smoke) +
  ggplot2::labs(
    title = "Gruplara Göre Doğum Ağırlığı Normal Q-Q Grafiği",
    x = "Teorik Kantiller",
    y = "Örneklem Kantilleri (gram)"
  ) +
  ggplot2::theme_minimal()


# 3. VARSAYIM TESTLERİ (Normallik ve Varyans Homojenliği)
# Shapiro-Wilk normallik testi
veri_temiz |>
  dplyr::group_by(smoke) |>
  dplyr::summarise(
    W = shapiro.test(bwt)$statistic,
    p_degeri = shapiro.test(bwt)$p.value,
    .groups = "drop"
  )

# Varyans homojenliği testi (F-testi)
var.test(bwt ~ smoke, data = veri_temiz)


# 4. İKİ GRUP KARŞILAŞTIRMA TESTLERİ VE ETKİ BÜYÜKLÜĞÜ
# Welch t-testi (parametrik)
t.test(bwt ~ smoke, data = veri_temiz, var.equal = FALSE)

# Mann-Whitney U testi (parametrik olmayan)
wilcox.test(bwt ~ smoke, data = veri_temiz, conf.int = TRUE)

# Cohen'in d'si
g1 <- veri_temiz$bwt[veri_temiz$smoke == "İçmiyor"]
g2 <- veri_temiz$bwt[veri_temiz$smoke == "İçiyor"]

s_havuz <- sqrt(((length(g1) - 1) * var(g1) + (length(g2) - 1) * var(g2)) / (length(g1) + length(g2) - 2))
cohen_d <- (mean(g1) - mean(g2)) / s_havuz
round(cohen_d, 3)


# 5. KATEGORİK ANALİZ (smoke x low)
capraz_tablo <- table(veri_temiz$smoke, veri_temiz$low)
capraz_tablo
round(prop.table(capraz_tablo, margin = 1) * 100, 1)

# Ki-kare testi ve beklenen frekanslar
ki_kare <- chisq.test(capraz_tablo)
ki_kare
ki_kare$expected

# Fisher kesin testi
fisher.test(capraz_tablo)

# Cramér'in V'si
cramer_v <- sqrt(as.numeric(ki_kare$statistic) / (sum(capraz_tablo) * (min(dim(capraz_tablo)) - 1)))
round(cramer_v, 3)


genel_ort <- mean(veri_temiz$bwt)

ggplot2::ggplot(veri_temiz, ggplot2::aes(x = smoke, y = bwt, color = smoke)) +
  ggplot2::geom_hline(yintercept = genel_ort, linetype = "dashed", color = "black", linewidth = 0.8) +
  ggplot2::geom_jitter(width = 0.18, alpha = 0.4, size = 1.8) +
  ggplot2::stat_summary(fun = mean, geom = "crossbar", width = 0.4, linewidth = 0.7, color = "black") +
  ggplot2::annotate(
    "text", x = 2.4, y = genel_ort + 120,
    label = paste0("Genel ort: ", round(genel_ort, 0), " g"),
    size = 3.5, hjust = 1
  ) +
  ggplot2::scale_color_manual(values = c("İçmiyor" = "#4E79A7", "İçiyor" = "#E15759")) +
  ggplot2::labs(
    title = "Sigara Kullanımına Göre Grupların Genel Ortalamadan Ayrışması",
    subtitle = "Kesikli çizgi genel ortalamayı, kalın yatay çizgiler grup ortalamalarını gösterir",
    x = "Hamilelikte Sigara Kullanımı",
    y = "Doğum ağırlığı (gram)"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "none")

y <- veri_temiz$bwt
g <- veri_temiz$smoke

k <- nlevels(g)
n <- length(y)
grup_ort <- tapply(y, g, mean)
grup_n <- tapply(y, g, length)

SKT <- sum((y - mean(y))^2)
SKG <- sum(grup_n * (grup_ort - mean(y))^2)
SKH <- sum((y - grup_ort[g])^2)

F_ist <- (SKG / (k - 1)) / (SKH / (n - k))
p_deger <- 1 - pf(F_ist, k - 1, n - k)
eta2 <- SKG / SKT

c(SKT = SKT, SKG = SKG, SKH = SKH, F = F_ist, p = p_deger, eta2 = eta2)

# aov() ile doğrulama (iki grupta F = t^2 olur)
summary(aov(bwt ~ smoke, data = veri_temiz))

###bebek ağırlıkları ırka göre değişiyor mu ?###

# 1) Irk gruplarına göre betimsel özet
ozet_irk <- veri_temiz |>
  dplyr::group_by(race) |>
  dplyr::summarise(
    n = dplyr::n(),
    ortalama = round(mean(bwt), 1),
    ss = round(sd(bwt), 1),
    ortanca = round(median(bwt), 1),
    cag = round(IQR(bwt), 1),
    .groups = "drop"
  )

ozet_irk

# 2) Tek yönlü ANOVA ve Etki Büyüklüğü (Eta-kare)
model_irk <- aov(bwt ~ race, data = veri_temiz)
summary(model_irk)

anova_tablo <- summary(model_irk)[[1]]
eta2_irk <- anova_tablo$`Sum Sq`[1] / sum(anova_tablo$`Sum Sq`)
round(eta2_irk, 4)

# 3) Varsayım Kontrolleri
# Artık grafikleri (4 tanı grafiği)
par(mfrow = c(2, 2))
plot(model_irk)
par(mfrow = c(1, 1))

# Artıkların normallik testi (Shapiro-Wilk)
shapiro.test(residuals(model_irk))

# Varyans homojenliği testleri
bartlett.test(bwt ~ race, data = veri_temiz)
# car paketi kuruluysa Levene testi (yönergede özellikle isteniyor):
# car::leveneTest(bwt ~ race, data = veri_temiz)

# 4) Varyanslar homojen değilse: Welch ANOVA
oneway.test(bwt ~ race, data = veri_temiz)

# 5) Post-hoc (Çoklu Karşılaştırmalar)
# Parametrik (varyanslar eşitse): Tukey HSD
tukey_irk <- TukeyHSD(model_irk)
tukey_irk

# Tukey güven aralıkları grafiği
par(mar = c(5, 8, 3, 2))
plot(tukey_irk, las = 1)
par(mar = c(5, 4, 4, 2) + 0.1)

# Varyanslar eşit değilse: Holm düzeltmeli ikili Welch t-testi
pairwise.t.test(veri_temiz$bwt, veri_temiz$race, p.adjust.method = "holm", pool.sd = FALSE)

# 6) Parametrik Olmayan Karşılık: Kruskal-Wallis ve İkili Karşılaştırma
kruskal.test(bwt ~ race, data = veri_temiz)
pairwise.wilcox.test(veri_temiz$bwt, veri_temiz$race, p.adjust.method = "holm", exact = FALSE)
# rstatix veya FSA paketi varsa Dunn testi de kullanılabilir:
# rstatix::dunn_test(veri_temiz, bwt ~ race, p.adjust.method = "holm")

df_plot_irk <- veri_temiz |>
  dplyr::arrange(race, bwt) |>
  dplyr::mutate(
    sira = dplyr::row_number(),
    genel_ort = mean(bwt)
  ) |>
  dplyr::group_by(race) |>
  dplyr::mutate(grup_ort = mean(bwt)) |>
  dplyr::ungroup()

df_uzun_irk <- dplyr::bind_rows(
  df_plot_irk |> dplyr::mutate(panel = "Toplam: SKT (Genel ortalamadan sapmalar)", hedef = genel_ort),
  df_plot_irk |> dplyr::mutate(panel = "Gruplar içi: SKH (Grup ortalamasından sapmalar)", hedef = grup_ort)
) |>
  dplyr::mutate(panel = factor(panel, levels = c(
    "Toplam: SKT (Genel ortalamadan sapmalar)",
    "Gruplar içi: SKH (Grup ortalamasından sapmalar)"
  )))

ggplot2::ggplot(df_uzun_irk, ggplot2::aes(x = sira, y = bwt, color = race)) +
  ggplot2::geom_segment(
    ggplot2::aes(xend = sira, y = hedef, yend = bwt),
    alpha = 0.45, linewidth = 0.4
  ) +
  ggplot2::geom_point(size = 1.1, alpha = 0.8) +
  ggplot2::geom_line(ggplot2::aes(y = hedef, group = interaction(panel, race)), linewidth = 0.9) +
  ggplot2::facet_wrap(~ panel, ncol = 1) +
  ggplot2::scale_color_manual(values = c("Beyaz" = "#4E79A7", "Siyah" = "#E15759", "Diğer" = "#59A14F")) +
  ggplot2::labs(
    title = "Irk Gruplarına Göre Gruplandırmanın Etkisi (SKT vs SKH)",
    x = "Gözlem sırası (ırk grubuna ve ağırlığa göre sıralı)",
    y = "Doğum ağırlığı (gram)",
    color = "Annenin Irkı"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "bottom")

genel_ort <- mean(veri_temiz$bwt)

ggplot2::ggplot(veri_temiz, ggplot2::aes(x = race, y = bwt, color = race)) +
  ggplot2::geom_hline(yintercept = genel_ort, linetype = "dashed", color = "black", linewidth = 0.8) +
  ggplot2::geom_jitter(width = 0.18, alpha = 0.4, size = 1.8) +
  ggplot2::stat_summary(
    fun.data = ggplot2::mean_cl_normal,
    geom = "pointrange",
    color = "black",
    size = 0.7,
    linewidth = 0.9
  ) +
  ggplot2::annotate(
    "text", x = 3.4, y = genel_ort + 120,
    label = paste0("Genel ort: ", round(genel_ort, 0), " g"),
    size = 3.5, hjust = 1
  ) +
  ggplot2::scale_color_manual(values = c("Beyaz" = "#4E79A7", "Siyah" = "#E15759", "Diğer" = "#59A14F")) +
  ggplot2::labs(
    title = "Irk Gruplarının Genel Ortalamadan Ayrışması ve %95 GA",
    subtitle = "Kesikli çizgi genel ortalamayı, siyah noktalar ve çubuklar grup ortalaması ± %95 GA'yı gösterir",
    x = "Annenin Irkı",
    y = "Doğum ağırlığı (gram)"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "none")

# Gruplara göre özet
veri_temiz |>
  dplyr::group_by(race) |>
  dplyr::summarise(
    n = dplyr::n(),
    ortalama = round(mean(bwt), 1),
    ss = round(sd(bwt), 1),
    ortanca = round(median(bwt), 1),
    cag = round(IQR(bwt), 1),
    .groups = "drop"
  )

# Elle SKT, SKG, SKH, F, p ve eta-kare
y <- veri_temiz$bwt
g <- veri_temiz$race

k <- nlevels(g)
n <- length(y)
grup_ort <- tapply(y, g, mean)
grup_n <- tapply(y, g, length)

SKT <- sum((y - mean(y))^2)
SKG <- sum(grup_n * (grup_ort - mean(y))^2)
SKH <- sum((y - grup_ort[g])^2)

F_ist <- (SKG / (k - 1)) / (SKH / (n - k))
p_deger <- 1 - pf(F_ist, k - 1, n - k)
eta2 <- SKG / SKT

c(SKT = SKT, SKG = SKG, SKH = SKH, F = F_ist, p = p_deger, eta2 = eta2)

# aov() ile doğrulama
model_irk <- aov(bwt ~ race, data = veri_temiz)
summary(model_irk)

# 1) Artık grafikleri (4 tanı grafiği)
par(mfrow = c(2, 2))
plot(model_irk)
par(mfrow = c(1, 1))

# 2) Artıkların normallik testi (Shapiro-Wilk)
shapiro.test(residuals(model_irk))

# 3) Varyans homojenliği testleri
bartlett.test(bwt ~ race, data = veri_temiz)
# car paketi kuruluysa:
# car::leveneTest(bwt ~ race, data = veri_temiz)

# 4) Varyanslar homojen değilse: Welch ANOVA
oneway.test(bwt ~ race, data = veri_temiz)

# 5) Çoklu karşılaştırmalar (Hangi ırklar birbirinden farklı?)
# Varyanslar eşitse: Tukey HSD
tukey_irk <- TukeyHSD(model_irk)
tukey_irk

par(mar = c(5, 8, 3, 2))
plot(tukey_irk, las = 1)
par(mar = c(5, 4, 4, 2) + 0.1)

# Varyanslar eşit değilse: Holm düzeltmeli ikili Welch t-testi
pairwise.t.test(veri_temiz$bwt, veri_temiz$race, p.adjust.method = "holm", pool.sd = FALSE)

# 6) Parametrik olmayan karşılık: Kruskal-Wallis ve ikili karşılaştırma
kruskal.test(bwt ~ race, data = veri_temiz)
pairwise.wilcox.test(veri_temiz$bwt, veri_temiz$race, p.adjust.method = "holm", exact = FALSE)





#with(veri, cohen_d(bwt[smoke == "İçmiyor"], bwt[smoke == "İçiyor"]))

