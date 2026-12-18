source("hazirlik.R")

# Kullanılan değişkenlerin açıklama tablosu
degisken_tablosu <- data.frame(
  degisken = c(
    "bwt", "lwt", "lwt_kg", "age", "race",
    "smoke", "low", "ptl", "ht", "ui", "ftv",
    "bdm", "bwt_grup", "risk_etmeni_sayisi", "log_lwt_kg"
  ),
  
  anlam = c(
    "Bebeğin doğum ağırlığı",
    "Annenin son adet dönemindeki ağırlığı",
    "Annenin son adet dönemindeki ağırlığının kilogram karşılığı",
    "Annenin yaşı",
    "Annenin ırk kategorisi",
    "Gebelikte sigara kullanımı",
    "Doğum ağırlığının 2500 gramın altında olma durumu",
    "Önceki erken doğum sayısı",
    "Hipertansiyon öyküsü",
    "Rahim irritabilitesi varlığı",
    "Gebeliğin ilk üç ayındaki doktor ziyareti sayısı",
    "(Bebek ağırlığı kg / anne ağırlığı kg) × 10",
    "Doğum ağırlığının belirlenen aralıklara ayrılmış grubu",
    "Sigara, hipertansiyon, rahim irritabilitesi ve önceki erken doğum öyküsünün sayısı",
    "Kilogram cinsinden anne ağırlığının doğal logaritması"
  ),
  
  birim = c(
    "Gram", "Libre", "Kilogram", "Yıl", "—",
    "—", "—", "Adet", "—", "—", "Adet",
    "Birimsiz", "Gram aralıkları", "Adet (0–4)", "ln(ağırlık / 1 kg)"
  ),
  
  tur = c(
    "Sayısal, sürekli",
    "Sayısal, sürekli",
    "Sayısal, sürekli",
    "Sayısal",
    "Kategorik, nominal",
    "Kategorik, iki düzeyli",
    "Kategorik, iki düzeyli",
    "Sayısal, kesikli",
    "Kategorik, iki düzeyli",
    "Kategorik, iki düzeyli",
    "Sayısal, kesikli",
    "Sayısal, sürekli",
    "Kategorik, sıralı",
    "Sayısal, kesikli",
    "Sayısal, sürekli"
  )
)

degisken_tablosu <- degisken_tablosu |>
  dplyr::filter(degisken %in% names(veri))

View(degisken_tablosu)

# Sayısal değişkenlerin betimsel istatistikleri
sayisal_degiskenler <- c("bwt", "lwt_kg", "age")

betimsel_tablo <- do.call(
  rbind,
  lapply(sayisal_degiskenler, function(ad) {
    x <- veri[[ad]]
    
    # Çarpıklık moment katsayısı
    ikinci_moment <- mean((x - mean(x))^2)
    
    carpiklik <- if (ikinci_moment == 0) {
      NA_real_
    } else {
      mean((x - mean(x))^3) / ikinci_moment^(3 / 2)
    }
    
    data.frame(
      degisken = ad,
      gozlem_sayisi = length(x),
      ortalama = mean(x),
      standart_sapma = sd(x),
      ortanca = median(x),
      cag = IQR(x),
      minimum = min(x),
      maksimum = max(x),
      carpiklik = carpiklik
    )
  })
)

# Sayısal sonuçları iki ondalık basamakla göster
betimsel_tablo <- betimsel_tablo |>
  dplyr::mutate(
    dplyr::across(
      where(is.numeric),
      function(x) round(x, 2)
    )
  )

View(betimsel_tablo)


# Sigara gruplarına göre doğum ağırlığının özeti
ozet_sigara <- veri |>
  dplyr::group_by(smoke) |>
  dplyr::summarise(
    bebek_sayisi = dplyr::n(),
    ortalama = mean(bwt),
    standart_sapma = sd(bwt),
    ortanca = median(bwt),
    cag = IQR(bwt),
    minimum = min(bwt),
    maksimum = max(bwt),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    dplyr::across(
      where(is.numeric),
      function(x) round(x, 2)
    )
  )

View(ozet_sigara)

# Ödevde istenen başlıklı tablo
knitr::kable(
  ozet_sigara,
  caption = "Gebelikte sigara kullanımına göre doğum ağırlığı özeti",
  col.names = c(
    "Sigara kullanımı", "Bebek sayısı", "Ortalama",
    "Standart sapma", "Ortanca", "ÇAG", "Minimum", "Maksimum"
  ),
  digits = 2
)


# Mevcut incelemeler; raporda ilgili R kod bloklarına taşınabilir.
dim(veri)
print(eksik_sayilari)

# Özgün değişkenlerde aynı değerlere sahip kayıtları kontrol et
tekrar_kontrolu <- duplicated(ham_veri) |
  duplicated(ham_veri, fromLast = TRUE)

# İlk kayıt dışındaki tekrar sayısı
sum(duplicated(ham_veri))

# Eşleşen kayıtların tamamı
ham_veri[tekrar_kontrolu, ]



table(veri$smoke)
table(veri$bwt_grup)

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

ozet <- veri |>
  dplyr::group_by(risk_etmeni_sayisi) |>
  dplyr::summarise(
    ortalama_bwt = mean(bwt),
    bebek_sayisi = dplyr::n(),
    .groups = "drop"
  )

risk_grafigi <- ggplot2::ggplot(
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

print(risk_grafigi)

table(veri$ht)
table(veri$ui)
table(factor(veri$risk_etmeni_sayisi, levels = 0:4))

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

print(karsilastirma)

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

print(karsilastirma_lwt)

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

# Dönüşüm öncesi ve sonrası aday sayıları
aykiri_sayilari <- data.frame(
  degisken = c("Anne ağırlığı", "Logaritmik anne ağırlığı"),
  aykiri_aday_sayisi = c(
    length(aykiri_bul(veri$lwt_kg)),
    length(aykiri_bul(veri$log_lwt_kg))
  )
)

print(aykiri_sayilari)

# Logaritma sonrası işaretlenen kayıtlar
aykiri_log <- aykiri_bul(veri$log_lwt_kg)

length(aykiri_log)
veri[aykiri_log, ]

veri_log_karsilastirma <- veri[
  !(seq_len(nrow(veri)) %in% aykiri_log),
]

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

print(karsilastirma_log)





# SORU 1 — Sigara gruplarına göre doğum ağırlığı
# H0: İki grubun ortalama doğum ağırlıkları eşittir.
# H1: İki grubun ortalama doğum ağırlıkları farklıdır.

# 1. Grup özetleri ve ortalamaların %95 güven aralıkları
sigara_karsilastirma <- veri |>
  dplyr::group_by(smoke) |>
  dplyr::summarise(
    n = dplyr::n(),
    ortalama = mean(bwt),
    standart_sapma = sd(bwt),
    ortanca = median(bwt),
    cag = IQR(bwt),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    standart_hata = standart_sapma / sqrt(n),
    alt_sinir = ortalama - qt(0.975, df = n - 1) * standart_hata,
    ust_sinir = ortalama + qt(0.975, df = n - 1) * standart_hata
  )

knitr::kable(
  sigara_karsilastirma,
  caption = "Sigara gruplarında doğum ağırlığı özeti (gram)",
  digits = 2
)


# 2. Gözlemler, ortalamalar ve %95 güven aralıkları
ggplot2::ggplot(
  veri,
  ggplot2::aes(x = smoke, y = bwt, color = smoke)
) +
  ggplot2::geom_point(
    position = ggplot2::position_jitter(
      width = 0.12,
      height = 0,
      seed = 347
    ),
    alpha = 0.35
  ) +
  ggplot2::geom_errorbar(
    data = sigara_karsilastirma,
    ggplot2::aes(
      x = smoke,
      ymin = alt_sinir,
      ymax = ust_sinir
    ),
    inherit.aes = FALSE,
    width = 0.15,
    color = "black"
  ) +
  ggplot2::geom_point(
    data = sigara_karsilastirma,
    ggplot2::aes(x = smoke, y = ortalama),
    inherit.aes = FALSE,
    color = "black",
    size = 3
  ) +
  ggplot2::labs(
    title = "Sigara kullanımına göre doğum ağırlığı",
    subtitle = "Siyah noktalar ortalamayı, çubuklar %95 güven aralığını gösterir",
    x = "Gebelikte sigara kullanımı",
    y = "Doğum ağırlığı (gram)"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "none")


# 3. Grupların Q-Q grafikleri
ggplot2::ggplot(
  veri,
  ggplot2::aes(sample = bwt)
) +
  ggplot2::stat_qq(color = "steelblue") +
  ggplot2::stat_qq_line(color = "firebrick") +
  ggplot2::facet_wrap(~ smoke) +
  ggplot2::labs(
    title = "Sigara gruplarında doğum ağırlığının Q-Q grafikleri",
    x = "Teorik normal quantile",
    y = "Doğum ağırlığı quantile (gram)"
  ) +
  ggplot2::theme_minimal()


# 4. Grupların ağırlıklarını ayrı vektörlere al
sigara_icmeyen <- veri$bwt[veri$smoke == "İçmiyor"]
sigara_icen <- veri$bwt[veri$smoke == "İçiyor"]


# 5. Shapiro–Wilk normallik kontrolleri
normallik_sigara <- veri |>
  dplyr::group_by(smoke) |>
  dplyr::summarise(
    W = unname(shapiro.test(bwt)$statistic),
    p_degeri = shapiro.test(bwt)$p.value,
    .groups = "drop"
  )

print(normallik_sigara)


# 6. Varyans eşitliği kontrolü
varyans_sigara <- var.test(bwt ~ smoke, data = veri)

print(varyans_sigara)


# 7. Welch t-testi
welch_sigara <- t.test(
  bwt ~ smoke,
  data = veri,
  alternative = "two.sided",
  var.equal = FALSE,
  conf.level = 0.95
)

print(welch_sigara)


# 8. Mann–Whitney U testi
mann_whitney_sigara <- wilcox.test(
  bwt ~ smoke,
  data = veri,
  alternative = "two.sided",
  exact = FALSE,
  conf.int = TRUE,
  conf.level = 0.95
)

print(mann_whitney_sigara)


# 9. Cohen'in d etki büyüklüğü
n_icmeyen <- length(sigara_icmeyen)
n_icen <- length(sigara_icen)

havuzlanmis_ss <- sqrt(
  (
    (n_icmeyen - 1) * var(sigara_icmeyen) +
      (n_icen - 1) * var(sigara_icen)
  ) /
    (n_icmeyen + n_icen - 2)
)

cohen_d_sigara <- (
  mean(sigara_icmeyen) - mean(sigara_icen)
) / havuzlanmis_ss


# 10. Sonuçları tek tabloda topla
sigara_test_ozeti <- data.frame(
  ortalama_farki_gram =
    mean(sigara_icmeyen) - mean(sigara_icen),
  welch_t = unname(welch_sigara$statistic),
  welch_sd = unname(welch_sigara$parameter),
  welch_p = welch_sigara$p.value,
  fark_ga_alt = welch_sigara$conf.int[1],
  fark_ga_ust = welch_sigara$conf.int[2],
  mann_whitney_W = unname(mann_whitney_sigara$statistic),
  mann_whitney_p = mann_whitney_sigara$p.value,
  cohen_d = cohen_d_sigara
)

View(sigara_test_ozeti)


# SORU 1 — Alt analiz
# Sigara kullanımı ile düşük doğum ağırlığı arasında ilişki var mı?
# H0: Sigara kullanımı ve düşük doğum ağırlığı bağımsızdır.
# H1: Sigara kullanımı ve düşük doğum ağırlığı arasında ilişki vardır.


# 1. Çapraz tablo
sigara_low_tablo <- table(
  Sigara = veri$smoke,
  Dogum_agirligi = veri$low
)

print(sigara_low_tablo)


# 2. Her sigara grubunun kendi içindeki yüzdeleri
sigara_low_yuzde <- prop.table(
  sigara_low_tablo,
  margin = 1
) * 100

round(sigara_low_yuzde, 2)


# 3. Pearson ki-kare testi
# Cramér'in V hesabı için düzeltmesiz istatistik kullanılıyor
ki_kare_sigara <- chisq.test(
  sigara_low_tablo,
  correct = FALSE
)

# Beklenen frekanslar
print(ki_kare_sigara$expected)


# 4. Beklenen frekanslara göre test seçimi
if (any(ki_kare_sigara$expected < 5)) {
  secilen_test_adi <- "Fisher kesin testi"
  secilen_test <- fisher.test(sigara_low_tablo)
} else {
  secilen_test_adi <- "Pearson ki-kare testi"
  secilen_test <- ki_kare_sigara
}

print(secilen_test_adi)
print(secilen_test)


# 5. Cramér'in V etki büyüklüğü
cramer_v_sigara <- sqrt(
  as.numeric(ki_kare_sigara$statistic) /
    (
      sum(sigara_low_tablo) *
        (min(dim(sigara_low_tablo)) - 1)
    )
)

print(cramer_v_sigara)


# 6. Sonuç özeti
sigara_low_ozet <- data.frame(
  secilen_test = secilen_test_adi,
  
  dusuk_agirlik_yuzde_icmeyen =
    sigara_low_yuzde["İçmiyor", "2500 g altı"],
  
  dusuk_agirlik_yuzde_icen =
    sigara_low_yuzde["İçiyor", "2500 g altı"],
  
  en_kucuk_beklenen_frekans =
    min(ki_kare_sigara$expected),
  
  p_degeri = secilen_test$p.value,
  
  cramer_v = cramer_v_sigara,
  
  row.names = NULL
)

View(sigara_low_ozet)


# 7. Gruplardaki doğum ağırlığı kategorilerinin yüzdeleri
ggplot2::ggplot(
  veri,
  ggplot2::aes(x = smoke, fill = low)
) +
  ggplot2::geom_bar(
    position = "fill",
    width = 0.6
  ) +
  ggplot2::scale_y_continuous(
    labels = function(x) paste0(round(x * 100), "%")
  ) +
  ggplot2::scale_fill_manual(
    values = c(
      "2500 g ve üzeri" = "steelblue",
      "2500 g altı" = "salmon"
    )
  ) +
  ggplot2::labs(
    title = "Sigara kullanımına göre doğum ağırlığı kategorileri",
    x = "Gebelikte sigara kullanımı",
    y = "Grup içindeki yüzde (%)",
    fill = "Doğum ağırlığı"
  ) +
  ggplot2::theme_minimal()




# SORU 2 — Irk kategorilerine göre doğum ağırlığı
# H0: Üç grubun ortalama doğum ağırlıkları eşittir.
# H1: En az bir grubun ortalama doğum ağırlığı farklıdır.


# 1. Gruplara göre betimsel özet
ozet_irk <- veri |>
  dplyr::group_by(race) |>
  dplyr::summarise(
    n = dplyr::n(),
    ortalama = mean(bwt),
    standart_sapma = sd(bwt),
    ortanca = median(bwt),
    cag = IQR(bwt),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    standart_hata = standart_sapma / sqrt(n),
    alt_sinir = ortalama - qt(0.975, df = n - 1) * standart_hata,
    ust_sinir = ortalama + qt(0.975, df = n - 1) * standart_hata
  )

knitr::kable(
  ozet_irk,
  caption = "Irk kategorilerine göre doğum ağırlığı özeti (gram)",
  digits = 2
)


# 2. Grup ortalamaları ve %95 güven aralıkları
ggplot2::ggplot(
  ozet_irk,
  ggplot2::aes(x = race, y = ortalama)
) +
  ggplot2::geom_errorbar(
    ggplot2::aes(ymin = alt_sinir, ymax = ust_sinir),
    width = 0.15,
    color = "steelblue"
  ) +
  ggplot2::geom_point(size = 3, color = "steelblue") +
  ggplot2::labs(
    title = "Irk kategorilerine göre ortalama doğum ağırlığı",
    subtitle = "Çubuklar grup ortalamalarının %95 güven aralıklarını gösterir",
    x = "Annenin ırk kategorisi",
    y = "Ortalama doğum ağırlığı (gram)"
  ) +
  ggplot2::theme_minimal()


# 3. Tek yönlü ANOVA
model_irk <- aov(bwt ~ race, data = veri)

anova_irk <- summary(model_irk)[[1]]

print(anova_irk)


# 4. Eta-kare etki büyüklüğü
eta_kare_irk <- anova_irk$`Sum Sq`[1] /
  sum(anova_irk$`Sum Sq`)

print(eta_kare_irk)


# 5. Modelin artık grafikleri
eski_ayar <- par(mfrow = c(2, 2))

plot(model_irk)

par(eski_ayar)


# 6. Artıkların normallik kontrolü
normallik_irk <- shapiro.test(residuals(model_irk))

print(normallik_irk)


# 7. Varyans homojenliği — Levene testi
levene_irk <- car::leveneTest(
  bwt ~ race,
  data = veri,
  center = median
)

print(levene_irk)


# 8. Varyans eşitliği gerektirmeyen Welch ANOVA
welch_irk <- oneway.test(
  bwt ~ race,
  data = veri,
  var.equal = FALSE
)

print(welch_irk)


# 9. Sıralara dayalı Kruskal–Wallis testi
kruskal_irk <- kruskal.test(
  bwt ~ race,
  data = veri
)

print(kruskal_irk)


# 10. Temel sonuçları tek tabloda göster
irk_test_ozeti <- data.frame(
  anova_F = anova_irk$`F value`[1],
  gruplar_arasi_sd = anova_irk$Df[1],
  gruplar_ici_sd = anova_irk$Df[2],
  anova_p = anova_irk$`Pr(>F)`[1],
  eta_kare = eta_kare_irk,
  shapiro_p = normallik_irk$p.value,
  levene_p = levene_irk$`Pr(>F)`[1],
  welch_p = welch_irk$p.value,
  kruskal_p = kruskal_irk$p.value
)

View(irk_test_ozeti)
















