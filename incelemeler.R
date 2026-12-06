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

