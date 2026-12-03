#Veri tanıtımı: Veri kümemiz ABD’de Baystate Tıp Merkezi’nde (Springfield, 1986) doğan 189 bebeğin doğum ağırlığı ve annelerine
#ait risk etmenleri.
#Veri kümesi boyutu 189 gözlem 10 değişkenden oluşmaktadır.(Sayıları quartoya atarken satır içi kod kullanmayı unutmayalım)
#Değişkenler bwt=bebeği doğum ağırlığı gram , lwt=annenin hamilelik öncesi son ağırlığı pound , age=annenin yaşı
#smoke=anne sigara içiyor mu , race=Irk 1beyaz 2siyah 3diğer, low= bebek 2500 den hafif mi 0 hayır 1 evet
#ht=hiperoer tansşyon var mı 0 hayır 1 evet, ptl=erken doğum sayısı, ui=rahim hassasiyeti var mı 0 hayır 1 evet
#kendi atatığımız değişkenler bdm= (bebek ağırlığı / anne ağırlığı)*10 (sayı değerleri küçük olduğu için 10 ile çarptık)
#

veri <- MASS::birthwt |>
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





# Tukey kuralıyla aykırı değer adaylarının satırlarını bul
aykiri_bul <- function(x) {
  q <- quantile(x, c(0.25, 0.75))
  cag <- q[2] - q[1]
  
  which(x < q[1] - 1.5 * cag | x > q[2] + 1.5 * cag)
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








