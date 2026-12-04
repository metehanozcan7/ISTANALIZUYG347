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

with(veri, cohen_d(bwt[smoke == "İçmiyor"], bwt[smoke == "İçiyor"]))
