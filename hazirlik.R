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
  dplyr::select(-low) |>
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