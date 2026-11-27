veri<- MASS::birthwt
View(veri)
dim(veri)

veri <- MASS::birthwt |>
  dplyr::mutate(
    smoke = factor(smoke, levels = c(0, 1),
                   labels = c("İçmiyor", "İçiyor")),
    race = factor(race, levels = c(1, 2, 3),
                  labels = c("Beyaz", "Siyah", "Diğer")),
    low = factor(low, levels = c(0, 1),
                 labels = c("2500 g ve üzeri", "2500 g altı")),
    lwt_kg = lwt * 0.45359237
  )

dim(veri)
colSums(is.na(veri))
table(veri$smoke)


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


veri <- veri |>
  dplyr::mutate(
    bdm = ((bwt / 1000) / lwt_kg) * 10
  )

View(veri)
mean(veri$bdm, na.rm = TRUE)