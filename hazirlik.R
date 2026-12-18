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
  library(rstatix)
  
  # Gerekli paketleri kontrol et
  for (paket in c("MASS", "dplyr")) {
    if (!requireNamespace(paket, quietly = TRUE)) {
      stop(paste0(
        "Gerekli paket kurulu değil: ", paket,
        ". Önce install.packages(\"", paket, "\") çalıştırın."
      ))
    }
  }
  
  # Yeni veri geldiğinde bu satırı yeni veriyi okuyan kodla değiştir
  ham_veri <- MASS::birthwt
  
  # Ham verinin yapısını kontrol et
  if (!is.data.frame(ham_veri)) {
    stop("Ham veri bir data.frame veya tibble olmalıdır.")
  }
  
  if (nrow(ham_veri) == 0) {
    stop("Ham veride en az bir gözlem bulunmalıdır.")
  }
  
  if (anyDuplicated(names(ham_veri)) > 0) {
    stop("Ham veride tekrarlanan sütun adları var. Sütun adlarını düzeltin.")
  }
  
  # Gerekli sütunları kontrol et
  gerekli_sutunlar <- c(
    "low", "age", "lwt", "race", "smoke",
    "ptl", "ht", "ui", "bwt"
  )
  
  eksik_sutunlar <- setdiff(gerekli_sutunlar, names(ham_veri))
  
  if (length(eksik_sutunlar) > 0) {
    stop(paste(
      "Gerekli sütunlar bulunamadı:",
      paste(eksik_sutunlar, collapse = ", ")
    ))
  }
  
  # Ham veride kategori kodları dahil bütün gerekli sütunlar sayısal olmalı
  sayisal_olmayanlar <- gerekli_sutunlar[
    !vapply(
      ham_veri[gerekli_sutunlar],
      is.numeric,
      logical(1)
    )
  ]
  
  if (length(sayisal_olmayanlar) > 0) {
    stop(paste(
      "Ham veride sayısal olması gereken sütunlar:",
      paste(sayisal_olmayanlar, collapse = ", ")
    ))
  }
  
  # Eksikleri say; eksik varsa düzeltme kararı verilene kadar işlemi durdur
  eksik_sayilari_ham <- colSums(
    is.na(ham_veri[gerekli_sutunlar])
  )
  
  if (any(eksik_sayilari_ham > 0)) {
    stop(paste(
      "Eksik değer bulunan sütunlar:",
      paste(
        names(eksik_sayilari_ham)[eksik_sayilari_ham > 0],
        collapse = ", "
      ),
      ". Eksik değerlerin nasıl ele alınacağını belirleyin."
    ))
  }
  
  # Sonsuz değerleri kontrol et
  sonlu_olmayanlar <- gerekli_sutunlar[
    !vapply(
      ham_veri[gerekli_sutunlar],
      function(x) all(is.finite(x)),
      logical(1)
    )
  ]
  
  if (length(sonlu_olmayanlar) > 0) {
    stop(paste(
      "Sonsuz değer bulunan sütunlar:",
      paste(sonlu_olmayanlar, collapse = ", ")
    ))
  }
  
  # Kategorik değişkenlerin özgün kodlarını kontrol et
  izinli_kodlar <- list(
    low = c(0, 1),
    race = c(1, 2, 3),
    smoke = c(0, 1),
    ht = c(0, 1),
    ui = c(0, 1)
  )
  
  for (ad in names(izinli_kodlar)) {
    if (any(!ham_veri[[ad]] %in% izinli_kodlar[[ad]])) {
      stop(paste0(
        ad,
        " sütununda geçersiz kod var. İzin verilen kodlar: ",
        paste(izinli_kodlar[[ad]], collapse = ", ")
      ))
    }
  }
  
  # Yaş ve ağırlıklar pozitif olmalı
  for (ad in c("age", "lwt", "bwt")) {
    if (any(ham_veri[[ad]] <= 0)) {
      stop(paste(
        ad,
        "sütununda sıfır veya negatif değer var."
      ))
    }
  }
  
  # Doğum ve ziyaret sayıları negatif olmayan tam sayılar olmalı
  for (ad in c("ptl")) {
    x <- ham_veri[[ad]]
    
    if (any(x < 0 | x != floor(x))) {
      stop(paste(
        ad,
        "sütunu negatif olmayan tam sayılardan oluşmalıdır."
      ))
    }
  }
  
  # low kodunun doğum ağırlığıyla tutarlılığını kontrol et
  if (any(ham_veri$low != as.integer(ham_veri$bwt < 2500))) {
    stop(
      "low ile bwt tutarsız. low, bwt < 2500 için 1, diğerleri için 0 olmalıdır."
    )
  }
  
  # Veriyi analize hazırla
  veri <- ham_veri |>
    dplyr::select(
      low, age, lwt, race, smoke,
      ptl, ht, ui, bwt
    ) |>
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
  
  # Risk sayısını ht ve ui etiketlenmeden önce hesapla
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
      log_lwt_kg = log(lwt_kg)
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
  
  veri <- dplyr::distinct(veri)
  
  eksik_sayilari <- colSums(is.na(veri))
  
  # Birim dönüşümü ve oran hesabı sonrası sonuçları kontrol et
  if (
    any(!is.finite(veri$lwt_kg) | veri$lwt_kg <= 0) ||
    any(!is.finite(veri$bdm)) ||
    any(!is.finite(veri$log_lwt_kg))
  ) {
    stop(
      "Ağırlık dönüşümü, oran veya logaritma hesabında geçersiz sonuç oluştu."
    )
  }
  
  if (any(eksik_sayilari > 0)) {
    stop("Dönüşümlerden sonra eksik değer oluştu. Kodlamaları kontrol edin.")
  }
  
  ortalama_agirlik <- function(agirliklar) {
    if (!is.numeric(agirliklar)) {
      stop("Doğum ağırlıkları sayısal olmalıdır.")
    }
    
    if (all(is.na(agirliklar))) {
      stop("Ortalama için en az bir geçerli doğum ağırlığı gerekir.")
    }
    
    mean(agirliklar, na.rm = TRUE)
  }
  
  # Tukey kuralıyla aykırı değer adaylarının satırlarını bul
  aykiri_bul <- function(x) {
    q <- quantile(x, c(0.25, 0.75))
    cag <- q[2] - q[1]
    
    which(x < q[1] - 1.5 * cag | x > q[2] + 1.5 * cag)
  }
  
  p_degeri <- function(p) {
    if (!is.numeric(p) || length(p) != 1 || is.na(p) || p < 0 || p > 1) {
      stop("p bir sayı olmalı ve 0 ile 1 arasında olmalıdır.")
    }
    if (p < 0.001) "< 0.001" else paste("=", formatC(p, format = "f", digits = 3))
  }
