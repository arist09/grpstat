#' Mean Data Berkelompok
#'
#' Menghitung rata-rata (mean) dari data distribusi frekuensi berkelompok.
#'
#' @param bawah Vektor numerik batas bawah setiap kelas.
#' @param atas Vektor numerik batas atas setiap kelas.
#' @param frek Vektor numerik frekuensi setiap kelas.
#' @return Nilai numerik rata-rata data berkelompok.
#' @examples
#' b <- c(10, 20, 30, 40)
#' a <- c(19, 29, 39, 49)
#' f <- c(5, 12, 8, 5)
#' mean_kelompok(b, a, f)
#' @export
mean_kelompok <- function(bawah, atas, frek) {
  if (length(bawah) != length(atas) || length(bawah) != length(frek)) {
    stop("Panjang vektor bawah, atas, dan frek harus sama.")
  }
  xi <- (bawah + atas) / 2
  hasil <- sum(frek * xi) / sum(frek)
  return(hasil)
}

#' Variansi Data Berkelompok
#'
#' Menghitung variansi sampel atau populasi dari data berkelompok.
#'
#' @param bawah Vektor numerik batas bawah setiap kelas.
#' @param atas Vektor numerik batas atas setiap kelas.
#' @param frek Vektor numerik frekuensi setiap kelas.
#' @param sampel Logika. TRUE untuk variansi sampel (n-1), FALSE untuk populasi (n).
#' @return Nilai numerik variansi data berkelompok.
#' @examples
#' b <- c(10, 20, 30, 40)
#' a <- c(19, 29, 39, 49)
#' f <- c(5, 12, 8, 5)
#' var_kelompok(b, a, f)
#' @export
var_kelompok <- function(bawah, atas, frek, sampel = TRUE) {
  if (length(bawah) != length(atas) || length(bawah) != length(frek)) {
    stop("Panjang vektor bawah, atas, dan frek harus sama.")
  }
  n <- sum(frek)
  xi <- (bawah + atas) / 2
  xbar <- sum(frek * xi) / n
  pembagi <- ifelse(sampel, n - 1, n)
  hasil <- sum(frek * (xi - xbar)^2) / pembagi
  return(hasil)
}

#' Kuartil Data Berkelompok
#'
#' Menghitung kuartil ke-1, ke-2, atau ke-3 dari data berkelompok.
#'
#' @param bawah Vektor numerik batas bawah setiap kelas.
#' @param atas Vektor numerik batas atas setiap kelas.
#' @param frek Vektor numerik frekuensi setiap kelas.
#' @param q Numerik (1, 2, atau 3). Menentukan kuartil yang dihitung.
#' @return Nilai numerik kuartil yang diminta.
#' @examples
#' b <- c(10, 20, 30, 40)
#' a <- c(19, 29, 39, 49)
#' f <- c(5, 12, 8, 5)
#' kuartil_kelompok(b, a, f, q = 1)
#' @export
kuartil_kelompok <- function(bawah, atas, frek, q = 1) {
  if (!(q %in% c(1, 2, 3))) {
    stop("Parameter q harus bernilai 1, 2, atau 3.")
  }
  n <- sum(frek)
  fk <- cumsum(frek)
  letak <- (q / 4) * n
  idx <- which(fk >= letak)[1]

  p <- bawah[2] - bawah[1]
  koreksi <- (bawah[2] - atas[1]) / 2
  L <- bawah[idx] - koreksi
  fk_sebelum <- ifelse(idx == 1, 0, fk[idx - 1])

  hasil <- L + ((letak - fk_sebelum) / frek[idx]) * p
  return(hasil)
}

#' Median Data Berkelompok
#'
#' Menghitung nilai tengah (median) dari data berkelompok.
#'
#' @param bawah Vektor numerik batas bawah setiap kelas.
#' @param atas Vektor numerik batas atas setiap kelas.
#' @param frek Vektor numerik frekuensi setiap kelas.
#' @return Nilai numerik median data berkelompok.
#' @examples
#' b <- c(10, 20, 30, 40)
#' a <- c(19, 29, 39, 49)
#' f <- c(5, 12, 8, 5)
#' median_kelompok(b, a, f)
#' @export
median_kelompok <- function(bawah, atas, frek) {
  return(kuartil_kelompok(bawah, atas, frek, q = 2))
}

#' Modus Data Berkelompok
#'
#' Menghitung modus (nilai yang paling sering muncul) dari data berkelompok.
#'
#' @param bawah Vektor numerik batas bawah setiap kelas.
#' @param atas Vektor numerik batas atas setiap kelas.
#' @param frek Vektor numerik frekuensi setiap kelas.
#' @return Nilai numerik modus data berkelompok.
#' @examples
#' b <- c(10, 20, 30, 40)
#' a <- c(19, 29, 39, 49)
#' f <- c(5, 12, 8, 5)
#' modus_kelompok(b, a, f)
#' @export
modus_kelompok <- function(bawah, atas, frek) {
  idx <- which.max(frek)
  p <- bawah[2] - bawah[1]
  koreksi <- (bawah[2] - atas[1]) / 2
  L <- bawah[idx] - koreksi

  d1 <- frek[idx] - ifelse(idx == 1, 0, frek[idx - 1])
  d2 <- frek[idx] - ifelse(idx == length(frek), 0, frek[idx + 1])

  hasil <- L + (d1 / (d1 + d2)) * p
  return(hasil)
}

#' Tabel Distribusi Frekuensi Lengkap
#'
#' Menyusun tabel distribusi frekuensi lengkap beserta titik tengah,
#' frekuensi kumulatif, dan frekuensi relatif.
#'
#' @param bawah Vektor numerik batas bawah setiap kelas.
#' @param atas Vektor numerik batas atas setiap kelas.
#' @param frek Vektor numerik frekuensi setiap kelas.
#' @return Sebuah \code{data.frame} berisi tabel distribusi frekuensi lengkap.
#' @examples
#' b <- c(10, 20, 30, 40)
#' a <- c(19, 29, 39, 49)
#' f <- c(5, 12, 8, 5)
#' tabel_frekuensi(b, a, f)
#' @export
tabel_frekuensi <- function(bawah, atas, frek) {
  data.frame(
    Interval = paste(bawah, "-", atas),
    Titik_Tengah = (bawah + atas) / 2,
    Frekuensi = frek,
    Frek_Kumulatif = cumsum(frek),
    Frek_Relatif_Persen = round((frek / sum(frek)) * 100, 2)
  )
}
