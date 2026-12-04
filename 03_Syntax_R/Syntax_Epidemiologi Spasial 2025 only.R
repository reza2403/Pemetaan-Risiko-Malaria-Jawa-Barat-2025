# =====================================================================
# EPIDEMIOLOGI SPASIAL - MALARIA JAWA BARAT TAHUN 2025
# Analisis: Raw Rate, Queen Contiguity, EB Global, EB Lokal,
# shrinkage, interval 95%, sensitivitas prior, Moran's I, dan LISA.
#
# Fokus analisis hanya tahun 2025 (27 kabupaten/kota).
# EB Lokal menggunakan prior dari wilayah itu sendiri + seluruh
# tetangga Queen ({i} U N_i), TANPA fallback EB Global.
# Analisis utama menggunakan Raw Rate, bukan SIR.
# LISA menggunakan p-value permutasi mentah; tidak ada koreksi BH.
# =====================================================================

rm(list = ls())
graphics.off()
set.seed(2026)
options(width = 150, scipen = 8)

# -------------------------- 1. PAKET -------------------------------
paket <- c("sf", "spdep", "readxl", "dplyr", "ggplot2",
           "patchwork", "writexl", "tidyr")

belum <- paket[!vapply(paket, requireNamespace, logical(1), quietly = TRUE)]
if (length(belum) > 0) install.packages(belum, dependencies = TRUE)
invisible(lapply(paket, library, character.only = TRUE))

tahun_analisis <- 2025L
jumlah_top <- 10L
jumlah_permutasi <- 999L
set.seed(2026)

judul <- function(x) {
  cat("\n", strrep("=", 72), "\n", x, "\n",
      strrep("=", 72), "\n", sep = "")
}
tabel <- function(x, angka = 4) {
  x <- as.data.frame(x)
  kol <- vapply(x, is.numeric, logical(1))
  x[kol] <- lapply(x[kol], round, digits = angka)
  print(x, row.names = FALSE)
}

# -------------------- 2. PILIH FOLDER DATA -------------------------
# Pilih folder yang memuat file Excel dan JABAR SHP.zip (atau JABAR.shp).
cat("Pilih folder yang berisi Data_Malaria_Jabar_2021_2025.xlsx\n",
    "dan JABAR SHP.zip / shapefile JABAR.shp.\n")
folder <- if (.Platform$OS.type == "windows") {
  utils::choose.dir(caption = "Pilih folder Data Epispasial")
} else {
  dirname(file.choose())
}
if (length(folder) != 1 || is.na(folder) || !dir.exists(folder)) {
  stop("Folder data tidak ditemukan atau belum dipilih.")
}

# Cari workbook dengan nama baku; bila tidak ada, cari satu file xlsx.
kandidat_xlsx <- c(
  file.path(folder, "Data_Malaria_Jabar_2021_2025.xlsx"),
  list.files(folder, pattern = "\\.xlsx$", full.names = TRUE,
             ignore.case = TRUE)
)
kandidat_xlsx <- unique(kandidat_xlsx[file.exists(kandidat_xlsx)])
if (length(kandidat_xlsx) == 0) stop("File Excel data malaria tidak ditemukan.")
if (length(kandidat_xlsx) > 1) {
  kandidat_baku <- kandidat_xlsx[basename(kandidat_xlsx) ==
                                  "Data_Malaria_Jabar_2021_2025.xlsx"]
  if (length(kandidat_baku) == 1) {
    file_excel <- kandidat_baku
  } else {
    stop("Ditemukan lebih dari satu file Excel. Sisakan/pilih workbook data yang benar.")
  }
} else {
  file_excel <- kandidat_xlsx[1]
}

folder_hasil <- file.path(folder, "Hasil_Analisis_Malaria_2025")
subfolder <- c("01_Tabel", "02_EDA", "03_Peta_Raw_EB",
               "04_Peta_LISA", "05_Scatter", "06_Prioritas",
               "07_Moran_LISA", "08_Diagnostik", "09_Sensitivitas",
               "10_Metadata")
for (f in c("", subfolder)) {
  dir.create(file.path(folder_hasil, f), recursive = TRUE,
             showWarnings = FALSE)
}
lokasi <- function(sub, nama) file.path(folder_hasil, sub, nama)
simpan_grafik <- function(g, sub, nama, lebar = 11, tinggi = 7) {
  ggplot2::ggsave(lokasi(sub, nama), plot = g,
                  width = lebar, height = tinggi, units = "in", dpi = 300)
}
cat("\nWorkbook:", normalizePath(file_excel), "\n")
cat("Folder output:", normalizePath(folder_hasil), "\n")

# ---------------------- 3. BACA DATA MALARIA -----------------------
sheet_data <- readxl::excel_sheets(file_excel)
if (!"Data_Malaria" %in% sheet_data) {
  stop("Sheet 'Data_Malaria' tidak ditemukan. Periksa nama sheet workbook.")
}
data_semua <- readxl::read_excel(file_excel, sheet = "Data_Malaria")
kolom_wajib <- c("Tahun", "Kode", "Wilayah", "Kasus", "Penduduk")
if (!all(kolom_wajib %in% names(data_semua))) {
  stop("Kolom wajib tidak lengkap. Harus ada: ",
       paste(kolom_wajib, collapse = ", "))
}

data <- data_semua |>
  dplyr::transmute(
    tahun = as.integer(Tahun),
    kode = as.integer(Kode),
    wilayah = trimws(as.character(Wilayah)),
    kasus = as.numeric(Kasus),
    penduduk = as.numeric(Penduduk)
  ) |>
  dplyr::filter(tahun == tahun_analisis) |>
  dplyr::arrange(kode)

kode_ref <- c(3201:3218, 3271:3279)
if (nrow(data) != 27 || anyNA(data) ||
    anyDuplicated(data$kode) > 0 ||
    !setequal(data$kode, kode_ref) ||
    any(data$kasus < 0) ||
    any(data$kasus != floor(data$kasus)) ||
    any(data$penduduk <= 0)) {
  stop("Validasi data 2025 gagal. Pastikan terdapat 27 wilayah, kode unik, ",
       "kasus bilangan bulat >= 0, dan penduduk > 0.")
}
judul("AUDIT DATA MALARIA TAHUN 2025")
tabel(data |> dplyr::summarise(
  tahun = unique(tahun), jumlah_wilayah = dplyr::n(),
  total_kasus = sum(kasus), total_penduduk = sum(penduduk)
))
cat("Jumlah observasi:", nrow(data), "\n")
cat("Tahun yang dianalisis:", tahun_analisis, "\n")

# ---------------------- 4. BACA SHAPEFILE --------------------------
ekstrak <- file.path(folder_hasil, "shapefile_ekstrak")
dir.create(ekstrak, recursive = TRUE, showWarnings = FALSE)

shp_langsung <- list.files(
  folder, pattern = "^JABAR\\.shp$", recursive = TRUE,
  full.names = TRUE, ignore.case = TRUE
)
shp_langsung <- shp_langsung[
  !grepl("(^|[/\\\\])(__MACOSX|Hasil_Analisis_Malaria_2025)($|[/\\\\])",
         shp_langsung, ignore.case = TRUE)
]

zip_kandidat <- list.files(folder, pattern = "\\.zip$",
                           full.names = TRUE, ignore.case = TRUE)
zip_berisi_shp <- character(0)
for (zfile in zip_kandidat) {
  isi_zip <- tryCatch(utils::unzip(zfile, list = TRUE)$Name,
                      error = function(e) character(0))
  if (any(grepl("(^|/)JABAR\\.shp$", isi_zip, ignore.case = TRUE) &
          !grepl("(^|/)__MACOSX/", isi_zip, ignore.case = TRUE))) {
    zip_berisi_shp <- c(zip_berisi_shp, zfile)
  }
}

if (length(shp_langsung) == 1) {
  shp <- shp_langsung
} else if (length(shp_langsung) == 0 && length(zip_berisi_shp) == 1) {
  utils::unzip(zip_berisi_shp, exdir = ekstrak)
  shp <- list.files(ekstrak, pattern = "^JABAR\\.shp$",
                    recursive = TRUE, full.names = TRUE,
                    ignore.case = TRUE)
  shp <- shp[!grepl("(^|[/\\\\])__MACOSX([/\\\\]|$)",
                    shp, ignore.case = TRUE)]
} else {
  stop("Shapefile tidak dapat ditentukan secara unik. Pastikan hanya ada satu ",
       "JABAR.shp atau satu ZIP yang memuat JABAR.shp.")
}
if (length(shp) != 1 || !file.exists(shp[1])) {
  stop("Harus ditemukan tepat satu file JABAR.shp.")
}

cat("\nShapefile:", normalizePath(shp[1]), "\n")
peta <- sf::st_read(shp[1], quiet = TRUE)
if (!"KABKOTNO" %in% names(peta)) {
  stop("Kolom KABKOTNO tidak ditemukan dalam shapefile.")
}
nomor <- suppressWarnings(as.integer(trimws(as.character(peta$KABKOTNO))))
peta$kode <- ifelse(nomor %in% kode_ref, nomor, 3200L + nomor)

if (nrow(peta) != 27 || anyNA(peta$kode) ||
    anyDuplicated(peta$kode) > 0 || !setequal(peta$kode, kode_ref)) {
  stop("Kode pada shapefile tidak cocok dengan 27 kabupaten/kota.")
}

crs_awal <- sf::st_crs(peta)
bbox_awal <- sf::st_bbox(peta)
peta <- sf::st_make_valid(peta) |>
  dplyr::select(kode) |>
  dplyr::arrange(kode)
if (!identical(peta$kode, sort(kode_ref))) {
  stop("Urutan/kode polygon tidak sesuai dengan kode wilayah yang diharapkan.")
}
metadata_spasial <- data.frame(
  item = c("Shapefile", "CRS terdefinisi", "CRS input",
           "Jumlah polygon", "Semua geometri valid"),
  nilai = c(basename(shp[1]), !is.na(crs_awal),
            if (is.na(crs_awal)) "Tidak tercatat" else crs_awal$input,
            nrow(peta), all(sf::st_is_valid(peta)))
)
judul("AUDIT SHAPEFILE DAN GEOMETRI")
print(metadata_spasial, row.names = FALSE)
cat("Bounding box koordinat:\n")
print(bbox_awal)
cat("Catatan: CRS tidak ditebak atau diubah. Geometri digunakan untuk Queen,\n",
    "bukan untuk pengukuran jarak atau luas.\n")

# ---------------------- 5. QUEEN CONTIGUITY ------------------------
# Queen: dua polygon bertetangga jika berbagi sisi atau titik sudut.
nb <- spdep::poly2nb(peta, queen = TRUE,
                     row.names = as.character(peta$kode))
if (length(nb) != 27) stop("Jumlah unit dalam Queen bukan 27.")
if (any(spdep::card(nb) == 0)) {
  stop("Ada wilayah tanpa tetangga Queen. Periksa geometri shapefile.")
}
lw <- spdep::nb2listw(nb, style = "W", zero.policy = TRUE)
matriks_queen <- spdep::nb2mat(nb, style = "B", zero.policy = TRUE)

jumlah_tetangga <- data.frame(
  kode = peta$kode,
  wilayah = data$wilayah[match(peta$kode, data$kode)],
  n_tetangga = spdep::card(nb)
)
judul("HASIL QUEEN CONTIGUITY TAHUN 2025")
tabel(jumlah_tetangga)
cat("Jumlah wilayah tanpa tetangga:", sum(spdep::card(nb) == 0), "\n")
cat("Jumlah relasi bertetangga (arah):", sum(spdep::card(nb)), "\n")
cat("Queen simetris:",
    isTRUE(all.equal(matriks_queen, t(matriks_queen))), "\n")
p_queen <- ggplot2::ggplot(peta) +
  ggplot2::geom_sf(fill = "#e7eff4", color = "#455a64", linewidth = 0.3) +
  ggplot2::labs(title = "Batas Kabupaten/Kota Jawa Barat",
                subtitle = "Geometri pembentukan Queen Contiguity tahun 2025") +
  ggplot2::theme_void()
print(p_queen)

# ---------------------- 6. RAW RATE & EDA --------------------------
data <- data |>
  dplyr::mutate(Raw_Rate = 100000 * kasus / penduduk)

ringkasan_raw <- data |>
  dplyr::summarise(
    tahun = 2025L,
    total_kasus = sum(kasus),
    total_penduduk = sum(penduduk),
    Raw_Rate_Provinsi = 100000 * total_kasus / total_penduduk,
    mean_kasus = mean(kasus),
    median_kasus = median(kasus),
    sd_kasus = sd(kasus),
    wilayah_nol_kasus = sum(kasus == 0),
    mean_Raw_Rate = mean(Raw_Rate),
    median_Raw_Rate = median(Raw_Rate),
    sd_Raw_Rate = sd(Raw_Rate)
  )
judul("HASIL RAW RATE DAN EDA TAHUN 2025")
tabel(ringkasan_raw)
tabel(data |> dplyr::arrange(dplyr::desc(Raw_Rate)) |>
        dplyr::select(kode, wilayah, kasus, penduduk, Raw_Rate))

p_bar_raw <- ggplot2::ggplot(
  data, ggplot2::aes(x = reorder(wilayah, Raw_Rate), y = Raw_Rate)
) +
  ggplot2::geom_col(fill = "#287f80") +
  ggplot2::coord_flip() +
  ggplot2::labs(title = "Raw Rate Malaria Kabupaten/Kota Jawa Barat Tahun 2025",
                x = NULL, y = "Kasus per 100.000 penduduk") +
  ggplot2::theme_minimal(base_size = 10)
print(p_bar_raw)

p_hist_raw <- ggplot2::ggplot(data, ggplot2::aes(Raw_Rate)) +
  ggplot2::geom_histogram(bins = 10, fill = "#a8d5d1",
                          color = "white") +
  ggplot2::labs(title = "Distribusi Raw Rate Malaria Tahun 2025",
                x = "Raw Rate per 100.000 penduduk", y = "Jumlah wilayah") +
  ggplot2::theme_minimal()
print(p_hist_raw)

# ---------------------- 7. FUNGSI EB --------------------------------
# Model Gamma-Poisson:
# O_i | lambda_i ~ Poisson(N_i * lambda_i)
# lambda_i ~ Gamma(alpha, beta), parameterisasi shape-rate.
# Prior diestimasi dengan metode momen; rate keluaran per 100.000.
prior_eb <- function(O, N) {
  if (length(O) != length(N) || length(O) < 2 ||
      any(!is.finite(O)) || any(!is.finite(N)) ||
      any(N <= 0) || any(O < 0)) return(NULL)
  mu <- sum(O) / sum(N)
  if (!is.finite(mu) || mu <= 0) return(NULL)
  rate_i <- O / N
  tau2 <- sum(N * (rate_i - mu)^2) / sum(N) -
    mu * length(O) / sum(N)
  tau2 <- max(0, tau2)
  list(mu = mu, tau2 = tau2)
}

hitung_eb <- function(O, N, prior, multiplier = 100000) {
  if (is.null(prior) || !is.finite(prior$mu) ||
      prior$mu <= 0 || !is.finite(prior$tau2)) {
    stop("Parameter prior EB tidak valid.")
  }
  if (prior$tau2 <= 0) {
    mu_rate <- prior$mu * multiplier
    return(data.frame(
      rate = rep(mu_rate, length(O)),
      bawah = rep(mu_rate, length(O)),
      atas = rep(mu_rate, length(O)),
      bobot_data = rep(0, length(O)),
      alpha = rep(NA_real_, length(O)),
      beta = rep(NA_real_, length(O)),
      prior_degenerat = rep(TRUE, length(O)),
      keterangan_interval = rep(
        "Interval titik akibat varians prior nol; bukan interval ketidakpastian biasa",
        length(O))
    ))
  }
  alpha <- prior$mu^2 / prior$tau2
  beta <- prior$mu / prior$tau2
  shape_post <- O + alpha
  rate_post <- N + beta
  data.frame(
    rate = (shape_post / rate_post) * multiplier,
    bawah = qgamma(0.025, shape = shape_post, rate = rate_post) * multiplier,
    atas = qgamma(0.975, shape = shape_post, rate = rate_post) * multiplier,
    bobot_data = N / (N + beta),
    alpha = alpha, beta = beta,
    prior_degenerat = rep(FALSE, length(O)),
    keterangan_interval = rep(
      "Interval posterior Gamma 95% dengan hyperparameter plug-in",
      length(O))
  )
}

# ---------------------- 8. EB GLOBAL & EB LOKAL --------------------
# Seluruh data sudah difilter ke tahun 2025, sehingga prior global dan
# prior lokal dihitung hanya dari informasi tahun 2025.
O <- data$kasus
N <- data$penduduk

prior_global <- prior_eb(O, N)
if (is.null(prior_global)) {
  stop("Prior EB Global tidak dapat diestimasi dari data tahun 2025.")
}
ebg <- hitung_eb(O, N, prior_global)

hasil_lokal <- lapply(seq_along(O), function(i) {
  # Prior lokal = wilayah itu sendiri + seluruh tetangga Queen.
  ix_prior_lokal <- sort(unique(c(i, nb[[i]])))
  prior_lokal <- prior_eb(O[ix_prior_lokal], N[ix_prior_lokal])
  if (is.null(prior_lokal) || !is.finite(prior_lokal$mu) ||
      prior_lokal$mu <= 0 || !is.finite(prior_lokal$tau2)) {
    stop("Prior EB Lokal tidak valid untuk wilayah ", data$wilayah[i],
         ". Tidak dilakukan fallback ke EB Global.")
  }
  ebl <- hitung_eb(O[i], N[i], prior_lokal)
  data.frame(
    EB_Lokal = ebl$rate,
    EB_Lokal_Lower = ebl$bawah,
    EB_Lokal_Upper = ebl$atas,
    Bobot_Lokal = ebl$bobot_data,
    Prior_Degenerate_Lokal = ebl$prior_degenerat,
    Keterangan_CI_Lokal = ebl$keterangan_interval,
    Prior_Mean_Lokal = prior_lokal$mu * 100000,
    Prior_Variance_Lokal = prior_lokal$tau2 * 100000^2,
    Jumlah_Tetangga = length(nb[[i]]),
    Jumlah_Unit_Prior_Lokal = length(ix_prior_lokal),
    Sumber_Prior_Lokal = "Wilayah sendiri + seluruh tetangga Queen"
  )
})

hasil <- data |>
  dplyr::mutate(
    EB_Global = ebg$rate,
    EB_Global_Lower = ebg$bawah,
    EB_Global_Upper = ebg$atas,
    Bobot_Global = ebg$bobot_data,
    Prior_Degenerate_Global = ebg$prior_degenerat,
    Keterangan_CI_Global = ebg$keterangan_interval,
    Prior_Mean_Global = prior_global$mu * 100000,
    Prior_Variance_Global = prior_global$tau2 * 100000^2
  ) |>
  dplyr::bind_cols(dplyr::bind_rows(hasil_lokal)) |>
  dplyr::mutate(
    Delta_Global = EB_Global - Raw_Rate,
    Delta_Lokal = EB_Lokal - Raw_Rate,
    Abs_Delta_Global = abs(Delta_Global),
    Abs_Delta_Lokal = abs(Delta_Lokal),
    Shrinkage_Global = 1 - Bobot_Global,
    Shrinkage_Lokal = 1 - Bobot_Lokal,
    Raw_CI_Lower = ifelse(
      kasus == 0, 0,
      qchisq(0.025, 2 * kasus) / (2 * penduduk) * 100000
    ),
    Raw_CI_Upper = qchisq(0.975, 2 * (kasus + 1)) /
      (2 * penduduk) * 100000
  )

judul("HASIL RAW RATE, EB GLOBAL, DAN EB LOKAL TAHUN 2025")
tabel(hasil |> dplyr::select(
  wilayah, kasus, penduduk, Raw_Rate, EB_Global, EB_Lokal,
  Raw_CI_Lower, Raw_CI_Upper, EB_Global_Lower, EB_Global_Upper,
  EB_Lokal_Lower, EB_Lokal_Upper
))

# ---------------------- 9. PERBANDINGAN METODE --------------------
hasil <- hasil |>
  dplyr::mutate(
    Rank_Raw = rank(-Raw_Rate, ties.method = "min"),
    Rank_EB_Global = rank(-EB_Global, ties.method = "min"),
    Rank_EB_Lokal = rank(-EB_Lokal, ties.method = "min"),
    Shift_Global = Rank_EB_Global - Rank_Raw,
    Shift_Lokal = Rank_EB_Lokal - Rank_Raw
  )

pasangan <- list(
  c("Raw_Rate", "EB_Global"),
  c("Raw_Rate", "EB_Lokal"),
  c("EB_Global", "EB_Lokal")
)
perbandingan <- dplyr::bind_rows(lapply(pasangan, function(ab) {
  x <- hasil[[ab[1]]]
  y <- hasil[[ab[2]]]
  data.frame(
    tahun = 2025L, metode_X = ab[1], metode_Y = ab[2],
    Pearson = cor(x, y, use = "complete.obs"),
    Spearman = cor(x, y, method = "spearman", use = "complete.obs"),
    MAE_selisih = mean(abs(y - x), na.rm = TRUE),
    RMSE_selisih = sqrt(mean((y - x)^2, na.rm = TRUE))
  )
}))
judul("PERBANDINGAN RAW RATE, EB GLOBAL, DAN EB LOKAL TAHUN 2025")
tabel(perbandingan)
cat("MAE dan RMSE mengukur selisih antar-estimasi, bukan akurasi terhadap nilai kebenaran eksternal.\n")

buat_scatter <- function(d, x, y) {
  r <- cor(d[[x]], d[[y]], use = "complete.obs")
  ggplot2::ggplot(d, ggplot2::aes(x = .data[[x]], y = .data[[y]])) +
    ggplot2::geom_point(color = "#237a78", size = 2.5) +
    ggplot2::geom_abline(slope = 1, intercept = 0,
                         linetype = "dashed", color = "#b23a48") +
    ggplot2::labs(title = paste(x, "vs", y, "- 2025"),
                  subtitle = paste("Korelasi Pearson =", round(r, 4)),
                  x = x, y = y) +
    ggplot2::theme_minimal()
}
p_scatter <- patchwork::wrap_plots(
  lapply(pasangan, function(ab) buat_scatter(hasil, ab[1], ab[2])),
  ncol = 3
)
print(p_scatter)

# ---------------------- 10. SHRINKAGE & DENOMINATOR -----------------
diagnostik <- hasil |>
  dplyr::summarise(
    median_shrink_global = median(Shrinkage_Global, na.rm = TRUE),
    median_shrink_lokal = median(Shrinkage_Lokal, na.rm = TRUE),
    median_abs_delta_global = median(Abs_Delta_Global, na.rm = TRUE),
    median_abs_delta_lokal = median(Abs_Delta_Lokal, na.rm = TRUE),
    wilayah_rank_berubah_global = sum(Shift_Global != 0, na.rm = TRUE),
    wilayah_rank_berubah_lokal = sum(Shift_Lokal != 0, na.rm = TRUE)
  )
ringkasan_shrinkage <- hasil |>
  dplyr::summarise(
    mean_bobot_data_global = mean(Bobot_Global, na.rm = TRUE),
    mean_kontribusi_prior_global = mean(Shrinkage_Global, na.rm = TRUE),
    mean_bobot_data_lokal = mean(Bobot_Lokal, na.rm = TRUE),
    mean_kontribusi_prior_lokal = mean(Shrinkage_Lokal, na.rm = TRUE),
    min_shrink_global = min(Shrinkage_Global, na.rm = TRUE),
    max_shrink_global = max(Shrinkage_Global, na.rm = TRUE),
    min_shrink_lokal = min(Shrinkage_Lokal, na.rm = TRUE),
    max_shrink_lokal = max(Shrinkage_Lokal, na.rm = TRUE)
  )
judul("DIAGNOSTIK SHRINKAGE TAHUN 2025")
tabel(diagnostik)
tabel(ringkasan_shrinkage)

data_shrinkage <- hasil |>
  dplyr::select(wilayah, Shrinkage_Global, Shrinkage_Lokal) |>
  tidyr::pivot_longer(
    cols = c(Shrinkage_Global, Shrinkage_Lokal),
    names_to = "metode", values_to = "proporsi_shrinkage"
  ) |>
  dplyr::mutate(metode = dplyr::recode(
    metode, Shrinkage_Global = "EB Global",
    Shrinkage_Lokal = "EB Lokal"
  ))
p_shrinkage <- ggplot2::ggplot(
  data_shrinkage,
  ggplot2::aes(x = metode, y = proporsi_shrinkage, fill = metode)
) +
  ggplot2::geom_boxplot() +
  ggplot2::coord_cartesian(ylim = c(0, 1)) +
  ggplot2::labs(title = "Proporsi Shrinkage EB Tahun 2025",
                x = "Metode", y = "Proporsi shrinkage") +
  ggplot2::theme_minimal()
print(p_shrinkage)

uji_denominator <- dplyr::bind_rows(lapply(c("Global", "Lokal"), function(m) {
  delta <- hasil[[paste0("Abs_Delta_", m)]]
  u <- suppressWarnings(cor.test(hasil$penduduk, delta,
                                 method = "spearman", exact = FALSE))
  data.frame(tahun = 2025L, metode = m,
             Spearman = unname(u$estimate), p_value = u$p.value)
}))
judul("HUBUNGAN JUMLAH PENDUDUK DENGAN BESAR PERUBAHAN EB")
tabel(uji_denominator)

p_denom <- ggplot2::ggplot(hasil,
                           ggplot2::aes(penduduk, Abs_Delta_Lokal)) +
  ggplot2::geom_point(color = "#237a78", size = 2.4) +
  ggplot2::geom_smooth(method = "loess", se = FALSE,
                       color = "#b23a48") +
  ggplot2::scale_x_log10() +
  ggplot2::labs(title = "Jumlah Penduduk vs Perubahan EB Lokal - 2025",
                x = "Jumlah penduduk (skala log10)",
                y = "|EB Lokal - Raw Rate|") +
  ggplot2::theme_minimal()
print(p_denom)

# ---------------------- 11. UNCERTAINTY ----------------------------
uncertainty_ringkas <- data.frame(
  tahun = 2025L,
  median_lebar_CI_raw = median(hasil$Raw_CI_Upper - hasil$Raw_CI_Lower,
                               na.rm = TRUE),
  median_lebar_CI_EB_Global = median(
    hasil$EB_Global_Upper - hasil$EB_Global_Lower, na.rm = TRUE),
  median_lebar_CI_EB_Lokal = median(
    hasil$EB_Lokal_Upper - hasil$EB_Lokal_Lower, na.rm = TRUE)
)
judul("RINGKASAN UNCERTAINTY / LEBAR INTERVAL 95%")
tabel(uncertainty_ringkas)
cat("Interval EB merupakan interval posterior Gamma dengan hyperparameter plug-in.\n",
    "Jika varians prior nol, interval menjadi interval titik dan bukan interval\n",
    "ketidakpastian biasa; periksa kolom Prior_Degenerate.\n")

# ---------------------- 12. SENSITIVITY PRIOR ---------------------
# Skenario mengubah mean dan varians prior relatif terhadap prior utama.
faktor_mean <- c(0.9, 1, 1.1)
faktor_var <- c(0.5, 1, 2)

hitung_sensitivitas <- function() {
  O <- hasil$kasus
  N <- hasil$penduduk
  prior_g <- prior_eb(O, N)
  hasil_sens <- list()
  for (metode in c("Global", "Lokal")) {
    referensi <- if (metode == "Global") hasil$EB_Global else hasil$EB_Lokal
    for (fm in faktor_mean) {
      for (fv in faktor_var) {
        estimasi <- numeric(nrow(hasil))
        for (i in seq_len(nrow(hasil))) {
          if (metode == "Global") {
            pr <- prior_g
          } else {
            ix <- sort(unique(c(i, nb[[i]])))
            pr <- prior_eb(O[ix], N[ix])
          }
          if (is.null(pr) || !is.finite(pr$mu) ||
              pr$mu <= 0 || !is.finite(pr$tau2)) {
            stop("Prior sensitivitas tidak valid untuk metode ", metode,
                 ", wilayah ", hasil$wilayah[i], ".")
          }
          pr$mu <- pr$mu * fm
          pr$tau2 <- pr$tau2 * fv
          estimasi[i] <- hitung_eb(O[i], N[i], pr)$rate
        }
        rank_ref <- rank(-referensi, ties.method = "average")
        rank_alt <- rank(-estimasi, ties.method = "average")
        top_ref <- order(referensi, decreasing = TRUE)[seq_len(5)]
        top_alt <- order(estimasi, decreasing = TRUE)[seq_len(5)]
        hasil_sens[[length(hasil_sens) + 1]] <- data.frame(
          tahun = 2025L, metode = metode,
          faktor_mean = fm, faktor_varians = fv,
          MAE_vs_utama = mean(abs(estimasi - referensi)),
          Spearman_ranking = cor(rank_ref, rank_alt,
                                 method = "spearman"),
          rata_abs_perubahan_rank = mean(abs(rank_alt - rank_ref)),
          top5_tetap = length(intersect(top_ref, top_alt))
        )
      }
    }
  }
  dplyr::bind_rows(hasil_sens)
}
sensitivitas <- hitung_sensitivitas() |>
  dplyr::mutate(skenario = dplyr::if_else(
    faktor_mean == 1 & faktor_varians == 1, "Baseline", "Alternatif"
  ))
ringkasan_sensitivitas <- sensitivitas |>
  dplyr::group_by(tahun, metode) |>
  dplyr::summarise(
    jumlah_skenario = dplyr::n(),
    min_spearman_ranking = min(Spearman_ranking, na.rm = TRUE),
    max_perubahan_rank = max(rata_abs_perubahan_rank, na.rm = TRUE),
    min_top5_tetap = min(top5_tetap, na.rm = TRUE),
    max_MAE_vs_utama = max(MAE_vs_utama, na.rm = TRUE),
    .groups = "drop"
  )
judul("SENSITIVITY ANALYSIS PRIOR TAHUN 2025")
tabel(sensitivitas)
tabel(ringkasan_sensitivitas)

p_sensitivitas <- sensitivitas |>
  dplyr::filter(skenario == "Alternatif") |>
  ggplot2::ggplot(ggplot2::aes(
    x = factor(faktor_varians), y = rata_abs_perubahan_rank,
    color = factor(faktor_mean), group = factor(faktor_mean)
  )) +
  ggplot2::geom_point(size = 2.5) +
  ggplot2::geom_line() +
  ggplot2::facet_wrap(~ metode) +
  ggplot2::labs(title = "Sensitivitas Prior EB Tahun 2025",
                x = "Pengali varians prior",
                y = "Rata-rata perubahan absolut ranking",
                color = "Pengali mean prior") +
  ggplot2::theme_minimal()
print(p_sensitivitas)

cek_prior_sensitivitas <- hasil |>
  dplyr::summarise(
    wilayah_prior_lokal_nol = sum(Prior_Variance_Lokal <= 0, na.rm = TRUE),
    wilayah_prior_lokal_n_unit_min = min(Jumlah_Unit_Prior_Lokal, na.rm = TRUE)
  )
judul("PEMERIKSAAN VARIANS PRIOR LOKAL")
tabel(cek_prior_sensitivitas)

# ---------------------- 13. MORAN'S I DAN LISA ---------------------
# Analisis tambahan menggunakan matriks bobot Queen dan 999 permutasi.
# LISA menggunakan p-value permutasi mentah tanpa koreksi BH.
moran_hasil <- list()
lisa_hasil <- list()
for (metode in c("Raw_Rate", "EB_Global", "EB_Lokal")) {
  x <- hasil[[metode]]
  if (any(!is.finite(x)) || length(unique(x)) < 2 || sd(x) == 0) {
    warning("Moran/LISA tidak dihitung untuk ", metode,
            " karena data tidak bervariasi atau tidak valid.")
    next
  }
  set.seed(2025)
  mor <- spdep::moran.mc(
    x, lw, nsim = jumlah_permutasi,
    alternative = "two.sided", zero.policy = TRUE
  )
  moran_hasil[[metode]] <- data.frame(
    tahun = 2025L, metode = metode,
    Moran_I = unname(mor$statistic),
    p_permutasi = mor$p.value,
    jumlah_permutasi = jumlah_permutasi
  )

  lm <- spdep::localmoran_perm(
    x, lw, nsim = jumlah_permutasi,
    alternative = "two.sided",
    zero.policy = TRUE, iseed = 2025
  )
  kolom_p <- grep("^Pr\\(folded\\) Sim$", colnames(lm), value = TRUE)
  if (length(kolom_p) == 0) {
    kolom_p <- grep("^Pr\\(\\) Sim$", colnames(lm), value = TRUE)
  }
  if (length(kolom_p) == 0) {
    stop("Kolom p-value permutasi LISA tidak ditemukan. Kolom tersedia: ",
         paste(colnames(lm), collapse = ", "))
  }
  p_sim <- as.numeric(lm[, kolom_p[1]])
  z <- as.numeric(scale(x))
  lag_z <- as.numeric(spdep::lag.listw(lw, z, zero.policy = TRUE))
  klaster <- ifelse(
    is.na(p_sim) | p_sim >= 0.05, "Tidak signifikan",
    ifelse(z >= 0 & lag_z >= 0, "High-High",
    ifelse(z < 0 & lag_z < 0, "Low-Low",
    ifelse(z >= 0 & lag_z < 0, "High-Low", "Low-High")))
  )
  lisa_hasil[[metode]] <- data.frame(
    tahun = 2025L, metode = metode,
    kode = hasil$kode, wilayah = hasil$wilayah,
    Local_I = as.numeric(lm[, "Ii"]),
    Z_Local = if ("Z.Ii" %in% colnames(lm))
      as.numeric(lm[, "Z.Ii"]) else NA_real_,
    p_permutasi = p_sim,
    sumber_p_permutasi = kolom_p[1],
    signifikan_05 = !is.na(p_sim) & p_sim < 0.05,
    z_wilayah = z, lag_z_tetangga = lag_z, klaster = klaster
  )
}
tabel_moran <- dplyr::bind_rows(moran_hasil)
tabel_lisa <- dplyr::bind_rows(lisa_hasil)
if (nrow(tabel_moran) == 0 || nrow(tabel_lisa) == 0) {
  stop("Hasil Moran/LISA kosong. Periksa variasi nilai dan output spdep.")
}
judul("MORAN'S I GLOBAL TAHUN 2025")
tabel(tabel_moran)
judul("HASIL LISA TAHUN 2025")
tabel(tabel_lisa)
judul("RINGKASAN KATEGORI LISA TAHUN 2025")
tabel(dplyr::count(tabel_lisa, metode, klaster,
                   name = "jumlah_wilayah"))

# ---------------------- 14. PRIORITAS WILAYAH ----------------------
# Prioritas utama = 10 EB Lokal tertinggi pada tahun 2025.
prioritas_eb_lokal <- hasil |>
  dplyr::arrange(dplyr::desc(EB_Lokal)) |>
  dplyr::mutate(Peringkat_Prioritas = dplyr::row_number()) |>
  dplyr::slice_head(n = jumlah_top) |>
  dplyr::select(Peringkat_Prioritas, wilayah, kasus, penduduk,
                Raw_Rate, EB_Global, EB_Lokal, Rank_Raw,
                Rank_EB_Lokal, Delta_Lokal, Sumber_Prior_Lokal)
prioritas_raw <- hasil |>
  dplyr::arrange(dplyr::desc(Raw_Rate)) |>
  dplyr::mutate(Peringkat_Raw = dplyr::row_number()) |>
  dplyr::slice_head(n = jumlah_top) |>
  dplyr::select(Peringkat_Raw, wilayah, kasus, penduduk, Raw_Rate)
prioritas_kasus <- hasil |>
  dplyr::arrange(dplyr::desc(kasus)) |>
  dplyr::mutate(Peringkat_Kasus = dplyr::row_number()) |>
  dplyr::slice_head(n = jumlah_top) |>
  dplyr::select(Peringkat_Kasus, wilayah, kasus, penduduk,
                Raw_Rate, EB_Lokal)

judul("TOP 10 WILAYAH PRIORITAS BERDASARKAN EB LOKAL - 2025")
tabel(prioritas_eb_lokal)
judul("TOP 10 WILAYAH BERDASARKAN RAW RATE - 2025")
tabel(prioritas_raw)
judul("TOP 10 WILAYAH BERDASARKAN JUMLAH KASUS - 2025")
tabel(prioritas_kasus)

p_top <- ggplot2::ggplot(
  prioritas_eb_lokal,
  ggplot2::aes(x = reorder(wilayah, EB_Lokal), y = EB_Lokal)
) +
  ggplot2::geom_col(fill = "#287f80") +
  ggplot2::coord_flip() +
  ggplot2::labs(title = "Top 10 Wilayah Prioritas EB Lokal - 2025",
                x = NULL, y = "EB Lokal (kasus per 100.000)") +
  ggplot2::theme_minimal(base_size = 10)
print(p_top)

# ---------------------- 15. PETA RAW RATE & EB ---------------------
geo_hasil <- dplyr::left_join(peta, hasil, by = "kode")
metode_peta <- c("Raw_Rate", "EB_Global", "EB_Lokal")
nilai_maks <- max(unlist(hasil[metode_peta]), na.rm = TRUE)
peta_metode <- function() {
  plots <- lapply(metode_peta, function(m) {
    ggplot2::ggplot(geo_hasil) +
      ggplot2::geom_sf(ggplot2::aes(fill = .data[[m]]),
                       color = "grey45", linewidth = 0.15) +
      ggplot2::scale_fill_gradientn(
        colours = c("#ffffcc", "#a1dab4", "#41b6c4", "#225ea8", "#253494"),
        limits = c(0, nilai_maks), name = "Rate"
      ) +
      ggplot2::labs(title = m, subtitle = "Tahun 2025") +
      ggplot2::theme_void(base_size = 10)
  })
  patchwork::wrap_plots(plots, ncol = 3)
}
p_map <- peta_metode()
print(p_map)

# ---------------------- 16. PETA LISA ------------------------------
warna_lisa <- c(
  "High-High" = "#d7191c",
  "Low-Low" = "#2c7bb6",
  "High-Low" = "#fdae61",
  "Low-High" = "#abd9e9",
  "Tidak signifikan" = "#dddddd"
)
peta_lisa_fungsi <- function() {
  plots <- lapply(c("Raw_Rate", "EB_Global", "EB_Lokal"), function(m) {
    d <- tabel_lisa[tabel_lisa$metode == m, , drop = FALSE]
    geo <- dplyr::left_join(peta, d, by = "kode")
    geo$klaster <- factor(geo$klaster, levels = names(warna_lisa))
    ggplot2::ggplot(geo) +
      ggplot2::geom_sf(ggplot2::aes(fill = klaster),
                       color = "grey45", linewidth = 0.15) +
      ggplot2::scale_fill_manual(values = warna_lisa,
                                 drop = FALSE, name = "Kategori LISA") +
      ggplot2::labs(title = m, subtitle = "LISA tahun 2025") +
      ggplot2::theme_void(base_size = 10)
  })
  patchwork::wrap_plots(plots, ncol = 3)
}
p_lisa <- peta_lisa_fungsi()
print(p_lisa)

# ---------------------- 17. RINGKASAN HASIL ------------------------
top_eb <- hasil |> dplyr::slice_max(EB_Lokal, n = 1, with_ties = FALSE)
top_raw <- hasil |> dplyr::slice_max(Raw_Rate, n = 1, with_ties = FALSE)
judul("RINGKASAN HASIL UTAMA TAHUN 2025")
cat("Total kasus:", sum(hasil$kasus), "\n")
cat("Total penduduk:", sum(hasil$penduduk), "\n")
cat("Raw Rate provinsi:", round(sum(hasil$kasus) /
                                  sum(hasil$penduduk) * 100000, 4), "\n")
cat("Wilayah dengan EB Lokal tertinggi:", top_eb$wilayah,
    "(", round(top_eb$EB_Lokal, 4), "per 100.000)\n")
cat("Wilayah dengan Raw Rate tertinggi:", top_raw$wilayah,
    "(", round(top_raw$Raw_Rate, 4), "per 100.000)\n")
cat("Interpretasi: prioritas berdasarkan EB Lokal adalah peringkat estimasi rate\n",
    "tersmoothing, bukan otomatis wilayah dengan jumlah kasus terbanyak.\n",
    "Moran's I dan LISA menguji pola autokorelasi spasial, bukan sebab-akibat.\n")

# ---------------------- 18. DOKUMENTASI DATA -----------------------
data_dictionary <- data.frame(
  variabel = c("tahun", "kode", "wilayah", "kasus", "penduduk",
               "Raw_Rate", "EB_Global", "EB_Lokal"),
  definisi = c(
    "Tahun observasi (2025)",
    "Kode kabupaten/kota",
    "Nama kabupaten/kota di Jawa Barat",
    "Jumlah kasus malaria tahun 2025",
    "Jumlah penduduk tahun 2025",
    "Kasus per 100.000 penduduk",
    "Estimasi Empirical Bayes dengan prior global",
    "Estimasi Empirical Bayes dengan prior lokal {wilayah sendiri + tetangga Queen}"
  ),
  satuan = c("Tahun", "Kode", "Nama wilayah", "Kasus", "Orang",
             "Kasus per 100.000", "Kasus per 100.000",
             "Kasus per 100.000")
)
judul("DATA DICTIONARY")
print(data_dictionary, row.names = FALSE)

# ---------------------- 19. SIMPAN SEMUA OUTPUT --------------------
writexl::write_xlsx(
  list(
    Data_Analisis_2025 = hasil,
    Ringkasan_Raw_Rate = ringkasan_raw,
    Audit_Queen = jumlah_tetangga,
    Metadata_Spasial = metadata_spasial,
    Perbandingan_Metode = perbandingan,
    Diagnostik_Shrinkage = diagnostik,
    Ringkasan_Shrinkage = ringkasan_shrinkage,
    Data_Shrinkage = data_shrinkage,
    Uji_Denominator = uji_denominator,
    Uncertainty = uncertainty_ringkas,
    Sensitivitas_Prior = sensitivitas,
    Ringkasan_Sensitivitas = ringkasan_sensitivitas,
    Cek_Varians_Prior = cek_prior_sensitivitas,
    Morans_I = tabel_moran,
    LISA = tabel_lisa,
    Prioritas_EB_Lokal = prioritas_eb_lokal,
    Prioritas_Raw_Rate = prioritas_raw,
    Prioritas_Jumlah_Kasus = prioritas_kasus,
    Data_Dictionary = data_dictionary
  ),
  path = lokasi("01_Tabel", "HASIL_ANALISIS_MALARIA_2025.xlsx")
)

write.csv(hasil, lokasi("01_Tabel", "Data_Analisis_Malaria_2025.csv"),
          row.names = FALSE)
write.csv(jumlah_tetangga, lokasi("01_Tabel", "Queen_Contiguity_2025.csv"),
          row.names = FALSE)
write.csv(cbind(kode = peta$kode, matriks_queen),
          lokasi("01_Tabel", "Matriks_Queen_2025.csv"), row.names = FALSE)
write.csv(perbandingan, lokasi("01_Tabel", "Perbandingan_Metode_2025.csv"),
          row.names = FALSE)
write.csv(tabel_moran, lokasi("07_Moran_LISA", "Morans_I_Global_2025.csv"),
          row.names = FALSE)
write.csv(tabel_lisa, lokasi("07_Moran_LISA", "LISA_2025.csv"),
          row.names = FALSE)
write.csv(prioritas_eb_lokal,
          lokasi("06_Prioritas", "Prioritas_EB_Lokal_2025.csv"),
          row.names = FALSE)
write.csv(prioritas_raw,
          lokasi("06_Prioritas", "Prioritas_Raw_Rate_2025.csv"),
          row.names = FALSE)
write.csv(prioritas_kasus,
          lokasi("06_Prioritas", "Prioritas_Jumlah_Kasus_2025.csv"),
          row.names = FALSE)
write.csv(data_dictionary,
          lokasi("10_Metadata", "Data_Dictionary.csv"), row.names = FALSE)
write.csv(metadata_spasial,
          lokasi("10_Metadata", "Audit_CRS_Geometri.csv"), row.names = FALSE)
write.csv(diagnostik,
          lokasi("08_Diagnostik", "Diagnostik_Shrinkage_2025.csv"),
          row.names = FALSE)
write.csv(ringkasan_shrinkage,
          lokasi("08_Diagnostik", "Ringkasan_Shrinkage_2025.csv"),
          row.names = FALSE)
write.csv(sensitivitas,
          lokasi("09_Sensitivitas", "Sensitivity_Prior_2025.csv"),
          row.names = FALSE)
write.csv(ringkasan_sensitivitas,
          lokasi("09_Sensitivitas", "Ringkasan_Sensitivity_2025.csv"),
          row.names = FALSE)

simpan_grafik(p_queen, "02_EDA", "Peta_Queen_Contiguity_2025.png", 9, 8)
simpan_grafik(p_bar_raw, "02_EDA", "Raw_Rate_27_Wilayah_2025.png", 10, 8)
simpan_grafik(p_hist_raw, "02_EDA", "Distribusi_Raw_Rate_2025.png", 9, 6)
simpan_grafik(p_scatter, "05_Scatter", "Scatter_Perbandingan_Metode_2025.png", 16, 5.5)
simpan_grafik(p_shrinkage, "08_Diagnostik", "Grafik_Shrinkage_2025.png", 9, 6)
simpan_grafik(p_denom, "08_Diagnostik", "Penduduk_vs_Delta_EB_Lokal_2025.png", 9, 6)
simpan_grafik(p_sensitivitas, "09_Sensitivitas", "Grafik_Sensitivity_Prior_2025.png", 12, 7)
simpan_grafik(p_top, "06_Prioritas", "Top10_EB_Lokal_2025.png", 10, 7)
simpan_grafik(p_map, "03_Peta_Raw_EB", "Peta_Raw_EB_2025.png", 17, 6)
simpan_grafik(p_lisa, "04_Peta_LISA", "Peta_LISA_2025.png", 17, 6)
capture.output(sessionInfo(),
               file = lokasi("10_Metadata", "sessionInfo_R.txt"))

cat("\n", strrep("=", 72), "\n", sep = "")
cat("ANALISIS MALARIA TAHUN 2025 SELESAI\n")
cat("Semua tabel dan grafik tersimpan di:\n",
    normalizePath(folder_hasil), "\n")
cat("File Excel utama: HASIL_ANALISIS_MALARIA_2025.xlsx\n")
cat("Hanya data tahun 2025 yang dianalisis; tidak ada perbandingan tahun lain.\n")
cat(strrep("=", 72), "\n", sep = "")
