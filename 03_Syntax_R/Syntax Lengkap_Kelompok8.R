# ================================================================
# EPIDEMIOLOGI SPASIAL - MALARIA JAWA BARAT 2021-2025
# Raw Rate, Empirical Bayes Global, Empirical Bayes Lokal, Queen,
# Moran's I, LISA, prioritas wilayah per tahun, dan perbandingan 5 tahun.
#
# Catatan:
# - Analisis utama menggunakan RAW RATE, bukan SIR.
# - EB dihitung sebagai rate per 100.000 penduduk.
# - EB Lokal membentuk prior dari wilayah itu sendiri dan seluruh
#   tetangga Queen: {i} U N_i.
# - Tidak menggunakan fallback EB Global untuk EB Lokal.
# - CRS tidak ditebak atau dipaksakan. Queen dibangun dari polygon.
# ================================================================

rm(list = ls())
graphics.off()
set.seed(2026)
options(width = 150, scipen = 8)

# -------------------------- 1. PAKET -------------------------------
paket <- c("sf", "spdep", "readxl", "dplyr", "ggplot2",
           "patchwork", "writexl", "tidyr", "stringr")

belum <- paket[!vapply(paket, requireNamespace, logical(1), quietly = TRUE)]
if (length(belum) > 0) install.packages(belum)
invisible(lapply(paket, library, character.only = TRUE))

tahun_analisis <- 2021:2025
jumlah_top <- 10
jumlah_permutasi <- 999
tahun_demo <- 2025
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
cat("Pilih folder Data Epispasial yang berisi file Excel dan JABAR SHP.zip.\n",
    "Nama ZIP boleh berbeda, selama di dalamnya terdapat JABAR.shp.\n")

folder <- if (.Platform$OS.type == "windows") {
  utils::choose.dir(caption = "Pilih folder Data Epispasial")
} else {
  dirname(file.choose())
}

if (length(folder) != 1 || is.na(folder) || !dir.exists(folder)) {
  stop("Folder data tidak ditemukan atau belum dipilih.")
}

file_excel <- file.path(folder, "Data_Malaria_Jabar_2021_2025.xlsx")
if (!file.exists(file_excel)) {
  stop("File Data_Malaria_Jabar_2021_2025.xlsx tidak ditemukan.")
}

folder_hasil <- file.path(folder, "epispasial revisi4")
subfolder <- c("01_Tabel", "02_EDA", "03_Peta_Raw_EB",
               "04_Peta_LISA", "05_Scatter", "06_Prioritas",
               "07_Moran_LISA", "08_Diagnostik", "09_Sensitivitas",
               "10_Perbandingan_5_Tahun", "11_Metadata")
for (f in c("", subfolder)) {
  dir.create(file.path(folder_hasil, f), recursive = TRUE,
             showWarnings = FALSE)
}
lokasi <- function(sub, nama) file.path(folder_hasil, sub, nama)

simpan_grafik <- function(g, sub, nama, lebar = 11, tinggi = 7) {
  ggplot2::ggsave(lokasi(sub, nama), plot = g,
                  width = lebar, height = tinggi, units = "in", dpi = 300)
}
cat("\nFolder output:", normalizePath(folder_hasil), "\n")

# ---------------------- 3. BACA DATA MALARIA -----------------------
data <- readxl::read_excel(file_excel, sheet = "Data_Malaria") |>
  dplyr::transmute(
    tahun = as.integer(Tahun),
    kode = as.integer(Kode),
    wilayah = trimws(as.character(Wilayah)),
    kasus = as.numeric(Kasus),
    penduduk = as.numeric(Penduduk)
  ) |>
  dplyr::arrange(tahun, kode)

kode_ref <- c(3201:3218, 3271:3279)

if (nrow(data) != 135 || anyNA(data) ||
    anyDuplicated(data[c("tahun", "kode")]) > 0 ||
    !setequal(unique(data$tahun), tahun_analisis) ||
    !setequal(unique(data$kode), kode_ref) ||
    any(data$kasus < 0) ||
    any(data$kasus != floor(data$kasus)) ||
    any(data$penduduk <= 0)) {
  stop("Validasi data gagal. Periksa 135 baris, tahun, kode, kasus, dan penduduk.")
}

cek_kode <- vapply(split(data$kode, data$tahun),
                   function(x) setequal(x, kode_ref), logical(1))
if (!all(cek_kode)) stop("Ada tahun yang tidak memiliki 27 kode wilayah.")

cek_nama <- vapply(split(data$wilayah, data$kode),
                   function(x) length(unique(x)) == 1, logical(1))
if (!all(cek_nama)) stop("Nama wilayah tidak konsisten pada kode yang sama.")

judul("AUDIT DATA MALARIA")
tabel(dplyr::count(data, tahun, name = "jumlah_wilayah"))
cat("Jumlah observasi:", nrow(data), "\n")
cat("Jumlah wilayah:", dplyr::n_distinct(data$kode), "\n")
cat("Rentang tahun:", min(data$tahun), "-", max(data$tahun), "\n")
cat("Total kasus 5 tahun:", sum(data$kasus), "\n")

# ---------------------- 4. BACA SHAPEFILE --------------------------
# Folder yang diberikan pengguna berisi:
#   Data_Malaria_Jabar_2021_2025.xlsx
#   JABAR SHP.zip
# Di dalam ZIP, shapefile berada pada subfolder "JABAR SHP/JABAR.shp".
# Nama ZIP tidak dikunci; script mencari ZIP yang benar-benar memuat JABAR.shp.

ekstrak <- file.path(folder_hasil, "shapefile_ekstrak")
dir.create(ekstrak, recursive = TRUE, showWarnings = FALSE)

# Cari shapefile yang sudah diekstrak langsung di folder data.
shp_langsung <- list.files(
  folder,
  pattern = "^JABAR\\.shp$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)
shp_langsung <- shp_langsung[
  !grepl("(^|[/\\\\])(__MACOSX|epispasial revisi[0-9]*)($|[/\\\\])",
         shp_langsung, ignore.case = TRUE)
]

# Cari semua ZIP dengan nama yang mengandung JABAR.
zip_kandidat <- list.files(
  folder,
  pattern = "^JABAR.*\\.zip$",
  full.names = TRUE,
  ignore.case = TRUE
)

zip_berisi_shp <- character(0)
for (zfile in zip_kandidat) {
  isi_zip <- tryCatch(
    utils::unzip(zfile, list = TRUE)$Name,
    error = function(e) character(0)
  )
  ada_shp <- any(
    grepl("(^|/)JABAR\\.shp$", isi_zip, ignore.case = TRUE) &
      !grepl("(^|/)__MACOSX/", isi_zip, ignore.case = TRUE)
  )
  if (ada_shp) zip_berisi_shp <- c(zip_berisi_shp, zfile)
}

if (length(shp_langsung) == 1) {
  shp <- shp_langsung
} else if (length(shp_langsung) == 0 && length(zip_berisi_shp) >= 1) {
  if (length(zip_berisi_shp) > 1) {
    cat("ZIP shapefile yang ditemukan:\\n")
    print(basename(zip_berisi_shp))
    stop("Lebih dari satu ZIP memuat JABAR.shp. Sisakan satu ZIP shapefile.")
  }

  # Ekstrak ZIP shapefile yang terdeteksi, tanpa mengasumsikan nama ZIP.
  utils::unzip(zip_berisi_shp[1], exdir = ekstrak)

  shp <- list.files(
    ekstrak,
    pattern = "^JABAR\\.shp$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  shp <- shp[!grepl("(^|[/\\\\])__MACOSX([/\\\\]|$)",
                    shp, ignore.case = TRUE)]
} else {
  cat("\\nShapefile langsung ditemukan:", length(shp_langsung), "\\n")
  cat("ZIP kandidat:", length(zip_kandidat), "\\n")
  cat("ZIP yang berisi JABAR.shp:", length(zip_berisi_shp), "\\n")
  stop(paste(
    "Shapefile tidak dapat ditentukan.",
    "Pastikan folder pilihan berisi JABAR SHP.zip atau JABAR.shp."
  ))
}

if (length(shp) != 1 || !file.exists(shp[1])) {
  cat("Kandidat JABAR.shp yang ditemukan:\\n")
  print(shp)
  stop("Harus ditemukan tepat satu JABAR.shp yang valid.")
}

cat("\\nShapefile yang digunakan:\\n", normalizePath(shp[1]), "\\n")

peta <- sf::st_read(shp[1], quiet = TRUE)
if (!"KABKOTNO" %in% names(peta)) {
  stop("Kolom KABKOTNO tidak ditemukan dalam shapefile.")
}

nomor <- suppressWarnings(as.integer(trimws(as.character(peta$KABKOTNO))))
peta$kode <- ifelse(nomor %in% kode_ref, nomor, 3200L + nomor)

if (nrow(peta) != 27 || anyNA(peta$kode) ||
    anyDuplicated(peta$kode) > 0 || !setequal(peta$kode, kode_ref)) {
  stop("Kode pada shapefile tidak cocok dengan 27 wilayah dalam Excel.")
}

# Audit CRS: jangan mengisi EPSG berdasarkan tebakan.
crs_awal <- sf::st_crs(peta)
bbox_awal <- sf::st_bbox(peta)
cat("\nCRS yang tercatat pada shapefile:\n")
print(crs_awal)
cat("\nBounding box koordinat:\n")
print(bbox_awal)
cat("\nValiditas geometri sebelum perbaikan:\n")
print(table(sf::st_is_valid(peta), useNA = "ifany"))

# Jika CRS tidak tersedia, geometri tetap dapat dipakai untuk
# pemeriksaan topologi/Queen selama polygon berada pada koordinat
# yang konsisten. Jangan lakukan pengukuran jarak/luas.
peta <- sf::st_make_valid(peta) |>
  dplyr::select(kode) |>
  dplyr::arrange(kode)

cat("\nCRS setelah st_make_valid (tidak diubah):\n")
print(sf::st_crs(peta))
cat("\nValiditas geometri setelah perbaikan:\n")
print(table(sf::st_is_valid(peta), useNA = "ifany"))

# Simpan audit metadata untuk laporan.
metadata_spasial <- data.frame(
  item = c("Shapefile", "CRS terdefinisi", "CRS input",
           "Jumlah polygon", "Semua geometri valid"),
  nilai = c(basename(shp[1]),
            !is.na(crs_awal),
            if (is.na(crs_awal)) "Tidak tercatat" else crs_awal$input,
            nrow(peta),
            all(sf::st_is_valid(peta)))
)
tabel(metadata_spasial)

# ---------------------- 5. QUEEN CONTIGUITY ------------------------
# Queen: dua polygon bertetangga jika berbagi sisi atau titik.
nb <- spdep::poly2nb(
  peta, queen = TRUE,
  row.names = as.character(peta$kode)
)
if (length(nb) != 27) stop("Jumlah unit dalam Queen bukan 27.")

jumlah_tetangga <- data.frame(
  kode = peta$kode,
  n_tetangga = spdep::card(nb)
) |>
  dplyr::left_join(
    data |> dplyr::filter(tahun == 2021) |>
      dplyr::select(kode, wilayah),
    by = "kode"
  ) |>
  dplyr::select(kode, wilayah, n_tetangga)

if (any(spdep::card(nb) == 0)) {
  stop(paste0(
    "Ada wilayah tanpa tetangga Queen. EB Lokal dengan prior {i} U N_i ",
    "memerlukan minimal satu tetangga agar prior dapat diestimasi dari ",
    "setidaknya dua unit (wilayah itu sendiri dan tetangganya). Periksa geometri."
  ))
}
lw <- spdep::nb2listw(nb, style = "W", zero.policy = TRUE)
matriks_queen <- spdep::nb2mat(nb, style = "B", zero.policy = TRUE)

judul("AUDIT QUEEN CONTIGUITY")
tabel(jumlah_tetangga)
cat("Jumlah wilayah tanpa tetangga:", sum(spdep::card(nb) == 0), "\n")
cat("Jumlah relasi bertetangga (arah):", sum(spdep::card(nb)), "\n")
cat("Queen simetris:", isTRUE(all.equal(matriks_queen,
                                        t(matriks_queen))), "\n")
cat("Komponen jaringan Queen:\n")
print(spdep::n.comp.nb(nb))

# Peta jaringan Queen untuk inspeksi visual.
p_queen <- ggplot2::ggplot(peta) +
  ggplot2::geom_sf(fill = "#e7eff4", color = "#455a64",
                   linewidth = 0.3) +
  ggplot2::labs(title = "Batas Kabupaten/Kota Jawa Barat",
                subtitle = "Geometri yang digunakan untuk Queen Contiguity") +
  ggplot2::theme_void()
print(p_queen)

# ---------------------- 6. RAW RATE & EDA --------------------------
data <- data |>
  dplyr::mutate(
    Raw_Rate = 100000 * kasus / penduduk
  )

ringkasan_tahunan <- data |>
  dplyr::group_by(tahun) |>
  dplyr::summarise(
    total_kasus = sum(kasus),
    total_penduduk = sum(penduduk),
    Raw_Rate_Provinsi = 100000 * total_kasus / total_penduduk,
    mean_kasus = mean(kasus),
    median_kasus = median(kasus),
    sd_kasus = sd(kasus),
    wilayah_nol_kasus = sum(kasus == 0),
    .groups = "drop"
  )

judul("EDA DAN RAW RATE")
tabel(ringkasan_tahunan)

p_tren <- ggplot2::ggplot(ringkasan_tahunan,
                          ggplot2::aes(tahun, Raw_Rate_Provinsi)) +
  ggplot2::geom_line(linewidth = 0.9, color = "#237a78") +
  ggplot2::geom_point(size = 3, color = "#237a78") +
  ggplot2::scale_x_continuous(breaks = tahun_analisis) +
  ggplot2::labs(title = "Tren Raw Rate Malaria Jawa Barat",
                x = "Tahun", y = "Kasus per 100.000 penduduk") +
  ggplot2::theme_minimal(base_size = 12)
print(p_tren)

p_box <- ggplot2::ggplot(data,
                         ggplot2::aes(factor(tahun), Raw_Rate)) +
  ggplot2::geom_boxplot(fill = "#a8d5d1", outlier.color = "#b23a48") +
  ggplot2::labs(title = "Distribusi Raw Rate per Kabupaten/Kota",
                x = "Tahun", y = "Raw Rate per 100.000") +
  ggplot2::theme_minimal(base_size = 12)
print(p_box)

p_heat <- ggplot2::ggplot(
  data, ggplot2::aes(factor(tahun), reorder(wilayah, kode),
                     fill = Raw_Rate)
) +
  ggplot2::geom_tile(color = "white") +
  ggplot2::scale_fill_gradient(low = "#f7fbff", high = "#b2182b") +
  ggplot2::labs(title = "Heatmap Raw Rate Malaria 2021-2025",
                x = "Tahun", y = "Kabupaten/Kota", fill = "Raw Rate") +
  ggplot2::theme_minimal(base_size = 10)
print(p_heat)

# ---------------------- 7. FUNGSI EB -------------------------------
# Model:
# O_i ~ Poisson(N_i * lambda_i)
# lambda_i ~ Gamma(alpha, beta), parameter beta = rate.
# E(lambda_i) = mu; Var(lambda_i) = tau2.
# Estimator method-of-moments mengikuti bentuk estimator pada
# syntax acuan: var(rate) dikurangi komponen variasi Poisson.
#
# Output EB dikembalikan sebagai rate per 100.000 penduduk.

prior_eb <- function(O, N) {
  if (length(O) != length(N) || length(O) < 2 ||
      any(!is.finite(O)) || any(!is.finite(N)) ||
      any(N <= 0) || any(O < 0)) {
    return(NULL)
  }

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

  # Varians prior nol: kondisi prior degenerat. Estimasi sama dengan
  # mean prior; interval titik bukan interval ketidakpastian biasa.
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
        length(O)
      )
    ))
  }

  alpha <- prior$mu^2 / prior$tau2
  beta <- prior$mu / prior$tau2
  shape_post <- O + alpha
  rate_post <- N + beta

  data.frame(
    rate = (shape_post / rate_post) * multiplier,
    bawah = qgamma(0.025, shape = shape_post,
                   rate = rate_post) * multiplier,
    atas = qgamma(0.975, shape = shape_post,
                  rate = rate_post) * multiplier,
    bobot_data = prior$tau2 / (prior$tau2 + prior$mu / N),
    alpha = alpha,
    beta = beta,
    prior_degenerat = rep(FALSE, length(O)),
    keterangan_interval = rep(
      "Interval posterior Gamma 95% dengan hyperparameter plug-in",
      length(O)
    )
  )
}

# ---------------------- 8. EB GLOBAL & EB LOKAL --------------------
analisis_tahun <- function(th) {
  d <- data |>
    dplyr::filter(tahun == th) |>
    dplyr::arrange(match(kode, peta$kode))

  if (!identical(d$kode, peta$kode)) {
    stop("Urutan kode data dan polygon tidak sama pada tahun ", th)
  }

  O <- d$kasus
  N <- d$penduduk
  rate_prov <- sum(O) / sum(N)
  if (!is.finite(rate_prov) || rate_prov <= 0) {
    stop("Raw rate provinsi tidak valid pada tahun ", th)
  }

  # EB Global: prior dari seluruh 27 kabupaten/kota pada tahun itu.
  prior_global <- prior_eb(O, N)
  ebg <- hitung_eb(O, N, prior_global)

  d$EB_Global <- ebg$rate
  d$EB_Global_Lower <- ebg$bawah
  d$EB_Global_Upper <- ebg$atas
  d$Bobot_Global <- ebg$bobot_data
  d$Prior_Degenerate_Global <- ebg$prior_degenerat
  d$Keterangan_CI_Global <- ebg$keterangan_interval
  d$Prior_Mean_Global <- prior_global$mu * 100000
  d$Prior_Variance_Global <- prior_global$tau2 * 100000^2

  # EB Lokal: prior dibentuk dari wilayah i sendiri DAN seluruh
  # tetangga Queen-nya, yaitu {i} U N_i. Dengan demikian wilayah
  # bertetangga satu tetap memiliki dua unit informasi atau lebih.
  # Tidak ada fallback ke EB Global.
  lokal <- lapply(seq_along(O), function(i) {
    ix_tetangga <- nb[[i]]
    ix_prior_lokal <- sort(unique(c(i, ix_tetangga)))

    prior_lokal <- prior_eb(O[ix_prior_lokal], N[ix_prior_lokal])

    if (is.null(prior_lokal) || !is.finite(prior_lokal$mu) ||
        prior_lokal$mu <= 0 || !is.finite(prior_lokal$tau2)) {
      stop(paste0(
        "Prior EB Lokal tidak dapat diestimasi untuk wilayah ",
        d$wilayah[i], " tahun ", th,
        ". Periksa kasus, penduduk, dan daftar tetangga Queen."
      ))
    }

    sumber_prior <- if (prior_lokal$tau2 == 0) {
      "Wilayah sendiri + tetangga Queen (varians prior = 0)"
    } else {
      "Wilayah sendiri + tetangga Queen"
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
      Jumlah_Tetangga = length(ix_tetangga),
      Jumlah_Unit_Prior_Lokal = length(ix_prior_lokal),
      Sumber_Prior_Lokal = sumber_prior
    )
  })

  d <- dplyr::bind_cols(d, dplyr::bind_rows(lokal))

  d |>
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
}

semua <- dplyr::bind_rows(lapply(tahun_analisis, analisis_tahun))

judul("RAW RATE, EB GLOBAL, DAN EB LOKAL")
for (th in tahun_analisis) {
  cat("\nTAHUN", th, "\n")
  tabel(
    semua |>
      dplyr::filter(tahun == th) |>
      dplyr::select(wilayah, kasus, penduduk, Raw_Rate,
                    EB_Global, EB_Lokal, Raw_CI_Lower, Raw_CI_Upper,
                    EB_Global_Lower, EB_Global_Upper,
                    EB_Lokal_Lower, EB_Lokal_Upper)
  )
}

# ---------------------- 9. PERBANDINGAN METODE --------------------
semua <- semua |>
  dplyr::group_by(tahun) |>
  dplyr::mutate(
    Rank_Raw = rank(-Raw_Rate, ties.method = "min"),
    Rank_EB_Global = rank(-EB_Global, ties.method = "min"),
    Rank_EB_Lokal = rank(-EB_Lokal, ties.method = "min"),
    Shift_Global = Rank_EB_Global - Rank_Raw,
    Shift_Lokal = Rank_EB_Lokal - Rank_Raw
  ) |>
  dplyr::ungroup()

pasangan <- list(
  c("Raw_Rate", "EB_Global"),
  c("Raw_Rate", "EB_Lokal"),
  c("EB_Global", "EB_Lokal")
)

perbandingan <- dplyr::bind_rows(lapply(tahun_analisis, function(th) {
  d <- dplyr::filter(semua, tahun == th)
  dplyr::bind_rows(lapply(pasangan, function(ab) {
    x <- d[[ab[1]]]
    y <- d[[ab[2]]]
    data.frame(
      tahun = th, metode_X = ab[1], metode_Y = ab[2],
      Pearson = cor(x, y, use = "complete.obs"),
      Spearman = cor(x, y, method = "spearman",
                     use = "complete.obs"),
      MAE_selisih = mean(abs(y - x), na.rm = TRUE),
      RMSE_selisih = sqrt(mean((y - x)^2, na.rm = TRUE))
    )
  }))
}))

judul("PERBANDINGAN RAW RATE DAN EB")
tabel(perbandingan)
cat("MAE/RMSE di sini mengukur selisih antar-estimasi, bukan akurasi prediksi.\n")

buat_scatter <- function(d, x, y, th) {
  r <- cor(d[[x]], d[[y]], use = "complete.obs")
  ggplot2::ggplot(d, ggplot2::aes(x = .data[[x]], y = .data[[y]])) +
    ggplot2::geom_point(color = "#237a78", size = 2.5) +
    ggplot2::geom_abline(slope = 1, intercept = 0,
                         linetype = "dashed", color = "#b23a48") +
    ggplot2::coord_equal() +
    ggplot2::labs(title = paste(th, x, "vs", y),
                  subtitle = paste("Korelasi Pearson =", round(r, 4)),
                  x = x, y = y) +
    ggplot2::theme_minimal(base_size = 10)
}

for (th in tahun_analisis) {
  d <- dplyr::filter(semua, tahun == th)
  p_sc <- patchwork::wrap_plots(
    lapply(pasangan, function(ab) buat_scatter(d, ab[1], ab[2], th)),
    ncol = 3
  )
  print(p_sc)
  simpan_grafik(p_sc, "05_Scatter",
                paste0("Scatter_Perbandingan_", th, ".png"), 16, 5.5)
}

# ---------------------- 10. SHRINKAGE & DENOMINATOR -----------------
diagnostik <- semua |>
  dplyr::group_by(tahun) |>
  dplyr::summarise(
    median_shrink_global = median(Shrinkage_Global, na.rm = TRUE),
    median_shrink_lokal = median(Shrinkage_Lokal, na.rm = TRUE),
    median_abs_delta_global = median(Abs_Delta_Global, na.rm = TRUE),
    median_abs_delta_lokal = median(Abs_Delta_Lokal, na.rm = TRUE),
    wilayah_rank_berubah_global = sum(Shift_Global != 0, na.rm = TRUE),
    wilayah_rank_berubah_lokal = sum(Shift_Lokal != 0, na.rm = TRUE),
    .groups = "drop"
  )
judul("DIAGNOSTIK SHRINKAGE")
tabel(diagnostik)

# Ringkasan lengkap bobot data dan kontribusi prior per tahun.
# Posterior mean = bobot_data * Raw Rate + (1 - bobot_data) * prior mean.
ringkasan_shrinkage <- semua |>
  dplyr::group_by(tahun) |>
  dplyr::summarise(
    mean_bobot_data_global = mean(Bobot_Global, na.rm = TRUE),
    mean_kontribusi_prior_global = mean(Shrinkage_Global, na.rm = TRUE),
    mean_bobot_data_lokal = mean(Bobot_Lokal, na.rm = TRUE),
    mean_kontribusi_prior_lokal = mean(Shrinkage_Lokal, na.rm = TRUE),
    min_shrink_global = min(Shrinkage_Global, na.rm = TRUE),
    max_shrink_global = max(Shrinkage_Global, na.rm = TRUE),
    min_shrink_lokal = min(Shrinkage_Lokal, na.rm = TRUE),
    max_shrink_lokal = max(Shrinkage_Lokal, na.rm = TRUE),
    .groups = "drop"
  )

judul("RINGKASAN BOBOT DATA DAN KONTRIBUSI PRIOR (SHRINKAGE)")
tabel(ringkasan_shrinkage)

# Grafik distribusi shrinkage tiap tahun dan metode.
data_shrinkage <- semua |>
  dplyr::select(tahun, wilayah, Shrinkage_Global, Shrinkage_Lokal) |>
  tidyr::pivot_longer(
    cols = c(Shrinkage_Global, Shrinkage_Lokal),
    names_to = "metode", values_to = "proporsi_shrinkage"
  ) |>
  dplyr::mutate(
    metode = dplyr::recode(
      metode,
      Shrinkage_Global = "EB Global",
      Shrinkage_Lokal = "EB Lokal"
    )
  )

p_shrinkage <- ggplot2::ggplot(
  data_shrinkage,
  ggplot2::aes(x = factor(tahun), y = proporsi_shrinkage, fill = metode)
) +
  ggplot2::geom_boxplot(position = ggplot2::position_dodge(width = 0.8),
                        outlier.size = 1.2) +
  ggplot2::scale_y_continuous(limits = c(0, 1)) +
  ggplot2::labs(
    title = "Proporsi Shrinkage EB Global dan EB Lokal",
    subtitle = "Nilai mendekati 1 menunjukkan kontribusi prior lebih besar",
    x = "Tahun", y = "Proporsi shrinkage", fill = "Metode"
  ) +
  ggplot2::theme_minimal(base_size = 11)
print(p_shrinkage)

uji_denominator <- dplyr::bind_rows(lapply(tahun_analisis, function(th) {
  d <- dplyr::filter(semua, tahun == th)
  dplyr::bind_rows(lapply(c("Global", "Lokal"), function(m) {
    delta <- d[[paste0("Abs_Delta_", m)]]
    u <- suppressWarnings(cor.test(d$penduduk, delta,
                                   method = "spearman",
                                   exact = FALSE))
    data.frame(tahun = th, metode = m,
               Spearman = unname(u$estimate), p_value = u$p.value)
  }))
}))
uji_denominator$p_BH <- p.adjust(uji_denominator$p_value, method = "BH")
judul("HUBUNGAN JUMLAH PENDUDUK DENGAN BESAR PERUBAHAN EB")
tabel(uji_denominator)

p_denom <- ggplot2::ggplot(
  dplyr::filter(semua, tahun == tahun_demo),
  ggplot2::aes(penduduk, Abs_Delta_Lokal)
) +
  ggplot2::geom_point(color = "#237a78", size = 2.4) +
  ggplot2::geom_smooth(method = "loess", se = FALSE,
                       color = "#b23a48") +
  ggplot2::scale_x_log10() +
  ggplot2::labs(title = paste("Penduduk vs perubahan EB Lokal -", tahun_demo),
                x = "Jumlah penduduk (skala log10)",
                y = "|EB Lokal - Raw Rate|") +
  ggplot2::theme_minimal()
print(p_denom)

# ---------------------- 11. UNCERTAINTY ----------------------------
# Raw Rate: exact Poisson confidence interval.
# EB: interval 95% dari distribusi posterior Gamma dengan prior
# dan parameter yang digunakan dalam estimator EB.
uncertainty_ringkas <- semua |>
  dplyr::group_by(tahun) |>
  dplyr::summarise(
    median_lebar_CI_raw = median(Raw_CI_Upper - Raw_CI_Lower,
                                 na.rm = TRUE),
    median_lebar_CI_EB_Global = median(EB_Global_Upper - EB_Global_Lower,
                                       na.rm = TRUE),
    median_lebar_CI_EB_Lokal = median(EB_Lokal_Upper - EB_Lokal_Lower,
                                      na.rm = TRUE),
    .groups = "drop"
  )
judul("RINGKASAN UNCERTAINTY / LEBAR INTERVAL 95%")
tabel(uncertainty_ringkas)

# ---------------------- 12. SENSITIVITY PRIOR ---------------------
# Sensitivitas Gamma-Poisson untuk EB Global dan EB Lokal.
# Skenario mengubah mean prior dan variance prior; ini bukan
# estimasi parameter baru dari data atau interval kepercayaan.
faktor_mean <- c(0.9, 1, 1.1)
faktor_var <- c(0.5, 1, 2)

hitung_sensitivitas <- function(th) {
  d <- dplyr::filter(semua, tahun == th) |>
    dplyr::arrange(match(kode, peta$kode))
  O <- d$kasus
  N <- d$penduduk
  prior_g <- prior_eb(O, N)
  hasil <- list()

  for (metode in c("Global", "Lokal")) {
    referensi <- if (metode == "Global") d$EB_Global else d$EB_Lokal

    for (fm in faktor_mean) {
      for (fv in faktor_var) {
        estimasi <- numeric(nrow(d))

        for (i in seq_len(nrow(d))) {
          if (metode == "Global") {
            pr <- prior_g
          } else {
            # Definisi prior lokal harus sama dengan analisis utama:
            # wilayah i sendiri + seluruh tetangga Queen.
            ix_prior_lokal <- sort(unique(c(i, nb[[i]])))
            pr <- prior_eb(O[ix_prior_lokal], N[ix_prior_lokal])
            if (is.null(pr) || !is.finite(pr$mu) || pr$mu <= 0 ||
                !is.finite(pr$tau2)) {
              stop(paste0(
                "Prior lokal untuk sensitivity tidak valid pada tahun ",
                th, ", wilayah ", d$wilayah[i]
              ))
            }
          }

          pr$mu <- pr$mu * fm
          pr$tau2 <- pr$tau2 * fv
          estimasi[i] <- hitung_eb(O[i], N[i], pr)$rate
        }

        rank_ref <- rank(-referensi, ties.method = "average")
        rank_alt <- rank(-estimasi, ties.method = "average")
        top_ref <- order(referensi, decreasing = TRUE)[seq_len(5)]
        top_alt <- order(estimasi, decreasing = TRUE)[seq_len(5)]

        hasil[[length(hasil) + 1]] <- data.frame(
          tahun = th, metode = metode,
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
  dplyr::bind_rows(hasil)
}

sensitivitas <- dplyr::bind_rows(
  lapply(tahun_analisis, hitung_sensitivitas)
)
judul("SENSITIVITY ANALYSIS PRIOR")
tabel(sensitivitas)

# Tandai skenario baseline (1x mean, 1x variance) dan perubahan
# relatif terhadap estimasi utama. Skenario ditampilkan per tahun
# dan per metode agar tidak tercampur.
sensitivitas <- sensitivitas |>
  dplyr::mutate(
    skenario = dplyr::if_else(
      faktor_mean == 1 & faktor_varians == 1,
      "Baseline", "Alternatif"
    )
  )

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

judul("RINGKASAN SENSITIVITAS PRIOR")
tabel(ringkasan_sensitivitas)

p_sensitivitas <- sensitivitas |>
  dplyr::filter(skenario == "Alternatif") |>
  ggplot2::ggplot(
    ggplot2::aes(
      x = factor(faktor_varians),
      y = rata_abs_perubahan_rank,
      color = factor(faktor_mean),
      group = factor(faktor_mean)
    )
  ) +
  ggplot2::geom_point(size = 2.5) +
  ggplot2::geom_line() +
  ggplot2::facet_grid(metode ~ tahun) +
  ggplot2::labs(
    title = "Sensitivity Analysis Prior EB",
    subtitle = "Perubahan ranking terhadap hasil EB utama",
    x = "Pengali varians prior",
    y = "Rata-rata perubahan absolut ranking",
    color = "Pengali mean prior"
  ) +
  ggplot2::theme_minimal(base_size = 10)
print(p_sensitivitas)

# Pemeriksaan apakah varians prior hasil estimasi bernilai nol.
# Jika nol, prior lokal menjadi prior degenerat; tidak diganti dengan
# prior EB Global. Pengalian varians tetap nol pada sensitivity.
cek_prior_sensitivitas <- semua |>
  dplyr::group_by(tahun) |>
  dplyr::summarise(
    wilayah_prior_lokal_nol = sum(Prior_Variance_Lokal <= 0, na.rm = TRUE),
    wilayah_prior_lokal_n_unit_min = min(Jumlah_Unit_Prior_Lokal, na.rm = TRUE),
    .groups = "drop"
  )
judul("PEMERIKSAAN VARIANS PRIOR UNTUK SENSITIVITAS")
tabel(cek_prior_sensitivitas)

# ---------------------- 13. MORAN'S I DAN LISA ---------------------
moran_hasil <- list()
lisa_hasil <- list()
lisa_dilewati <- list()

for (th in tahun_analisis) {
  d <- dplyr::filter(semua, tahun == th) |>
    dplyr::arrange(match(kode, peta$kode))

  for (metode in c("Raw_Rate", "EB_Global", "EB_Lokal")) {
    x <- d[[metode]]

    # Jangan melewati analisis secara diam-diam.
    alasan_skip <- NULL
    if (is.null(x)) {
      alasan_skip <- paste0("Kolom ", metode, " tidak ditemukan.")
    } else if (length(x) != nrow(d)) {
      alasan_skip <- "Jumlah nilai tidak sama dengan jumlah wilayah."
    } else if (any(!is.finite(x))) {
      alasan_skip <- paste0(
        "Terdapat ", sum(!is.finite(x)),
        " nilai NA/NaN/Inf pada variabel."
      )
    } else if (length(unique(x)) < 2 || !is.finite(stats::sd(x)) ||
               stats::sd(x) == 0) {
      alasan_skip <- "Variabel konstan atau simpangan baku tidak valid."
    }

    if (!is.null(alasan_skip)) {
      lisa_dilewati[[length(lisa_dilewati) + 1]] <- data.frame(
        tahun = th, metode = metode, alasan = alasan_skip
      )
      next
    }

    set.seed(2026 + th)
    mor <- spdep::moran.mc(
      x, lw, nsim = jumlah_permutasi,
      alternative = "two.sided", zero.policy = TRUE
    )

    moran_hasil[[length(moran_hasil) + 1]] <- data.frame(
      tahun = th, metode = metode,
      Moran_I = unname(mor$statistic),
      p_permutasi = mor$p.value,
      jumlah_permutasi = jumlah_permutasi
    )

    # LISA: statistik Local Moran dan p-value permutation.
    # Signifikansi menggunakan p-value permutation tanpa koreksi BH.
    # Karena ada banyak pengujian lokal, hasil ditafsirkan secara eksploratif.
    lm <- spdep::localmoran_perm(
      x, lw, nsim = jumlah_permutasi,
      alternative = "two.sided",
      zero.policy = TRUE,
      iseed = 2026 + th
    )
    z <- as.numeric(scale(x))
    lag_z <- spdep::lag.listw(lw, z, zero.policy = TRUE)

    kolom_p_sim <- grep("^Pr\\(folded\\) Sim$", colnames(lm), value = TRUE)

    # Prioritaskan p-value permutation folded untuk uji dua arah.
    # Jika versi spdep tidak menyediakan kolom tersebut, gunakan p-value
    # permutation rank-based, bukan kolom Pr() yang berbasis normal.
    if (length(kolom_p_sim) == 0) {
      kolom_p_sim <- grep("^Pr\\(\\) Sim$", colnames(lm), value = TRUE)
    }
    if (length(kolom_p_sim) == 0) {
      stop(
        paste0(
          "Kolom p-value permutation tidak ditemukan. Kolom tersedia: ",
          paste(colnames(lm), collapse = ", ")
        )
      )
    }
    p_sim <- as.numeric(lm[, kolom_p_sim[1]])

    # Tanpa koreksi BH: gunakan p-value permutation mentah.
    klaster <- ifelse(
      is.na(p_sim) | p_sim >= 0.05, "Tidak signifikan",
      ifelse(z >= 0 & lag_z >= 0, "High-High",
      ifelse(z < 0 & lag_z < 0, "Low-Low",
      ifelse(z >= 0 & lag_z < 0, "High-Low", "Low-High")))
    )

    lisa_hasil[[length(lisa_hasil) + 1]] <- data.frame(
      tahun = th, metode = metode,
      kode = d$kode, wilayah = d$wilayah,
      Local_I = as.numeric(lm[, "Ii"]),
      Z_Local = if ("Z.Ii" %in% colnames(lm)) as.numeric(lm[, "Z.Ii"]) else NA_real_,
      p_permutasi = p_sim,
      sumber_p_permutasi = kolom_p_sim[1],
      signifikan_05 = !is.na(p_sim) & p_sim < 0.05,
      z_wilayah = z,
      lag_z_tetangga = lag_z,
      klaster = klaster
    )
  }
}

tabel_moran <- dplyr::bind_rows(moran_hasil)
tabel_lisa <- dplyr::bind_rows(lisa_hasil)
tabel_lisa_dilewati <- dplyr::bind_rows(lisa_dilewati)

judul("DIAGNOSTIK PERHITUNGAN LISA")
if (nrow(tabel_lisa_dilewati) > 0) {
  tabel(tabel_lisa_dilewati)
} else {
  cat("Tidak ada kombinasi tahun-metode yang dilewati.\\n")
}

if (nrow(tabel_lisa) == 0) {
  stop(
    paste0(
      "Tidak ada hasil LISA yang berhasil dihitung. ",
      "Lihat tabel diagnostik di atas untuk mengetahui tahun, metode, ",
      "dan alasan dilewati. Periksa juga nilai Raw_Rate, EB_Global, ",
      "dan EB_Lokal pada objek 'semua'."
    )
  )
}

judul("MORAN'S I GLOBAL")
tabel(tabel_moran)
judul("RINGKASAN LISA")
tabel(dplyr::count(tabel_lisa, tahun, metode, klaster,
                   name = "jumlah_wilayah"))

# ---------------------- 14. PRIORITAS TIAP TAHUN -------------------
# Prioritas utama dalam analisis ini: 10 wilayah dengan EB Lokal
# tertinggi pada masing-masing tahun (estimasi rate tersmoothing).
# Ditampilkan juga 10 wilayah dengan Raw Rate tertinggi sebagai
# pembanding, serta jumlah kasus tertinggi sebagai indikator beban.
prioritas_eb_lokal <- semua |>
  dplyr::group_by(tahun) |>
  dplyr::arrange(dplyr::desc(EB_Lokal), .by_group = TRUE) |>
  dplyr::mutate(Peringkat_Prioritas = dplyr::row_number()) |>
  dplyr::slice_head(n = jumlah_top) |>
  dplyr::ungroup() |>
  dplyr::select(tahun, Peringkat_Prioritas, wilayah, kasus, penduduk,
                Raw_Rate, EB_Global, EB_Lokal, Rank_Raw, Rank_EB_Lokal,
                Delta_Lokal, Sumber_Prior_Lokal)

prioritas_raw <- semua |>
  dplyr::group_by(tahun) |>
  dplyr::arrange(dplyr::desc(Raw_Rate), .by_group = TRUE) |>
  dplyr::mutate(Peringkat_Raw = dplyr::row_number()) |>
  dplyr::slice_head(n = jumlah_top) |>
  dplyr::ungroup() |>
  dplyr::select(tahun, Peringkat_Raw, wilayah, kasus, penduduk, Raw_Rate)

prioritas_kasus <- semua |>
  dplyr::group_by(tahun) |>
  dplyr::arrange(dplyr::desc(kasus), .by_group = TRUE) |>
  dplyr::mutate(Peringkat_Kasus = dplyr::row_number()) |>
  dplyr::slice_head(n = jumlah_top) |>
  dplyr::ungroup() |>
  dplyr::select(tahun, Peringkat_Kasus, wilayah, kasus, penduduk, Raw_Rate,
                EB_Lokal)

judul("WILAYAH PRIORITAS BERDASARKAN EB LOKAL - SETIAP TAHUN")
for (th in tahun_analisis) {
  cat("\nTOP", jumlah_top, "PRIORITAS TAHUN", th, "\n")
  tabel(prioritas_eb_lokal |> dplyr::filter(tahun == th))
}

judul("TOP 10 RAW RATE SETIAP TAHUN")
for (th in tahun_analisis) {
  cat("\nTAHUN", th, "\n")
  tabel(prioritas_raw |> dplyr::filter(tahun == th))
}

judul("TOP 10 JUMLAH KASUS SETIAP TAHUN")
for (th in tahun_analisis) {
  cat("\nTAHUN", th, "\n")
  tabel(prioritas_kasus |> dplyr::filter(tahun == th))
}

# Frekuensi wilayah masuk top 10 EB Lokal dalam lima tahun.
frekuensi_prioritas <- prioritas_eb_lokal |>
  dplyr::count(wilayah, name = "jumlah_tahun_masuk_top10") |>
  dplyr::arrange(dplyr::desc(jumlah_tahun_masuk_top10), wilayah)
judul("KONSISTENSI WILAYAH PRIORITAS SELAMA 2021-2025")
tabel(frekuensi_prioritas)

# Grafik top 10 EB Lokal untuk setiap tahun.
for (th in tahun_analisis) {
  # Subset base R untuk menghindari konflik argumen `by` pada filter().
  d <- prioritas_eb_lokal[
    !is.na(prioritas_eb_lokal[["tahun"]]) &
      prioritas_eb_lokal[["tahun"]] == th,
    , drop = FALSE
  ]

  if (nrow(d) == 0) {
    warning("Tidak ada data prioritas EB Lokal untuk tahun ", th)
    next
  }

  p_top <- ggplot2::ggplot(
    d, ggplot2::aes(reorder(wilayah, EB_Lokal), EB_Lokal)
  ) +
    ggplot2::geom_col(fill = "#287f80") +
    ggplot2::coord_flip() +
    ggplot2::labs(title = paste("Top 10 Wilayah Prioritas EB Lokal -", th),
                  x = NULL, y = "EB Lokal (kasus per 100.000)") +
    ggplot2::theme_minimal(base_size = 10)
  print(p_top)
  simpan_grafik(p_top, "06_Prioritas",
                paste0("Top10_Prioritas_EB_Lokal_", th, ".png"), 10, 7)
}

# ---------------------- 15. PETA RAW RATE & EB ---------------------
metode_peta <- c("Raw_Rate", "EB_Global", "EB_Lokal")
nilai_maks <- max(unlist(semua[metode_peta]), na.rm = TRUE)

peta_metode <- function(th) {
  d <- dplyr::filter(semua, tahun == th)
  geo <- dplyr::left_join(peta, d, by = "kode")

  plots <- lapply(metode_peta, function(m) {
    ggplot2::ggplot(geo) +
      ggplot2::geom_sf(ggplot2::aes(fill = .data[[m]]),
                       color = "grey45", linewidth = 0.15) +
      ggplot2::scale_fill_gradientn(
        colours = c("#ffffcc", "#a1dab4", "#41b6c4", "#225ea8", "#253494"),
        limits = c(0, nilai_maks), name = "Rate"
      ) +
      ggplot2::labs(title = m,
                    subtitle = paste("Tahun", th)) +
      ggplot2::theme_void(base_size = 10)
  })
  patchwork::wrap_plots(plots, ncol = 3)
}

warna_lisa <- c(
  "High-High" = "#d7191c",
  "Low-Low" = "#2c7bb6",
  "High-Low" = "#fdae61",
  "Low-High" = "#abd9e9",
  "Tidak signifikan" = "#dddddd"
)

peta_lisa_fungsi <- function(th) {
  plots <- lapply(metode_peta, function(m) {
    # Gunakan subset base R agar tidak bergantung pada versi dplyr/filter.
    d <- tabel_lisa[
      !is.na(tabel_lisa[["tahun"]]) &
        tabel_lisa[["tahun"]] == th &
        !is.na(tabel_lisa[["metode"]]) &
        tabel_lisa[["metode"]] == m,
      , drop = FALSE
    ]

    if (nrow(d) == 0) {
      return(
        ggplot2::ggplot() +
          ggplot2::theme_void() +
          ggplot2::labs(
            title = m,
            subtitle = paste("Tidak ada hasil LISA untuk tahun", th)
          )
      )
    }

    geo <- dplyr::left_join(peta, d, by = "kode")
    geo$klaster <- factor(geo$klaster, levels = names(warna_lisa))

    ggplot2::ggplot(geo) +
      ggplot2::geom_sf(ggplot2::aes(fill = klaster),
                       color = "grey45", linewidth = 0.15) +
      ggplot2::scale_fill_manual(values = warna_lisa,
                                 drop = FALSE, name = "Kategori LISA") +
      ggplot2::labs(title = m, subtitle = paste("Tahun", th)) +
      ggplot2::theme_void(base_size = 10)
  })
  patchwork::wrap_plots(plots, ncol = 3)
}

for (th in tahun_analisis) {
  p_map <- peta_metode(th)
  print(p_map)
  simpan_grafik(p_map, "03_Peta_Raw_EB",
                paste0("Peta_Raw_EB_", th, ".png"), 17, 6)

  p_lisa <- peta_lisa_fungsi(th)
  print(p_lisa)
  simpan_grafik(p_lisa, "04_Peta_LISA",
                paste0("Peta_LISA_", th, ".png"), 17, 6)
}

# ---------------------- 16. PERBANDINGAN LIMA TAHUN ---------------
# Tabel panel 27 wilayah x 5 tahun; satu baris per wilayah-tahun.
perbandingan_5_tahun <- semua |>
  dplyr::select(tahun, kode, wilayah, kasus, penduduk,
                Raw_Rate, EB_Global, EB_Lokal,
                Rank_Raw, Rank_EB_Global, Rank_EB_Lokal)

korelasi_antartahun <- dplyr::bind_rows(lapply(2022:2025, function(th) {
  d1 <- semua |> dplyr::filter(tahun == th - 1) |> dplyr::arrange(kode)
  d2 <- semua |> dplyr::filter(tahun == th) |> dplyr::arrange(kode)

  dplyr::bind_rows(lapply(c("Raw_Rate", "EB_Global", "EB_Lokal"), function(m) {
    data.frame(
      tahun_awal = th - 1, tahun_akhir = th, metode = m,
      Spearman = cor(d1[[m]], d2[[m]], method = "spearman",
                     use = "complete.obs")
    )
  }))
}))
judul("PERBANDINGAN POLA ANTAR-TAHUN")
tabel(korelasi_antartahun)

# Perbandingan tren menggunakan agregasi berbobot penduduk untuk ketiga
# metode. Agregat rate = sum(N_i * R_i) / sum(N_i). Untuk Raw Rate,
# rumus ini identik dengan total kasus / total penduduk.
tren_metode <- semua |>
  dplyr::group_by(tahun) |>
  dplyr::summarise(
    Total_Penduduk = sum(penduduk),
    Raw_Rate = sum(kasus) / sum(penduduk) * 100000,
    EB_Global = sum(penduduk * EB_Global) / sum(penduduk),
    EB_Lokal = sum(penduduk * EB_Lokal) / sum(penduduk),
    Raw_Rate_Rata_Rata_Wilayah = mean(Raw_Rate),
    EB_Global_Rata_Rata_Wilayah = mean(EB_Global),
    EB_Lokal_Rata_Rata_Wilayah = mean(EB_Lokal),
    .groups = "drop"
  )

judul("PERBANDINGAN TREN LIMA TAHUN - AGREGASI BERBOBOT PENDUDUK")
tabel(tren_metode)

p_tren_metode <- tren_metode |>
  dplyr::select(tahun, Raw_Rate, EB_Global, EB_Lokal) |>
  tidyr::pivot_longer(-tahun, names_to = "metode", values_to = "rate") |>
  ggplot2::ggplot(ggplot2::aes(tahun, rate, color = metode,
                               group = metode)) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::geom_point(size = 2.5) +
  ggplot2::scale_x_continuous(breaks = tahun_analisis) +
  ggplot2::labs(
    title = "Perbandingan Tren Rate 2021-2025",
    subtitle = "Ketiga metode diagregasi dengan bobot penduduk",
    x = "Tahun", y = "Rate per 100.000", color = "Metode"
  ) +
  ggplot2::theme_minimal()
print(p_tren_metode)

# ---------------------- 17. RINGKASAN HASIL ------------------------
judul("RINGKASAN HASIL UTAMA")
for (th in tahun_analisis) {
  d <- semua |> dplyr::filter(tahun == th)
  top <- d |> dplyr::slice_max(EB_Lokal, n = 1, with_ties = FALSE)
  top_raw <- d |> dplyr::slice_max(Raw_Rate, n = 1, with_ties = FALSE)

  cat("\nTahun:", th,
      "\nRaw Rate provinsi:", round(sum(d$kasus) / sum(d$penduduk) * 100000, 3),
      "\nPrioritas EB Lokal tertinggi:", top$wilayah,
      " (", round(top$EB_Lokal, 3), " per 100.000)",
      "\nRaw Rate tertinggi:", top_raw$wilayah,
      " (", round(top_raw$Raw_Rate, 3), " per 100.000)",
      "\n", sep = "")
}

cat("\nInterpretasi penting:\n")
cat("- Wilayah prioritas EB Lokal adalah wilayah dengan estimasi rate tersmoothing tertinggi.\n")
cat("- Prioritas berdasarkan rate tidak sama dengan prioritas beban kasus.\n")
cat("- Top 10 jumlah kasus disediakan terpisah agar beban kasus tetap terlihat.\n")
cat("- LISA menunjukkan pola lokal; wilayah top rate belum tentu cluster High-High signifikan.\n")
cat("- Moran's I dan LISA menguji pola spasial, bukan hubungan sebab-akibat.\n")

# ---------------------- 18. DOKUMENTASI DATA -----------------------
data_dictionary <- data.frame(
  variabel = c("tahun", "kode", "wilayah", "kasus", "penduduk",
               "Raw_Rate", "EB_Global", "EB_Lokal"),
  definisi = c(
    "Tahun observasi",
    "Kode kabupaten/kota",
    "Nama kabupaten/kota di Jawa Barat",
    "Jumlah kasus malaria pada wilayah dan tahun terkait",
    "Jumlah penduduk; satuan orang",
    "Kasus per 100.000 penduduk, dihitung dari kasus/penduduk",
    "Estimasi rate Empirical Bayes dengan prior global",
    "Estimasi rate Empirical Bayes dengan prior lokal {wilayah sendiri + tetangga Queen}"
  ),
  tipe = c("Integer", "Integer", "Character", "Integer",
           "Numeric", "Numeric", "Numeric", "Numeric"),
  satuan = c("Tahun", "Kode wilayah", "Nama wilayah", "Kasus",
             "Orang", "Kasus per 100.000", "Kasus per 100.000",
             "Kasus per 100.000"),
  sumber = c("Data_Malaria sheet Data_Malaria", "Data_Malaria sheet Data_Malaria",
             "Data_Malaria sheet Data_Malaria", "Nama sumber pada sheet Keterangan",
             "Nama sumber pada sheet Keterangan", "Hasil perhitungan R",
             "Hasil estimasi R", "Hasil estimasi R"),
  stringsAsFactors = FALSE
)

# Metadata yang tidak tercantum di workbook sengaja tidak ditebak.
# Lengkapi URL, tanggal akses, versi rilis, dan lisensi dari sumber asli.
tanggal_akses_data <- NA_character_  # isi YYYY-MM-DD sesuai tanggal akses sebenarnya
versi_data <- "Belum tercantum pada workbook input; verifikasi metadata sumber"
lisensi_data <- "Belum tercantum pada workbook input; verifikasi metadata sumber"

data_source_card <- data.frame(
  dataset = c("Data kasus malaria", "Data jumlah penduduk", "Batas administrasi Jawa Barat"),
  provider = c(
    "Belum teridentifikasi dari workbook; verifikasi metadata sumber awal",
    "Belum teridentifikasi dari workbook; verifikasi metadata sumber awal",
    "Belum teridentifikasi dari arsip shapefile; verifikasi metadata sumber"
  ),
  nama_file_asal = c(
    "od_18554_jml_kasus_penyakit_malaria_brdsrkn_kabupatenkota_v1.xlsx",
    "od_20495_jumlah_penduduk_berdasarkan_kabupatenkota_v2.xlsx",
    basename(shp[1])
  ),
  url_sumber = NA_character_,
  tanggal_akses = tanggal_akses_data,
  versi_data = versi_data,
  lisensi = lisensi_data,
  catatan = c(
    "Nama file tercatat pada sheet Keterangan; URL/provider perlu diverifikasi",
    "Nama file tercatat pada sheet Keterangan; data penduduk sumber awal dalam ribu orang dan dikalikan 1000",
    "CRS tidak tercatat; geometri digunakan untuk Queen Contiguity, bukan pengukuran jarak/luas"
  ),
  stringsAsFactors = FALSE
)

cat("\\nDATA DICTIONARY\\n")
print(data_dictionary, row.names = FALSE)
cat("\\nDATA SOURCE CARD - lengkapi metadata yang belum tersedia\\n")
print(data_source_card, row.names = FALSE)

# ---------------------- 19. SIMPAN SEMUA OUTPUT --------------------
# Simpan tabel utama ke satu workbook Excel.
writexl::write_xlsx(
  list(
    Data_135_Observasi = semua,
    EDA_Tahunan = ringkasan_tahunan,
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
    Prioritas_EB_Lokal_Tahunan = prioritas_eb_lokal,
    Prioritas_Raw_Rate_Tahunan = prioritas_raw,
    Prioritas_Jumlah_Kasus = prioritas_kasus,
    Frekuensi_Top10_5Tahun = frekuensi_prioritas,
    Perbandingan_5_Tahun = perbandingan_5_tahun,
    Korelasi_Antar_Tahun = korelasi_antartahun,
    Tren_Agregat_Berbobot = tren_metode,
    Data_Dictionary = data_dictionary,
    Data_Source_Card = data_source_card
  ),
  path = lokasi("01_Tabel", "HASIL_EPISPASIAL_RAW_RATE_EB_2021_2025.xlsx")
)

write.csv(semua, lokasi("01_Tabel", "Data_Analisis_135_Baris.csv"),
          row.names = FALSE)
write.csv(jumlah_tetangga, lokasi("01_Tabel", "Queen_Contiguity.csv"),
          row.names = FALSE)
write.csv(cbind(kode = peta$kode, matriks_queen),
          lokasi("01_Tabel", "Matriks_Queen.csv"), row.names = FALSE)
write.csv(tabel_moran, lokasi("07_Moran_LISA", "Morans_I_Global.csv"),
          row.names = FALSE)
write.csv(tabel_lisa, lokasi("07_Moran_LISA", "LISA_Seluruh_Tahun.csv"),
          row.names = FALSE)
write.csv(prioritas_eb_lokal,
          lokasi("06_Prioritas", "Prioritas_EB_Lokal_Per_Tahun.csv"),
          row.names = FALSE)
write.csv(prioritas_raw,
          lokasi("06_Prioritas", "Prioritas_Raw_Rate_Per_Tahun.csv"),
          row.names = FALSE)
write.csv(prioritas_kasus,
          lokasi("06_Prioritas", "Prioritas_Jumlah_Kasus_Per_Tahun.csv"),
          row.names = FALSE)
write.csv(frekuensi_prioritas,
          lokasi("06_Prioritas", "Frekuensi_Top10_EB_Lokal_2021_2025.csv"),
          row.names = FALSE)
if (!exists("perbandingan_5_tahun")) {
  stop("Objek perbandingan_5_tahun belum terbentuk. Periksa error pertama di bagian perbandingan lima tahun.")
}
write.csv(perbandingan_5_tahun,
          lokasi("10_Perbandingan_5_Tahun", "Panel_Perbandingan_5_Tahun.csv"),
          row.names = FALSE)
write.csv(metadata_spasial,
          lokasi("11_Metadata", "Audit_CRS_Geometri.csv"), row.names = FALSE)
write.csv(data_dictionary,
          lokasi("11_Metadata", "Data_Dictionary.csv"), row.names = FALSE)
write.csv(data_source_card,
          lokasi("11_Metadata", "Data_Source_Card.csv"), row.names = FALSE)
write.csv(tren_metode,
          lokasi("10_Perbandingan_5_Tahun", "Tren_Agregat_Berbobot_Penduduk.csv"),
          row.names = FALSE)

# Simpan tabel dan grafik shrinkage serta sensitivity secara terpisah.
write.csv(diagnostik, lokasi("08_Diagnostik", "Diagnostik_Shrinkage.csv"),
          row.names = FALSE)
write.csv(ringkasan_shrinkage,
          lokasi("08_Diagnostik", "Ringkasan_Bobot_dan_Shrinkage.csv"),
          row.names = FALSE)
write.csv(data_shrinkage,
          lokasi("08_Diagnostik", "Data_Shrinkage_Per_Wilayah.csv"),
          row.names = FALSE)
write.csv(sensitivitas,
          lokasi("09_Sensitivitas", "Sensitivity_Prior_Per_Tahun.csv"),
          row.names = FALSE)
write.csv(ringkasan_sensitivitas,
          lokasi("09_Sensitivitas", "Ringkasan_Sensitivity_Prior.csv"),
          row.names = FALSE)
write.csv(cek_prior_sensitivitas,
          lokasi("09_Sensitivitas", "Cek_Varians_Prior.csv"),
          row.names = FALSE)

simpan_grafik(p_shrinkage, "08_Diagnostik",
               "Grafik_Shrinkage_EB_Global_Lokal.png", 10, 6)
simpan_grafik(p_sensitivitas, "09_Sensitivitas",
               "Grafik_Sensitivity_Prior.png", 16, 10)

# Simpan grafik EDA dan tren.
simpan_grafik(p_tren, "02_EDA", "Tren_Raw_Rate_2021_2025.png", 10, 6)
simpan_grafik(p_box, "02_EDA", "Distribusi_Raw_Rate.png", 10, 6)
simpan_grafik(p_heat, "02_EDA", "Heatmap_Raw_Rate.png", 11, 10)
simpan_grafik(p_queen, "02_EDA", "Peta_Queen_Geometri.png", 9, 8)
simpan_grafik(p_denom, "08_Diagnostik", "Penduduk_vs_Delta_EB_Lokal.png", 10, 6)
if (!exists("p_tren_metode")) {
  stop("Objek p_tren_metode belum terbentuk. Periksa error pertama pada bagian perbandingan lima tahun.")
}
simpan_grafik(p_tren_metode, "10_Perbandingan_5_Tahun",
               "Tren_Raw_EB_2021_2025.png", 10, 6)

# Simpan sessionInfo dan catatan metode agar proses dapat diaudit.
capture.output(sessionInfo(),
               file = lokasi("11_Metadata", "sessionInfo_R.txt"))

cat("\n", strrep("=", 72), "\n", sep = "")
cat("ANALISIS SELESAI\n")
cat("Output tersimpan di:\n", normalizePath(folder_hasil), "\n")
cat("File utama: HASIL_EPISPASIAL_RAW_RATE_EB_2021_2025.xlsx\n")
cat("Grafik tersedia pada folder 02 sampai 10.\n")
cat("Periksa Console dan tab Plots untuk hasil visual.\n")
cat(strrep("=", 72), "\n", sep = "")
