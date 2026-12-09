library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(stringr)
library(forcats)
library(purrr)
library(tibble)
library(scales)
library(sf)
library(cluster)
library(knitr)
library(RColorBrewer)
library(plotly)
library(DT)


HITUNG_ULANG_ANALISIS <- FALSE


jalankan_analisis <- function() {
  opsi_awal <- options(); on.exit(options(opsi_awal), add = TRUE)


  paket <- c("dplyr", "tidyr", "readr", "ggplot2", "stringr", "forcats",
             "purrr", "tibble", "scales", "sf", "cluster", "knitr", "RColorBrewer")

  set.seed(2026)


  dir_data_manual <- NULL

  cari_dir_data <- function() {
    if (!is.null(dir_data_manual)) return(dir_data_manual)
    kandidat <- list.dirs(".", recursive = TRUE, full.names = TRUE)
    hit <- kandidat[basename(kandidat) == "01_Data_Iklim_NASA_POWER"]
    if (length(hit) == 0) {
      stop("Folder '01_Data_Iklim_NASA_POWER' tidak ditemukan. ",
           "Ekstrak ZIP data ke folder yang sama dengan file .Rmd atau isi 'dir_data_manual'.",
           call. = FALSE)
    }
    dirname(hit[1])
}

dir_data  <- cari_dir_data()
dir_nasa  <- file.path(dir_data, "01_Data_Iklim_NASA_POWER")
dir_spas  <- file.path(dir_data, "02_Data_Pendukung_Spasial_ENSO")
file_oni  <- file.path(dir_spas, "01_NOAA_ONI_Indeks_ENSO_1950_2026.txt")
file_gadm <- file.path(dir_spas, "02_GADM_Batas_Provinsi_Indonesia_Level1.json")
files_nasa <- list.files(dir_nasa, pattern = "\\.csv$", full.names = TRUE)

dir_out <- "output"
dir.create(file.path(dir_out, "gambar"), recursive = TRUE, showWarnings = FALSE)


stopifnot(length(files_nasa) == 6, file.exists(file_oni), file.exists(file_gadm))


DESIMAL <- "."
fmt <- function(x, d = 2) {
  formatC(x, format = "f", digits = d, big.mark = "", decimal.mark = DESIMAL)
}
fmt_p <- function(p) ifelse(is.na(p), "NA", ifelse(p < 0.001, "< 0,001", formatC(p, format = "f", digits = 3, decimal.mark = DESIMAL)))
options(scipen = 999, digits = 5)


.no_tabel <- 0
tab <- function(x, cap, digits = 2, ...) {
  .no_tabel <<- .no_tabel + 1
  hasil <- knitr::kable(x, caption = paste0("Tabel ", .no_tabel, ". ", cap), digits = digits, ...)
  print(hasil)
  invisible(hasil)
}


tema_evd <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(colour = "grey35"),
        plot.caption = element_text(colour = "grey45", hjust = 0),
        strip.text = element_text(face = "bold"),
        legend.position = "bottom",
        panel.grid.minor = element_blank())
theme_set(tema_evd)

sumber <- "Sumber: NASA POWER (MERRA-2/CERES), NOAA CPC, GADM; diolah penulis"
pal_prov <- c("Banten" = "#E69F00", "DKI Jakarta" = "#999999", "Jawa Barat" = "#0072B2",
              "Jawa Tengah" = "#009E73", "DI Yogyakarta" = "#CC79A7", "Jawa Timur" = "#D55E00")
pal_fase <- c("La Nina" = "#0072B2", "Netral" = "grey60", "El Nino" = "#D55E00")


tampil <- function(p, nama, w = 9, h = 5.5) {
  ggsave(file.path(dir_out, "gambar", paste0(nama, ".png")), p, width = w, height = h, dpi = 150)
  p
}


var_info <- tibble::tribble(
  ~kode_asli,           ~v,      ~nama,                       ~satuan,        ~agregasi_tahunan,
  "T2M",                "T2M",   "Suhu udara 2 m",            "\u00B0C",        "rata-rata",
  "RH2M",               "RH2M",  "Kelembapan relatif 2 m",    "%",            "rata-rata",
  "PRECTOTCORR_SUM",    "CH",    "Curah hujan terkoreksi",    "mm/bulan",     "jumlah",
  "WS2M",               "WS2M",  "Kecepatan angin 2 m",       "m/s",          "rata-rata",
  "PS",                 "PS",    "Tekanan permukaan",         "kPa",          "rata-rata",
  "ALLSKY_SFC_SW_DWN",  "SW",    "Radiasi gelombang pendek",  "MJ/m\u00B2/hari", "rata-rata"
)
vars       <- var_info$v
rename_map <- setNames(var_info$v, var_info$kode_asli)
lab_var    <- setNames(paste0(var_info$nama, " (", var_info$satuan, ")"), var_info$v)
lab_tahun  <- lab_var; lab_tahun["CH"] <- "Curah hujan terkoreksi (mm/tahun)"
bln_lab    <- c("Jan", "Feb", "Mar", "Apr", "Mei", "Jun", "Jul", "Agu", "Sep", "Okt", "Nov", "Des")
nama_prov  <- c(banten = "Banten", jakartaraya = "DKI Jakarta", dkijakarta = "DKI Jakarta",
                jawabarat = "Jawa Barat", jawatengah = "Jawa Tengah",
                yogyakarta = "DI Yogyakarta", diyogyakarta = "DI Yogyakarta",
                daerahistimewayogyakarta = "DI Yogyakarta", jawatimur = "Jawa Timur")


baca_power <- function(path) {
  stopifnot(file.exists(path))
  ln  <- sub("\r$", "", readLines(path, warn = FALSE))
  idx <- grep("^PARAMETER,YEAR", ln)[1]
  if (is.na(idx)) stop("Baris judul tabel tidak ditemukan pada: ", path, call. = FALSE)
  dat <- readr::read_csv(
    I(paste(ln[idx:length(ln)], collapse = "\n")),
    col_types = readr::cols(.default = readr::col_double(),
                            PARAMETER = readr::col_character(),
                            YEAR = readr::col_integer()),
    progress = FALSE
  )
  list(data = dat, meta = trimws(ln[seq_len(idx - 1)]))
}

raw_list <- lapply(files_nasa, baca_power)
kode_param <- vapply(raw_list, function(x) x$data$PARAMETER[1], character(1))
stopifnot(all(kode_param %in% names(rename_map)))
names(raw_list) <- unname(rename_map[kode_param])
raw_list <- raw_list[vars]


oni_raw <- tibble::as_tibble(read.table(file_oni, header = TRUE, stringsAsFactors = FALSE))
stopifnot(all(c("SEAS", "YR", "TOTAL", "ANOM") %in% names(oni_raw)))


prov_all <- sf::st_read(file_gadm, quiet = TRUE)


for (v in vars) {
  baris_param <- grep("MERRA|CERES", raw_list[[v]]$meta, value = TRUE)
  cat(sprintf("%-6s | %s\n", v, baris_param))
}
cat("\nKode data hilang menurut metadata NASA POWER: ",
    grep("missing source data", raw_list$T2M$meta, value = TRUE), "\n")
cat("Cakupan tanggal: ", grep("^Dates", raw_list$T2M$meta, value = TRUE), "\n")


ringkas_nasa <- purrr::imap_dfr(raw_list, function(x, v) {
  d <- x$data
  tibble::tibble(
    Variabel = v, Parameter = d$PARAMETER[1], Baris = nrow(d), Kolom = ncol(d),
    `Titik koordinat` = dplyr::n_distinct(d$LAT, d$LON),
    Tahun = paste(range(d$YEAR), collapse = "-"),
    `Resolusi lat (°)` = min(diff(sort(unique(d$LAT)))),
    `Resolusi lon (°)` = min(diff(sort(unique(d$LON))))
  )
})
tab(ringkas_nasa, "Ringkasan struktur dataset NASA POWER", digits = 3)

cat("Struktur dataset T2M (struktur lima dataset lain identik, kecuali jumlah baris):\n")
str(raw_list$T2M$data)
cat("\nNama kolom identik pada seluruh dataset: ",
    all(vapply(raw_list, function(x) identical(names(x$data), names(raw_list$T2M$data)), logical(1))), "\n")
cat("\nStruktur ONI:\n"); str(oni_raw)
cat("\nStruktur batas provinsi (atribut):\n"); str(sf::st_drop_geometry(prov_all))

tab(head(raw_list$T2M$data, 5), "Lima baris awal dataset suhu udara (T2M)")
tab(head(raw_list$SW$data, 5), "Lima baris awal dataset radiasi matahari (ALLSKY_SFC_SW_DWN)")
tab(head(oni_raw, 5), "Lima baris awal dataset ONI")
tab(head(sf::st_drop_geometry(prov_all)[, c("GID_1", "NAME_1", "ENGTYPE_1", "ISO_1")], 5),
    "Lima baris awal atribut batas provinsi (GADM level 1)")


desk_var <- tibble::tribble(
  ~Variabel, ~Deskripsi, ~Satuan, ~`Tipe`, ~Sumber,
  "YEAR", "Tahun pengamatan", "tahun", "Numerik diskrit (integer)", "NASA POWER",
  "LAT, LON", "Koordinat titik grid", "derajat", "Numerik kontinu", "NASA POWER",
  "JAN-DEC", "Nilai bulanan variabel iklim", "sesuai variabel", "Numerik kontinu", "NASA POWER",
  "ANN", "Nilai tahunan (rata-rata; jumlah untuk curah hujan)", "sesuai variabel", "Numerik kontinu", "NASA POWER",
  "T2M", "Suhu udara 2 m", "\u00B0C", "Numerik kontinu", "NASA POWER (MERRA-2)",
  "RH2M", "Kelembapan relatif 2 m", "%", "Numerik kontinu", "NASA POWER (MERRA-2)",
  "PRECTOTCORR_SUM (CH)", "Presipitasi terkoreksi (akumulasi)", "mm/bulan", "Numerik kontinu (≥ 0)", "NASA POWER (MERRA-2)",
  "WS2M", "Kecepatan angin 2 m", "m/s", "Numerik kontinu (≥ 0)", "NASA POWER (MERRA-2)",
  "PS", "Tekanan permukaan", "kPa", "Numerik kontinu", "NASA POWER (MERRA-2)",
  "ALLSKY_SFC_SW_DWN (SW)", "Radiasi gelombang pendek ke permukaan, kondisi langit apa adanya", "MJ/m\u00B2/hari", "Numerik kontinu", "NASA POWER (CERES SYN1deg)",
  "SEAS", "Musim tiga bulanan ONI (mis. DJF)", "-", "Kategorik ordinal (turunan: faktor)", "NOAA CPC",
  "YR, TOTAL, ANOM", "Tahun, suhu permukaan laut Nino 3.4, dan anomalinya (ONI)", "tahun; \u00B0C", "Numerik", "NOAA CPC",
  "NAME_1", "Nama provinsi", "-", "Kategorik nominal (faktor)", "GADM 4.x level 1",
  "fase ENSO, musim, periode", "Variabel turunan (Subbab 3.8)", "-", "Kategorik (faktor)", "Hasil rekayasa fitur"
)
tab(desk_var, "Deskripsi variabel dataset", align = "lllll")


kolom_bulan <- toupper(month.abb)
kolom_nilai <- c(kolom_bulan, "ANN")
seas_levels <- c("DJF", "JFM", "FMA", "MAM", "AMJ", "MJJ", "JJA", "JAS", "ASO", "SON", "OND", "NDJ")
tab_aman <- function(x, cap, ...) {
  if (nrow(x) == 0) x <- tibble::tibble(Keterangan = "Tidak ada observasi yang terdeteksi.")
  tab(x, cap, ...)
}


tipe_awal <- purrr::imap_dfr(raw_list, function(x, v) {
  d <- x$data
  tibble::tibble(
    Variabel = v,
    YEAR = class(d$YEAR)[1], LAT = class(d$LAT)[1], LON = class(d$LON)[1],
    `JAN-DEC` = paste(unique(vapply(d[kolom_bulan], function(z) class(z)[1], character(1))), collapse = ","),
    ANN = class(d$ANN)[1]
  )
})
tab(tipe_awal, "Tipe data awal kolom kunci dan kolom nilai", align = "lccccc")

raw_clean <- lapply(raw_list, function(x) {
  x$data %>%
    dplyr::mutate(YEAR = as.integer(YEAR),
                  dplyr::across(c(LAT, LON, dplyr::all_of(kolom_nilai)), as.numeric))
})
oni_clean <- oni_raw %>%
  dplyr::mutate(SEAS = factor(SEAS, levels = seas_levels, ordered = TRUE),
                YR = as.integer(YR))
stopifnot(!anyNA(oni_clean$SEAS))

tipe_akhir <- tibble::tibble(
  Objek = c("YEAR", "LAT", "LON", "Kolom bulanan", "SEAS (ONI)", "YR (ONI)"),
  Tipe = c(class(raw_clean$T2M$YEAR)[1], class(raw_clean$T2M$LAT)[1], class(raw_clean$T2M$LON)[1],
           class(raw_clean$T2M$JAN)[1], paste(class(oni_clean$SEAS), collapse = "/"), class(oni_clean$YR)[1])
)
tab(tipe_akhir, "Tipe data setelah koreksi")


tab_miss <- purrr::imap_dfr(raw_clean, function(d, v) {
  m <- as.matrix(d[kolom_nilai])
  n_999 <- sum(m == -999, na.rm = TRUE)
  n_na  <- sum(is.na(m))
  tibble::tibble(Variabel = v, `Jumlah sel` = length(m), `Kode/sentinel` = n_999, `NA asli` = n_na,
                 `Persentase hilang (%)` = (n_999 + n_na) / length(m) * 100)
})
tab_miss_oni <- tibble::tibble(
  Variabel = "ONI (TOTAL, ANOM)", `Jumlah sel` = 2 * nrow(oni_clean),
  `Kode/sentinel` = sum(oni_clean$TOTAL <= -90, na.rm = TRUE) + sum(oni_clean$ANOM <= -90, na.rm = TRUE),
  `NA asli` = sum(is.na(oni_clean$TOTAL)) + sum(is.na(oni_clean$ANOM)))
tab_miss_oni$`Persentase hilang (%)` <- (tab_miss_oni$`Kode/sentinel` + tab_miss_oni$`NA asli`) / tab_miss_oni$`Jumlah sel` * 100
tab_miss_awal <- dplyr::bind_rows(tab_miss, tab_miss_oni)
tab(tab_miss_awal, "Jumlah dan persentase data hilang sebelum penanganan")


raw_clean <- lapply(raw_clean, function(d) {
  dplyr::mutate(d, dplyr::across(dplyr::all_of(kolom_nilai), ~ dplyr::na_if(.x, -999)))
})
oni_clean <- oni_clean %>%
  dplyr::mutate(dplyr::across(c(TOTAL, ANOM), ~ dplyr::if_else(.x <= -90, NA_real_, as.numeric(.x))))
total_hilang_awal <- sum(tab_miss_awal$`Kode/sentinel` + tab_miss_awal$`NA asli`)

if (total_hilang_awal > 0) {
  ggplot(tab_miss_awal, aes(x = reorder(Variabel, `Persentase hilang (%)`), y = `Persentase hilang (%)`)) +
    geom_col(fill = "#0072B2") + coord_flip() +
    labs(title = "Persentase data hilang per dataset", x = NULL, y = "Persentase (%)", caption = sumber)
}

if (total_hilang_awal > 0) {
  stop("Data hilang terdeteksi. Audit sudah dicatat, tetapi pipeline lanjutan memerlukan keputusan penanganan (penghapusan atau imputasi yang beralasan) sebelum dapat dijalankan.", call. = FALSE)
}


kunci <- c("YEAR", "LAT", "LON")
tab_dup <- purrr::imap_dfr(raw_clean, function(d, v) {
  tibble::tibble(
    Variabel = v, `Baris awal` = nrow(d),
    `Duplikat berdasarkan kunci` = sum(duplicated(d[kunci])),
    `Duplikat seluruh kolom` = sum(duplicated(d)),
    `Baris diharapkan (titik × tahun)` = dplyr::n_distinct(d$LAT, d$LON) * dplyr::n_distinct(d$YEAR)
  )
})
dup_oni <- sum(duplicated(oni_clean[c("SEAS", "YR")]))


raw_clean <- lapply(raw_clean, function(d) dplyr::distinct(d, dplyr::across(dplyr::all_of(kunci)), .keep_all = TRUE))
oni_clean <- dplyr::distinct(oni_clean, SEAS, YR, .keep_all = TRUE)

tab_dup$`Baris akhir` <- vapply(raw_clean, nrow, integer(1))[tab_dup$Variabel]
tab(tab_dup, "Hasil deteksi dan penghapusan duplikasi")


set_koord <- lapply(raw_clean[vars[vars != "SW"]], function(d) sort(unique(paste(d$LAT, d$LON))))
koord_sama <- all(vapply(set_koord, function(z) identical(z, set_koord[[1]]), logical(1)))


batas <- tibble::tribble(
  ~variabel, ~bawah, ~atas, ~dasar,
  "T2M",  -50,  60,   "Rentang suhu udara permukaan bumi",
  "RH2M",   0, 100,   "Kelembapan relatif secara definisi 0-100%",
  "CH",     0, 9300,  "Tidak negatif; atas ≈ rekor curah hujan bulanan global (± 9.300 mm)",
  "WS2M",   0,  50,   "Kecepatan angin tidak negatif; rerata bulanan > 50 m/s tidak realistis",
  "PS",    60, 110,   "Tekanan permukaan: puncak tertinggi Jawa (± 3.700 m) hingga permukaan laut",
  "SW",     0,  45,   "Tidak negatif; atas ≈ insolasi harian maksimum di puncak atmosfer"
)

ke_long <- function(d, v) {
  d %>%
    dplyr::select(tahun = YEAR, lat = LAT, lon = LON, dplyr::all_of(kolom_bulan)) %>%
    tidyr::pivot_longer(dplyr::all_of(kolom_bulan), names_to = "bln", values_to = "nilai") %>%
    dplyr::mutate(variabel = v, bulan = match(bln, kolom_bulan)) %>%
    dplyr::select(variabel, tahun, lat, lon, bulan, nilai)
}
long_all <- purrr::imap_dfr(raw_clean, ke_long)

cek_fisik <- long_all %>%
  dplyr::left_join(batas, by = "variabel") %>%
  dplyr::group_by(variabel) %>%
  dplyr::summarise(
    `Jumlah nilai` = dplyr::n(),
    Minimum = min(nilai, na.rm = TRUE), Maksimum = max(nilai, na.rm = TRUE),
    `Batas bawah` = dplyr::first(bawah), `Batas atas` = dplyr::first(atas),
    `Nilai tidak logis` = sum(nilai < dplyr::first(bawah) | nilai > dplyr::first(atas), na.rm = TRUE),
    .groups = "drop")
tab(cek_fisik, "Pemeriksaan nilai terhadap batas fisik variabel")


cek_temporal <- tibble::tibble(
  Pemeriksaan = c("Tahun berada pada 2015-2025", "Bulan berada pada 1-12", "Lintang −11° s.d. −5°", "Bujur 104° s.d. 116°"),
  Hasil = c(all(long_all$tahun %in% 2015:2025), all(long_all$bulan %in% 1:12),
            all(long_all$lat >= -11 & long_all$lat <= -5), all(long_all$lon >= 104 & long_all$lon <= 116))
)
tab(cek_temporal, "Pemeriksaan periode dan koordinat")


cek_ann <- purrr::imap_dfr(raw_clean, function(d, v) {
  agg <- if (v == "CH") rowSums(d[kolom_bulan]) else rowMeans(d[kolom_bulan])
  sel <- abs(agg - d$ANN)
  tibble::tibble(Variabel = v, Agregasi = ifelse(v == "CH", "jumlah", "rata-rata"),
                 `Selisih maksimum` = max(sel), `Selisih > 0,15` = sum(sel > 0.15))
})
tab(cek_ann, "Konsistensi kolom ANN dengan agregasi nilai bulanan", digits = 4)


long_all <- long_all %>%
  dplyr::left_join(batas[, c("variabel", "bawah", "atas")], by = "variabel") %>%
  dplyr::mutate(nilai = dplyr::if_else(nilai < bawah | nilai > atas, NA_real_, nilai)) %>%
  dplyr::select(-bawah, -atas)
n_tidak_logis <- sum(cek_fisik$`Nilai tidak logis`)

if (n_tidak_logis > 0) {
  stop("Nilai di luar batas fisik terdeteksi. Periksa tabel pemeriksaan nilai tidak logis dan metadata sumber sebelum melanjutkan analisis.", call. = FALSE)
}


sf::sf_use_s2(FALSE)
if (is.na(sf::st_crs(prov_all))) sf::st_crs(prov_all) <- 4326
crs_awal  <- sf::st_crs(prov_all)$input
prov_all  <- sf::st_transform(prov_all, 4326)
tidak_valid_awal <- sum(!sf::st_is_valid(prov_all))
prov_all  <- sf::st_make_valid(prov_all)
tidak_valid_akhir <- sum(!sf::st_is_valid(prov_all))

kunci_nama <- gsub("[^a-z]", "", tolower(prov_all$NAME_1))
prov_all$provinsi_std <- unname(nama_prov[kunci_nama])
prov_jawa <- prov_all %>%
  dplyr::filter(!is.na(provinsi_std)) %>%
  dplyr::mutate(provinsi = factor(provinsi_std, levels = names(pal_prov))) %>%
  dplyr::select(provinsi, GID_1)
stopifnot(nrow(prov_jawa) == 6)

tab_crs <- tibble::tibble(
  Pemeriksaan = c("CRS asli berkas", "CRS yang digunakan", "Jumlah provinsi dalam berkas",
                  "Provinsi Pulau Jawa teridentifikasi", "Geometri tidak valid (awal)", "Geometri tidak valid (setelah perbaikan)"),
  Hasil = c(crs_awal, "EPSG:4326 (WGS84)", nrow(prov_all), nrow(prov_jawa), tidak_valid_awal, tidak_valid_akhir)
)
tab(tab_crs, "Pemeriksaan sistem koordinat dan validitas geometri")


titik <- long_all %>%
  dplyr::filter(variabel != "SW") %>%
  dplyr::distinct(lat, lon) %>%
  dplyr::arrange(lat, lon) %>%
  dplyr::mutate(id_titik = sprintf("P%03d", dplyr::row_number()),
                lat_sel = floor(lat) + 0.5, lon_sel = floor(lon) + 0.5)

titik_sf <- sf::st_as_sf(titik, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
titik <- sf::st_join(titik_sf, prov_jawa[, "provinsi"], join = sf::st_within) %>%
  sf::st_drop_geometry() %>%
  dplyr::distinct(id_titik, .keep_all = TRUE) %>%
  dplyr::mutate(status = factor(ifelse(is.na(provinsi), "Di luar daratan Jawa", "Daratan Jawa"),
                                levels = c("Daratan Jawa", "Di luar daratan Jawa")))
titik_sf <- sf::st_as_sf(titik, coords = c("lon", "lat"), crs = 4326, remove = FALSE)

n_titik_total <- nrow(titik)
n_titik_darat <- sum(titik$status == "Daratan Jawa")
tab_titik_prov <- titik %>%
  dplyr::filter(status == "Daratan Jawa") %>%
  dplyr::count(provinsi, .drop = FALSE, name = "Jumlah titik grid")
prov_tanpa_titik <- as.character(tab_titik_prov$provinsi[tab_titik_prov$`Jumlah titik grid` == 0])
tab(tab_titik_prov, "Jumlah titik grid MERRA-2 yang berada di daratan tiap provinsi")

p_titik <- ggplot() +
  geom_sf(data = prov_jawa, aes(fill = provinsi), colour = "grey30", linewidth = 0.2, alpha = 0.55) +
  geom_sf(data = titik_sf, aes(colour = status, shape = status), size = 1.8) +
  scale_fill_manual(values = pal_prov, name = "Provinsi", drop = FALSE) +
  scale_colour_manual(values = c("Daratan Jawa" = "black", "Di luar daratan Jawa" = "grey60"), name = "Status titik") +
  scale_shape_manual(values = c("Daratan Jawa" = 16, "Di luar daratan Jawa" = 1), name = "Status titik") +
  coord_sf(xlim = c(104.8, 115.2), ylim = c(-9.2, -4.8)) +
  labs(title = "Pencocokan titik grid NASA POWER dengan daratan Pulau Jawa",
       subtitle = "Hanya titik yang berada di dalam poligon provinsi yang dianalisis",
       x = "Bujur", y = "Lintang", caption = sumber) +
  guides(fill = guide_legend(nrow = 2), colour = guide_legend(nrow = 2))
tampil(p_titik, "01_peta_titik_grid", 9, 5)


long_5  <- long_all %>% dplyr::filter(variabel != "SW")
long_sw <- long_all %>% dplyr::filter(variabel == "SW")
stopifnot(all(long_sw$lat %% 1 == 0.5), all(long_sw$lon %% 1 == 0.5))

sw_sel <- long_sw %>%
  dplyr::transmute(tahun, bulan, lat_sel = lat, lon_sel = lon, SW = nilai)

iklim <- long_5 %>%
  tidyr::pivot_wider(names_from = variabel, values_from = nilai) %>%
  dplyr::inner_join(
    titik %>% dplyr::filter(status == "Daratan Jawa") %>%
      dplyr::select(id_titik, provinsi, lat, lon, lat_sel, lon_sel),
    by = c("lat", "lon")) %>%
  dplyr::left_join(sw_sel, by = c("tahun", "bulan", "lat_sel", "lon_sel")) %>%
  dplyr::select(id_titik, provinsi, lat, lon, lat_sel, lon_sel, tahun, bulan, dplyr::all_of(vars)) %>%
  dplyr::arrange(id_titik, tahun, bulan)

n_bulan_harapan <- n_titik_darat * 11 * 12
tab_gabung <- tibble::tibble(
  Pemeriksaan = c("Titik darat", "Observasi bulanan harapan (titik × 11 tahun × 12 bulan)",
                  "Observasi bulanan pada tabel gabungan", "Observasi tanpa nilai radiasi (NA)",
                  "Sel radiasi 1°×1° yang digunakan oleh titik darat", "Rata-rata titik darat per sel radiasi"),
  Nilai = c(n_titik_darat, n_bulan_harapan, nrow(iklim), sum(is.na(iklim$SW)),
            dplyr::n_distinct(iklim$lat_sel, iklim$lon_sel),
            n_titik_darat / dplyr::n_distinct(iklim$lat_sel, iklim$lon_sel))
)
tab(tab_gabung, "Hasil penggabungan enam variabel pada titik daratan Pulau Jawa")
stopifnot(nrow(iklim) == n_bulan_harapan)


iklim_long <- iklim %>%
  tidyr::pivot_longer(dplyr::all_of(vars), names_to = "variabel", values_to = "nilai") %>%
  dplyr::mutate(variabel = factor(variabel, levels = vars)) %>%
  dplyr::group_by(variabel) %>%
  dplyr::mutate(out_global = nilai < quantile(nilai, 0.25) - 1.5 * IQR(nilai) |
                             nilai > quantile(nilai, 0.75) + 1.5 * IQR(nilai)) %>%
  dplyr::group_by(variabel, bulan) %>%
  dplyr::mutate(out_kond = nilai < quantile(nilai, 0.25) - 1.5 * IQR(nilai) |
                           nilai > quantile(nilai, 0.75) + 1.5 * IQR(nilai)) %>%
  dplyr::ungroup()

tab_out <- iklim_long %>%
  dplyr::group_by(variabel) %>%
  dplyr::summarise(Observasi = dplyr::n(),
                   `Outlier global` = sum(out_global), `Persen global (%)` = mean(out_global) * 100,
                   `Outlier kondisional` = sum(out_kond), `Persen kondisional (%)` = mean(out_kond) * 100,
                   .groups = "drop")
tab(tab_out, "Jumlah dan persentase outlier berdasarkan IQR (observasi bulanan titik daratan)")

p_box <- ggplot(iklim_long, aes(y = nilai)) +
  geom_boxplot(fill = "#CFE3F1", outlier.colour = "firebrick", outlier.size = 0.8, outlier.alpha = 0.5) +
  facet_wrap(~ variabel, scales = "free_y", nrow = 1, labeller = as_labeller(lab_var, label_wrap_gen(14))) +
  labs(title = "Sebaran nilai bulanan variabel iklim", subtitle = "Seluruh titik daratan dan seluruh bulan 2015-2025",
       x = NULL, y = "Nilai", caption = sumber) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
tampil(p_box, "02_boxplot_global", 11, 4.5)

p_box_bln <- ggplot(iklim_long, aes(x = factor(bulan, 1:12, bln_lab), y = nilai)) +
  geom_boxplot(fill = "#F6E3C5", outlier.colour = "firebrick", outlier.size = 0.7, outlier.alpha = 0.5) +
  facet_wrap(~ variabel, scales = "free_y", ncol = 2, labeller = as_labeller(lab_var)) +
  labs(title = "Sebaran nilai variabel iklim menurut bulan", subtitle = "Outlier kondisional dinilai terhadap bulan yang sama",
       x = "Bulan", y = "Nilai", caption = sumber)
tampil(p_box_bln, "03_boxplot_per_bulan", 10, 7)

bandingkan_out <- iklim_long %>%
  dplyr::group_by(variabel) %>%
  dplyr::summarise(
    `Mean (semua)` = mean(nilai), `Mean (tanpa outlier kond.)` = mean(nilai[!out_kond]),
    `Median (semua)` = median(nilai), `Median (tanpa outlier kond.)` = median(nilai[!out_kond]),
    `SD (semua)` = sd(nilai), `SD (tanpa outlier kond.)` = sd(nilai[!out_kond]),
    `Perubahan mean (%)` = (mean(nilai[!out_kond]) - mean(nilai)) / abs(mean(nilai)) * 100,
    .groups = "drop")
tab(bandingkan_out, "Perbandingan ringkasan statistik sebelum dan sesudah mengeluarkan outlier kondisional", digits = 3)

out_prov_var <- iklim_long %>%
  dplyr::filter(out_kond) %>%
  dplyr::count(variabel, name = "n") %>%
  dplyr::arrange(dplyr::desc(n))
v_out_tertinggi <- as.character(tab_out$variabel[which.max(tab_out$`Persen global (%)`)])
v_outk_tertinggi <- as.character(tab_out$variabel[which.max(tab_out$`Persen kondisional (%)`)])


titik_tahunan <- iklim_long %>%
  dplyr::group_by(id_titik, provinsi, lat, lon, variabel, tahun) %>%
  dplyr::summarise(nilai = if (dplyr::first(variabel) == "CH") sum(nilai) else mean(nilai), .groups = "drop")

titik_clim <- titik_tahunan %>%
  dplyr::group_by(id_titik, provinsi, lat, lon, variabel) %>%
  dplyr::summarise(nilai = mean(nilai), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = variabel, values_from = nilai) %>%
  dplyr::select(id_titik, provinsi, lat, lon, dplyr::all_of(vars))

fit_full <- lm(T2M ~ PS + RH2M + CH + WS2M + SW, data = titik_clim)
n_obs <- nrow(titik_clim); p_par <- length(coef(fit_full))

infl <- titik_clim %>%
  dplyr::mutate(hat = hatvalues(fit_full), rstud = rstudent(fit_full),
                cook = cooks.distance(fit_full), dffits = dffits(fit_full),
                flag_hat = hat > 2 * p_par / n_obs,
                flag_rstud = abs(rstud) > 3,
                flag_cook = cook > 4 / n_obs,
                flag_any = flag_hat | flag_rstud | flag_cook)

ambang <- tibble::tibble(
  Ukuran = c("Leverage (hat)", "Studentized residual", "Cook's Distance"),
  Ambang = c(paste0("> 2p/n = ", fmt(2 * p_par / n_obs, 3)), "|r*| > 3", paste0("> 4/n = ", fmt(4 / n_obs, 3))),
  `Jumlah titik terdeteksi` = c(sum(infl$flag_hat), sum(infl$flag_rstud), sum(infl$flag_cook)))
tab(ambang, "Ambang dan jumlah titik berpengaruh pada model T2M ~ PS + RH2M + CH + WS2M + SW")

tab_aman(infl %>% dplyr::filter(flag_any) %>%
           dplyr::select(id_titik, provinsi, lat, lon, hat, rstud, cook, flag_hat, flag_rstud, flag_cook) %>%
           dplyr::arrange(dplyr::desc(cook)),
         "Titik yang terindikasi berpengaruh", digits = 3)

p_cook <- ggplot(infl, aes(x = reorder(id_titik, -cook), y = cook, fill = flag_cook)) +
  geom_col() +
  geom_hline(yintercept = 4 / n_obs, linetype = "dashed", colour = "firebrick") +
  scale_fill_manual(values = c("FALSE" = "grey70", "TRUE" = "firebrick"), guide = "none") +
  labs(title = "Cook's Distance per titik grid", subtitle = "Garis putus-putus: ambang 4/n",
       x = "Titik grid (diurutkan menurut Cook's D)", y = "Cook's Distance", caption = sumber) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, size = 7))
tampil(p_cook, "04_cooks_distance", 9, 4.5)

ids_cook <- infl$id_titik[infl$flag_cook]
data_tanpa <- titik_clim[!titik_clim$id_titik %in% ids_cook, ]
fit_tanpa <- lm(formula(fit_full), data = data_tanpa)
sens <- tibble::tibble(
  Koefisien = names(coef(fit_full)),
  `Model penuh` = unname(coef(fit_full)),
  `Tanpa titik Cook > 4/n` = unname(coef(fit_tanpa)),
  `Perubahan relatif (%)` = (`Tanpa titik Cook > 4/n` - `Model penuh`) / abs(`Model penuh`) * 100,
  `Tanda sama` = sign(`Model penuh`) == sign(`Tanpa titik Cook > 4/n`))
tab(sens, "Uji sensitivitas koefisien setelah mengeluarkan titik dengan Cook's D tinggi", digits = 4)
r2_full <- summary(fit_full)$adj.r.squared; r2_tanpa <- summary(fit_tanpa)$adj.r.squared


titik_z <- titik_clim %>%
  dplyr::mutate(dplyr::across(dplyr::all_of(vars), ~ as.numeric(scale(.x)), .names = "{.col}_z"))

skew <- function(x) { x <- x[is.finite(x)]; mean((x - mean(x))^3) / (mean((x - mean(x))^2)^1.5) }
cek_z <- tibble::tibble(
  Variabel = vars,
  `Mean z` = vapply(vars, function(v) mean(titik_z[[paste0(v, "_z")]]), numeric(1)),
  `SD z` = vapply(vars, function(v) sd(titik_z[[paste0(v, "_z")]]), numeric(1)))
tab(cek_z, "Verifikasi hasil standardisasi (mean ≈ 0 dan SD = 1)", digits = 4)

iklim <- iklim %>% dplyr::mutate(CH_log = log1p(CH))
cek_log <- tibble::tibble(
  Transformasi = c("Curah hujan bulanan asli (mm)", "log(1 + curah hujan)"),
  Skewness = c(skew(iklim$CH), skew(iklim$CH_log)))
tab(cek_log, "Perbandingan kemencengan (skewness) curah hujan sebelum dan sesudah transformasi log", digits = 3)


oni_semua <- oni_clean %>%
  dplyr::transmute(tahun = YR, bulan = match(as.character(SEAS), seas_levels), seas = as.character(SEAS),
                   oni_total = TOTAL, oni = ANOM,
                   tanggal = as.Date(sprintf("%d-%02d-01", YR, match(as.character(SEAS), seas_levels)))) %>%
  dplyr::arrange(tanggal)
stopifnot(!anyNA(oni_semua$bulan), !anyDuplicated(oni_semua$tanggal),
          all(diff(12L * oni_semua$tahun + oni_semua$bulan) == 1L))


status_awal <- dplyr::case_when(
  is.na(oni_semua$oni) ~ "Data hilang",
  oni_semua$oni >= 0.5 ~ "El Nino",
  oni_semua$oni <= -0.5 ~ "La Nina",
  TRUE ~ "Netral"
)
run_status <- rle(status_awal)
fase_historis <- unlist(Map(function(status, panjang) {
  if (status == "Data hilang") return(rep(NA_character_, panjang))
  if (status %in% c("El Nino", "La Nina") && panjang >= 5) return(rep(status, panjang))
  rep("Netral", panjang)
}, run_status$values, run_status$lengths), use.names = FALSE)
oni_semua$fase <- factor(fase_historis, levels = c("La Nina", "Netral", "El Nino"))


oni <- oni_semua %>% dplyr::filter(tahun %in% 2015:2025)
stopifnot(nrow(oni) == 132, !anyNA(oni$bulan), !anyNA(oni$oni), !anyNA(oni$fase),
          all(table(oni$tahun) == 12))

tambah_fitur <- function(d) {
  d %>%
    dplyr::mutate(
      tanggal = as.Date(sprintf("%d-%02d-01", tahun, bulan)),
      bulan_lab = factor(bulan, 1:12, labels = bln_lab),
      musim = factor(ifelse(bulan %in% c(11, 12, 1, 2, 3, 4), "Musim hujan", "Musim kemarau"),
                     levels = c("Musim hujan", "Musim kemarau")),
      musim_met = factor(dplyr::case_when(bulan %in% c(12, 1, 2) ~ "DJF", bulan %in% 3:5 ~ "MAM",
                                          bulan %in% 6:8 ~ "JJA", TRUE ~ "SON"),
                         levels = c("DJF", "MAM", "JJA", "SON")),
      periode = cut(tahun, breaks = c(2014, 2018, 2022, 2025), labels = c("2015-2018", "2019-2022", "2023-2025"))
    ) %>%
    dplyr::left_join(oni[, c("tahun", "bulan", "oni", "fase")], by = c("tahun", "bulan"))
}

iklim <- tambah_fitur(iklim)
iklim_long <- tambah_fitur(iklim_long) %>%
  dplyr::group_by(id_titik, variabel, bulan) %>%
  dplyr::mutate(klim = mean(nilai), anom = nilai - klim) %>%
  dplyr::ungroup()


reg_bulanan <- iklim_long %>%
  dplyr::group_by(variabel, tahun, bulan) %>%
  dplyr::summarise(nilai = mean(nilai), .groups = "drop") %>%
  dplyr::group_by(variabel, bulan) %>%
  dplyr::mutate(klim = mean(nilai), anom = nilai - klim, anom_pct = anom / klim * 100) %>%
  dplyr::ungroup() %>%
  tambah_fitur() %>%
  dplyr::arrange(variabel, tanggal)


reg_tahunan <- reg_bulanan %>%
  dplyr::group_by(variabel, tahun) %>%
  dplyr::summarise(nilai = if (dplyr::first(variabel) == "CH") sum(nilai) else mean(nilai), .groups = "drop")

prov_tahunan <- titik_tahunan %>%
  dplyr::group_by(provinsi, variabel, tahun) %>%
  dplyr::summarise(nilai = mean(nilai), n_titik = dplyr::n_distinct(id_titik), .groups = "drop")

titik_tahunan <- titik_tahunan %>%
  dplyr::mutate(periode = cut(tahun, breaks = c(2014, 2018, 2022, 2025), labels = c("2015-2018", "2019-2022", "2023-2025")))


cek_musim <- reg_bulanan %>%
  dplyr::filter(variabel == "CH") %>%
  dplyr::group_by(musim) %>%
  dplyr::summarise(`Rerata curah hujan (mm/bulan)` = mean(nilai), `Minimum rerata bulanan` = min(nilai),
                   `Maksimum rerata bulanan` = max(nilai), .groups = "drop")
tab(cek_musim, "Verifikasi pembagian musim hujan dan kemarau menurut curah hujan regional")

tab_fase <- oni %>%
  dplyr::count(fase, name = "Jumlah musim ONI") %>%
  dplyr::mutate(`Persentase (%)` = `Jumlah musim ONI` / sum(`Jumlah musim ONI`) * 100)
tab(tab_fase, "Fase episode ENSO berdasarkan kriteria lima musim ONI berturut-turut, 2015-2025 (132 musim)")


n_awal_nasa <- sum(vapply(raw_list, function(x) nrow(x$data), integer(1)))
n_akhir_nasa <- sum(vapply(raw_clean, nrow, integer(1)))
eval_prep <- tibble::tibble(
  Aspek = c("Baris data NASA POWER (6 dataset, format wide)",
            "Baris ONI (1950-2026 → 2015-2025)",
            "Titik grid (seluruh grid → daratan Jawa)",
            "Nilai bulanan seluruh variabel (baris × 12 bulan → observasi analisis × 6 variabel)",
            "Sel data hilang",
            "Duplikat berdasarkan kunci",
            "Nilai di luar batas fisik",
            "Observasi variabel yang ditandai outlier kondisional (dipertahankan)"),
  Sebelum = c(n_awal_nasa, nrow(oni_raw), n_titik_total, n_awal_nasa * 12,
              total_hilang_awal, sum(tab_dup$`Duplikat berdasarkan kunci`) + dup_oni, n_tidak_logis, NA),
  Sesudah = c(n_akhir_nasa, nrow(oni), n_titik_darat, nrow(iklim) * 6,
              sum(is.na(iklim[vars])), sum(duplicated(iklim[c("id_titik", "tahun", "bulan")])),
              sum(is.na(long_all$nilai)), sum(iklim_long$out_kond))
)
tab(eval_prep, "Ringkasan perubahan data selama preprocessing", digits = 0, format.args = list(big.mark = "."))


mode_est <- function(x) { d <- density(x); d$x[which.max(d$y)] }

tabel_desk <- iklim_long %>%
  dplyr::group_by(variabel) %>%
  dplyr::summarise(
    n = dplyr::n(), rerata = mean(nilai), med = median(nilai), modus = mode_est(nilai),
    minimum = min(nilai), q1 = quantile(nilai, 0.25), q3 = quantile(nilai, 0.75), maksimum = max(nilai),
    varians = var(nilai), simpangan_baku = sd(nilai), rentang = maksimum - minimum, iqr = IQR(nilai),
    cv = ifelse(dplyr::first(variabel) == "T2M", NA_real_, sd(nilai) / mean(nilai) * 100),
    kemencengan = skew(nilai), .groups = "drop") %>%
  dplyr::mutate(variabel = as.character(variabel))

tab_pusat <- tabel_desk %>%
  dplyr::transmute(Variabel = lab_var[variabel], n, Rerata = rerata, Median = med, `Modus (estimasi)` = modus,
                   Minimum = minimum, Q1 = q1, Q3 = q3, Maksimum = maksimum)
tab_sebar <- tabel_desk %>%
  dplyr::transmute(Variabel = lab_var[variabel], Varians = varians, `Simpangan baku` = simpangan_baku,
                   Rentang = rentang, IQR = iqr, `CV (%)` = cv, Kemencengan = kemencengan)
tab(tab_pusat, "Ukuran pemusatan dan posisi variabel iklim (observasi bulanan titik daratan)", digits = 2)
tab(tab_sebar, "Ukuran penyebaran dan bentuk distribusi variabel iklim", digits = 2)

cv_kat <- function(cv) ifelse(is.na(cv), "tidak dihitung karena skala interval",
                       ifelse(cv < 15, "rendah", ifelse(cv < 30, "sedang", "tinggi")))
bentuk <- function(sk) ifelse(abs(sk) < 0.5, "mendekati simetris",
                       ifelse(sk > 0, "menjulur ke kanan (ekor nilai tinggi lebih panjang)",
                                      "menjulur ke kiri (ekor nilai rendah lebih panjang)"))
for (i in seq_len(nrow(tabel_desk))) {
  r <- tabel_desk[i, ]; vi <- var_info[var_info$v == r$variabel, ]
  cat(sprintf(
    "**%s.** Rerata `%s` adalah %s %s dengan median %s %s; selisih rerata dan median sebesar %s menandakan distribusi yang %s (kemencengan = %s). Nilai berkisar dari %s hingga %s %s (rentang %s). Simpangan baku sebesar %s dan separuh data terpusat dalam IQR %s (%s-%s). Variasi relatif %s%s.\n\n",
    vi$nama, vi$v, fmt(r$rerata), vi$satuan, fmt(r$med), vi$satuan, fmt(abs(r$rerata - r$med)), bentuk(r$kemencengan),
    fmt(r$kemencengan), fmt(r$minimum), fmt(r$maksimum), vi$satuan, fmt(r$rentang), fmt(r$simpangan_baku), fmt(r$iqr),
    fmt(r$q1), fmt(r$q3), cv_kat(r$cv), ifelse(is.na(r$cv), "", paste0(" (CV = ", fmt(r$cv, 1), "%)"))))
}
cv_ok <- tabel_desk[!is.na(tabel_desk$cv), ]
v_cv_max <- cv_ok$variabel[which.max(cv_ok$cv)]; v_cv_min <- cv_ok$variabel[which.min(cv_ok$cv)]
cat(sprintf(
  "**Perbandingan antarvariabel dan temuan menonjol.** Dengan kriteria heuristik CV < 15%% (rendah), 15-30%% (sedang), dan > 30%% (tinggi), variabilitas relatif terbesar dimiliki oleh %s (CV = %s%%) dan terkecil oleh %s (CV = %s%%). Hal ini menunjukkan bahwa dinamika iklim Pulau Jawa paling kuat tercermin pada curah hujan, sedangkan tekanan permukaan dan suhu relatif stabil terhadap waktu; variasi tekanan permukaan yang ada lebih mencerminkan perbedaan ketinggian antartitik daripada dinamika waktu (diuji pada Bab 7). Karena data mencakup seluruh titik dan seluruh bulan, simpangan baku di atas memadukan variasi musiman, antartahun, dan antarlokasi sehingga perlu diuraikan melalui visualisasi pada bab berikut.\n\n",
  tolower(var_info$nama[var_info$v == v_cv_max]), fmt(max(cv_ok$cv), 1),
  tolower(var_info$nama[var_info$v == v_cv_min]), fmt(min(cv_ok$cv), 1)))


p_hist <- ggplot(iklim_long, aes(x = nilai)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#9CC5E3", colour = "white") +
  geom_density(colour = "#D55E00", linewidth = 0.8) +
  facet_wrap(~ variabel, scales = "free", ncol = 3, labeller = as_labeller(lab_var, label_wrap_gen(24))) +
  labs(title = "Distribusi nilai bulanan variabel iklim Pulau Jawa",
       subtitle = "Histogram (kepadatan) dan kurva densitas; titik daratan, 2015-2025",
       x = "Nilai (satuan pada judul panel)", y = "Kepadatan", caption = sumber)
tampil(p_hist, "05_histogram_densitas", 10, 6)

miring <- tabel_desk %>% dplyr::filter(abs(kemencengan) >= 0.5)
sim <- tabel_desk %>% dplyr::filter(abs(kemencengan) < 0.5)
nm <- function(vv) paste(tolower(var_info$nama[match(vv, var_info$v)]), collapse = ", ")
kal_miring <- if (nrow(miring) > 0) {
  vmax <- miring$variabel[which.max(abs(miring$kemencengan))]
  paste0("distribusi ", nm(miring$variabel), " tidak simetris (|kemencengan| ≥ 0,5), dengan kemencengan terbesar pada ",
         tolower(var_info$nama[var_info$v == vmax]), " (", fmt(miring$kemencengan[miring$variabel == vmax], 2), ")")
} else "seluruh variabel berdistribusi relatif simetris"
kal_sim <- if (nrow(sim) > 0) paste0(", sedangkan ", nm(sim$variabel), " relatif simetris") else ""
kal_hist <- paste0(kal_miring, kal_sim)

p_violin <- ggplot(iklim_long, aes(x = musim, y = nilai, fill = musim)) +
  geom_violin(alpha = 0.7, colour = "grey30") +
  geom_boxplot(width = 0.12, outlier.shape = NA, fill = "white") +
  scale_fill_manual(values = c("Musim hujan" = "#56B4E9", "Musim kemarau" = "#E69F00"), guide = "none") +
  facet_wrap(~ variabel, scales = "free_y", ncol = 3, labeller = as_labeller(lab_var, label_wrap_gen(24))) +
  labs(title = "Perbedaan sebaran variabel iklim antara musim hujan dan kemarau",
       subtitle = "Boxplot kecil di dalam violin menunjukkan median dan kuartil", x = NULL, y = "Nilai", caption = sumber)
tampil(p_violin, "06_violin_musim", 10, 6)

beda_musim <- iklim_long %>%
  dplyr::group_by(variabel, musim) %>%
  dplyr::summarise(med = median(nilai), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = musim, values_from = med) %>%
  dplyr::mutate(selisih = `Musim hujan` - `Musim kemarau`,
                selisih_rel = selisih / abs(`Musim kemarau`) * 100)
v_bm <- as.character(beda_musim$variabel[which.max(abs(beda_musim$selisih_rel))])
bm <- beda_musim[as.character(beda_musim$variabel) == v_bm, ]
bm_t <- beda_musim[beda_musim$variabel == "T2M", ]


p_ts <- ggplot(reg_bulanan, aes(x = tanggal, y = nilai)) +
  geom_line(colour = "#0072B2", linewidth = 0.5) +
  geom_smooth(method = "loess", span = 0.3, se = FALSE, colour = "#D55E00", linewidth = 0.7) +
  facet_wrap(~ variabel, scales = "free_y", ncol = 2, labeller = as_labeller(lab_var)) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(title = "Perubahan bulanan variabel iklim, rata-rata titik daratan Pulau Jawa",
       subtitle = "Garis biru: nilai bulanan; garis oranye: pemulus LOESS", x = "Waktu", y = "Nilai", caption = sumber)
tampil(p_ts, "07_deret_waktu_bulanan", 10, 7)

klim_reg <- reg_bulanan %>%
  dplyr::group_by(variabel, bulan) %>% dplyr::summarise(k = mean(nilai), .groups = "drop") %>%
  dplyr::group_by(variabel) %>%
  dplyr::summarise(bulan_max = bln_lab[bulan[which.max(k)]], bulan_min = bln_lab[bulan[which.min(k)]],
                   k_max = max(k), k_min = min(k), amplitudo = max(k) - min(k), .groups = "drop")
ak <- function(v) klim_reg[klim_reg$variabel == v, ]
sd_antartahun <- function(v) sd(reg_tahunan$nilai[reg_tahunan$variabel == v])

p_tahun <- ggplot(reg_tahunan, aes(x = tahun, y = nilai)) +
  geom_line(colour = "grey40") + geom_point(size = 2, colour = "#0072B2") +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", colour = "#D55E00", linewidth = 0.6) +
  facet_wrap(~ variabel, scales = "free_y", ncol = 2, labeller = as_labeller(lab_tahun)) +
  scale_x_continuous(breaks = 2015:2025) +
  labs(title = "Perubahan nilai tahunan variabel iklim Pulau Jawa",
       subtitle = "Garis putus-putus: garis tren linear sebagai ilustrasi (uji tren formal pada Subbab 6.2)",
       x = "Tahun", y = "Nilai tahunan", caption = sumber) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
tampil(p_tahun, "08_nilai_tahunan", 10, 7)

yr <- function(v, f) { d <- reg_tahunan[reg_tahunan$variabel == v, ]; d[f(d$nilai), ] }
t_min <- yr("T2M", which.min); t_max <- yr("T2M", which.max)
c_min <- yr("CH", which.min); c_max <- yr("CH", which.max)
oni_tahunan <- oni %>% dplyr::group_by(tahun) %>% dplyr::summarise(oni = mean(oni), .groups = "drop")
oni_th <- function(y) oni_tahunan$oni[oni_tahunan$tahun == y]

pola_bln <- reg_bulanan %>%
  dplyr::group_by(variabel, bulan) %>%
  dplyr::summarise(rerata = mean(nilai), minimum = min(nilai), maksimum = max(nilai), .groups = "drop")
p_musiman <- ggplot(pola_bln, aes(x = bulan, y = rerata)) +
  geom_ribbon(aes(ymin = minimum, ymax = maksimum), fill = "#9CC5E3", alpha = 0.5) +
  geom_line(colour = "#0072B2", linewidth = 0.9) + geom_point(colour = "#0072B2") +
  facet_wrap(~ variabel, scales = "free_y", ncol = 2, labeller = as_labeller(lab_var)) +
  scale_x_continuous(breaks = 1:12, labels = bln_lab) +
  labs(title = "Pola musiman variabel iklim Pulau Jawa",
       subtitle = "Garis: rerata 2015-2025; pita: rentang minimum-maksimum antartahun", x = "Bulan", y = "Nilai", caption = sumber)
tampil(p_musiman, "09_pola_musiman", 10, 7)

lebar_pita <- pola_bln %>% dplyr::group_by(variabel) %>%
  dplyr::summarise(lebar = mean(maksimum - minimum), bln_lebar = bln_lab[bulan[which.max(maksimum - minimum)]], .groups = "drop")
lp <- function(v) lebar_pita[lebar_pita$variabel == v, ]

d_ch <- reg_bulanan %>% dplyr::filter(variabel == "CH")
p_heat_ch <- ggplot(d_ch, aes(x = factor(bulan, 1:12, bln_lab), y = factor(tahun), fill = anom_pct)) +
  geom_tile(colour = "white") +
  scale_fill_gradient2(low = "#B35806", mid = "white", high = "#2166AC", midpoint = 0, name = "Anomali (%)") +
  labs(title = "Anomali curah hujan bulanan regional Pulau Jawa",
       subtitle = "Biru: lebih basah dari klimatologi bulan yang sama; cokelat: lebih kering", x = "Bulan", y = "Tahun", caption = sumber) +
  theme(legend.key.width = grid::unit(1.5, "cm"))
tampil(p_heat_ch, "10_heatmap_anomali_ch", 9, 4.8)

d_neg <- d_ch[which.min(d_ch$anom_pct), ]; d_pos <- d_ch[which.max(d_ch$anom_pct), ]


tab_prov <- titik_clim %>%
  dplyr::group_by(provinsi, .drop = TRUE) %>%
  dplyr::summarise(`Jumlah titik` = dplyr::n(), dplyr::across(dplyr::all_of(vars), mean), .groups = "drop")
tab(tab_prov, "Rerata klimatologi 2015-2025 per provinsi (rerata titik grid daratan; curah hujan dalam mm/tahun)", digits = 2)

p_prov <- ggplot(titik_tahunan %>% dplyr::filter(!is.na(provinsi)), aes(x = provinsi, y = nilai, fill = provinsi)) +
  geom_boxplot(outlier.size = 0.7, alpha = 0.85) +
  scale_fill_manual(values = pal_prov, guide = "none") +
  facet_wrap(~ variabel, scales = "free_y", ncol = 2, labeller = as_labeller(lab_tahun)) +
  labs(title = "Perbandingan kondisi iklim antarprovinsi di Pulau Jawa",
       subtitle = "Setiap pengamatan = nilai tahunan satu titik grid; DKI Jakarta tidak memiliki titik grid di daratan",
       x = NULL, y = "Nilai tahunan", caption = sumber) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
tampil(p_prov, "11_boxplot_provinsi", 10, 7)

pv <- function(v, f) { d <- tab_prov; d[f(d[[v]]), ] }
tp <- pv("T2M", which.max); tr <- pv("T2M", which.min)
cp <- pv("CH", which.max); cr <- pv("CH", which.min)

reg_periode <- reg_tahunan %>%
  dplyr::mutate(periode = cut(tahun, breaks = c(2014, 2018, 2022, 2025), labels = c("2015-2018", "2019-2022", "2023-2025")))
p_periode <- ggplot(reg_periode, aes(x = periode, y = nilai)) +
  geom_boxplot(fill = "#E3D5F0", outlier.shape = NA) +
  geom_jitter(width = 0.08, size = 2, colour = "#0072B2") +
  facet_wrap(~ variabel, scales = "free_y", ncol = 2, labeller = as_labeller(lab_tahun)) +
  labs(title = "Karakteristik iklim regional antarperiode", subtitle = "Setiap titik = nilai tahunan regional (4, 4, dan 3 tahun per periode)",
       x = "Periode", y = "Nilai tahunan", caption = sumber)
tampil(p_periode, "12_periode", 10, 7)
tab_periode <- reg_periode %>%
  dplyr::group_by(variabel, periode) %>% dplyr::summarise(rerata = mean(nilai), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = periode, values_from = rerata) %>%
  dplyr::mutate(`Selisih 2023-2025 vs 2015-2018` = `2023-2025` - `2015-2018`,
                variabel = lab_tahun[as.character(variabel)])
tab(tab_periode, "Rerata tahunan regional menurut periode", digits = 2)

sp <- function(v) { d <- reg_periode %>% dplyr::filter(variabel == v) %>% dplyr::group_by(periode) %>% dplyr::summarise(m = mean(nilai), .groups = "drop"); d$m }
st <- sp("T2M"); sc <- sp("CH")


anom_wide <- reg_bulanan %>%
  dplyr::select(tanggal, variabel, anom) %>%
  tidyr::pivot_wider(names_from = variabel, values_from = anom) %>%
  dplyr::left_join(oni[, c("tanggal", "oni")], by = "tanggal") %>%
  dplyr::rename(ONI = oni)

r_spasial  <- cor(titik_clim[vars], method = "spearman")
r_temporal <- cor(anom_wide[c(vars, "ONI")], method = "spearman")

lng <- function(r, nama) {
  as.data.frame(as.table(r)) %>% setNames(c("x", "y", "rho")) %>% dplyr::mutate(matriks = nama)
}
d_kor <- dplyr::bind_rows(
  lng(r_spasial, "Spasial: klimatologi titik grid (n = 34)"),
  lng(r_temporal, "Temporal: anomali bulanan regional (n = 132)")) %>%
  dplyr::mutate(x = factor(x, levels = c(vars, "ONI")), y = factor(y, levels = rev(c(vars, "ONI"))))

pasangan <- function(r) {
  idx <- which(upper.tri(r), arr.ind = TRUE)
  tibble::tibble(a = rownames(r)[idx[, 1]], b = colnames(r)[idx[, 2]], rho = r[idx]) %>%
    dplyr::arrange(dplyr::desc(abs(rho)))
}
pas_sp <- pasangan(r_spasial); pas_tm <- pasangan(r_temporal[vars, vars])
oni_tm <- tibble::tibble(variabel = vars, rho_oni = r_temporal[vars, "ONI"])

p_kor <- ggplot(d_kor, aes(x = x, y = y, fill = rho)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", rho)), size = 3) +
  scale_fill_gradient2(low = "#0072B2", mid = "white", high = "#D55E00", limits = c(-1, 1), name = "Spearman ρ") +
  facet_wrap(~ matriks) + coord_equal() +
  labs(title = "Korelasi antarvariabel iklim", subtitle = "Kiri: antarlokasi; kanan: antarwaktu (anomali) dan ONI",
       x = NULL, y = NULL, caption = sumber) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.key.width = grid::unit(1.5, "cm"))
tampil(p_kor, "13_heatmap_korelasi", 11, 5.2)

nmv <- function(k) tolower(var_info$nama[match(k, var_info$v)])
rho_oni <- function(v) oni_tm$rho_oni[oni_tm$variabel == v]

p_sc1 <- ggplot(titik_clim, aes(x = PS, y = T2M)) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30", fill = "grey85", linewidth = 0.6) +
  geom_point(aes(colour = provinsi), size = 2.6) +
  scale_colour_manual(values = pal_prov, name = "Provinsi") +
  labs(title = "Suhu udara rata-rata menurun seiring penurunan tekanan permukaan (proksi ketinggian)",
       x = "Tekanan permukaan rata-rata (kPa)", y = "Suhu udara rata-rata (°C)", caption = sumber)
p_sc2 <- ggplot(titik_clim, aes(x = CH, y = SW)) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30", fill = "grey85", linewidth = 0.6) +
  geom_point(aes(colour = provinsi), size = 2.6) +
  scale_colour_manual(values = pal_prov, name = "Provinsi") +
  labs(title = "Radiasi matahari dan curah hujan tahunan antartitik grid",
       subtitle = "Radiasi bersifat per sel 1°×1° sehingga beberapa titik bernilai sama",
       x = "Curah hujan rata-rata (mm/tahun)", y = "Radiasi gelombang pendek (MJ/m²/hari)", caption = sumber)
tampil(p_sc1, "14_scatter_T2M_PS", 8, 4.6)
tampil(p_sc2, "15_scatter_SW_CH", 8, 4.6)

rs1 <- cor(titik_clim$PS, titik_clim$T2M, method = "spearman")
b1 <- coef(lm(T2M ~ PS, data = titik_clim))[2]
rs2 <- cor(titik_clim$CH, titik_clim$SW, method = "spearman")

d_oni <- oni %>% dplyr::transmute(tanggal, nilai = oni, fase, panel = "ONI (°C), batas ±0,5 °C")
d_chp <- reg_bulanan %>% dplyr::filter(variabel == "CH") %>%
  dplyr::transmute(tanggal, nilai = anom_pct, panel = "Anomali curah hujan regional (%)")
p_oni_ts <- ggplot() +
  geom_col(data = d_oni, aes(x = tanggal, y = nilai, fill = fase), width = 25) +
  geom_hline(data = tibble::tibble(panel = "ONI (°C), batas ±0,5 °C", y = c(-0.5, 0.5)), aes(yintercept = y), linetype = "dashed", colour = "grey30") +
  geom_line(data = d_chp, aes(x = tanggal, y = nilai), colour = "#0072B2", linewidth = 0.6) +
  geom_hline(data = tibble::tibble(panel = "Anomali curah hujan regional (%)", y = 0), aes(yintercept = y), colour = "grey50") +
  facet_grid(panel ~ ., scales = "free_y") +
  scale_fill_manual(values = pal_fase, name = "Fase ENSO") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "Fase ENSO dan anomali curah hujan Pulau Jawa, 2015-2025",
       subtitle = "ONI dipetakan ke bulan tengah musim tiga bulanan", x = "Waktu", y = NULL, caption = sumber)
tampil(p_oni_ts, "16_oni_vs_curah_hujan", 10, 6)

d_sc_oni <- reg_bulanan %>% dplyr::filter(variabel == "CH")
p_oni_sc <- ggplot(d_sc_oni, aes(x = oni, y = anom_pct)) +
  geom_hline(yintercept = 0, colour = "grey60") + geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(aes(colour = fase), size = 2, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, colour = "black", linewidth = 0.6) +
  scale_colour_manual(values = pal_fase, name = "Fase ENSO") +
  labs(title = "ONI dan anomali curah hujan regional (lag 0)",
       subtitle = "Setiap titik = satu bulan; titik berdekatan waktu tidak independen",
       x = "ONI (°C)", y = "Anomali curah hujan (%)", caption = sumber)
tampil(p_oni_sc, "17_scatter_oni_ch", 8, 4.8)

ch_fase <- d_sc_oni %>% dplyr::group_by(fase) %>% dplyr::summarise(m = mean(anom_pct), .groups = "drop")
mf <- function(f) ch_fase$m[ch_fase$fase == f]


moran_I <- function(x, koord, nsim = 999) {

  rad <- pi / 180
  lon <- koord[, 1] * rad; lat <- koord[, 2] * rad
  xyz <- cbind(cos(lat) * cos(lon), cos(lat) * sin(lon), sin(lat))
  chord <- as.matrix(dist(xyz))
  D <- 2 * 6371 * asin(pmin(chord / 2, 1))
  W <- 1 / D; diag(W) <- 0
  if (any(!is.finite(rowSums(W))) || any(rowSums(W) <= 0)) stop("Matriks bobot Moran tidak valid.", call. = FALSE)
  W <- W / rowSums(W)
  hitung <- function(z) (length(z) / sum(W)) * sum(W * outer(z, z)) / sum(z^2)
  z <- x - mean(x); I_obs <- hitung(z)
  sims <- replicate(nsim, hitung(sample(z)))
  EI <- -1 / (length(x) - 1)
  tibble::tibble(I = I_obs, E_I = EI,
                 p = (sum(abs(sims - EI) >= abs(I_obs - EI)) + 1) / (nsim + 1))
}
koord_titik <- as.matrix(titik_clim[c("lon", "lat")])
tab_moran <- purrr::map_dfr(vars, function(v) dplyr::bind_cols(tibble::tibble(Variabel = v), moran_I(titik_clim[[v]], koord_titik))) %>%
  dplyr::mutate(p_holm = p.adjust(p, method = "holm"))
tab_moran$Kesimpulan <- ifelse(tab_moran$p_holm < 0.05 & tab_moran$I > 0 & tab_moran$I > tab_moran$E_I, "Mengelompok (autokorelasi positif)",
                        ifelse(tab_moran$p_holm < 0.05 & tab_moran$I < 0 & tab_moran$I < tab_moran$E_I, "Menyebar (autokorelasi negatif)", "Tidak signifikan setelah koreksi Holm"))
tab(dplyr::mutate(tab_moran, Variabel = lab_var[Variabel]), "Indeks Moran's I klimatologi titik grid (n = 34); p Holm dikoreksi untuk enam variabel", digits = 3)

prov_lab <- suppressWarnings(suppressMessages(sf::st_point_on_surface(prov_jawa)))

peta_var <- function(v) {
  d <- titik_clim %>% dplyr::mutate(nilai = .data[[v]]) %>%
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  p <- ggplot() +
    geom_sf(data = prov_jawa, fill = "grey95", colour = "grey40", linewidth = 0.25) +
    geom_sf(data = d, aes(colour = nilai), shape = 15, size = 4.2) +
    geom_sf_text(data = prov_lab, aes(label = provinsi), size = 2.5, colour = "grey25", fontface = "italic") +
    scale_colour_viridis_c(option = "C", name = lab_tahun[v]) +
    coord_sf(xlim = c(105, 114.8), ylim = c(-8.9, -5.7)) +
    labs(title = paste0("Rata-rata ", tolower(var_info$nama[var_info$v == v]), ", 2015-2025"),
         subtitle = "Kotak = titik grid MERRA-2 pada daratan Jawa", x = "Bujur", y = "Lintang", caption = sumber) +
    guides(colour = guide_colourbar(barwidth = 14, title.position = "top"))
  tampil(p, paste0("peta_", v), 10, 3.9)
}

narasi_peta <- function(v) {
  d <- titik_clim; vi <- var_info[var_info$v == v, ]
  pm <- d %>% dplyr::group_by(provinsi) %>% dplyr::summarise(m = mean(.data[[v]]), .groups = "drop")
  hi <- pm[which.max(pm$m), ]; lo <- pm[which.min(pm$m), ]
  ih <- which.max(d[[v]]); il <- which.min(d[[v]])
  mo <- tab_moran[tab_moran$Variabel == v, ]
  pola <- ifelse(mo$p_holm >= 0.05, "tidak menunjukkan autokorelasi spasial yang signifikan setelah koreksi Holm",
                 ifelse(grepl("Mengelompok", mo$Kesimpulan), "mengelompok secara spasial (titik berdekatan bernilai mirip)", "menyebar"))
  sat <- ifelse(v == "CH", "mm/tahun", vi$satuan)
  paste0("Rerata provinsi tertinggi terdapat di ", hi$provinsi, " (", fmt(hi$m), " ", sat, ") dan terendah di ", lo$provinsi,
         " (", fmt(lo$m), " ", sat, "). Antartitik, nilai berkisar dari ", fmt(d[[v]][il]), " (titik ", d$id_titik[il], ", ", d$provinsi[il],
         ") hingga ", fmt(d[[v]][ih]), " ", sat, " (titik ", d$id_titik[ih], ", ", d$provinsi[ih], "), sehingga rentang spasial mencapai ",
         fmt(d[[v]][ih] - d[[v]][il]), " ", sat, ". Indeks Moran sebesar ", fmt(mo$I, 3), " (p Holm ", ifelse(mo$p_holm < 0.001, "< 0,001", paste0("= ", fmt(mo$p_holm, 3))),
         ") menunjukkan bahwa sebaran nilai ", pola, ".")
}

peta_var("T2M")

peta_var("RH2M")

peta_var("CH")

peta_var("WS2M")

peta_var("PS")

sw_cell_clim <- sw_sel %>%
  dplyr::group_by(lat_sel, lon_sel) %>% dplyr::summarise(SW = mean(SW), .groups = "drop")
p_peta_sw <- ggplot() +
  geom_tile(data = sw_cell_clim, aes(x = lon_sel, y = lat_sel, fill = SW), width = 1, height = 1, colour = "white", alpha = 0.95) +
  geom_sf(data = prov_jawa, fill = NA, colour = "grey15", linewidth = 0.3) +
  geom_sf_text(data = prov_lab, aes(label = provinsi), size = 2.5, colour = "grey10", fontface = "italic") +
  scale_fill_viridis_c(option = "C", name = lab_var["SW"]) +
  coord_sf(xlim = c(105, 114.8), ylim = c(-8.9, -5.7)) +
  labs(title = "Rata-rata radiasi gelombang pendek ke permukaan, 2015-2025",
       subtitle = "Sel CERES 1°×1°; sel yang menutupi laut tetap ditampilkan", x = "Bujur", y = "Lintang", caption = sumber) +
  guides(fill = guide_colourbar(barwidth = 14, title.position = "top"))
tampil(p_peta_sw, "peta_SW", 10, 3.9)

sw_hi <- sw_cell_clim[which.max(sw_cell_clim$SW), ]; sw_lo <- sw_cell_clim[which.min(sw_cell_clim$SW), ]
sw_prov <- titik_clim %>% dplyr::group_by(provinsi) %>% dplyr::summarise(m = mean(SW), .groups = "drop")


metode <- tibble::tribble(
  ~Analisis, ~`Unit analisis`, ~`Alasan pemilihan`, ~`Asumsi/keterbatasan utama`,
  "Uji tren Mann-Kendall dan Sen's slope", "Seri tahunan regional (n = 11) dan per provinsi",
  "Nonparametrik, tahan terhadap nilai ekstrem dan tidak mensyaratkan kenormalan", "Daya uji rendah pada n = 11; autokorelasi serial dan pengaruh ENSO dapat menyesatkan",
  "Korelasi lag dan perbandingan fase ENSO", "Anomali bulanan regional (n = 132)",
  "Menjawab keterkaitan iklim-ENSO dengan memperhitungkan sifat ONI sebagai rerata bergulir tiga bulan", "ONI dan anomali iklim persisten; ukuran sampel efektif lebih kecil dari 132",
  "Regresi linear berganda", "Klimatologi titik grid (n = 34)",
  "Mengkuantifikasi hubungan suhu dengan variabel iklim lain antarlokasi; model asosiatif", "Autokorelasi spasial residual; multikolinearitas; n kecil",
  "PCA", "Klimatologi titik grid (n = 34)",
  "Meringkas struktur hubungan enam variabel yang berskala berbeda", "Memerlukan standardisasi; radiasi hanya beresolusi 1°",
  "Klastering (k-means, validasi Ward)", "Klimatologi titik grid (n = 34)",
  "Mengelompokkan karakteristik iklim wilayah secara objektif tanpa label", "Bergantung pada pemilihan k; titik berdekatan cenderung sekelompok",
  "Uji Kruskal-Wallis antarprovinsi", "Klimatologi titik grid (n = 34)",
  "Menguji perbedaan antarwilayah tanpa asumsi kenormalan", "Banten (n = 2) dan DI Yogyakarta (n = 1) berukuran sangat kecil; dependensi spasial"
)
tab(metode, "Ringkasan metode analisis lanjutan, alasan, dan keterbatasannya", align = "llll")


mk_sen <- function(y, t) {
  ok <- is.finite(y); y <- y[ok]; t <- t[ok]
  ct <- suppressWarnings(cor.test(t, y, method = "kendall"))
  idx <- utils::combn(length(y), 2)
  sl <- (y[idx[2, ]] - y[idx[1, ]]) / (t[idx[2, ]] - t[idx[1, ]])
  tibble::tibble(n = length(y), tau = unname(ct$estimate), p = ct$p.value, sen = median(sl),
                 rerata = mean(y), r1 = stats::acf(y, plot = FALSE, lag.max = 1)$acf[2])
}
beri_arah <- function(p, s) ifelse(p < 0.05 & s > 0, "Naik signifikan", ifelse(p < 0.05 & s < 0, "Turun signifikan", "Tidak signifikan"))

tren_reg <- reg_tahunan %>%
  dplyr::group_by(variabel) %>%
  dplyr::group_modify(~ mk_sen(.x$nilai, .x$tahun)) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(sen_dekade = sen * 10, persen_dekade = sen_dekade / rerata * 100,
                p_holm = p.adjust(p, "holm"), kesimpulan = beri_arah(p_holm, sen))

tab(tren_reg %>% dplyr::transmute(Variabel = lab_tahun[as.character(variabel)], n, `τ Kendall` = tau, `p-value` = p,
                                  `p Holm` = p_holm, `Sen's slope (per tahun)` = sen, `Per dekade` = sen_dekade,
                                  `Per dekade (% rerata)` = persen_dekade, `Autokorelasi lag-1 seri` = r1, Kesimpulan = kesimpulan),
    "Hasil uji Mann-Kendall dan Sen's slope pada seri tahunan regional, 2015-2025", digits = 3)

tren_prov <- prov_tahunan %>%
  dplyr::group_by(provinsi, variabel) %>%
  dplyr::group_modify(~ mk_sen(.x$nilai, .x$tahun)) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(p_holm = p.adjust(p, "holm"), kesimpulan = beri_arah(p_holm, sen),
                bintang = ifelse(p_holm < 0.05, "*", ""))

p_tren <- ggplot(tren_prov, aes(x = variabel, y = provinsi, fill = tau)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = paste0(sprintf("%.2f", tau), bintang)), size = 3.2) +
  scale_fill_gradient2(low = "#0072B2", mid = "white", high = "#D55E00", limits = c(-1, 1), name = "τ Kendall") +
  scale_x_discrete(labels = c(T2M = "Suhu", RH2M = "Kelembapan", CH = "Curah hujan", WS2M = "Angin", PS = "Tekanan", SW = "Radiasi")) +
  labs(title = "Tren tahunan variabel iklim per provinsi, 2015-2025",
       subtitle = "Tanda * menandakan p < 0,05 setelah koreksi Holm", x = NULL, y = NULL, caption = sumber) +
  theme(legend.key.width = grid::unit(1.5, "cm"))
tampil(p_tren, "24_heatmap_tren", 9, 4.6)

for (i in seq_len(nrow(tren_reg))) {
  r <- tren_reg[i, ]; vi <- var_info[var_info$v == as.character(r$variabel), ]
  sat <- ifelse(vi$v == "CH", "mm/tahun", vi$satuan)
  cat(sprintf("- **%s**: τ = %s, p mentah = %s, Sen's slope = %s %s per tahun (%s per dekade, %s%% dari rerata). Kesimpulan pada α = 5%%: **%s**.\n",
              vi$nama, fmt(r$tau, 2), fmt(r$p, 3), fmt(r$sen, 3), sat, fmt(r$sen_dekade, 2), fmt(r$persen_dekade, 1), tolower(r$kesimpulan)))
}
n_sig_raw <- sum(tren_reg$p < 0.05); n_sig <- sum(tren_reg$p_holm < 0.05)
n_sig_prov_raw <- sum(tren_prov$p < 0.05); n_sig_prov <- sum(tren_prov$p_holm < 0.05); n_uji_prov <- nrow(tren_prov)
cat(sprintf("\nPada tingkat regional, %d dari 6 variabel signifikan setelah koreksi Holm (%d sebelum koreksi). Pada tingkat provinsi, %d dari %d uji (provinsi × variabel) signifikan setelah koreksi Holm (%d sebelum koreksi). %s Hasil ini perlu dibaca dengan tiga catatan: (1) hanya 11 pengamatan tahunan sehingga daya uji rendah dan tren yang kecil sulit terdeteksi; (2) rentang 2015-2025 memuat dua kejadian *El Nino* kuat (2015 dan 2023) sehingga kemiringan sangat dipengaruhi oleh tahun awal dan akhir, bukan semata tren jangka panjang; dan (3) estimasi Sen's slope bersifat deskriptif dan tidak menyiratkan penyebab perubahan. Provinsi bertitik sedikit (DI Yogyakarta, Banten) memiliki ketidakpastian yang lebih besar.\n\n",
            n_sig, n_sig_raw, n_sig_prov, n_uji_prov, n_sig_prov_raw,
            ifelse(n_sig == 0, "Dengan demikian tidak ditemukan bukti tren monotonik yang kuat pada periode ini.",
                   paste0("Variabel bertren signifikan: ", paste(tolower(var_info$nama[match(as.character(tren_reg$variabel[tren_reg$p_holm < 0.05]), var_info$v)]), collapse = ", "), "."))))


reg_resp <- reg_bulanan %>%
  dplyr::mutate(respon = ifelse(variabel == "CH", anom_pct, anom))
lab_anom <- c(T2M = "Anomali suhu (°C)", RH2M = "Anomali kelembapan (%)", CH = "Anomali curah hujan (%)",
              WS2M = "Anomali angin (m/s)", PS = "Anomali tekanan (kPa)", SW = "Anomali radiasi (MJ/m\u00B2/hari)")

n_eff <- function(x, y) {

  n <- length(x)
  rx <- stats::acf(rank(x, ties.method = "average"), plot = FALSE, lag.max = 1)$acf[2]
  ry <- stats::acf(rank(y, ties.method = "average"), plot = FALSE, lag.max = 1)$acf[2]
  produk <- rx * ry
  penyebut <- 1 + produk
  ne <- if (!is.finite(penyebut) || penyebut <= 0) n else n * (1 - produk) / penyebut
  max(2, min(n, ne))
}
korelasi_lag <- function(v, L) {
  d <- reg_resp %>% dplyr::filter(variabel == v) %>% dplyr::arrange(tanggal)
  n <- nrow(d); yy <- d$respon[(L + 1):n]; xx <- d$oni[1:(n - L)]
  rho <- cor(xx, yy, method = "spearman"); ne <- n_eff(xx, yy)
  penyebut <- max(1 - rho^2, .Machine$double.eps)
  p_adj <- if (ne > 2) 2 * pt(-abs(rho * sqrt((ne - 2) / penyebut)), ne - 2) else NA_real_
  tibble::tibble(variabel = v, lag = L, n = length(xx), rho = rho, n_eff = ne,
                 p_naif = suppressWarnings(cor.test(xx, yy, method = "spearman", exact = FALSE)$p.value), p_adj = p_adj)
}
enso_lag <- purrr::map_dfr(vars, function(v) purrr::map_dfr(0:6, function(L) korelasi_lag(v, L))) %>%
  dplyr::mutate(p_holm = p.adjust(p_adj, method = "holm"))
enso_best <- enso_lag %>%
  dplyr::group_by(variabel) %>% dplyr::slice_max(abs(rho), n = 1, with_ties = FALSE) %>% dplyr::ungroup()
enso_l0 <- enso_lag %>% dplyr::filter(lag == 0)
tab(enso_best %>% dplyr::transmute(Variabel = lab_var[variabel], `Lag terbaik (bulan)` = lag, n, `Spearman ρ` = rho,
                                   `n efektif` = n_eff, `p naif` = p_naif, `p ukuran sampel efektif` = p_adj, `p Holm (42 uji)` = p_holm),
    "Korelasi Spearman anomali iklim regional dengan ONI pada lag dengan |ρ| terbesar", digits = 3)

p_lag <- ggplot(enso_lag %>% dplyr::mutate(signif = p_holm < 0.05),
                aes(x = lag, y = rho, colour = factor(variabel, levels = vars, labels = var_info$nama))) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.7) + geom_point(aes(shape = signif), size = 2.6) +
  scale_shape_manual(values = c("FALSE" = 1, "TRUE" = 16), labels = c("p Holm ≥ 0,05", "p Holm < 0,05"), name = NULL) +
  scale_colour_brewer(palette = "Dark2", name = NULL) +
  scale_x_continuous(breaks = 0:6) +
  labs(title = "Korelasi Spearman anomali iklim regional dengan ONI menurut lag",
       subtitle = "ONI mendahului iklim sebanyak 'lag' bulan; titik terisi: signifikan setelah koreksi Holm",
       x = "Lag ONI (bulan)", y = "Korelasi Spearman (ρ)", caption = sumber) +
  guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2))
tampil(p_lag, "25_korelasi_lag_oni", 9, 4.8)

for (i in seq_len(nrow(enso_best))) {
  b <- enso_best[i, ]; v <- as.character(b$variabel); l0 <- enso_l0[enso_l0$variabel == v, ]
  cat(sprintf("- **%s**: korelasi pada lag 0 sebesar ρ = %s (p efektif = %s); korelasi terkuat terjadi pada lag %d bulan dengan ρ = %s (n efektif ≈ %s; p Holm = %s).\n",
              var_info$nama[var_info$v == v], fmt(l0$rho, 2), fmt(l0$p_adj, 3), b$lag, fmt(b$rho, 2), fmt(b$n_eff, 0), fmt(b$p_holm, 3)))
}
v_kuat <- as.character(enso_best$variabel[which.max(abs(enso_best$rho))]); bk <- enso_best[enso_best$variabel == v_kuat, ]
n_sig_enso <- sum(enso_best$p_holm < 0.05, na.rm = TRUE)
cat(sprintf("\nKeterkaitan terkuat dengan ONI terdapat pada **%s** (ρ = %s pada lag %d bulan), %s. Secara keseluruhan %d dari 6 variabel memiliki korelasi signifikan (p Holm < 0,05) pada lag terbaiknya. Tanda negatif untuk curah hujan berarti ONI yang lebih tinggi (*El Nino*) berasosiasi dengan curah hujan di bawah normal, dan sebaliknya. P-value korelasi terlebih dahulu dihitung dengan pendekatan ukuran sampel efektif berbasis autokorelasi peringkat, lalu dikoreksi dengan Holm secara global untuk seluruh 42 kombinasi variabel dan lag. Pendekatan ukuran sampel efektif ini tetap merupakan pendekatan, bukan pengganti model deret waktu yang eksplisit; hasil dibaca bersama bentuk keseluruhan kurva pada Gambar 25. Korelasi merupakan ukuran asosiasi; ENSO bukan satu-satunya faktor yang memengaruhi iklim Jawa (misalnya Indian Ocean Dipole dan monsun), yang tidak dimodelkan di sini.\n\n",
            tolower(var_info$nama[var_info$v == v_kuat]), fmt(bk$rho, 2), bk$lag,
            ifelse(is.na(bk$p_holm), "", ifelse(bk$p_holm < 0.05, "signifikan setelah penyesuaian ukuran sampel efektif dan koreksi Holm", "namun tidak signifikan setelah penyesuaian ukuran sampel efektif dan koreksi Holm")),
            n_sig_enso))


kw_fase <- purrr::map_dfr(vars, function(v) {
  d <- reg_resp %>% dplyr::filter(variabel == v)
  d$fase <- droplevels(d$fase)
  kt <- kruskal.test(d$respon ~ d$fase); k <- nlevels(d$fase); n <- nrow(d)
  tibble::tibble(variabel = v, H = unname(kt$statistic), df = unname(kt$parameter), p = kt$p.value,
                 epsilon2 = max(0, (unname(kt$statistic) - k + 1) / (n - k)),
                 `Rerata La Nina` = mean(d$respon[d$fase == "La Nina"]),
                 `Rerata Netral` = mean(d$respon[d$fase == "Netral"]),
                 `Rerata El Nino` = mean(d$respon[d$fase == "El Nino"]))
}) %>% dplyr::mutate(p_holm = p.adjust(p, "holm"))
tab(kw_fase %>% dplyr::transmute(Variabel = lab_anom[variabel], H, df, `p-value` = p, `p Holm` = p_holm, `ε²` = epsilon2,
                                 `Rerata La Nina`, `Rerata Netral`, `Rerata El Nino`),
    "Uji Kruskal-Wallis anomali iklim regional menurut fase ENSO (lag 0)", digits = 3)

p_fase <- ggplot(reg_resp, aes(x = fase, y = respon, fill = fase)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_boxplot(outlier.size = 0.8, alpha = 0.85) +
  scale_fill_manual(values = pal_fase, guide = "none") +
  facet_wrap(~ variabel, scales = "free_y", ncol = 3, labeller = as_labeller(lab_anom)) +
  labs(title = "Anomali variabel iklim Pulau Jawa menurut fase ENSO",
       subtitle = "Episode ditetapkan bila ambang ONI ±0,5 °C bertahan ≥5 musim tiga-bulanan berturut-turut", x = NULL, y = "Anomali", caption = sumber)
tampil(p_fase, "26_anomali_fase_enso", 10, 6.5)

kc <- kw_fase[kw_fase$variabel == "CH", ]; kt2 <- kw_fase[kw_fase$variabel == "T2M", ]
v_eps <- kw_fase$variabel[which.max(kw_fase$epsilon2)]


musim_cor <- reg_resp %>%
  dplyr::group_by(variabel, musim_met) %>%
  dplyr::summarise(n = dplyr::n(), rho = cor(oni, respon, method = "spearman"),
                   p = suppressWarnings(cor.test(oni, respon, method = "spearman", exact = FALSE)$p.value), .groups = "drop") %>%
  dplyr::mutate(p_holm = p.adjust(p, "holm"))
tab_musim_cor <- musim_cor %>%
  dplyr::mutate(sel = sprintf("%.2f%s", rho, ifelse(p_holm < 0.05, "*", ""))) %>%
  dplyr::select(variabel, musim_met, sel) %>%
  tidyr::pivot_wider(names_from = musim_met, values_from = sel) %>%
  dplyr::mutate(variabel = lab_var[as.character(variabel)])
tab(tab_musim_cor, "Korelasi Spearman anomali iklim-ONI (lag 0) menurut musim; * = signifikan setelah koreksi Holm (24 uji)")
cm <- musim_cor %>% dplyr::filter(variabel == "CH")


fit_red <- lm(T2M ~ PS, data = titik_clim)
sm <- summary(fit_full); ci <- confint(fit_full)
koef <- tibble::tibble(Koefisien = rownames(sm$coefficients), Estimasi = sm$coefficients[, 1], SE = sm$coefficients[, 2],
                       `t` = sm$coefficients[, 3], `p-value` = sm$coefficients[, 4],
                       `CI 95% bawah` = ci[, 1], `CI 95% atas` = ci[, 2])
Zdat <- titik_z[c("T2M_z", "PS_z", "RH2M_z", "CH_z", "WS2M_z", "SW_z")]
fit_z <- lm(T2M_z ~ PS_z + RH2M_z + CH_z + WS2M_z + SW_z, data = Zdat)
koef$`Koef. terstandardisasi` <- c(NA, unname(coef(fit_z))[-1])
tab(koef, "Koefisien regresi linear berganda: T2M ~ PS + RH2M + CH + WS2M + SW", digits = 4)

hitung_vif <- function(fit) {
  X <- model.matrix(fit)[, -1, drop = FALSE]
  v <- vapply(seq_len(ncol(X)), function(j) 1 / (1 - summary(lm(X[, j] ~ X[, -j, drop = FALSE]))$r.squared), numeric(1))
  setNames(v, colnames(X))
}
vif <- hitung_vif(fit_full)
bp_test <- function(fit) {
  e2 <- resid(fit)^2
  X <- as.data.frame(model.matrix(fit)[, -1, drop = FALSE])
  if (ncol(X) == 0) stop("Model tidak memiliki prediktor untuk uji heteroskedastisitas.", call. = FALSE)
  X$.e2 <- e2
  aux <- lm(.e2 ~ ., data = X)
  LM <- nobs(fit) * summary(aux)$r.squared
  df <- aux$rank - 1L
  c(LM = LM, df = df, p = pchisq(LM, df, lower.tail = FALSE))
}
bp <- bp_test(fit_full); sw_res <- shapiro.test(resid(fit_full))
mor_res <- moran_I(resid(fit_full), koord_titik)

kecocokan <- tibble::tibble(
  Ukuran = c("R²", "R² disesuaikan", "Galat baku residual (°C)", "F-statistik", "p-value model", "AIC", "AIC model T2M ~ PS", "R² disesuaikan model T2M ~ PS", "p-value uji F bertingkat (penuh vs sederhana)"),
  Nilai = c(sm$r.squared, sm$adj.r.squared, sm$sigma, unname(sm$fstatistic[1]),
            pf(sm$fstatistic[1], sm$fstatistic[2], sm$fstatistic[3], lower.tail = FALSE),
            AIC(fit_full), AIC(fit_red), summary(fit_red)$adj.r.squared, anova(fit_red, fit_full)$`Pr(>F)`[2]))
tab(kecocokan, "Ukuran kecocokan model dan perbandingan dengan model sederhana", digits = 4)

asumsi <- tibble::tibble(
  Asumsi = c("Normalitas residual (Shapiro-Wilk)", "Homoskedastisitas (Breusch-Pagan/Koenker pada seluruh prediktor)",
             "Independensi spasial residual (Moran's I)", "Multikolinearitas (VIF maksimum)"),
  Statistik = c(unname(sw_res$statistic), unname(bp["LM"]), mor_res$I, max(vif)),
  `p-value` = c(sw_res$p.value, unname(bp["p"]), mor_res$p, NA),
  Kesimpulan = c(ifelse(sw_res$p.value > 0.05, "Tidak ada bukti pelanggaran normalitas", "Ada bukti penyimpangan normalitas"),
                 ifelse(bp["p"] > 0.05, "Tidak ada bukti heteroskedastisitas", "Ada bukti heteroskedastisitas"),
                 ifelse(mor_res$p > 0.05, "Tidak ada bukti autokorelasi spasial residual", "Ada bukti autokorelasi spasial residual"),
                 ifelse(max(vif) < 10, "Tidak ada indikasi multikolinearitas berat (VIF < 10)", "Indikasi multikolinearitas berat (VIF ≥ 10)")))
tab(asumsi, "Hasil pemeriksaan asumsi model regresi", digits = 4)
tab(tibble::tibble(Prediktor = names(vif), VIF = unname(vif)), "Variance Inflation Factor", digits = 2)

dres <- tibble::tibble(fitted = fitted(fit_full), resid = resid(fit_full), rstud = rstudent(fit_full), provinsi = titik_clim$provinsi)
p_res <- ggplot(dres, aes(x = fitted, y = resid, colour = provinsi)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") + geom_point(size = 2.4) +
  geom_smooth(aes(group = 1), method = "loess", se = FALSE, colour = "black", linewidth = 0.5) +
  scale_colour_manual(values = pal_prov, name = "Provinsi") +
  labs(title = "Residual terhadap nilai terprediksi", x = "Suhu terprediksi (°C)", y = "Residual (°C)", caption = sumber)
p_qq <- ggplot(dres, aes(sample = rstud)) +
  stat_qq(colour = "#0072B2", size = 2) + stat_qq_line(colour = "firebrick") +
  labs(title = "Q-Q plot residual terstudentisasi", x = "Kuantil teoretis", y = "Kuantil sampel", caption = sumber)
tampil(p_res, "27_residual_vs_fitted", 8, 4.6)
tampil(p_qq, "28_qq_residual", 6, 4.6)

sig_pred <- koef %>% dplyr::filter(Koefisien != "(Intercept)", `p-value` < 0.05)
kal_koef <- function(k) {
  r <- koef[koef$Koefisien == k, ]
  vi <- var_info[var_info$v == ifelse(k == "CH", "CH", k), ]
  sat <- ifelse(k == "CH", "mm/tahun", vi$satuan)
  paste0("setiap kenaikan 1 ", sat, " pada ", tolower(vi$nama), " berasosiasi dengan selisih suhu rata-rata terprediksi sebesar ",
         fmt(r$Estimasi, 4), " °C (CI 95%: ", fmt(r$"CI 95% bawah", 4), " s.d. ", fmt(r$"CI 95% atas", 4), "; p ",
         ifelse(r$"p-value" < 0.001, "< 0,001", paste0("= ", fmt(r$"p-value", 3))), ")")
}
kal_semua <- if (nrow(sig_pred) > 0) paste0("Dengan prediktor lain tetap, ", paste(vapply(sig_pred$Koefisien, kal_koef, character(1)), collapse = "; "), ".") else "Tidak ada prediktor yang signifikan pada α = 5% setelah prediktor lain dikendalikan."
beta_max <- koef$Koefisien[-1][which.max(abs(koef$"Koef. terstandardisasi"[-1]))]


pca <- prcomp(titik_clim[vars], scale. = TRUE)
eig <- pca$sdev^2
tab_eig <- tibble::tibble(Komponen = paste0("PC", seq_along(eig)), Eigenvalue = eig,
                          `Varians (%)` = eig / sum(eig) * 100, `Kumulatif (%)` = cumsum(eig) / sum(eig) * 100)
k_pc <- max(sum(eig > 1), which(cumsum(eig) / sum(eig) >= 0.70)[1])
tab(tab_eig, "Eigenvalue dan proporsi varians komponen utama", digits = 3)
load_tab <- as.data.frame(pca$rotation[, seq_len(k_pc), drop = FALSE]) %>%
  tibble::rownames_to_column("Variabel") %>% dplyr::mutate(Variabel = lab_var[Variabel])
tab(load_tab, paste0("Loading ", k_pc, " komponen utama pertama"), digits = 3)

p_scree <- ggplot(tab_eig, aes(x = Komponen, y = Eigenvalue, group = 1)) +
  geom_col(fill = "#9CC5E3") + geom_line(colour = "#D55E00") + geom_point(colour = "#D55E00", size = 2.5) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey30") +
  labs(title = "Scree plot PCA", subtitle = "Garis putus-putus: eigenvalue = 1 (kriteria Kaiser)", x = NULL, y = "Eigenvalue", caption = sumber)

skor <- as.data.frame(pca$x[, 1:2]); skor$provinsi <- titik_clim$provinsi
ld <- as.data.frame(pca$rotation[, 1:2]); ld$v <- rownames(ld)
mult <- 0.85 * min(diff(range(skor$PC1)) / diff(range(ld$PC1)), diff(range(skor$PC2)) / diff(range(ld$PC2)))
p_biplot <- ggplot() +
  geom_hline(yintercept = 0, colour = "grey80") + geom_vline(xintercept = 0, colour = "grey80") +
  geom_point(data = skor, aes(PC1, PC2, colour = provinsi), size = 2.6) +
  geom_segment(data = ld, aes(x = 0, y = 0, xend = PC1 * mult, yend = PC2 * mult),
               arrow = grid::arrow(length = grid::unit(0.2, "cm")), colour = "grey20") +
  geom_text(data = ld, aes(PC1 * mult * 1.1, PC2 * mult * 1.1, label = v), fontface = "bold", size = 3.4) +
  scale_colour_manual(values = pal_prov, name = "Provinsi") +
  labs(title = "Biplot PCA klimatologi titik grid",
       x = paste0("PC1 (", fmt(tab_eig$`Varians (%)`[1], 1), "%)"), y = paste0("PC2 (", fmt(tab_eig$`Varians (%)`[2], 1), "%)"), caption = sumber)
tampil(p_scree, "29_scree_plot", 6, 4.6)
tampil(p_biplot, "30_biplot_pca", 8, 5.2)

tafsir_pc <- function(j) {
  l <- pca$rotation[, j]; kuat <- l[abs(l) >= 0.4]
  pos <- names(kuat)[kuat > 0]; neg <- names(kuat)[kuat < 0]
  nmk <- function(z) if (length(z) == 0) "—" else paste(tolower(var_info$nama[match(z, var_info$v)]), collapse = ", ")
  sprintf("**PC%d** (eigenvalue = %s; %s%% varian) memiliki loading positif tinggi (≥ 0,4) pada: %s, dan loading negatif tinggi pada: %s.",
          j, fmt(eig[j], 2), fmt(eig[j] / sum(eig) * 100, 1), nmk(pos), nmk(neg))
}
cat(sprintf("Berdasarkan kriteria di atas dipertahankan **%d komponen utama** yang secara kumulatif menjelaskan %s%% varians total (komponen dengan eigenvalue > 1 berjumlah %d).\n\n",
            k_pc, fmt(cumsum(eig)[k_pc] / sum(eig) * 100, 1), sum(eig > 1)))
for (j in seq_len(k_pc)) cat(tafsir_pc(j), "\n\n")
cat(sprintf("Pada biplot, titik-titik dari provinsi yang sama cenderung berdekatan, yang menandakan bahwa struktur komponen utama (terutama PC1) mencerminkan gradien geografis. Panah yang searah menunjukkan variabel yang berkorelasi positif antarlokasi, sedangkan panah berlawanan arah menunjukkan korelasi negatif. PC1 saja telah merangkum %s%% informasi, sehingga sebagian besar perbedaan iklim antartitik dapat diringkas dalam satu gradien utama.\n\n",
            fmt(tab_eig$`Varians (%)`[1], 1)))


Zmat <- scale(as.matrix(titik_clim[vars])); rownames(Zmat) <- titik_clim$id_titik
set.seed(2026)
uji_k <- purrr::map_dfr(2:6, function(k) {
  km_k <- kmeans(Zmat, centers = k, nstart = 50)
  sil <- cluster::silhouette(km_k$cluster, dist(Zmat))
  tibble::tibble(k = k, `Rerata silhouette` = mean(sil[, 3]), WSS = km_k$tot.withinss)
})
k_opt <- uji_k$k[which.max(uji_k$`Rerata silhouette`)]
set.seed(2026)
km <- kmeans(Zmat, centers = k_opt, nstart = 100)


urut <- order(tapply(titik_clim$T2M, km$cluster, mean), decreasing = TRUE)
titik_clim$klaster <- factor(match(km$cluster, urut), levels = seq_len(k_opt), labels = paste("Klaster", seq_len(k_opt)))
titik_clim$PC1 <- pca$x[, 1]; titik_clim$PC2 <- pca$x[, 2]

sil_akhir <- cluster::silhouette(as.integer(titik_clim$klaster), dist(Zmat))
hc <- hclust(dist(Zmat), method = "ward.D2"); cl_h <- cutree(hc, k_opt)
ari <- function(a, b) {
  tb <- table(a, b); n <- sum(tb); sc <- function(x) sum(choose(x, 2))
  idx <- sum(sc(tb)); ra <- sum(sc(rowSums(tb))); rb <- sum(sc(colSums(tb))); ex <- ra * rb / choose(n, 2)
  (idx - ex) / (0.5 * (ra + rb) - ex)
}
ari_val <- ari(as.integer(titik_clim$klaster), cl_h)
tab(uji_k, "Penentuan jumlah klaster: rerata silhouette dan WSS", digits = 3)

p_k <- ggplot(uji_k, aes(x = k, y = `Rerata silhouette`)) +
  geom_line(colour = "grey50") + geom_point(aes(colour = k == k_opt), size = 3.2) +
  scale_colour_manual(values = c("FALSE" = "grey50", "TRUE" = "#D55E00"), guide = "none") +
  scale_x_continuous(breaks = 2:6) +
  labs(title = "Rata-rata silhouette menurut jumlah klaster", subtitle = "Titik oranye: jumlah klaster terpilih", x = "Jumlah klaster (k)", y = "Rerata silhouette", caption = sumber)
pal_kl <- setNames(c("#D55E00", "#E69F00", "#009E73", "#0072B2", "#CC79A7", "#56B4E9")[seq_len(k_opt)], levels(titik_clim$klaster))
p_kl_pc <- ggplot(titik_clim, aes(x = PC1, y = PC2, colour = klaster, shape = provinsi)) +
  geom_point(size = 3) +
  scale_colour_manual(values = pal_kl, name = "Klaster") + scale_shape_discrete(name = "Provinsi") +
  labs(title = "Klaster titik grid pada ruang komponen utama", x = "PC1", y = "PC2", caption = sumber)
tampil(p_k, "31_silhouette_k", 6.5, 4.2)
tampil(p_kl_pc, "32_klaster_pc", 8, 4.8)

d_kl <- sf::st_as_sf(titik_clim, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
p_kl_peta <- ggplot() +
  geom_sf(data = prov_jawa, fill = "grey95", colour = "grey40", linewidth = 0.25) +
  geom_sf(data = d_kl, aes(colour = klaster), shape = 15, size = 4.2) +
  geom_sf_text(data = prov_lab, aes(label = provinsi), size = 2.5, colour = "grey25", fontface = "italic") +
  scale_colour_manual(values = pal_kl, name = "Klaster") +
  coord_sf(xlim = c(105, 114.8), ylim = c(-8.9, -5.7)) +
  labs(title = "Pengelompokan titik grid berdasarkan karakteristik iklim", subtitle = "k-means pada enam variabel terstandardisasi",
       x = "Bujur", y = "Lintang", caption = sumber)
tampil(p_kl_peta, "33_peta_klaster", 10, 3.9)

profil <- titik_clim %>%
  dplyr::group_by(klaster) %>%
  dplyr::summarise(`Jumlah titik` = dplyr::n(), dplyr::across(dplyr::all_of(vars), mean), .groups = "drop")
tab(profil, "Profil klaster (rerata variabel dalam satuan asli; curah hujan dalam mm/tahun)", digits = 2)
sil_kl <- tibble::tibble(klaster = titik_clim$klaster, sil = sil_akhir[, 3]) %>%
  dplyr::group_by(klaster) %>% dplyr::summarise(`Rerata silhouette` = mean(sil), `Titik bersilhouette negatif` = sum(sil < 0), .groups = "drop")
tab(sil_kl, "Kualitas klaster berdasarkan silhouette", digits = 3)
tab(as.data.frame.matrix(table(Provinsi = droplevels(titik_clim$provinsi), titik_clim$klaster)) %>% tibble::rownames_to_column("Provinsi"),
    "Sebaran titik grid per provinsi pada setiap klaster")
prof_z <- aggregate(Zmat, by = list(klaster = titik_clim$klaster), FUN = mean)

cat(sprintf("Rata-rata silhouette tertinggi dicapai pada **k = %d** (%s), sehingga jumlah klaster tersebut dipilih. Rata-rata silhouette akhir sebesar %s; nilai di atas 0,5 umumnya dianggap struktur klaster yang masuk akal, 0,25-0,5 lemah, dan di bawah 0,25 hampir tidak ada struktur yang jelas (kriteria heuristik). Validasi dengan Ward menghasilkan *Adjusted Rand Index* %s terhadap k-means (1 berarti identik), yang menunjukkan kesesuaian `%s`.\n\n",
            k_opt, fmt(max(uji_k$`Rerata silhouette`), 3), fmt(mean(sil_akhir[, 3]), 3), fmt(ari_val, 2),
            ifelse(ari_val >= 0.8, "tinggi", ifelse(ari_val >= 0.5, "sedang", "rendah"))))
for (i in seq_len(k_opt)) {
  kl <- levels(titik_clim$klaster)[i]; z <- unlist(prof_z[prof_z$klaster == kl, vars]); pr <- profil[profil$klaster == kl, ]
  tinggi <- names(z)[z >= 0.5]; rendah <- names(z)[z <= -0.5]
  nmk <- function(zz) if (length(zz) == 0) "tidak ada" else paste(tolower(var_info$nama[match(zz, var_info$v)]), collapse = ", ")
  tb_pr <- table(droplevels(titik_clim$provinsi[titik_clim$klaster == kl]))
  cat(sprintf("- **%s** (%d titik; provinsi dominan: %s): suhu rerata %s °C, tekanan permukaan %s kPa, curah hujan %s mm/tahun, kelembapan %s%%. Dibandingkan rerata seluruh titik, klaster ini relatif **lebih tinggi** pada: %s; dan **lebih rendah** pada: %s (rerata z ≥ 0,5 atau ≤ −0,5).\n",
              kl, pr$`Jumlah titik`, paste0(names(tb_pr)[which.max(tb_pr)], " (", max(tb_pr), ")"),
              fmt(pr$T2M), fmt(pr$PS), fmt(pr$CH, 0), fmt(pr$RH2M, 1), nmk(tinggi), nmk(rendah)))
}
cat("\nPola klaster pada Gambar 33 sejalan dengan gradien geografis dan ketinggian yang terlihat pada PCA. Karena sebagian variabel dapat menunjukkan autokorelasi spasial (lihat Subbab 5.5), klaster dapat membentuk kelompok yang menyatu secara geografis; klaster ini sebaiknya dibaca sebagai zona iklim deskriptif, bukan batas tegas. Hasilnya juga sensitif terhadap pemilihan variabel (radiasi hanya beresolusi 1°) dan jumlah titik yang kecil.\n\n")


kw_prov <- purrr::map_dfr(vars, function(v) {
  d <- titik_clim[c("provinsi", v)]
  d$provinsi <- droplevels(d$provinsi)
  names(d)[2] <- "y"
  kt <- kruskal.test(y ~ provinsi, data = d); k <- nlevels(d$provinsi); n <- nrow(d)
  tibble::tibble(variabel = v, H = unname(kt$statistic), df = unname(kt$parameter), p = kt$p.value,
                 epsilon2 = max(0, (unname(kt$statistic) - k + 1) / (n - k)))
}) %>% dplyr::mutate(p_holm = p.adjust(p, "holm"), kesimpulan = ifelse(p_holm < 0.05, "Berbeda signifikan", "Tidak signifikan"))
tab(kw_prov %>% dplyr::transmute(Variabel = lab_var[variabel], H, df, `p-value` = p, `p Holm` = p_holm, `ε²` = epsilon2, Kesimpulan = kesimpulan),
    "Uji Kruskal-Wallis perbedaan klimatologi antarprovinsi (klimatologi titik grid)", digits = 3)


tpv <- tab_prov[which.max(tab_prov$T2M), ]; trv <- tab_prov[which.min(tab_prov$T2M), ]
cat(sprintf("**1. Siklus musiman jauh lebih dominan daripada perubahan antartahun.** Curah hujan regional berayun dari sekitar %s mm pada %s hingga %s mm pada %s, sedangkan suhu regional hanya berayun %s °C sepanjang tahun. Artinya, perbedaan musim di Pulau Jawa pada data ini terutama ditandai oleh air (hujan, kelembapan, dan radiasi yang berlawanan arah), bukan oleh suhu. Insight praktisnya, pemantauan iklim Jawa perlu berfokus pada curah hujan dan kelembapan ketika menilai perubahan kondisi dari tahun ke tahun.\n\n",
            fmt(ak("CH")$k_max, 0), ak("CH")$bulan_max, fmt(ak("CH")$k_min, 0), ak("CH")$bulan_min, fmt(ak("T2M")$amplitudo, 2)))

n_moran_sig_insight <- sum(tab_moran$p_holm < 0.05, na.rm = TRUE)
cat(sprintf("**2. Perbedaan spasial suhu berkaitan erat dengan tekanan permukaan sebagai proksi ketinggian, sedangkan batas provinsi saja tidak menjelaskan seluruh variasi.** Korelasi Spearman antara suhu dan tekanan permukaan (proksi ketinggian) antartitik adalah %s, dan model regresi sederhana `T2M ~ PS` sendiri menjelaskan %s%% variasi suhu antartitik. Rerata suhu provinsi berkisar dari %s °C (%s) hingga %s °C (%s), tetapi variasi di dalam provinsi juga perlu diperhatikan. Dari enam variabel, %d menunjukkan autokorelasi spasial signifikan setelah koreksi Holm; untuk variabel yang signifikan, nilai Moran positif menunjukkan kecenderungan titik berdekatan memiliki nilai serupa. Karena itu, independensi spasial tidak dapat diasumsikan begitu saja.\n\n",
            fmt(rs1, 2), fmt(summary(fit_red)$r.squared * 100, 1), fmt(trv$T2M, 2), trv$provinsi, fmt(tpv$T2M, 2), tpv$provinsi, n_moran_sig_insight))

cat(sprintf("**3. Wilayah Jawa dapat diringkas menjadi %d zona iklim.** PCA menunjukkan PC1 merangkum %s%% varians keenam variabel, dan klastering k-means (silhouette = %s) mengelompokkan titik grid menurut gradien tersebut. Zona ini bermanfaat sebagai dasar stratifikasi wilayah pada kajian lanjutan, dengan catatan bahwa batasnya bersifat gradual.\n\n",
            k_opt, fmt(tab_eig$`Varians (%)`[1], 1), fmt(mean(sil_akhir[, 3]), 3)))

cat(sprintf("**4. ENSO berasosiasi dengan penyimpangan curah hujan, tetapi periode pengamatan belum cukup untuk menyimpulkan tren iklim jangka panjang.** Rerata anomali curah hujan regional adalah %s%% pada fase *El Nino*, %s%% pada fase netral, dan %s%% pada fase *La Nina*. Korelasi anomali-ONI terkuat terdapat pada %s (ρ = %s pada lag %d bulan; p Holm = %s). Di sisi lain, %d dari 6 variabel menunjukkan tren tahunan signifikan setelah koreksi Holm pada 2015-2025. Karena periode hanya 11 tahun dan memuat variabilitas ENSO, data ini belum dapat memisahkan pengaruh ENSO dari tren iklim jangka panjang.\n\n",
            fmt(kc$`Rerata El Nino`, 1), fmt(kc$`Rerata Netral`, 1), fmt(kc$`Rerata La Nina`, 1),
            tolower(var_info$nama[var_info$v == v_kuat]), fmt(bk$rho, 2), bk$lag, fmt(bk$p_holm, 3), n_sig))

cat(sprintf("**5. Keterbatasan struktur data memengaruhi kekuatan kesimpulan.** Hanya %d dari %d titik grid yang berada di daratan, DKI Jakarta tidak memiliki titik grid, radiasi hanya tersedia pada %d sel 1° × 1°, dan seluruh angka berasal dari reanalisis (MERRA-2) serta produk satelit (CERES), bukan pengukuran stasiun. Karena itu hasil paling layak dipakai untuk menggambarkan pola regional, bukan nilai lokal.\n\n",
            n_titik_darat, n_titik_total, dplyr::n_distinct(iklim$lat_sel, iklim$lon_sel)))


cat(sprintf("1. **Karakteristik dataset.** Dataset terdiri atas enam variabel iklim bulanan NASA POWER (153 titik grid, 2015-2025), indeks ONI NOAA (132 musim tiga bulanan yang beririsan), dan batas provinsi GADM. Setelah pencocokan *point-in-polygon*, %d titik grid berada di daratan lima dari enam provinsi Jawa; DKI Jakarta tidak memiliki titik grid. Penggabungan radiasi (grid 1° × 1°) dilakukan dengan pemetaan titik ke sel yang memuatnya.\n\n", n_titik_darat))
pengaruh_robust <- if (all(sens$`Tanda sama`)) {
  "pengeluaran sementara titik ber-Cook tinggi tidak membalik tanda koefisien"
} else {
  "pengeluaran sementara titik ber-Cook tinggi membalik tanda sebagian koefisien"
}
cat(sprintf("2. **Hasil preprocessing.** Data hilang (%d), duplikasi (%d), dan nilai tidak logis (%d) tidak ditemukan; curah hujan diperlakukan sebagai akumulasi mm/bulan sesuai definisi parameter PRECTOTCORR_SUM pada katalog NASA, sedangkan label mm/day pada header CSV dicatat sebagai inkonsistensi metadata. Outlier (%s%% hingga %s%% per variabel menurut IQR kondisional) dipertahankan dan ditandai karena merupakan variasi iklim yang sah; influential observations diperiksa melalui Cook's Distance dan %s pada analisis sensitivitas.\n\n",
            total_hilang_awal, sum(tab_dup$`Duplikat berdasarkan kunci`) + dup_oni, n_tidak_logis,
            fmt(min(tab_out$`Persen kondisional (%)`), 2), fmt(max(tab_out$`Persen kondisional (%)`), 2), pengaruh_robust))
cat(sprintf("3. **Statistika deskriptif dan pola temporal.** Variabilitas relatif terbesar dimiliki %s (CV = %s%%). Curah hujan bersifat musiman kuat (puncak %s, terendah %s), sedangkan suhu hanya bervariasi sekitar %s °C sepanjang tahun.\n\n",
            tolower(var_info$nama[var_info$v == v_cv_max]), fmt(max(cv_ok$cv), 1), ak("CH")$bulan_max, ak("CH")$bulan_min, fmt(ak("T2M")$amplitudo, 2)))
n_moran_positif <- sum(tab_moran$I > 0)
n_moran_signif <- sum(tab_moran$p_holm < 0.05)
cat(sprintf("4. **Pola spasial dan hubungan antarvariabel.** Suhu tertinggi berada pada %s dan terendah pada %s; hubungan suhu-tekanan permukaan (proksi ketinggian) antartitik adalah ρ = %s. Indeks Moran positif pada %d dari enam variabel; %d variabel menunjukkan autokorelasi spasial signifikan setelah koreksi Holm.\n\n",
            tpv$provinsi, trv$provinsi, fmt(rs1, 2), n_moran_positif, n_moran_signif))
cat(sprintf("5. **Analisis lanjutan.** Regresi berganda menjelaskan %s%% variasi suhu antartitik (R² disesuaikan = %s), PCA menyederhanakan struktur menjadi %d komponen (kumulatif %s%%), dan klastering mengelompokkan titik menjadi %d zona iklim. Uji Mann-Kendall menemukan %d dari 6 tren regional signifikan setelah koreksi Holm; perbandingan antarfase ENSO menunjukkan rerata anomali curah hujan %s%% (*El Nino*) berbanding %s%% (*La Nina*).\n\n",
            fmt(sm$r.squared * 100, 1), fmt(sm$adj.r.squared, 3), k_pc, fmt(cumsum(eig)[k_pc] / sum(eig) * 100, 1), k_opt, n_sig,
            fmt(kc$`Rerata El Nino`, 1), fmt(kc$`Rerata La Nina`, 1)))
cat("6. **Insight utama.** Iklim Pulau Jawa 2015-2025 pada data ini ditandai oleh siklus monsun yang kuat pada curah hujan, gradien suhu yang berkaitan dengan tekanan permukaan sebagai proksi ketinggian, dan variasi antartahun yang berasosiasi dengan ENSO. Seluruh temuan bersifat asosiatif.\n\n")


tab(tab_titik_prov, "Jumlah titik grid daratan per provinsi (termasuk provinsi tanpa titik)")
tab(tab_moran %>% dplyr::mutate(Variabel = lab_var[Variabel]), "Indeks Moran klimatologi titik grid", digits = 3)
tab(kw_prov %>% dplyr::transmute(Variabel = lab_var[variabel], H, `p-value` = p, `p Holm` = p_holm, `ε²` = epsilon2), "Uji Kruskal-Wallis antarprovinsi", digits = 3)


simpan <- function(x, nama) {
  utils::write.csv(x, file.path(dir_out, nama), row.names = FALSE, fileEncoding = "UTF-8")
}
simpan(iklim %>% dplyr::select(id_titik, provinsi, lat, lon, tahun, bulan, tanggal, musim, periode, dplyr::all_of(vars), oni, fase),
       "data_bulanan_darat.csv")
simpan(titik_clim, "data_titik_klimatologi.csv")
simpan(titik_tahunan %>% dplyr::select(id_titik, provinsi, lat, lon, variabel, tahun, nilai), "data_tahunan_titik.csv")
simpan(reg_bulanan %>% dplyr::select(variabel, tahun, bulan, tanggal, nilai, klim, anom, anom_pct, oni, fase), "data_regional_bulanan.csv")
simpan(oni, "oni_2015_2025.csv")
simpan(sw_cell_clim, "radiasi_sel_klimatologi.csv")
simpan(tabel_desk, "hasil_deskriptif.csv")
simpan(tren_reg, "hasil_tren_regional.csv")
simpan(tren_prov, "hasil_tren_provinsi.csv")
simpan(enso_lag, "hasil_enso_lag.csv")
simpan(kw_fase, "hasil_enso_fase.csv")
simpan(koef, "hasil_regresi_koefisien.csv")
simpan(tibble::tibble(variabel = rownames(pca$rotation), as.data.frame(pca$rotation)), "hasil_pca_loading.csv")
simpan(tab_eig, "hasil_pca_eigen.csv")
simpan(profil, "hasil_klaster_profil.csv")
simpan(kw_prov, "hasil_kruskal_provinsi.csv")
simpan(tab_moran, "hasil_moran.csv")
simpan(var_info, "info_variabel.csv")
simpan(eval_prep, "evaluasi_preprocessing.csv")
sf::st_write(prov_jawa, file.path(dir_out, "jawa_provinsi.geojson"), delete_dsn = TRUE, quiet = TRUE)
saveRDS(list(iklim = iklim, titik_clim = titik_clim, reg_bulanan = reg_bulanan, prov_jawa = prov_jawa),
        file.path(dir_out, "objek_analisis.rds"))
daftar_output <- tibble::tibble(Berkas = list.files(dir_out, recursive = FALSE))
tab(daftar_output, "Berkas pada folder output")


cat("Versi R:", R.version.string, "\n")
cat("Platform:", R.version$platform, "\n\n")
print(utils::sessionInfo())

versi <- tibble::tibble(Paket = c(paket, "stats", "utils"),
                        Versi = vapply(c(paket, "stats", "utils"), function(p) as.character(utils::packageVersion(p)), character(1)))
tab(versi, "Versi paket yang digunakan")

invisible(NULL)
}


tanda_sumber <- function() {
  dd <- list.dirs(".", recursive = TRUE, full.names = TRUE)
  dd <- dd[basename(dd) %in% c("01_Data_Iklim_NASA_POWER", "02_Data_Pendukung_Spasial_ENSO")]
  if (length(dd) == 0) return(NA_character_)
  f <- sort(list.files(dd, recursive = TRUE, full.names = TRUE))
  paste(f, unname(tools::md5sum(f)), sep = "  ")
}
berkas_tanda <- file.path("output", ".tanda_sumber.txt")
output_kedaluwarsa <- function() {
  skrg <- tanda_sumber()
  if (all(is.na(skrg))) return(FALSE)
  if (!file.exists(berkas_tanda)) return(TRUE)
  !identical(readLines(berkas_tanda, encoding = "UTF-8"), skrg)
}

output_lengkap <- function(dir_out = "output") {
  f <- c("data_bulanan_darat.csv", "data_titik_klimatologi.csv", "data_tahunan_titik.csv",
         "data_regional_bulanan.csv", "oni_2015_2025.csv", "radiasi_sel_klimatologi.csv",
         "info_variabel.csv", "evaluasi_preprocessing.csv", "jawa_provinsi.geojson",
         "hasil_tren_regional.csv", "hasil_tren_provinsi.csv", "hasil_enso_lag.csv",
         "hasil_enso_fase.csv", "hasil_regresi_koefisien.csv", "hasil_pca_loading.csv",
         "hasil_pca_eigen.csv", "hasil_klaster_profil.csv", "hasil_kruskal_provinsi.csv",
         "hasil_moran.csv")
  all(file.exists(file.path(dir_out, f)))
}

if (HITUNG_ULANG_ANALISIS || !output_lengkap("output") || output_kedaluwarsa()) {
  message("Menjalankan pipeline analisis (Bagian 1) ...")
  jalankan_analisis()
  ggplot2::theme_set(ggplot2::theme_grey())
  skrg <- tanda_sumber()
  if (!all(is.na(skrg))) tryCatch(writeLines(skrg, berkas_tanda, useBytes = TRUE), error = function(e) NULL)
} else {
  message("Output analisis sudah lengkap dan sesuai data sumber: Bagian 1 dilewati.")
}

if (utils::packageVersion("bslib") < "0.6.0") {
  stop("Dashboard ini memerlukan bslib >= 0.6.0.", call. = FALSE)
}
sf::sf_use_s2(FALSE)


dir_out <- "output"
file_wajib <- c(
  "data_bulanan_darat.csv", "data_titik_klimatologi.csv", "data_tahunan_titik.csv",
  "data_regional_bulanan.csv", "oni_2015_2025.csv", "radiasi_sel_klimatologi.csv",
  "info_variabel.csv", "evaluasi_preprocessing.csv", "jawa_provinsi.geojson",
  "hasil_tren_regional.csv", "hasil_tren_provinsi.csv", "hasil_enso_lag.csv", "hasil_enso_fase.csv",
  "hasil_regresi_koefisien.csv", "hasil_pca_loading.csv", "hasil_pca_eigen.csv",
  "hasil_klaster_profil.csv", "hasil_kruskal_provinsi.csv", "hasil_moran.csv"
)
hilang <- file_wajib[!file.exists(file.path(dir_out, file_wajib))]
if (length(hilang) > 0) {
  stop("Berkas hasil analisis belum lengkap di folder 'output': ", paste(hilang, collapse = ", "),
       ".\nJalankan file ini dari folder proyek yang berisi folder data agar Bagian 1 membuat output ",
       "(atau set HITUNG_ULANG_ANALISIS <- TRUE).", call. = FALSE)
}
baca <- function(f) utils::read.csv(file.path(dir_out, f), stringsAsFactors = FALSE,
                                    check.names = FALSE, fileEncoding = "UTF-8")

bulanan  <- baca("data_bulanan_darat.csv")
titik    <- baca("data_titik_klimatologi.csv")
tahunan  <- baca("data_tahunan_titik.csv")
regional <- baca("data_regional_bulanan.csv")
oni      <- baca("oni_2015_2025.csv")
sw_sel   <- baca("radiasi_sel_klimatologi.csv")
info     <- baca("info_variabel.csv")

# Normalisasi label satuan agar tidak bergantung pada encoding CSV/locale server.
unit_override <- c(T2M = "\u00B0C", SW = "MJ/m\u00B2/hari")
idx_unit <- match(names(unit_override), info$v)
if (anyNA(idx_unit)) {
  stop("Kode variabel T2M atau SW tidak ditemukan pada info_variabel.csv.", call. = FALSE)
}
info$satuan[idx_unit] <- unname(unit_override)
info$satuan <- enc2utf8(as.character(info$satuan))
if (!all(info$satuan[idx_unit] == unname(unit_override))) {
  stop("Normalisasi satuan T2M dan SW gagal.", call. = FALSE)
}
evalprep <- baca("evaluasi_preprocessing.csv")
tren     <- baca("hasil_tren_regional.csv")
tren_prov <- baca("hasil_tren_provinsi.csv")
enso_lag <- baca("hasil_enso_lag.csv")
enso_fase <- baca("hasil_enso_fase.csv")
koef     <- baca("hasil_regresi_koefisien.csv")
pca_load <- baca("hasil_pca_loading.csv")
pca_eig  <- baca("hasil_pca_eigen.csv")
profil   <- baca("hasil_klaster_profil.csv")
kw_prov  <- baca("hasil_kruskal_provinsi.csv")
moran    <- baca("hasil_moran.csv")
prov_sf  <- sf::st_read(file.path(dir_out, "jawa_provinsi.geojson"), quiet = TRUE)

fase_lv <- c("La Nina", "Netral", "El Nino")
regional$tanggal <- as.Date(regional$tanggal)
regional$fase <- factor(regional$fase, levels = fase_lv)
oni$tanggal <- as.Date(oni$tanggal)
oni$fase <- factor(oni$fase, levels = fase_lv)

vars <- as.character(info$v)
nama_var <- setNames(paste0(info$nama, " (", info$satuan, ")"), info$v)
nama_thn <- nama_var; nama_thn["CH"] <- "Curah hujan terkoreksi (mm/tahun)"
prov_ada <- sort(unique(bulanan$provinsi))
bln_lab <- c("Jan", "Feb", "Mar", "Apr", "Mei", "Jun", "Jul", "Agu", "Sep", "Okt", "Nov", "Des")


kol_primer <- "#0072B2"
kol_aksen  <- "#D55E00"
kol_lembut <- "#A7CDE6"
kol_netral <- "#B8C2CF"
opsi_viridis <- "D"

pal_prov <- c("Banten" = "#E69F00", "DKI Jakarta" = "#999999", "Jawa Barat" = "#0072B2",
              "Jawa Tengah" = "#009E73", "DI Yogyakarta" = "#CC79A7", "Jawa Timur" = "#D55E00")
pal_fase <- c("La Nina" = "#0072B2", "Netral" = "#94A3B8", "El Nino" = "#D55E00")
pal_musim <- c("Musim hujan" = "#56B4E9", "Musim kemarau" = "#E69F00")
pal_klaster <- c("#D55E00", "#E69F00", "#009E73", "#0072B2", "#CC79A7", "#56B4E9")

tema <- theme_minimal(base_size = 12) +
  theme(
    text = element_text(colour = "#334155"),
    plot.title = element_text(face = "bold", size = 13, colour = "#16212E", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10.5, colour = "#64748B", margin = margin(b = 8)),
    plot.title.position = "plot",
    axis.title = element_text(size = 10.5, colour = "#64748B"),
    axis.text = element_text(size = 10, colour = "#64748B"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#E8ECF2", linewidth = 0.35),
    legend.position = "bottom",
    legend.title = element_text(size = 10.5, colour = "#64748B"),
    legend.text = element_text(size = 10),
    plot.margin = margin(8, 12, 8, 8)
  )


tahunan_titik <- function(d, v) {
  d %>%
    group_by(id_titik, provinsi, lat, lon, tahun) %>%
    summarise(x = if (v == "CH") sum(.data[[v]]) else mean(.data[[v]]), .groups = "drop")
}


prov_lab <- suppressWarnings(suppressMessages(sf::st_point_on_surface(prov_sf)))


peta_dasar <- function(titik_lain = NULL) {
  list(geom_sf(data = prov_sf, fill = "#EEF1F5", colour = "#94A3B8", linewidth = 0.25),
       if (!is.null(titik_lain) && nrow(titik_lain) > 0)
         geom_sf(data = titik_lain, colour = "#D5DCE6", shape = 15, size = 5),
       geom_sf_text(data = prov_lab, aes(label = provinsi), size = 2.7, colour = "#64748B",
                    fontface = "italic"),
       coord_sf(xlim = c(105, 114.8), ylim = c(-8.9, -5.7)),
       labs(x = "Bujur", y = "Lintang"), tema)
}

titik_di_luar <- function(ids_aktif) {
  d <- titik[!titik$id_titik %in% ids_aktif, c("id_titik", "lon", "lat"), drop = FALSE]
  if (nrow(d) == 0) NULL else st_as_sf(d, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
}


fmt_id <- function(x, digits = 2) {
  formatC(x, format = "f", digits = digits, big.mark = ".", decimal.mark = ",")
}
fmt_p_id <- function(p) ifelse(is.na(p), "-", ifelse(p < 0.001, "< 0,001", fmt_id(p, 3)))


ke_plotly <- function(p, tooltip = "text") {
  g <- plotly::ggplotly(p + labs(title = NULL, subtitle = NULL), tooltip = tooltip)
  g <- plotly::layout(g, legend = list(orientation = "h", x = 0, y = -0.25, title = list(text = "")),
                      margin = list(t = 10, r = 10))
  plotly::config(g, displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"))
}


bahasa_dt <- list(search = "Cari:", thousands = ".", infoThousands = ".", lengthMenu = "Tampilkan _MENU_ baris",
                  info = "Menampilkan _START_ s.d. _END_ dari _TOTAL_ baris", infoEmpty = "Tidak ada data",
                  zeroRecords = "Tidak ada data yang cocok", infoFiltered = "(disaring dari _MAX_ baris)",
                  paginate = list(previous = "Sebelumnya", `next` = "Berikutnya"))
# Konversi tipe data yang aman untuk dikirim ke browser (DT maupun tabel Shiny).
normalisasi_data_tabel <- function(d, pesan_kosong = "Tidak ada data yang tersedia.") {
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  rownames(d) <- NULL

  if (nrow(d) == 0L || ncol(d) == 0L) {
    return(data.frame(Keterangan = pesan_kosong, check.names = FALSE))
  }

  for (nm in names(d)) {
    x <- d[[nm]]

    if (is.factor(x)) {
      d[[nm]] <- as.character(x)
    } else if (inherits(x, "Date")) {
      d[[nm]] <- ifelse(is.na(x), NA_character_, format(x, "%Y-%m-%d"))
    } else if (inherits(x, "POSIXt")) {
      d[[nm]] <- ifelse(is.na(x), NA_character_, format(x, "%Y-%m-%d %H:%M:%S"))
    } else if (is.numeric(x)) {
      x[!is.finite(x)] <- NA_real_
      d[[nm]] <- x
    } else if (is.list(x)) {
      d[[nm]] <- vapply(x, function(z) {
        z <- unlist(z, recursive = TRUE, use.names = FALSE)
        if (length(z) == 0L) "" else paste(as.character(z), collapse = ", ")
      }, character(1), USE.NAMES = FALSE)
    }
  }

  d
}

dt_hasil <- function(d, kolom_p = character(0), digit = 3, paging = FALSE, halaman = 10) {
  d <- normalisasi_data_tabel(d)

  w <- DT::datatable(d, rownames = FALSE, class = "compact stripe hover", escape = TRUE,
                     options = list(dom = if (paging) "lfrtip" else "t", paging = paging, pageLength = halaman,
                                    lengthMenu = c(5, 10, 25, 50), scrollX = TRUE, ordering = TRUE, language = bahasa_dt))
  kd <- names(d)[vapply(d, is.double, logical(1))]
  if (length(kd) > 0L) w <- DT::formatRound(w, kd, digit, mark = "")

  kp <- intersect(kolom_p, names(d))
  if (length(kp) > 0L) {
    w <- DT::formatStyle(w, kp,
                         fontWeight = DT::styleInterval(0.05, c("700", "400")),
                         color = DT::styleInterval(0.05, c("#FFA94D", "inherit")))
  }

  w
}

# Enam tabel inferensial memakai tableOutput/renderTable agar tidak bergantung pada Ajax/DataTables.
# Hasil uji sudah berupa data.frame ringkasan; broom::tidy() tidak diperlukan.
siapkan_tabel_statistik <- function(d, kolom_p = character(0)) {
  d <- normalisasi_data_tabel(
    d,
    pesan_kosong = "Tidak ada hasil uji untuk ditampilkan."
  )

  # P-value ditampilkan informatif, bukan dibulatkan menjadi 0,000.
  for (nm in intersect(kolom_p, names(d))) {
    x <- d[[nm]]
    if (is.numeric(x)) {
      hasil <- rep("—", length(x))
      layak <- is.finite(x)
      hasil[layak] <- ifelse(
        x[layak] < 0.001,
        "<0,001",
        formatC(x[layak], format = "f", digits = 3, decimal.mark = ",")
      )
      d[[nm]] <- hasil
    }
  }

  d
}


prov_lab_xy <- {
  k <- sf::st_coordinates(prov_lab)
  data.frame(provinsi = prov_lab$provinsi, x = k[, 1], y = k[, 2])
}
peta_plotly <- function(d, judul_legenda = NULL, kategori = NULL, skala = NULL, tinggi = 420) {

  g <- plotly::plot_ly(height = tinggi)
  g <- plotly::add_sf(g, data = prov_sf, color = I("#EEF1F5"), stroke = I("#94A3B8"), span = I(0.8),
                      hoverinfo = "none", showlegend = FALSE)
  if (is.null(kategori)) {
    lim <- if (is.null(skala)) range(d$x) else skala
    g <- plotly::add_markers(g, data = d, x = ~lon, y = ~lat, text = ~teks, hoverinfo = "text",
                             showlegend = FALSE,
                             marker = list(symbol = "square", size = 15, color = d$x, colorscale = "Viridis",
                                           cmin = lim[1], cmax = lim[2], line = list(color = "#FFFFFF", width = 1),
                                           colorbar = list(title = list(text = judul_legenda, side = "right"),
                                                           thickness = 12, len = 0.8, outlinewidth = 0)))
  } else {
    for (k in names(kategori)) {
      dk <- d[d$grup == k, , drop = FALSE]
      if (nrow(dk) == 0) next
      g <- plotly::add_markers(g, data = dk, x = ~lon, y = ~lat, text = ~teks, hoverinfo = "text", name = k,
                               marker = list(symbol = "square", size = 15, color = kategori[[k]],
                                             line = list(color = "#FFFFFF", width = 1)))
    }
  }
  g <- plotly::add_text(g, data = prov_lab_xy, x = ~x, y = ~y, text = ~provinsi, hoverinfo = "none",
                        textfont = list(size = 11, color = "#475569"), showlegend = FALSE)
  g <- plotly::layout(g, xaxis = list(title = "Bujur", range = c(105, 114.8), zeroline = FALSE, ticksuffix = "°E"),
                      yaxis = list(title = "Lintang", range = c(-8.9, -5.7), scaleanchor = "x", zeroline = FALSE, ticksuffix = "°"),
                      margin = list(t = 10, r = 10, b = 40),
                      legend = list(orientation = "h", x = 0, y = -0.18),
                      plot_bgcolor = "#FFFFFF", paper_bgcolor = "#FFFFFF")
  plotly::config(g, displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"))
}


flag_out <- local({
  w <- bulanan[, c("id_titik", "provinsi", "tahun", "bulan")]
  tanda <- function(x) { q <- stats::quantile(x, c(0.25, 0.75)); i <- q[2] - q[1]; x < q[1] - 1.5 * i | x > q[2] + 1.5 * i }
  for (v in vars) {
    w[[paste0("g_", v)]] <- tanda(bulanan[[v]])
    w[[paste0("k_", v)]] <- as.logical(stats::ave(bulanan[[v]], bulanan$bulan, FUN = tanda))
  }
  w
})


infl <- local({
  fit <- stats::lm(T2M ~ PS + RH2M + CH + WS2M + SW, data = titik)
  n <- nrow(titik); k <- length(stats::coef(fit))
  d <- data.frame(id_titik = titik$id_titik, provinsi = titik$provinsi, hat = stats::hatvalues(fit),
                  rstud = stats::rstudent(fit), cook = stats::cooks.distance(fit), stringsAsFactors = FALSE)
  d$flag_hat <- d$hat > 2 * k / n
  d$flag_rstud <- abs(d$rstud) > 3
  d$flag_cook <- d$cook > 4 / n
  attr(d, "ambang") <- c(hat = 2 * k / n, cook = 4 / n)
  d
})


Zmat <- scale(as.matrix(titik[vars])); rownames(Zmat) <- titik$id_titik
hc_titik <- stats::hclust(stats::dist(Zmat), method = "ward.D2")
segmen_dendro <- function(hc) {
  n <- length(hc$order); pos <- numeric(n); pos[hc$order] <- seq_len(n)
  xs <- numeric(nrow(hc$merge)); ys <- hc$height
  seg <- vector("list", nrow(hc$merge))
  for (i in seq_len(nrow(hc$merge))) {
    xy <- lapply(hc$merge[i, ], function(m) if (m < 0) c(pos[-m], 0) else c(xs[m], ys[m]))
    xs[i] <- mean(c(xy[[1]][1], xy[[2]][1]))
    seg[[i]] <- data.frame(x = c(xy[[1]][1], xy[[1]][1], xy[[2]][1]), xend = c(xy[[1]][1], xy[[2]][1], xy[[2]][1]),
                           y = c(xy[[1]][2], ys[i], xy[[2]][2]), yend = rep(ys[i], 3))
  }
  do.call(rbind, seg)
}
nama_pendek <- c(T2M = "Suhu", RH2M = "Kelembapan", CH = "Curah hujan", WS2M = "Angin", PS = "Tekanan", SW = "Radiasi")


NAMA_KELOMPOK <- "6"
KELAS_KELOMPOK <- "SD-A2"
LABEL_KELOMPOK <- paste0("Kelompok ", NAMA_KELOMPOK, " · Kelas ", KELAS_KELOMPOK)

options(shiny.maxRequestSize = 30 * 1024^2)


font_ui    <- font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "Arial", "sans-serif")
font_judul <- font_collection("Georgia", "Cambria", "Times New Roman", "serif")
tema_bs <- bs_theme(
  version = 5,
  bg = "#FFFFFF", fg = "#334155",
  primary = "#0072B2", secondary = "#5B6B7E",
  base_font = font_ui, heading_font = font_judul,
  "font-size-base" = "0.9375rem"
)

css_pk <- r"---(
:root {
  --ink: #0B2A4A; --text: #334155; --muted: #5B6B7E; --line: #DDE3EA; --line-soft: #EDF1F5;
  --side: #F4F6F9; --primary: #0072B2; --primary-soft: #E6F1F8; --accent: #D55E00; --accent-soft: #FDF3E9;
  --serif: Georgia, Cambria, "Times New Roman", serif; --radius: 8px;
}
body { color: var(--text); background: #fff; }
h1, h2, h3, h4 { text-wrap: balance; }
.pk-main { max-width: 1240px; margin: 0 auto; padding-bottom: 3rem; }

/* ---------- Sidebar: merek, navigasi, filter ---------- */
.pk-brand { padding: .25rem .25rem 1rem; border-bottom: 1px solid var(--line); margin-bottom: 1rem; }
.pk-brand-nama { font-family: var(--serif); font-size: 1.25rem; font-weight: 700; color: var(--ink); line-height: 1.2; }
.pk-brand-sub { font-size: .85rem; color: var(--muted); margin-top: .2rem; }
a.nav-item-pk { display: flex; align-items: center; gap: .75rem; padding: .55rem .75rem; margin-bottom: 2px;
  border-radius: 6px; border-left: 3px solid transparent; color: var(--text); text-decoration: none;
  font-size: .95rem; font-weight: 500; }
a.nav-item-pk svg, a.nav-item-pk .fa, a.nav-item-pk .fas { width: 1.1rem; text-align: center; color: var(--muted); flex: none; }
a.nav-item-pk:hover { background: #E6ECF3; color: var(--ink); }
a.nav-item-pk.aktif { background: #fff; color: var(--ink); font-weight: 650; border-left-color: var(--primary);
  box-shadow: inset 0 0 0 1px var(--line); }
a.nav-item-pk.aktif svg, a.nav-item-pk.aktif .fa, a.nav-item-pk.aktif .fas { color: var(--primary); }
a.nav-item-pk:focus-visible { outline: 2px solid var(--primary); outline-offset: 2px; }
.pk-filter-blok { margin-top: 1.5rem; padding-top: 1rem; border-top: 1px solid var(--line); }
.pk-filter-judul { font-size: .85rem; font-weight: 700; color: var(--ink); margin-bottom: .75rem; }
.pk-filter-blok .form-group, .pk-filter-blok .shiny-input-container { margin-bottom: .9rem; width: 100%; max-width: 100%; }
.pk-filter-blok label.control-label, .kontrol label.control-label { font-size: .85rem; font-weight: 600; color: var(--muted); margin-bottom: .3rem; }
.pk-hint { font-size: .8rem; color: var(--muted); margin: .3rem 0 0; line-height: 1.45; }
.pk-side-foot { margin-top: 1.25rem; padding-top: .9rem; border-top: 1px solid var(--line); font-size: .8rem; line-height: 1.5; color: var(--muted); }

/* ---------- Input ---------- */
.form-control, .form-select, .selectize-input { background-color: #fff; border-color: #CBD3DD; border-radius: 6px; }
.form-select, .form-control { min-height: 36px; }
.selectize-input { min-height: 36px; padding: .32rem .6rem; box-shadow: none; }
.selectize-input.focus, .form-select:focus, .form-control:focus { border-color: var(--primary); box-shadow: 0 0 0 3px rgba(0,114,178,.15); }
.selectize-control.multi .selectize-input > div { background: var(--primary-soft); color: var(--primary); border-radius: 4px; font-weight: 500; }
.btn { border-radius: 6px; font-weight: 500; }

/* ---------- Kepala halaman ---------- */
.pk-header { margin: .25rem 0 1.5rem; padding-bottom: 1rem; border-bottom: 1px solid var(--line); }
.pk-judul { font-family: var(--serif); font-size: 1.6rem; font-weight: 700; color: var(--ink); margin: 0; letter-spacing: -.01em; }
.pk-deskripsi { color: var(--muted); margin: .35rem 0 0; max-width: 80ch; }
.hal-kepala { margin-bottom: 1rem; }
.hal-judul { font-family: var(--serif); font-size: 1.3rem; font-weight: 700; color: var(--ink); margin: 0; }
.hal-desk { color: var(--muted); margin: .2rem 0 0; max-width: 80ch; }
.filter-aktif { font-size: .85rem; color: var(--muted); margin: .5rem 0 0; }
.filter-aktif strong { color: var(--ink); font-weight: 600; }
.bagian { margin: 2rem 0 1rem; }
.bagian-judul { font-family: var(--serif); font-size: 1.1rem; font-weight: 700; color: var(--ink); margin: 0; }
.bagian-desk { color: var(--muted); font-size: .9rem; margin: .2rem 0 0; max-width: 80ch; }

/* ---------- Subnavigasi (tab bawah judul) ---------- */
.nav-underline { flex-wrap: nowrap; overflow-x: auto; white-space: nowrap; gap: 1.25rem; border-bottom: 1px solid var(--line); margin-bottom: 1.5rem;
  --bs-nav-underline-link-active-color: var(--ink); }
.nav-underline .nav-link { color: var(--muted); font-weight: 500; padding: .55rem .1rem; font-size: .95rem; }
.nav-underline .nav-link:hover { color: var(--ink); }
.nav-underline .nav-link.active { color: var(--ink); font-weight: 650; border-bottom-color: var(--primary); }

/* ---------- Grid, figur, kontrol ---------- */
.grid { display: grid; gap: 1.5rem 2.25rem; margin-bottom: .5rem; }
.g2 { grid-template-columns: repeat(2, minmax(0, 1fr)); }
.g75 { grid-template-columns: minmax(0, 7fr) minmax(0, 5fr); }
@media (max-width: 991px) { .g2, .g75 { grid-template-columns: minmax(0, 1fr); } }
.figur { margin-bottom: 2rem; min-width: 0; }
.figur-kepala { display: flex; justify-content: space-between; align-items: center; gap: 1rem; flex-wrap: wrap;
  border-bottom: 1px solid var(--line); padding-bottom: .4rem; margin-bottom: .75rem; }
.figur-judul { font-family: inherit; font-size: 1rem; font-weight: 650; color: var(--ink); margin: 0; }
.figur-aksi { display: flex; gap: .5rem; align-items: center; }
.figur-isi { min-width: 0; overflow-x: auto; }
.figur-ket { font-size: .85rem; color: var(--muted); margin: .5rem 0 0; max-width: 95ch; line-height: 1.5; }
.kontrol { background: #F7F9FB; border: 1px solid var(--line-soft); border-radius: var(--radius); padding: .9rem 1rem; margin-bottom: 1.5rem; }
.kontrol-grid { display: grid; gap: .75rem 1.5rem; grid-template-columns: repeat(auto-fit, minmax(200px, 1fr)); align-items: start; }
.kontrol .form-group, .kontrol .shiny-input-container { margin-bottom: 0; width: 100%; max-width: 100%; }
.kontrol-inline { display: flex; gap: 1.5rem; align-items: center; flex-wrap: wrap; margin-bottom: .75rem; }
.kontrol-inline .form-group, .kontrol-inline .shiny-input-container { margin-bottom: 0; }
.kunci-fase { display: flex; flex-wrap: wrap; gap: .4rem 1.25rem; font-size: .85rem; margin-bottom: .6rem; }
.kunci-fase span { display: inline-flex; align-items: center; gap: .4rem; }
.kunci-fase i { width: 12px; height: 12px; border-radius: 2px; display: inline-block; }
details.rinci { margin: .5rem 0 2rem; border-top: 1px solid var(--line); }
details.rinci > summary { cursor: pointer; font-weight: 600; color: var(--primary); padding: .6rem 0; font-size: .92rem; }
details.rinci[open] > summary { margin-bottom: .5rem; }

/* ---------- Ringkasan angka (satu baris, tanpa kotak per angka) ---------- */
.strip { display: flex; flex-wrap: wrap; border-top: 1px solid var(--line); border-bottom: 1px solid var(--line); margin: .5rem 0 1rem; }
.strip-item { flex: 1 1 170px; padding: .8rem 1rem; border-right: 1px solid var(--line-soft); min-width: 0; }
.strip-item:last-child { border-right: 0; }
.strip-label { font-size: .85rem; color: var(--muted); }
.strip-nilai { font-family: var(--serif); font-size: 1.45rem; font-weight: 700; color: var(--ink); line-height: 1.3; font-variant-numeric: tabular-nums; }
.strip-sub { font-size: .85rem; color: var(--muted); }
@media (max-width: 575px) { .strip-item { flex-basis: 45%; border-bottom: 1px solid var(--line-soft); } }
dl.info { display: grid; grid-template-columns: max-content 1fr; gap: .45rem 1.25rem; margin: 0; }
dl.info dt { font-weight: 600; color: var(--ink); }
dl.info dd { margin: 0; }
@media (max-width: 575px) { dl.info { grid-template-columns: 1fr; gap: 0; } dl.info dd { margin-bottom: .6rem; } }

/* ---------- Tabel ---------- */
.tabel-wrap { overflow-x: auto; }
.tabel-wrap table { width: 100%; border-collapse: collapse; font-size: .9rem; }
.tabel-stat table { width: 100%; table-layout: auto; color: var(--text); background: transparent; }
.tabel-stat th { padding: .5rem .65rem; color: var(--muted); background: var(--line-soft); font-weight: 700;
  white-space: nowrap; border-bottom: 1px solid var(--line); }
.tabel-stat td { padding: .5rem .65rem; color: var(--text); border-bottom: 1px solid var(--line-soft);
  vertical-align: top; font-variant-numeric: tabular-nums; }
.tabel-stat tbody tr:hover td { background: var(--line-soft); }
.tabel-wrap table.cek th { background: #F8FAFC; color: var(--muted); font-weight: 600; text-align: left; padding: .45rem .75rem; border-bottom: 1px solid var(--line); }
.tabel-wrap table.cek td { padding: .45rem .75rem; border-bottom: 1px solid var(--line-soft); vertical-align: top; }
.status { display: inline-block; font-size: .8rem; font-weight: 650; padding: .1rem .55rem; border-radius: 999px; white-space: nowrap; }
.status.lolos { background: #E3F4EC; color: #0B6B4A; }
.status.peringatan { background: var(--accent-soft); color: #9A4400; }
.status.gagal { background: #FBE9E7; color: #A3261A; }
.dataTables_wrapper { font-size: .9rem; color: var(--text); }
.dataTables_wrapper .dataTables_length, .dataTables_wrapper .dataTables_filter { margin-bottom: .6rem; }
.dataTables_wrapper .dataTables_length label, .dataTables_wrapper .dataTables_filter label { display: inline-flex; align-items: center; gap: .4rem; font-weight: 500; color: var(--muted); margin: 0; }
.dataTables_wrapper .dataTables_filter { float: right; }
.dataTables_wrapper .dataTables_length { float: left; }
.dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select { border: 1px solid #CBD3DD; border-radius: 6px; padding: .2rem .5rem; margin: 0; }
.dataTables_wrapper .dataTables_length select { width: auto; min-width: 4.5rem; padding-right: 1.6rem; }
.dataTables_wrapper .dataTables_filter input { width: 14rem; max-width: 100%; }
.dataTables_wrapper .dataTables_info { padding-top: .8rem; color: var(--muted); font-size: .85rem; }
.dataTables_wrapper .dataTables_paginate { padding-top: .6rem; }
.dataTables_wrapper .dataTables_paginate .paginate_button { border-radius: 6px !important; border: 1px solid transparent !important; padding: .2rem .65rem !important; color: var(--text) !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button:hover { background: var(--line-soft) !important; border-color: var(--line) !important; color: var(--ink) !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button.current, .dataTables_wrapper .dataTables_paginate .paginate_button.current:hover { background: var(--primary-soft) !important; border: 1px solid var(--primary) !important; color: var(--primary) !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button.disabled { opacity: .45; }
table.dataTable { margin-top: .25rem !important; }
table.dataTable thead th { background: #F8FAFC; color: var(--muted); font-weight: 600; white-space: nowrap; font-size: .85rem; border-bottom: 1px solid var(--line) !important; }
table.dataTable tbody td { font-variant-numeric: tabular-nums; padding: .4rem .75rem; }
table.dataTable.no-footer { border-bottom: 1px solid var(--line); }
.js-plotly-plot, .plot-container { max-width: 100%; }
.shiny-plot-output img { max-width: 100%; }

/* ---------- Indikator memuat dan keadaan kosong ---------- */
.html-widget.recalculating, .shiny-plot-output.recalculating { position: relative; opacity: .4; transition: opacity .2s; }
.html-widget.recalculating::after, .shiny-plot-output.recalculating::after {
  content: ""; position: absolute; top: calc(50% - 15px); left: calc(50% - 15px); width: 30px; height: 30px;
  border: 3px solid var(--line); border-top-color: var(--primary); border-radius: 50%; animation: pk-putar .8s linear infinite; }
@keyframes pk-putar { to { transform: rotate(360deg); } }
@media (prefers-reduced-motion: reduce) { .html-widget.recalculating::after, .shiny-plot-output.recalculating::after { animation-duration: 3s; } }
.htmlwidgets-error { position: static !important; top: auto !important; left: auto !important; max-width: none !important; width: 100% !important; height: auto !important; box-sizing: border-box; }
.html-widget:has(+ .htmlwidgets-error) { display: none; }
.shiny-output-error-validation { display: flex; align-items: center; justify-content: center; text-align: center; min-height: 140px;
  padding: 1.5rem; border: 1px dashed #C2CCD8; border-radius: var(--radius); background: #FAFBFC; color: var(--muted); font-weight: 500; }

/* ---------- Teks interpretasi ---------- */
.interp { max-width: 78ch; }
.interp h3 { font-family: var(--serif); font-size: 1.05rem; font-weight: 700; color: var(--ink); margin: 1.75rem 0 .5rem; }
.interp h3:first-child { margin-top: 0; }
.interp p, .interp li { line-height: 1.7; }
.interp .angka { font-weight: 650; color: var(--ink); font-variant-numeric: tabular-nums; }
.interp .sig { color: #9A4400; font-weight: 650; }
.interp .catatan { border-left: 3px solid var(--accent); background: var(--accent-soft); padding: .6rem .9rem; border-radius: 0 6px 6px 0; font-size: .92rem; margin: 1rem 0; }
.interp .rujuk { font-size: .85rem; color: var(--muted); }

/* ---------- Layar kecil ---------- */
@media (max-width: 767px) {
  .pk-judul { font-size: 1.35rem; }
  .dataTables_wrapper .dataTables_filter, .dataTables_wrapper .dataTables_length { float: none; text-align: left; }
}
)---"

js_pk <- r"---(
function pkPilih(id, tutupSidebar) {
  var $a = $('a.nav-item-pk[data-page="' + id + '"]');
  if (!$a.length) return;
  $('a.nav-item-pk').removeClass('aktif').removeAttr('aria-current');
  $a.addClass('aktif').attr('aria-current', 'page');
  Shiny.setInputValue('nav_page', id, {priority: 'event'});
  try { history.replaceState(null, '', '#' + id); } catch (err) {}
  window.scrollTo(0, 0);
  var m = document.querySelector('.bslib-sidebar-layout > .main');
  if (m) m.scrollTop = 0;
  try {
    if (tutupSidebar && window.innerWidth < 992) {
      var l = document.querySelector('.bslib-sidebar-layout');
      var t = l && l.querySelector(':scope > .collapse-toggle');
      if (t && l.getAttribute('data-bslib-sidebar-open') !== 'closed') { t.click(); }
    }
  } catch (err) {}
  setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 150);
}
$(document).on('click', 'a.nav-item-pk', function(e) { e.preventDefault(); pkPilih($(this).data('page'), true); });
$(document).on('keydown', 'a.nav-item-pk', function(e) { if (e.key === ' ') { e.preventDefault(); $(this).click(); } });
// Grafik dan tabel perlu dihitung ulang ukurannya setelah tab/lipatan dibuka
$(document).on('shown.bs.tab', function() {
  setTimeout(function() {
    $('table.dataTable').each(function() {
      if ($(this).is(':visible') && $.fn.dataTable.isDataTable(this)) {
        try { $(this).DataTable().columns.adjust(); } catch (err) {}
      }
    });
    window.dispatchEvent(new Event('resize'));
  }, 150);
});
// Pesan galat lama milik htmlwidgets tidak ikut terhapus; buang saat keluaran kembali berisi nilai
function pkBersihGalat(el) { $(el).siblings('.htmlwidgets-error').remove(); }
$(document).on('shiny:value shiny:recalculated', function(e) { var el = e.target; pkBersihGalat(el); setTimeout(function() { pkBersihGalat(el); }, 50); setTimeout(function() { pkBersihGalat(el); }, 400); });
$(document).on('shiny:error', function(e) { /* galat baru ditangani htmlwidgets */ });
document.addEventListener('toggle', function(e) {
  var d = e.target;
  if (!d || d.tagName !== 'DETAILS') return;
  setTimeout(function() {
    $(d).find('table.dataTable').each(function() { try { $(this).DataTable().columns.adjust(); } catch (err) {} });
    window.dispatchEvent(new Event('resize'));
  }, 60);
}, true);
$(document).on('shiny:connected', function() {
  var h = (location.hash || '').replace('#', '');
  if (h && $('a.nav-item-pk[data-page="' + h + '"]').length) pkPilih(h, false);
});
)---"

nav_item <- function(id, label, ikon, aktif = FALSE) {
  tags$a(href = "#", role = "button", class = paste("nav-item-pk", if (aktif) "aktif"),
         `data-page` = id, icon(ikon), span(label))
}


halaman <- function(id, judul, desk, ...) {
  nav_panel_hidden(
    id,
    div(class = "halaman",
        div(class = "hal-kepala",
            h2(class = "hal-judul", judul), p(class = "hal-desk", desk),
            uiOutput(paste0("filter_", id), class = "filter-aktif")),
        ...)
  )
}
bagian <- function(judul, desk = NULL) {
  div(class = "bagian", h2(class = "bagian-judul", judul), if (!is.null(desk)) p(class = "bagian-desk", desk))
}

figur <- function(judul, ..., aksi = NULL, ket = NULL) {
  div(class = "figur",
      div(class = "figur-kepala", h3(class = "figur-judul", judul), if (!is.null(aksi)) div(class = "figur-aksi", aksi)),
      div(class = "figur-isi", ...),
      if (!is.null(ket)) p(class = "figur-ket", ket))
}
rinci <- function(judul, ...) tags$details(class = "rinci", tags$summary(judul), ...)
unduh_btn <- function(id, label = "Unduh PNG") {
  downloadButton(id, label, icon = icon("download"), class = "btn-sm btn-outline-primary")
}
tabel_dt <- function(id) div(class = "tabel-wrap", DT::DTOutput(id))
tabel_stat <- function(id) div(class = "tabel-wrap tabel-stat", shiny::tableOutput(id))
grafik <- function(id, tinggi = 340) plotly::plotlyOutput(id, height = tinggi)


kunci_fase <- function() {
  div(class = "kunci-fase",
      span(tags$i(style = paste0("background:", pal_fase[["El Nino"]])), "El Nino (ONI ≥ +0,5 °C)"),
      span(tags$i(style = paste0("background:", pal_fase[["Netral"]])), "Netral"),
      span(tags$i(style = paste0("background:", pal_fase[["La Nina"]])), "La Nina (ONI ≤ −0,5 °C)"))
}
strip_item <- function(label, nilai, sub = NULL) {
  label <- paste(as.character(label), collapse = "")
  nilai <- if (is.null(nilai) || length(nilai) == 0L) "—" else paste(as.character(nilai), collapse = "")
  sub <- if (is.null(sub)) NULL else paste(as.character(sub), collapse = "")

  div(
    class = "strip-item",
    div(class = "strip-label", label),
    div(class = "strip-nilai", nilai),
    if (!is.null(sub)) div(class = "strip-sub", sub)
  )
}


css_skin <- r"---(
:root {
  --navy-0: #071A33; --navy-1: #0B2A4A; --navy-2: #123C6B; --biru: #1E6FD9; --langit: #5BB5F0;
  --jingga: #F28C38; --jingga-2: #D55E00; --emas: #F2B632; --tosca: #19B3A6; --ungu: #6A5ACD;
  --canvas: #EAF0F7; --kartu: #FFFFFF; --bayang: 0 1px 2px rgba(11,42,74,.06), 0 8px 24px rgba(11,42,74,.07);
  --serif: system-ui, -apple-system, "Segoe UI", Roboto, Arial, sans-serif;
}
html, body { background: var(--canvas); }
body { font-feature-settings: "tnum" 1, "cv11" 1; }
.bslib-sidebar-layout > .main { background: var(--canvas); padding: 0 !important; }
.pk-main { max-width: 1320px; padding: 0 1.5rem 3rem; }

/* ---------- Sidebar gelap ---------- */
.bslib-sidebar-layout > .sidebar { background: linear-gradient(180deg, var(--navy-0) 0%, var(--navy-1) 55%, #0F3563 100%) !important; color: #CBD8E8 !important; border-right: 0 !important; }
.bslib-sidebar-layout > .sidebar .sidebar-content { padding: 1.25rem 1.1rem 1.5rem !important; }
.bslib-sidebar-layout > .sidebar .collapse-toggle { color: #CBD8E8; }
.pk-brand { display: flex; align-items: center; gap: .75rem; border-bottom: 1px solid rgba(255,255,255,.12); padding: .25rem 0 1.1rem; }
.pk-logo { width: 42px; height: 42px; border-radius: 12px; flex: none; display: grid; place-items: center; color: #fff; font-size: 1.15rem;
  background: linear-gradient(135deg, var(--jingga) 0%, var(--emas) 100%); box-shadow: 0 6px 16px rgba(242,140,56,.35); }
.pk-brand-nama { font-family: var(--serif); font-size: 1.1rem; font-weight: 800; color: #fff; letter-spacing: .01em; }
.pk-brand-sub { color: #9FB6D1; font-size: .8rem; }
a.nav-item-pk { color: #CBD8E8; border-left: 0; border-radius: 12px; padding: .7rem .9rem; margin-bottom: .35rem; transition: background .2s, transform .2s, color .2s; }
a.nav-item-pk svg, a.nav-item-pk .fa, a.nav-item-pk .fas { color: #7FA3CC; }
a.nav-item-pk:hover { background: rgba(255,255,255,.08); color: #fff; transform: translateX(2px); }
a.nav-item-pk.aktif { background: linear-gradient(90deg, var(--biru), #2F8BF0); color: #fff; box-shadow: 0 8px 20px rgba(30,111,217,.45); }
a.nav-item-pk.aktif svg, a.nav-item-pk.aktif .fa, a.nav-item-pk.aktif .fas { color: #fff; }
.pk-filter-blok { border-top: 1px solid rgba(255,255,255,.12); }
.pk-filter-judul { color: #fff; text-transform: uppercase; letter-spacing: .08em; font-size: .72rem; }
.pk-filter-blok label.control-label { color: #9FB6D1; }
.pk-hint, .pk-side-foot { color: #8FA8C6; }
.pk-side-foot { border-top: 1px solid rgba(255,255,255,.12); }
.pk-filter-blok .form-select, .pk-filter-blok .selectize-input { background: rgba(255,255,255,.96); border: 0; border-radius: 10px; }
.pk-filter-blok .irs--shiny .irs-bar { background: var(--jingga); border-color: var(--jingga); }
.pk-filter-blok .irs--shiny .irs-handle { border-color: var(--jingga); background: #fff; }
.pk-filter-blok .irs--shiny .irs-from, .pk-filter-blok .irs--shiny .irs-to, .pk-filter-blok .irs--shiny .irs-single { background: var(--jingga); }
.pk-filter-blok .irs--shiny .irs-line { background: rgba(255,255,255,.18); border-color: transparent; }
.pk-filter-blok .irs--shiny .irs-min, .pk-filter-blok .irs--shiny .irs-max { background: rgba(255,255,255,.1); color: #CBD8E8; }
.pk-filter-blok .irs--shiny .irs-grid-text { color: #7FA3CC; }
.pk-filter-blok .irs--shiny .irs-grid-pol { background: #3A5F8C; }
.pk-filter-blok .btn-outline-secondary { color: #fff; border-color: rgba(255,255,255,.35); border-radius: 10px; }
.pk-filter-blok .btn-outline-secondary:hover { background: rgba(255,255,255,.12); border-color: #fff; color: #fff; }

/* ---------- Hero ---------- */
.pk-hero { position: relative; overflow: hidden; margin: 1.25rem 0 1rem; border-radius: 22px; color: #fff; padding: 1.75rem 2rem 1.6rem;
  background: radial-gradient(900px 300px at 85% -20%, rgba(91,181,240,.45), transparent 60%),
              radial-gradient(600px 260px at 0% 120%, rgba(242,140,56,.35), transparent 60%),
              linear-gradient(120deg, var(--navy-0) 0%, var(--navy-2) 70%, #1B5AA6 100%);
  box-shadow: 0 18px 40px rgba(11,42,74,.28); }
.pk-hero svg.kontur { position: absolute; inset: 0; width: 100%; height: 100%; opacity: .22; pointer-events: none; }
.pk-hero-baris { position: relative; display: flex; gap: 1.5rem; justify-content: space-between; align-items: flex-end; flex-wrap: wrap; }
.pk-kicker { display: inline-flex; align-items: center; gap: .5rem; font-size: .75rem; font-weight: 700; letter-spacing: .12em; text-transform: uppercase; color: #FFD9A8; margin-bottom: .6rem; }
.pk-kicker::before { content: ""; width: 26px; height: 3px; border-radius: 2px; background: var(--jingga); }
.pk-judul { color: #fff; font-family: var(--serif); font-weight: 800; font-size: clamp(1.45rem, 2.6vw, 2.15rem); line-height: 1.15; letter-spacing: -.015em; max-width: 24ch; }
.pk-judul em { font-style: normal; background: linear-gradient(90deg, #FFD08A, var(--jingga)); -webkit-background-clip: text; background-clip: text; color: transparent; }
.pk-deskripsi { color: #C9D9EC; max-width: 62ch; margin-top: .6rem; }
.pk-chips { display: flex; flex-wrap: wrap; gap: .5rem; justify-content: flex-end; }
.pk-chip { display: inline-flex; align-items: center; gap: .45rem; font-size: .8rem; font-weight: 600; color: #fff; padding: .4rem .8rem; border-radius: 999px;
  background: rgba(255,255,255,.12); border: 1px solid rgba(255,255,255,.22); backdrop-filter: blur(6px); }
.pk-chip svg, .pk-chip i { color: #FFD08A; }
.pk-header { border: 0; padding: 0; margin: 0; }

/* ---------- Chip provinsi cepat ---------- */
.pk-wilayah { background: var(--kartu); border-radius: 16px; box-shadow: var(--bayang); padding: .55rem .9rem; margin-bottom: 1.25rem; display: flex; gap: .75rem; align-items: center; flex-wrap: wrap; }
.pk-wilayah-label { font-size: .72rem; text-transform: uppercase; letter-spacing: .08em; font-weight: 700; color: var(--muted); }
.pk-wilayah .shiny-input-container { margin: 0; width: auto; }
.pk-wilayah .shiny-options-group { display: flex; flex-wrap: wrap; gap: .4rem; }
.pk-wilayah .radio-inline, .pk-wilayah .radio { margin: 0; padding: 0; }
.pk-wilayah label { cursor: pointer; margin: 0; }
.pk-wilayah input[type=radio] { position: absolute; opacity: 0; pointer-events: none; }
.pk-wilayah label > span { display: inline-block; padding: .38rem .95rem; border-radius: 999px; font-size: .88rem; font-weight: 600; color: var(--muted);
  background: #F1F5FA; border: 1px solid transparent; transition: all .18s; }
.pk-wilayah label:hover > span { background: #E3ECF7; color: var(--ink); }
.pk-wilayah input:checked + span { color: #fff; background: linear-gradient(90deg, var(--biru), #2F8BF0); box-shadow: 0 6px 14px rgba(30,111,217,.35); }
.pk-wilayah input:focus-visible + span { outline: 2px solid var(--jingga); outline-offset: 2px; }

/* ---------- Judul halaman dan subtab (pil) ---------- */
.hal-kepala { margin: .25rem 0 1rem; }
.hal-judul { font-family: var(--serif); font-weight: 800; font-size: 1.35rem; color: var(--ink); }
.hal-judul::before { content: ""; display: inline-block; width: 6px; height: 1.1em; border-radius: 3px; background: linear-gradient(var(--biru), var(--langit)); margin-right: .6rem; vertical-align: -.15em; }
.filter-aktif { margin-top: .35rem; }
.nav-underline { background: var(--kartu); border: 0; border-radius: 999px; padding: .35rem; gap: .25rem; box-shadow: var(--bayang); width: fit-content; max-width: 100%; margin-bottom: 1.5rem; }
.nav-underline .nav-link { border: 0 !important; border-radius: 999px; padding: .5rem 1.1rem; color: var(--muted); font-weight: 600; transition: background .18s, color .18s; }
.nav-underline .nav-link:hover { background: #EEF3F9; color: var(--ink); }
.nav-underline .nav-link.active { background: linear-gradient(90deg, var(--navy-2), var(--biru)); color: #fff !important; box-shadow: 0 6px 14px rgba(18,60,107,.35); }

/* ---------- Kartu (figur) ---------- */
.figur { background: var(--kartu); border-radius: 18px; box-shadow: var(--bayang); padding: 1.1rem 1.25rem 1rem; transition: transform .2s, box-shadow .2s; }
.figur:hover { transform: translateY(-2px); box-shadow: 0 2px 4px rgba(11,42,74,.07), 0 14px 32px rgba(11,42,74,.11); }
.figur-kepala { border-bottom: 1px solid var(--line-soft); }
.figur-judul { display: flex; align-items: center; gap: .6rem; font-weight: 700; }
.figur-judul::before { content: ""; width: 10px; height: 18px; border-radius: 3px; background: linear-gradient(180deg, var(--biru), var(--langit)); flex: none; }
.grid { gap: 1.25rem; }
.figur { margin-bottom: 1.25rem; }
.kontrol { background: var(--kartu); border: 0; border-radius: 16px; box-shadow: var(--bayang); }
.bagian { margin: 2rem 0 .9rem; }
.bagian-judul { font-family: var(--serif); font-weight: 800; color: var(--ink); }
.bagian-judul::after { content: ""; display: block; width: 44px; height: 3px; border-radius: 2px; margin-top: .4rem; background: linear-gradient(90deg, var(--jingga), var(--emas)); }
details.rinci { background: var(--kartu); border: 0; border-radius: 14px; box-shadow: var(--bayang); padding: 0 1.1rem; }
.shiny-output-error-validation { border-radius: 14px; background: #F6F9FD; }
.btn-primary { background: linear-gradient(90deg, var(--navy-2), var(--biru)); border: 0; border-radius: 10px; }
.btn-outline-primary { border-radius: 10px; }

/* ---------- Ringkasan angka: ubin gradasi ---------- */
.strip { display: grid; grid-template-columns: repeat(auto-fit, minmax(190px, 1fr)); gap: 1rem; border: 0; margin: .25rem 0 1.5rem; }
.strip-item { position: relative; overflow: hidden; border: 0; border-radius: 18px; padding: 1.05rem 1.2rem 1.1rem; color: #fff; min-height: 118px;
  box-shadow: 0 10px 24px rgba(11,42,74,.18); transition: transform .2s; }
.strip-item:hover { transform: translateY(-3px); }
.strip-item::after { content: ""; position: absolute; right: -28px; top: -28px; width: 110px; height: 110px; border-radius: 50%; background: rgba(255,255,255,.14); }
.strip-item::before { content: ""; position: absolute; right: 24px; bottom: -40px; width: 120px; height: 120px; border-radius: 50%; background: rgba(255,255,255,.08); }
.strip-item:nth-child(5n+1) { background: linear-gradient(135deg, #1B5AA6, #3C93F0); }
.strip-item:nth-child(5n+2) { background: linear-gradient(135deg, #D55E00, #F7A15B); }
.strip-item:nth-child(5n+3) { background: linear-gradient(135deg, #D99A0B, #F6CE57); }
.strip-item:nth-child(5n+4) { background: linear-gradient(135deg, #0E8F86, #3CD2C3); }
.strip-item:nth-child(5n+5) { background: linear-gradient(135deg, #4B3FB1, #8B7CF0); }
.strip-label { color: rgba(255,255,255,.92); font-weight: 600; position: relative; z-index: 1; }
.strip-nilai { color: #fff; font-family: var(--serif); font-weight: 800; font-size: clamp(1.4rem, 1.7vw, 1.9rem); white-space: nowrap; position: relative; z-index: 1; }
.strip-sub { color: rgba(255,255,255,.85); position: relative; z-index: 1; }
@media (max-width: 575px) { .strip-item { flex-basis: auto; border-bottom: 0; } }

/* ---------- Tabel dan interpretasi ---------- */
.tabel-wrap table.cek th, table.dataTable thead th { background: #EEF3F9; color: var(--navy-2); }
table.dataTable tbody tr:hover > td { background: #F4F8FD !important; }
.interp { background: var(--kartu); border-radius: 18px; box-shadow: var(--bayang); padding: 1.5rem 1.75rem; max-width: 86ch; }
.interp h3 { color: var(--navy-2); display: flex; align-items: center; gap: .6rem; }
.interp h3::before { content: ""; width: 8px; height: 8px; border-radius: 50%; background: var(--jingga); }

/* ---------- Footer dan gerak ---------- */
.pk-foot { margin-top: 2rem; padding: 1rem 0 0; border-top: 1px solid #D5DEEA; color: var(--muted); font-size: .85rem; display: flex; justify-content: space-between; gap: 1rem; flex-wrap: wrap; }
.tab-pane.active { animation: pk-muncul .35s ease both; }
@keyframes pk-muncul { from { opacity: 0; transform: translateY(6px); } to { opacity: 1; transform: none; } }
@media (prefers-reduced-motion: reduce) { .tab-pane.active, .figur, .strip-item, a.nav-item-pk { animation: none !important; transition: none !important; } }
@media (max-width: 767px) { .pk-main { padding: 0 .9rem 2rem; } .pk-hero { padding: 1.25rem 1.1rem; border-radius: 18px; } .pk-chips { justify-content: flex-start; } .nav-underline { border-radius: 16px; } }
)---"


latar_bawaan <- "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"
latar_uri <- local({
  f <- Filter(file.exists, c("latar.jpg", "latar.jpeg", "latar.png"))
  if (length(f) > 0) {
    mime <- if (grepl("png$", f[1], ignore.case = TRUE)) "image/png" else "image/jpeg"
    paste0("data:", mime, ";base64,", gsub("\\s", "", jsonlite::base64_enc(readBin(f[1], "raw", file.size(f[1])))))
  } else paste0("data:image/jpeg;base64,", latar_bawaan)
})
css_latar <- paste0(":root { --latar: url('", latar_uri, "'); }")

css_orbit <- r"---(
:root {
  --canvas: #050D1C; --kartu: rgba(7, 20, 44, .78); --ink: #F2F7FF; --text: #CFDDEF; --muted: #93A9C7;
  --line: rgba(130,170,230,.20); --line-soft: rgba(130,170,230,.12); --primary: #5BB5F0; --primary-soft: rgba(91,181,240,.16);
  --bayang: 0 10px 30px rgba(0,0,0,.35); --kaca: blur(12px) saturate(1.2);
  --bs-body-bg: #050D1C; --bs-body-color: #CFDDEF; --bs-border-color: rgba(130,170,230,.2); --bs-link-color: #7CC4F5;
}
html { background: #050D1C; color-scheme: dark; }
body { background: transparent !important; color: var(--text); }
/* Latar: foto malam + lapisan navy + bintang */
body::before { content: ""; position: fixed; inset: 0; z-index: -2;
  background: linear-gradient(180deg, rgba(3,9,22,.38) 0%, rgba(4,11,26,.55) 50%, rgba(3,8,20,.86) 100%), var(--latar) center 40% / cover no-repeat; }
body::after { content: ""; position: fixed; inset: 0; z-index: -1; pointer-events: none; opacity: .55;
  background-image: radial-gradient(1px 1px at 12% 18%, #fff, transparent), radial-gradient(1px 1px at 28% 72%, #cfe3ff, transparent),
    radial-gradient(1.5px 1.5px at 47% 33%, #fff, transparent), radial-gradient(1px 1px at 63% 86%, #cfe3ff, transparent),
    radial-gradient(1px 1px at 78% 22%, #fff, transparent), radial-gradient(1.5px 1.5px at 91% 58%, #cfe3ff, transparent),
    radial-gradient(1px 1px at 8% 90%, #fff, transparent), radial-gradient(1px 1px at 55% 8%, #fff, transparent),
    radial-gradient(1px 1px at 36% 48%, #cfe3ff, transparent), radial-gradient(1px 1px at 84% 92%, #fff, transparent);
  background-size: 420px 420px; }
.bslib-page-sidebar, .bslib-sidebar-layout, .bslib-sidebar-layout > .main { background: transparent !important; }
* { scrollbar-color: #2B4F86 transparent; }
::selection { background: #1E6FD9; color: #fff; }

/* Sidebar kaca gelap */
.bslib-sidebar-layout > .sidebar { background: rgba(3,10,24,.78) !important; backdrop-filter: var(--kaca); -webkit-backdrop-filter: var(--kaca);
  border-right: 1px solid var(--line) !important; }
.pk-logo { background: linear-gradient(135deg, #1E6FD9, #5BB5F0); box-shadow: 0 0 0 1px rgba(255,255,255,.2) inset, 0 0 22px rgba(91,181,240,.55); }
a.nav-item-pk.aktif { background: linear-gradient(90deg, rgba(30,111,217,.95), rgba(47,139,240,.75)); box-shadow: 0 0 22px rgba(47,139,240,.45); }
.pk-filter-blok .selectize-input, .pk-filter-blok .selectize-input input, .pk-filter-blok .form-select { color: #16212E; }
.pk-filter-blok .selectize-control.multi .selectize-input > div { background: #E3EEFA; color: #123C6B; }

/* Hero: foto terlihat jelas di sisi kanan */
.pk-hero { border: 1px solid rgba(130,170,230,.28);
  background: linear-gradient(90deg, rgba(3,10,24,.93) 0%, rgba(5,16,36,.70) 40%, rgba(6,20,46,.05) 100%), var(--latar) center 40% / cover no-repeat;
  box-shadow: 0 20px 50px rgba(0,0,0,.5), 0 0 60px rgba(30,111,217,.18); }
.pk-hero svg.kontur { opacity: .5; }
.pk-kicker { color: #8FD0FF; }
.pk-kicker::before { background: #5BB5F0; box-shadow: 0 0 10px #5BB5F0; }
.pk-judul em { background: linear-gradient(90deg, #9AD7FF, #5BB5F0 60%, #7C9CFF); -webkit-background-clip: text; background-clip: text; color: transparent; }
.pk-deskripsi { color: #B9CCE4; }
.pk-chip { background: rgba(8,22,48,.55); border-color: rgba(130,190,255,.35); }
.pk-chip svg, .pk-chip i { color: #7CC4F5; }
.pk-sat { position: absolute; right: 7%; top: 14%; color: #BFE3FF; font-size: 1.5rem; filter: drop-shadow(0 0 8px rgba(124,196,245,.9)); animation: pk-orbit 7s ease-in-out infinite alternate; }
@keyframes pk-orbit { from { transform: translate(0, 0) rotate(-12deg); } to { transform: translate(-46px, 18px) rotate(10deg); } }

/* Kartu kaca */
.figur, .kontrol, .interp, .pk-wilayah, .nav-underline, details.rinci { background: var(--kartu); border: 1px solid var(--line); box-shadow: var(--bayang);
  backdrop-filter: var(--kaca); -webkit-backdrop-filter: var(--kaca); }
.figur:hover { box-shadow: 0 16px 40px rgba(0,0,0,.45), 0 0 0 1px rgba(91,181,240,.35); }
.figur-judul::before { background: linear-gradient(180deg, #5BB5F0, #1E6FD9); box-shadow: 0 0 10px rgba(91,181,240,.7); }
.hal-judul::before { background: linear-gradient(#5BB5F0, #1E6FD9); box-shadow: 0 0 12px rgba(91,181,240,.8); }
.bagian-judul::after { background: linear-gradient(90deg, #5BB5F0, transparent); }
.interp h3 { color: #9AD7FF; }
.interp h3::before { background: #5BB5F0; box-shadow: 0 0 8px #5BB5F0; }
.interp .catatan { background: rgba(213,94,0,.15); }
.interp .sig { color: #FFB366; }
.filter-aktif strong, .figur-judul, .hal-judul, .bagian-judul, .pk-wilayah-label { color: var(--ink); }
.pk-wilayah-label { color: var(--muted); }

/* Navigasi bawah judul, chip wilayah */
.nav-underline .nav-link { color: #A9BEDA; }
.nav-underline .nav-link:hover { background: rgba(255,255,255,.08); color: #fff; }
.nav-underline .nav-link.active { background: linear-gradient(90deg, #1E6FD9, #2F8BF0); box-shadow: 0 0 18px rgba(47,139,240,.5); }
.pk-wilayah label > span { background: rgba(255,255,255,.07); color: #B6C9E2; }
.pk-wilayah label:hover > span { background: rgba(255,255,255,.14); color: #fff; }
.pk-wilayah input:checked + span { background: linear-gradient(90deg, #1E6FD9, #2F8BF0); box-shadow: 0 0 16px rgba(47,139,240,.55); color: #fff; }

/* Input di area utama */
.kontrol .form-select, .kontrol .form-control, .kontrol .selectize-input, .kontrol .selectize-input input {
  background-color: rgba(255,255,255,.07); color: #E6EEF9; border-color: rgba(150,190,240,.35); }
.kontrol .selectize-input.input-active, .kontrol .selectize-input.focus { background-color: rgba(255,255,255,.12); }
.kontrol .form-select { --bs-form-select-bg-img: url("data:image/svg+xml,%3csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 16 16'%3e%3cpath fill='none' stroke='%23CFDDEF' stroke-linecap='round' stroke-linejoin='round' stroke-width='2' d='m2 5 6 6 6-6'/%3e%3c/svg%3e"); }
.kontrol label, .kontrol .radio label, .kontrol .form-check-label, .kontrol .control-label { color: #C7D7EC; }
.kontrol .form-check-input { background-color: rgba(255,255,255,.1); border-color: rgba(150,190,240,.6); }
.kontrol .form-check-input:checked { background-color: #2F8BF0; border-color: #2F8BF0; }
.irs--shiny .irs-line { background: rgba(255,255,255,.18); border-color: transparent; }
.irs--shiny .irs-min, .irs--shiny .irs-max { background: rgba(255,255,255,.1); color: #CBD8E8; }
.irs--shiny .irs-grid-text { color: #7FA3CC; }
.irs--shiny .irs-bar { background: #F28C38; border-color: #F28C38; }
.irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single { background: #F28C38; }
.btn-outline-primary { color: #8FD0FF; border-color: rgba(143,208,255,.5); }
.btn-outline-primary:hover, .btn-outline-primary:focus { background: rgba(91,181,240,.2); color: #fff; border-color: #8FD0FF; }
.btn-outline-secondary { color: #CBD8E8; border-color: rgba(203,216,232,.4); }
details.rinci > summary { color: #8FD0FF; }
code { color: #FFB366; background: rgba(255,255,255,.06); padding: 0 .3rem; border-radius: 4px; }

/* Tabel */
table.dataTable, .tabel-wrap table { --bs-table-bg: transparent; --bs-table-color: #CFDDEF; --bs-table-striped-bg: rgba(255,255,255,.035);
  --bs-table-striped-color: #CFDDEF; --bs-table-hover-bg: rgba(91,181,240,.12); --bs-table-hover-color: #fff; --bs-table-border-color: rgba(130,170,230,.12); color: #CFDDEF; }
table.dataTable thead th, .tabel-wrap table.cek th { background: rgba(91,181,240,.10) !important; color: #A9D4FF !important; border-bottom: 1px solid var(--line) !important; }
table.dataTable tbody tr, table.dataTable tbody td { background-color: transparent; color: #CFDDEF; }
table.dataTable tbody tr:hover > td { background: rgba(91,181,240,.12) !important; }
table.dataTable.no-footer { border-bottom-color: var(--line); }
.dataTables_wrapper { color: #CFDDEF; }
.dataTables_wrapper .dataTables_length label, .dataTables_wrapper .dataTables_filter label, .dataTables_wrapper .dataTables_info { color: #93A9C7; }
.dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select { background-color: rgba(255,255,255,.07); color: #E6EEF9; border-color: rgba(150,190,240,.35); }
.dataTables_wrapper .dataTables_paginate .paginate_button { color: #CFDDEF !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button:hover { background: rgba(255,255,255,.1) !important; color: #fff !important; border-color: var(--line) !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button.current, .dataTables_wrapper .dataTables_paginate .paginate_button.current:hover { background: rgba(47,139,240,.3) !important; color: #fff !important; border-color: #5BB5F0 !important; }
.status.lolos { background: rgba(74,222,154,.16); color: #4ADE9A; }
.status.peringatan { background: rgba(255,179,102,.16); color: #FFB366; }
.status.gagal { background: rgba(255,138,128,.16); color: #FF8A80; }
.shiny-output-error-validation { background: rgba(255,255,255,.04); border-color: rgba(150,190,240,.35); color: #A9BEDA; }
.kosong { color: #A9BEDA; }
.pk-foot { border-top-color: var(--line); color: #7F97B6; }
dl.info dt { color: #E6EEF9; }

/* Grafik Plotly di atas latar gelap (warna seri tidak diubah; hanya latar, teks, dan garis bantu) */
.js-plotly-plot .main-svg { background: transparent !important; }
.js-plotly-plot .bg { fill: transparent !important; }
.js-plotly-plot .infolayer text, .js-plotly-plot .cartesianlayer .xtick text, .js-plotly-plot .cartesianlayer .ytick text { fill: #C7D7EC !important; }
.js-plotly-plot .cartesianlayer .gridlayer path, .js-plotly-plot .cartesianlayer .zerolinelayer path { stroke: rgba(160,190,230,.16) !important; }
.js-plotly-plot .cartesianlayer .crisp { stroke: rgba(160,190,230,.35) !important; }
.js-plotly-plot .cartesianlayer .plot .trace { filter: brightness(1.18); }
.js-plotly-plot .colorbar .cbbg { fill: transparent !important; }
.js-plotly-plot .legend .bg { fill: transparent !important; }
.modebar { background: transparent !important; }
.modebar-btn path { fill: #8FA8C6 !important; }
.modebar-btn:hover path, .modebar-btn.active path { fill: #fff !important; }
.html-widget.recalculating::after, .shiny-plot-output.recalculating::after { border-color: rgba(255,255,255,.2); border-top-color: #5BB5F0; }
)---"


pilihan_var <- setNames(vars, info$nama)

tab_data_ui <- halaman(
  "data", "Data", "Dataset utama, mutu data, tabel yang dapat diunduh, dan pemeriksaan dataset unggahan.",
  navset_underline(
    id = "data_sub",
    nav_panel("Ikhtisar", value = "ikhtisar",
      uiOutput("strip_data"),
      bagian("Sumber dan cakupan"),
      div(class = "grid g2",
          tags$dl(class = "info",
                  tags$dt("Iklim"), tags$dd("NASA POWER bulanan: suhu, kelembapan, curah hujan, angin, tekanan (MERRA-2, ±0,5°×0,625°) dan radiasi gelombang pendek (CERES, 1°×1°)."),
                  tags$dt("ENSO"), tags$dd("NOAA CPC Oceanic Nino Index (ONI)."),
                  tags$dt("Batas wilayah"), tags$dd("GADM level 1 (provinsi).")),
          tags$dl(class = "info",
                  tags$dt("Periode"), tags$dd("2015-2025, bulanan."),
                  tags$dt("Titik grid"), tags$dd("34 dari 153 titik grid berada di daratan Pulau Jawa. DKI Jakarta tidak memiliki titik grid, Banten 2 titik, DI Yogyakarta 1 titik."),
                  tags$dt("Radiasi"), tags$dd("Dipetakan ke sel 1°×1° yang memuat titik MERRA-2 sehingga beberapa titik berbagi nilai yang sama."))),
      bagian("Struktur dataset terfilter", "Setiap kolom pada tabel data yang sedang aktif (mengikuti filter)."),
      figur("Ringkasan kolom", tabel_dt("tab_struktur")),
      bagian("Deskripsi variabel"),
      figur("Variabel iklim", tabel_dt("tab_var"))),

    nav_panel("Kualitas data", value = "kualitas",
      bagian("Data hilang dan duplikasi", "Diperiksa pada data terfilter dan pada seluruh dataset utama."),
      figur("Pemeriksaan dasar", tabel_dt("tab_kualitas")),
      bagian("Ringkasan preprocessing"),
      figur("Evaluasi preprocessing", tabel_dt("tab_eval"),
            ket = "Sebelum = data mentah; Sesudah = data analisis (daratan Jawa, 2015-2025)."),
      bagian("Outlier", "Aturan IQR 1,5 seperti pada analisis. Outlier ditandai dan dipertahankan karena merupakan variasi iklim yang sah."),
      figur("Jumlah outlier pada data terfilter", tabel_dt("tab_outlier"),
            ket = "Global: terhadap seluruh nilai variabel. Kondisional: terhadap bulan kalender yang sama."),
      bagian("Influential observations", "Model T2M ~ PS + RH2M + CH + WS2M + SW pada klimatologi 34 titik grid (tidak mengikuti filter)."),
      div(class = "grid g75",
          figur("Cook's Distance per titik grid", grafik("plot_cook", 320), aksi = unduh_btn("unduh_cook"),
                ket = "Garis putus-putus = ambang 4/n. Batang oranye = melampaui ambang."),
          figur("Ambang dan titik terdeteksi", tabel_dt("tab_infl_ambang"), tabel_dt("tab_infl")))),

    nav_panel("Tabel dan unduhan", value = "tabel",
      figur("Data bulanan terfilter", tabel_dt("tab_data"),
            aksi = downloadButton("unduh", "Unduh data terfilter (CSV)", icon = icon("download"), class = "btn-sm btn-primary"),
            ket = "Gunakan kotak Cari dan klik judul kolom untuk mengurutkan. Berkas CSV memuat seluruh baris sesuai filter.")),

    nav_panel("Unggah dataset", value = "unggah",
      div(class = "kontrol",
          div(class = "kontrol-grid",
              uiOutput("ui_berkas"),
              div(p(class = "pk-hint", style = "margin-top:0",
                    "Dataset unggahan hanya diperiksa dan dibandingkan di halaman ini. Seluruh grafik, tabel, dan hasil analisis tetap memakai dataset utama penelitian."),
                  p(class = "pk-hint", "Format: CSV dengan kolom wajib ", tags$code("tahun"), ", ", tags$code("bulan"), ", ",
                    tags$code(paste(vars, collapse = ", ")), ". Kolom ", tags$code("id_titik"), " dan ", tags$code("provinsi"),
                    " dianjurkan."),
                  actionButton("hapus_unggahan", "Hapus unggahan", icon = icon("xmark"), class = "btn-sm btn-outline-secondary")))),
      uiOutput("hasil_unggahan"))
  ))

tab_viz_ui <- halaman(
  "visualisasi", "Visualisasi", "Grafik dikelompokkan menurut jenis analisis. Arahkan kursor untuk nilai, seret untuk memperbesar, klik ganda untuk mengembalikan.",
  uiOutput("strip_viz"),
  navset_underline(
    id = "viz_sub",

    nav_panel("Statistik deskriptif", value = "desk",
      figur("Statistik deskriptif (observasi bulanan)", tabel_dt("tab_desk"),
            ket = "CV tidak dihitung untuk suhu (°C) karena skala interval. Klik judul kolom untuk mengurutkan."),
      div(class = "grid g2",
          figur("Histogram dan kurva densitas", grafik("plot_hist", 340), aksi = unduh_btn("unduh_hist"),
                ket = "Batang = kepadatan; kurva oranye = estimasi densitas; garis putus-putus = median, garis tegas = rerata."),
          figur("Sebaran per provinsi", grafik("plot_box_prov", 340),
                aksi = tagList(radioButtons("jenis_sebaran", NULL, choices = c("Boxplot" = "box", "Violin" = "violin"), inline = TRUE),
                               unduh_btn("unduh_box_prov")),
                ket = "Boxplot: kotak = Q1-Q3, garis tengah = median, titik = pencilan. Violin: lebar = kepadatan nilai."))),

    nav_panel("Analisis temporal", value = "temporal",
      div(class = "kontrol",
          radioButtons("jenis", "Jenis nilai pada seri regional dan peta panas", choices = c("Nilai asli" = "nilai", "Anomali" = "anom"), inline = TRUE),
          uiOutput("ket_regional")),
      figur("Seri bulanan regional", grafik("plot_regional", 330), aksi = unduh_btn("unduh_regional"),
            ket = "Seri regional mencakup seluruh titik daratan sehingga tidak mengikuti filter provinsi."),
      figur("Peta panas bulan × tahun", grafik("plot_pixel", 360), aksi = unduh_btn("unduh_pixel"),
            ket = "Setiap sel = rerata regional satu bulan pada satu tahun. Anomali memakai skala biru-oranye yang berpusat di nol."),
      div(class = "grid g2",
          figur("Perubahan tahunan per provinsi", grafik("plot_tahunan", 340), aksi = unduh_btn("unduh_tahunan"),
                ket = "Curah hujan = jumlah tahunan (mm/tahun); variabel lain = rerata."),
          figur("Pola musiman per provinsi", grafik("plot_musiman", 340), aksi = unduh_btn("unduh_musiman"))),
      bagian("Tren tahunan", "Mann-Kendall dan Sen's slope pada 11 nilai tahunan (seluruh periode; daya uji rendah)."),
      div(class = "grid g2",
          figur("Tren regional", grafik("plot_tren", 320), aksi = unduh_btn("unduh_tren"),
                ket = "Batang oranye = signifikan setelah koreksi Holm; abu-abu = tidak signifikan."),
          figur("Tren per provinsi", grafik("plot_tren_prov", 320),
                ket = "* = signifikan setelah koreksi Holm. Mengikuti filter provinsi.")),
      figur("Statistik tren regional", tabel_stat("tab_tren"))),

    nav_panel("Analisis spasial", value = "spasial",
      figur("Peta rata-rata variabel", grafik("plot_peta", 450), aksi = unduh_btn("unduh_peta"),
            ket = "Kotak berwarna = titik grid MERRA-2 pada provinsi terpilih (rerata pada rentang tahun terpilih; curah hujan mm/tahun). Tidak dilakukan interpolasi; DKI Jakarta tidak memiliki titik."),
      rinci("Tabel nilai per titik grid", tabel_dt("tab_peta")),
      figur("Peta per tahun",
            sliderInput("thn_peta", "Tahun (tekan tombol putar untuk animasi)", min = 2015, max = 2025, value = 2020, step = 1, sep = "",
                        animate = animationOptions(interval = 1500, loop = TRUE), width = "100%"),
            grafik("plot_peta_thn", 450), aksi = unduh_btn("unduh_peta_thn"),
            ket = "Skala warna dikunci pada rentang seluruh tahun agar antartahun dapat dibandingkan. Mengikuti filter provinsi."),
      rinci("Tabel nilai per titik grid pada tahun terpilih", tabel_dt("tab_peta_thn")),
      figur("Peta klaster iklim", grafik("plot_klaster", 400),
            ket = "Klaster k-means pada karakteristik iklim titik grid (tidak mengikuti filter). Klaster 1 = terhangat."),
      figur("Radiasi gelombang pendek", plotOutput("plot_peta_sw", height = 340),
            ket = "Radiasi per sel CERES 1°×1° (rerata 2015-2025); tidak mengikuti filter."),
      bagian("Pola spasial dan perbedaan antarprovinsi"),
      div(class = "grid g75",
          figur("Autokorelasi spasial (Moran's I)", tabel_stat("tab_moran")),
          figur("Moran's I per variabel", grafik("plot_moran", 300), ket = "Batang oranye = signifikan setelah koreksi Holm.")),
      div(class = "grid g75",
          figur("Uji Kruskal-Wallis antarprovinsi", tabel_stat("tab_kw"),
                ket = "Banten (2 titik) dan DI Yogyakarta (1 titik) berukuran sangat kecil."),
          figur("Ukuran efek (ε²) per variabel", grafik("plot_kw", 300), ket = "Batang oranye = signifikan setelah koreksi Holm."))),

    nav_panel("Analisis ENSO", value = "enso",
      figur("Oceanic Nino Index", kunci_fase(), grafik("plot_oni", 280), aksi = unduh_btn("unduh_oni"),
            ket = "ENSO: ONI ≥ +0,5 °C (El Nino) atau ≤ −0,5 °C (La Nina) selama ≥ 5 musim tiga-bulanan berturut-turut; selain itu Netral. Mengikuti rentang tahun."),
      div(class = "grid g2",
          figur("ONI dan anomali regional (lag 0)", grafik("plot_oni_sc", 330),
                ket = "Pilih curah hujan pada filter variabel untuk melihat hubungannya dengan ONI. Titik berdekatan waktu tidak independen."),
          figur("Korelasi anomali-ONI menurut lag", grafik("plot_lag", 330), aksi = unduh_btn("unduh_lag"))),
      figur("Perbandingan antarfase ENSO (semua variabel)", tabel_stat("tab_fase"),
            ket = "Uji Kruskal-Wallis pada anomali regional (lag 0). Angka tebal oranye = p < 0,05."),
      rinci("Tabel korelasi menurut lag", tabel_stat("tab_lag"))),

    nav_panel("Hubungan dan multivariat", value = "multi",
      div(class = "kontrol",
          div(class = "kontrol-grid",
              selectInput("xv", "Sumbu X", choices = pilihan_var, selected = "PS"),
              selectInput("yv", "Sumbu Y", choices = pilihan_var, selected = "T2M"),
              selectInput("zv", "Sumbu Z (grafik 3D)", choices = pilihan_var, selected = "RH2M"),
              radioButtons("agg", "Unit analisis", choices = c("Klimatologi titik grid" = "klim", "Nilai bulanan titik" = "bln")),
              conditionalPanel("input.agg == 'bln'",
                               selectInput("warna", "Warna titik", choices = c("Provinsi" = "provinsi", "Musim" = "musim", "Fase ENSO" = "fase"))))),
      div(class = "grid g2",
          figur("Diagram sebar 2D", grafik("plot_scatter", 420), aksi = unduh_btn("unduh_scatter"),
                ket = "Garis abu kebiruan = regresi linear sederhana (deskriptif). Observasi saling bergantung secara spasial dan temporal."),
          figur("Heatmap korelasi Spearman", grafik("plot_korelasi", 420), aksi = unduh_btn("unduh_korelasi"),
                ket = "Antarenam variabel pada unit analisis di atas. Korelasi deskriptif, bukan sebab-akibat.")),
      figur("Diagram sebar 3D (klimatologi titik grid)", grafik("plot_3d", 520),
            ket = "Satu titik = rerata satu titik grid. Seret untuk memutar, gulir untuk memperbesar."),
      bagian("Regresi"),
      figur("Regresi linear berganda (T2M sebagai respons; unit: titik grid)", tabel_stat("tab_reg")),
      bagian("PCA", "Dihitung pada 34 titik grid (tidak mengikuti filter)."),
      div(class = "grid g2",
          figur("Scree plot", grafik("plot_scree", 340)),
          figur("Biplot PC1-PC2", grafik("plot_biplot", 340), aksi = unduh_btn("unduh_biplot"),
                ket = "Warna = klaster k-means; titik di luar provinsi terpilih dipudarkan. Panjang panah diskalakan hanya untuk tampilan.")),
      rinci("Eigenvalue dan loading komponen", tabel_dt("tab_eig"), tabel_dt("tab_pca")),
      bagian("Klaster"),
      div(class = "grid g75",
          figur("Dendrogram (Ward.D2)", grafik("plot_dendro", 380), aksi = unduh_btn("unduh_dendro"),
                ket = "Klasterisasi hierarkis pelengkap pada variabel terstandardisasi yang sama; warna titik = klaster k-means."),
          figur("Profil klaster", tabel_dt("tab_klaster"),
                ket = "Rerata variabel per klaster k-means (satuan variabel)."))))
)

tab_interp_ui <- halaman(
  "interpretasi", "Interpretasi", "Penjelasan hasil yang menyesuaikan variabel, tahun, dan provinsi yang dipilih pada filter.",
  navset_underline(
    id = "interp_sub",
    nav_panel("Deskriptif", value = "i_desk", div(class = "interp", uiOutput("interp_desk"))),
    nav_panel("Temporal", value = "i_temp", div(class = "interp", uiOutput("interp_temp"))),
    nav_panel("Spasial", value = "i_spasial", div(class = "interp", uiOutput("interp_spasial"))),
    nav_panel("ENSO", value = "i_enso", div(class = "interp", uiOutput("interp_enso"))),
    nav_panel("Multivariat", value = "i_multi", div(class = "interp", uiOutput("interp_multi"))),
    nav_panel("Keterbatasan", value = "i_batas", div(class = "interp", uiOutput("interp_batas")))
  ))

ui <- page_sidebar(
  window_title = paste0("Dashboard Kelompok ", NAMA_KELOMPOK, " - Iklim Pulau Jawa 2015-2025"),
  theme = tema_bs,
  fillable = FALSE,
  sidebar = sidebar(
    width = 300, bg = "#0B2A4A", fg = "#CBD8E8",
    div(class = "pk-brand",
        div(class = "pk-logo", icon("satellite")),
        div(div(class = "pk-brand-nama", "Iklim Pulau Jawa"),
            div(class = "pk-brand-sub", LABEL_KELOMPOK))),
    tags$nav(`aria-label` = "Navigasi utama",
             nav_item("data", "Data", "database", aktif = TRUE),
             nav_item("visualisasi", "Visualisasi", "chart-line"),
             nav_item("interpretasi", "Interpretasi", "book-open")),
    div(class = "pk-filter-blok",
        div(class = "pk-filter-judul", "Filter data"),
        selectInput("var", "Variabel iklim", choices = pilihan_var, selected = "T2M", width = "100%"),
        sliderInput("tahun", "Rentang tahun", min = 2015, max = 2025, value = c(2015, 2025), step = 1, sep = "", width = "100%"),
        div(selectizeInput("prov", "Provinsi", choices = prov_ada, selected = prov_ada, multiple = TRUE, width = "100%",
                           options = list(plugins = list("remove_button"), placeholder = "Pilih provinsi")),
            p(class = "pk-hint", "DKI Jakarta tidak memiliki titik grid daratan (grid lebih kasar daripada luas wilayahnya).")),
        actionButton("reset", "Atur ulang filter", icon = icon("rotate-left"), class = "btn-sm btn-outline-secondary w-100")),
    div(class = "pk-side-foot", "Sumber: NASA POWER (MERRA-2, CERES), NOAA CPC (ONI), GADM. Data reanalisis/satelit bulanan, bukan data stasiun.")
  ),
  tags$head(tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
            tags$style(HTML(css_pk)), tags$style(HTML(css_skin)), tags$style(HTML(css_latar)), tags$style(HTML(css_orbit)), tags$script(HTML(js_pk))),
  div(class = "pk-main",
      div(class = "pk-hero",
          HTML('<svg class="kontur" viewBox="0 0 1200 260" preserveAspectRatio="none" aria-hidden="true"><g fill="none" stroke="#9AD7FF" stroke-width="1.1"><ellipse cx="900" cy="190" rx="520" ry="130" transform="rotate(-8 900 190)"/><ellipse cx="900" cy="190" rx="400" ry="96" transform="rotate(-8 900 190)" stroke-dasharray="3 7"/><ellipse cx="900" cy="190" rx="620" ry="170" transform="rotate(-8 900 190)" opacity=".5"/></g></svg>'),
          span(class = "pk-sat", icon("satellite")),
          div(class = "pk-hero-baris",
              div(div(class = "pk-kicker", "Final Project EVD · ", LABEL_KELOMPOK),
                  h1(class = "pk-judul", HTML("Eksplorasi dan Visualisasi Data <em>Iklim Pulau Jawa</em> 2015-2025")),
                  p(class = "pk-deskripsi",
                    "Suhu, kelembapan, curah hujan, angin, tekanan, dan radiasi bulanan pada 34 titik grid daratan, beserta keterkaitannya dengan ENSO.")),
              div(class = "pk-chips",
                  span(class = "pk-chip", icon("calendar-days"), "2015-2025"),
                  span(class = "pk-chip", icon("location-dot"), "34 titik grid"),
                  span(class = "pk-chip", icon("satellite-dish"), "NASA POWER · NOAA ONI")))),
      div(class = "pk-wilayah",
          span(class = "pk-wilayah-label", "Wilayah"),
          radioButtons("cepat_prov", NULL, choices = c("Semua provinsi" = "semua", setNames(prov_ada, prov_ada)),
                       selected = "semua", inline = TRUE)),
      navset_hidden(id = "halaman", tab_data_ui, tab_viz_ui, tab_interp_ui),
      div(class = "pk-foot",
          span("Sumber: NASA POWER (MERRA-2, CERES), NOAA CPC (ONI), GADM level 1."),
          span(paste0("Dashboard ", LABEL_KELOMPOK, " · Universitas Airlangga"))))
)
provinsi_pendek <- function(x) x
server <- function(input, output, session) {
  observeEvent(input$nav_page, nav_select("halaman", input$nav_page))
  observeEvent(input$reset, {
    updateSelectInput(session, "var", selected = "T2M")
    updateSliderInput(session, "tahun", value = c(2015, 2025))
    updateSelectizeInput(session, "prov", selected = prov_ada)
    updateSliderInput(session, "thn_peta", value = 2020)
    updateSelectInput(session, "xv", selected = "PS")
    updateSelectInput(session, "yv", selected = "T2M")
    updateSelectInput(session, "zv", selected = "RH2M")
    updateRadioButtons(session, "agg", selected = "klim")
    updateSelectInput(session, "warna", selected = "provinsi")
    updateRadioButtons(session, "jenis", selected = "nilai")
    updateRadioButtons(session, "jenis_sebaran", selected = "box")
    updateRadioButtons(session, "cepat_prov", selected = "semua")
  })


  observeEvent(input$cepat_prov, {
    pilih <- if (identical(input$cepat_prov, "semua")) prov_ada else input$cepat_prov
    if (!setequal(pilih, input$prov)) updateSelectizeInput(session, "prov", selected = pilih)
  }, ignoreInit = TRUE)
  observeEvent(input$prov, {
    sel <- if (setequal(input$prov, prov_ada)) "semua" else if (length(input$prov) == 1) input$prov else character(0)
    if (length(sel) == 1 && !identical(sel, input$cepat_prov)) updateRadioButtons(session, "cepat_prov", selected = sel)
    if (length(sel) == 0) updateRadioButtons(session, "cepat_prov", selected = character(0))
  }, ignoreNULL = FALSE, ignoreInit = TRUE)


  teks_filter <- reactive({
    req(input$var, input$tahun)
    n_prov <- length(input$prov)
    span("Filter aktif: ", strong(info$nama[info$v == input$var]), " · ",
         strong(paste0(input$tahun[1], "-", input$tahun[2])), " · ",
         if (n_prov == 0) "belum ada provinsi dipilih" else tagList(strong(n_prov), " dari ", length(prov_ada), " provinsi"))
  })
  output$filter_data <- renderUI(teks_filter())
  output$filter_visualisasi <- renderUI(teks_filter())
  output$filter_interpretasi <- renderUI(teks_filter())

  dat <- reactive({
    shiny::validate(shiny::need(length(input$prov) > 0, "Pilih minimal satu provinsi pada filter."))
    req(input$tahun)
    d <- bulanan %>% filter(provinsi %in% input$prov, tahun >= input$tahun[1], tahun <= input$tahun[2])
    shiny::validate(shiny::need(nrow(d) > 0, "Tidak ada data pada filter yang dipilih. Ubah filter atau tekan Atur ulang filter."))
    d
  })

  unduh_png <- function(rx, nama) downloadHandler(
    filename = function() paste0(nama, "_", input$var, ".png"),
    content = function(file) ggsave(file, rx(), device = "png", width = 9, height = 5.5, dpi = 150)
  )


  output$strip_data <- renderUI({
    d <- dat()
    div(class = "strip",
        strip_item("Observasi bulanan", format(nrow(d), big.mark = "."), paste("dari", format(nrow(bulanan), big.mark = "."), "pada dataset utama")),
        strip_item("Titik grid", n_distinct(d$id_titik), paste("dari", n_distinct(bulanan$id_titik), "titik daratan")),
        strip_item("Provinsi", n_distinct(d$provinsi), paste("dari", length(prov_ada), "yang memiliki titik")),
        strip_item("Periode", paste0(input$tahun[1], "-", input$tahun[2]), paste(input$tahun[2] - input$tahun[1] + 1, "tahun")),
        strip_item("Variabel iklim", length(vars), "ditambah ONI dan fase ENSO"))
  })
  output$strip_viz <- renderUI({
    d <- dat(); v <- input$var; x <- d[[v]]; sat <- info$satuan[info$v == v]
    im <- which.max(x); in_ <- which.min(x)
    div(class = "strip",
        strip_item(paste("Rerata", tolower(info$nama[info$v == v])), fmt_id(mean(x)), sat),
        strip_item("Nilai tertinggi", fmt_id(max(x)), paste(provinsi_pendek(d$provinsi[im]), bln_lab[d$bulan[im]], d$tahun[im])),
        strip_item("Nilai terendah", fmt_id(min(x)), paste(provinsi_pendek(d$provinsi[in_]), bln_lab[d$bulan[in_]], d$tahun[in_])),
        strip_item("Simpangan baku", fmt_id(sd(x)), sat),
        strip_item("Observasi", format(length(x), big.mark = "."), paste(n_distinct(d$id_titik), "titik grid")))
  })
  output$tab_struktur <- DT::renderDT({
    d <- dat()
    ket <- c(id_titik = "Kode titik grid", provinsi = "Provinsi", lat = "Lintang (°)", lon = "Bujur (°)", tahun = "Tahun",
             bulan = "Bulan (1-12)", tanggal = "Tanggal (awal bulan)", musim = "Musim hujan/kemarau", periode = "Kelompok periode",
             setNames(nama_var[vars], vars), oni = "Oceanic Nino Index (°C)", fase = "Fase ENSO")
    jenis <- function(x) if (is.integer(x)) "bilangan bulat" else if (is.numeric(x)) "numerik" else "teks"
    out <- do.call(rbind, lapply(names(d), function(k) {
      x <- d[[k]]
      data.frame(Kolom = k, Keterangan = if (k %in% names(ket)) unname(ket[k]) else "", Tipe = jenis(x),
                 `Nilai unik` = length(unique(x)), `Data hilang` = sum(is.na(x)),
                 Minimum = if (is.integer(x)) as.character(min(x, na.rm = TRUE)) else if (is.numeric(x)) fmt_id(min(x, na.rm = TRUE)) else "",
                 Maksimum = if (is.integer(x)) as.character(max(x, na.rm = TRUE)) else if (is.numeric(x)) fmt_id(max(x, na.rm = TRUE)) else "", check.names = FALSE)
    }))
    dt_hasil(out, digit = 0)
  })
  output$tab_var <- DT::renderDT({
    d <- info[, c("kode_asli", "nama", "satuan", "agregasi_tahunan")]
    names(d) <- c("Kode NASA POWER", "Variabel", "Satuan", "Agregasi tahunan")
    dt_hasil(d)
  })
  output$tab_eval <- DT::renderDT(dt_hasil(evalprep, digit = 0))

  output$tab_kualitas <- DT::renderDT({
    d <- dat()
    kunci <- c("id_titik", "tahun", "bulan")
    fisik <- evalprep$Sesudah[grepl("batas fisik", evalprep$Aspek)]
    data.frame(
      Pemeriksaan = c("Jumlah observasi (baris)", "Sel data hilang (NA)", "Duplikasi baris menurut id_titik, tahun, bulan", "Nilai di luar batas fisik"),
      `Data terfilter` = c(nrow(d), sum(is.na(d)), sum(duplicated(d[kunci])), NA),
      `Seluruh dataset utama` = c(nrow(bulanan), sum(is.na(bulanan)), sum(duplicated(bulanan[kunci])), fisik[1]),
      check.names = FALSE) %>% dt_hasil(digit = 0)
  })
  output$tab_outlier <- DT::renderDT({
    invisible(dat())
    f <- flag_out[flag_out$provinsi %in% input$prov & flag_out$tahun >= input$tahun[1] & flag_out$tahun <= input$tahun[2], ]
    do.call(rbind, lapply(vars, function(v) {
      g <- f[[paste0("g_", v)]]; k <- f[[paste0("k_", v)]]
      data.frame(Variabel = nama_var[[v]], Observasi = nrow(f), `Outlier global` = sum(g), `Persen global (%)` = mean(g) * 100,
                 `Outlier kondisional` = sum(k), `Persen kondisional (%)` = mean(k) * 100, check.names = FALSE)
    })) %>% dt_hasil(digit = 2)
  })
  gambar_cook <- reactive({
    d <- infl[order(-infl$cook), ]; d$id_titik <- factor(d$id_titik, levels = d$id_titik)
    d$status <- factor(ifelse(d$flag_cook, "Melampaui ambang", "Di bawah ambang"), levels = c("Di bawah ambang", "Melampaui ambang"))
    d$teks <- sprintf("Titik %s (%s)<br>Cook's D = %s<br>Leverage = %s; r* = %s", d$id_titik, d$provinsi, fmt_id(d$cook, 3), fmt_id(d$hat, 3), fmt_id(d$rstud, 2))
    ggplot(d, aes(id_titik, cook, fill = status, text = teks)) + geom_col() +
      geom_hline(yintercept = attr(infl, "ambang")[["cook"]], linetype = "dashed", colour = "#64748B") +
      scale_fill_manual(values = c(`Di bawah ambang` = kol_netral, `Melampaui ambang` = kol_aksen), name = NULL, drop = FALSE) +
      labs(title = "Cook's Distance per titik grid", subtitle = "Garis putus-putus: ambang 4/n", x = "Titik grid (urut menurut Cook's D)", y = "Cook's Distance") + tema +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 9))
  })
  output$plot_cook <- plotly::renderPlotly(ke_plotly(gambar_cook()))
  output$unduh_cook <- unduh_png(gambar_cook, "cooks_distance")
  output$tab_infl_ambang <- DT::renderDT({
    a <- attr(infl, "ambang")
    data.frame(Ukuran = c("Leverage (hat)", "Studentized residual", "Cook's Distance"),
               Ambang = c(paste0("> 2p/n = ", fmt_id(a[["hat"]], 3)), "|r*| > 3", paste0("> 4/n = ", fmt_id(a[["cook"]], 3))),
               `Titik terdeteksi` = c(sum(infl$flag_hat), sum(infl$flag_rstud), sum(infl$flag_cook)), check.names = FALSE) %>% dt_hasil(digit = 0)
  })
  output$tab_infl <- DT::renderDT({
    d <- infl[infl$flag_hat | infl$flag_rstud | infl$flag_cook, c("id_titik", "provinsi", "hat", "rstud", "cook")]
    names(d) <- c("Titik", "Provinsi", "Leverage", "r*", "Cook's D")
    dt_hasil(d[order(-d$`Cook's D`), ], digit = 3)
  })

  output$tab_data <- DT::renderDT({
    dat() %>% select(id_titik, provinsi, tahun, bulan, all_of(vars), oni, fase) %>%
      dt_hasil(paging = TRUE, digit = 2, halaman = 10)
  })
  output$unduh <- downloadHandler(
    filename = function() paste0("data_iklim_jawa_", input$tahun[1], "_", input$tahun[2], ".csv"),
    content = function(file) utils::write.csv(dat(), file, row.names = FALSE, fileEncoding = "UTF-8")
  )


  output$tab_desk <- DT::renderDT({
    d <- dat()
    do.call(rbind, lapply(vars, function(v) {
      x <- d[[v]]
      data.frame(Variabel = nama_var[[v]], n = length(x), Rerata = mean(x), Median = median(x), SD = sd(x),
                 Minimum = min(x), Q1 = unname(quantile(x, .25)), Q3 = unname(quantile(x, .75)), Maksimum = max(x),
                 `CV (%)` = ifelse(v == "T2M", NA, sd(x) / mean(x) * 100), check.names = FALSE)
    })) %>% dt_hasil(digit = 2)
  })
  gambar_hist <- reactive({
    d <- dat(); v <- input$var; x <- d[[v]]
    ggplot(d, aes(x = .data[[v]])) +
      geom_histogram(aes(y = after_stat(density)), bins = 30, fill = kol_lembut, colour = "white") +
      geom_density(colour = kol_aksen, linewidth = 0.8) +
      geom_vline(xintercept = mean(x), colour = "#5C86C4", linewidth = 0.6) +
      geom_vline(xintercept = median(x), colour = "#5C86C4", linewidth = 0.6, linetype = "dashed") +
      labs(title = paste("Distribusi", tolower(nama_var[[v]])),
           subtitle = sprintf("n = %s; rerata = %s; median = %s", format(length(x), big.mark = "."), fmt_id(mean(x)), fmt_id(median(x))),
           x = nama_var[[v]], y = "Kepadatan") + tema
  })
  output$plot_hist <- plotly::renderPlotly(ke_plotly(gambar_hist(), tooltip = c("x", "y")))
  output$unduh_hist <- unduh_png(gambar_hist, "histogram")

  gambar_box <- reactive({
    d <- dat(); v <- input$var
    g <- ggplot(d, aes(provinsi, .data[[v]], fill = provinsi))
    g <- if (input$jenis_sebaran == "violin") {
      g + geom_violin(linewidth = 0.4, alpha = 0.9, scale = "width") +
        geom_boxplot(width = 0.12, fill = "white", outlier.shape = NA, linewidth = 0.4)
    } else g + geom_boxplot(outlier.size = 0.8, outlier.alpha = 0.5, linewidth = 0.4)
    g + scale_fill_manual(values = pal_prov, guide = "none") +
      labs(title = paste(if (input$jenis_sebaran == "violin") "Violin" else "Sebaran", tolower(nama_var[[v]]), "per provinsi"), x = NULL, y = nama_var[[v]]) + tema +
      theme(axis.text.x = element_text(angle = 20, hjust = 1))
  })
  output$plot_box_prov <- plotly::renderPlotly(ke_plotly(gambar_box(), tooltip = "y"))
  output$unduh_box_prov <- unduh_png(gambar_box, "sebaran_provinsi")


  gambar_tahunan <- reactive({
    v <- input$var
    nm <- info$nama[info$v == v]; sat <- ifelse(v == "CH", "mm/tahun", info$satuan[info$v == v])
    d <- tahunan_titik(dat(), v) %>% group_by(provinsi, tahun) %>% summarise(x = mean(x), .groups = "drop") %>%
      mutate(teks = sprintf("%s<br>Tahun %d<br>%s: %s %s", provinsi, tahun, nm, fmt_id(x), sat))
    ggplot(d, aes(tahun, x, colour = provinsi)) + geom_line(linewidth = 0.9) + geom_point(aes(text = teks), size = 2) +
      scale_colour_manual(values = pal_prov, name = "Provinsi") + scale_x_continuous(breaks = 2015:2025) +
      labs(title = paste("Perubahan tahunan:", tolower(nama_thn[[v]])), x = "Tahun", y = nama_thn[[v]]) + tema
  })
  output$plot_tahunan <- plotly::renderPlotly(ke_plotly(gambar_tahunan()))
  output$unduh_tahunan <- unduh_png(gambar_tahunan, "perubahan_tahunan")

  gambar_musiman <- reactive({
    v <- input$var
    nm <- info$nama[info$v == v]; sat <- info$satuan[info$v == v]
    d <- dat() %>% group_by(provinsi, bulan) %>% summarise(x = mean(.data[[v]]), .groups = "drop") %>%
      mutate(teks = sprintf("%s<br>%s<br>%s: %s %s", provinsi, bln_lab[bulan], nm, fmt_id(x), sat))
    ggplot(d, aes(bulan, x, colour = provinsi)) + geom_line(linewidth = 0.9) + geom_point(aes(text = teks), size = 2) +
      scale_colour_manual(values = pal_prov, name = "Provinsi") + scale_x_continuous(breaks = 1:12, labels = bln_lab) +
      labs(title = paste("Pola musiman:", tolower(nama_var[[v]])), x = "Bulan", y = nama_var[[v]]) + tema
  })
  output$plot_musiman <- plotly::renderPlotly(ke_plotly(gambar_musiman()))
  output$unduh_musiman <- unduh_png(gambar_musiman, "pola_musiman")

  output$ket_regional <- renderUI({
    p(class = "pk-hint", if (input$jenis == "anom") {
      "Anomali = selisih nilai bulanan terhadap rerata bulan kalender yang sama (klimatologi 2015-2025); untuk curah hujan dinyatakan dalam persen. Garis putus-putus = nol."
    } else {
      "Nilai asli = rerata seluruh titik daratan pada setiap bulan."
    })
  })
  gambar_regional <- reactive({
    v <- input$var
    d <- regional %>% filter(variabel == v, tahun >= input$tahun[1], tahun <= input$tahun[2])
    shiny::validate(shiny::need(nrow(d) > 0, "Tidak ada data."))
    d$y <- if (input$jenis == "anom") { if (v == "CH") d$anom_pct else d$anom } else d$nilai
    yl <- if (input$jenis == "anom") { if (v == "CH") "Anomali curah hujan (%)" else paste("Anomali", nama_var[[v]]) } else nama_var[[v]]
    d$teks <- sprintf("%s %d<br>%s: %s", bln_lab[d$bulan], d$tahun, yl, fmt_id(d$y))
    ggplot(d, aes(tanggal, y)) +
      { if (input$jenis == "anom") geom_hline(yintercept = 0, colour = "grey65", linetype = "dashed") } +
      geom_line(colour = kol_primer, linewidth = 0.7) +
      geom_point(aes(text = teks), colour = kol_primer, size = 1.2, alpha = 0.6) +
      labs(title = paste("Seri bulanan regional:", tolower(nama_var[[v]])), x = "Waktu", y = yl) + tema
  })
  output$plot_regional <- plotly::renderPlotly(ke_plotly(gambar_regional()))
  output$unduh_regional <- unduh_png(gambar_regional, "seri_regional")
  gambar_pixel <- reactive({
    v <- input$var
    d <- regional %>% filter(variabel == v, tahun >= input$tahun[1], tahun <= input$tahun[2])
    shiny::validate(shiny::need(nrow(d) > 0, "Tidak ada data."))
    anom <- input$jenis == "anom"
    d$y <- if (anom) { if (v == "CH") d$anom_pct else d$anom } else d$nilai
    yl <- if (anom) { if (v == "CH") "Anomali curah hujan (%)" else paste("Anomali", nama_var[[v]]) } else nama_var[[v]]
    d$teks <- sprintf("%s %d<br>%s: %s", bln_lab[d$bulan], d$tahun, yl, fmt_id(d$y))
    skala <- if (anom) {
      b <- max(abs(d$y), na.rm = TRUE); if (!is.finite(b) || b == 0) b <- 1
      scale_fill_gradient2(low = "#0072B2", mid = "#F7F7F7", high = "#D55E00", limits = c(-b, b), name = yl)
    } else scale_fill_viridis_c(option = opsi_viridis, name = yl)
    ggplot(d, aes(factor(tahun), factor(bulan, levels = 12:1, labels = rev(bln_lab)), fill = y, text = teks)) +
      geom_tile(colour = "white", linewidth = 0.4) + skala +
      labs(title = paste("Peta panas bulan × tahun:", tolower(yl)), x = "Tahun", y = "Bulan") + tema +
      theme(panel.grid = element_blank(), legend.key.width = grid::unit(1.5, "cm"))
  })
  output$plot_pixel <- plotly::renderPlotly(ke_plotly(gambar_pixel()))
  output$unduh_pixel <- unduh_png(gambar_pixel, "peta_panas_bulan_tahun")
  gambar_tren <- reactive({
    d <- tren; d$nama <- info$nama[match(d$variabel, info$v)]; d$signif <- factor(ifelse(d$p_holm < 0.05, "Signifikan (Holm)", "Tidak signifikan"), levels = c("Tidak signifikan", "Signifikan (Holm)"))
    d$teks <- sprintf("%s<br>Sen's slope: %s %% per dekade<br>τ Kendall = %s; p Holm = %s", d$nama,
                      fmt_id(d$persen_dekade), fmt_id(d$tau, 2), fmt_p_id(d$p_holm))
    ggplot(d, aes(reorder(nama, persen_dekade), persen_dekade, fill = signif, text = teks)) + geom_col() + coord_flip() +
      scale_fill_manual(values = c(`Tidak signifikan` = kol_netral, `Signifikan (Holm)` = kol_aksen), name = NULL, drop = FALSE) +
      labs(title = "Sen's slope relatif per dekade (regional)", x = NULL, y = "% rerata per dekade") + tema
  })
  output$plot_tren <- plotly::renderPlotly(ke_plotly(gambar_tren()))
  output$unduh_tren <- unduh_png(gambar_tren, "tren_regional")
  output$tab_tren <- shiny::renderTable({
    d <- tren %>% dplyr::transmute(Variabel = info$nama[match(variabel, info$v)], n, `τ Kendall` = tau,
                                   `p mentah` = p, `p Holm` = p_holm, `Sen/tahun` = sen,
                                   `Sen/dekade` = sen_dekade, `% per dekade` = persen_dekade,
                                   Kesimpulan = kesimpulan)
    siapkan_tabel_statistik(d, kolom_p = c("p mentah", "p Holm"))
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%",
  digits = 3, na = "—", rownames = FALSE)
  output$plot_tren_prov <- plotly::renderPlotly({
    d <- tren_prov %>% filter(provinsi %in% input$prov)
    shiny::validate(shiny::need(nrow(d) > 0, "Pilih minimal satu provinsi."))
    d$variabel <- factor(d$variabel, levels = vars)
    d$teks <- sprintf("%s<br>%s<br>τ Kendall = %s; p Holm = %s", d$provinsi, nama_var[as.character(d$variabel)],
                      fmt_id(d$tau, 2), fmt_p_id(d$p_holm))
    ke_plotly(ggplot(d, aes(variabel, provinsi, fill = tau, text = teks)) + geom_tile(colour = "white") +
      geom_text(aes(label = paste0(sprintf("%.2f", tau), ifelse(p_holm < 0.05, "*", ""))), size = 3.2) +
      scale_fill_gradient2(low = "#0072B2", mid = "white", high = "#D55E00", limits = c(-1, 1), name = "τ Kendall") +
      scale_x_discrete(labels = c(T2M = "Suhu", RH2M = "Kelembapan", CH = "Curah hujan", WS2M = "Angin", PS = "Tekanan", SW = "Radiasi")) +
      labs(title = "Tren tahunan per provinsi (τ Kendall)", subtitle = "* = signifikan setelah koreksi Holm", x = NULL, y = NULL) + tema +
      theme(legend.key.width = grid::unit(1.5, "cm"), axis.text.x = element_text(angle = 30, hjust = 1)))
  })

  data_peta <- reactive({
    tahunan_titik(dat(), input$var) %>%
      group_by(id_titik, provinsi, lon, lat) %>% summarise(x = mean(x), .groups = "drop")
  })
  gambar_peta <- reactive({
    v <- input$var
    d <- data_peta()
    m <- st_as_sf(d, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
    ggplot() + peta_dasar(titik_di_luar(d$id_titik)) +
      geom_sf(data = m, aes(colour = x), shape = 15, size = 5) +
      scale_colour_viridis_c(option = opsi_viridis, name = nama_thn[[v]]) +
      labs(title = paste("Rata-rata", tolower(nama_thn[[v]]), input$tahun[1], "-", input$tahun[2])) +
      theme(legend.key.width = grid::unit(2, "cm"))
  })
  output$plot_peta <- plotly::renderPlotly({
    v <- input$var
    d <- data_peta()
    d$teks <- sprintf("Titik %s (%s)<br>%s: %s<br>Bujur %s, Lintang %s", d$id_titik, d$provinsi,
                      nama_thn[[v]], fmt_id(d$x), fmt_id(d$lon, 2), fmt_id(d$lat, 2))
    peta_plotly(d, judul_legenda = nama_thn[[v]], tinggi = 430)
  })
  output$unduh_peta <- unduh_png(gambar_peta, "peta")
  output$tab_peta <- DT::renderDT({
    d <- data_peta() %>% arrange(desc(x))
    out <- data.frame(Titik = d$id_titik, Provinsi = d$provinsi, Bujur = d$lon, Lintang = d$lat, Nilai = d$x, check.names = FALSE)
    names(out)[5] <- nama_thn[[input$var]]
    dt_hasil(out, paging = TRUE, digit = 2, halaman = 5)
  })

  semua_tahunan <- reactive(tahunan_titik(bulanan, input$var))
  data_peta_thn <- reactive({
    req(input$prov, input$thn_peta)
    d <- semua_tahunan() %>% filter(tahun == input$thn_peta, provinsi %in% input$prov)
    shiny::validate(shiny::need(nrow(d) > 0, "Tidak ada data untuk filter yang dipilih."))
    d
  })
  gambar_peta_thn <- reactive({
    v <- input$var
    d <- data_peta_thn()
    m <- st_as_sf(d, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
    ggplot() + peta_dasar(titik_di_luar(d$id_titik)) +
      geom_sf(data = m, aes(colour = x), shape = 15, size = 5) +
      scale_colour_viridis_c(option = opsi_viridis, limits = range(semua_tahunan()$x), name = nama_thn[[v]]) +
      labs(title = paste(nama_thn[[v]], "tahun", input$thn_peta), subtitle = "Skala warna tetap untuk seluruh tahun") +
      theme(legend.key.width = grid::unit(2, "cm"))
  })
  output$plot_peta_thn <- plotly::renderPlotly({
    v <- input$var
    d <- data_peta_thn()
    d$teks <- sprintf("Titik %s (%s)<br>Tahun %d<br>%s: %s", d$id_titik, d$provinsi, input$thn_peta,
                      nama_thn[[v]], fmt_id(d$x))
    peta_plotly(d, judul_legenda = nama_thn[[v]], skala = range(semua_tahunan()$x), tinggi = 430)
  })
  output$unduh_peta_thn <- unduh_png(gambar_peta_thn, "peta_tahun")
  output$tab_peta_thn <- DT::renderDT({
    d <- data_peta_thn() %>% arrange(desc(x))
    out <- data.frame(Titik = d$id_titik, Provinsi = d$provinsi, Bujur = d$lon, Lintang = d$lat, Nilai = d$x, check.names = FALSE)
    names(out)[5] <- nama_thn[[input$var]]
    dt_hasil(out, paging = TRUE, digit = 2, halaman = 5)
  })
  output$plot_peta_sw <- renderPlot(bg = "transparent", {
    ggplot() +
      geom_tile(data = sw_sel, aes(lon_sel, lat_sel, fill = SW), width = 1, height = 1, colour = "white", alpha = 0.95) +
      geom_sf(data = prov_sf, fill = NA, colour = "#7C93B0", linewidth = 0.3) +
      geom_sf_text(data = prov_lab, aes(label = provinsi), size = 2.7, colour = "#7C93B0", fontface = "italic") +
      scale_fill_viridis_c(option = opsi_viridis, name = nama_var[["SW"]]) +
      coord_sf(xlim = c(105, 114.8), ylim = c(-8.9, -5.7)) +
      labs(title = "Radiasi gelombang pendek per sel 1°×1° (rerata 2015-2025)", x = "Bujur", y = "Lintang") + tema +
      theme(legend.key.width = grid::unit(2, "cm"), text = element_text(colour = "#C7D7EC"), axis.text = element_text(colour = "#C7D7EC"), axis.title = element_text(colour = "#C7D7EC"),
            plot.title = element_text(colour = "#F2F7FF"), legend.text = element_text(colour = "#C7D7EC"), legend.title = element_text(colour = "#C7D7EC"),
            plot.background = element_rect(fill = NA, colour = NA), panel.background = element_rect(fill = NA, colour = NA),
            panel.grid = element_line(colour = "#FFFFFF22"), legend.background = element_rect(fill = NA, colour = NA))
  })
  output$plot_klaster <- plotly::renderPlotly({
    lv <- sort(unique(titik$klaster))
    d <- titik
    d$grup <- d$klaster
    d$teks <- sprintf("Titik %s (%s)<br>%s", d$id_titik, d$provinsi, d$klaster)
    peta_plotly(d, kategori = as.list(setNames(pal_klaster[seq_along(lv)], lv)), tinggi = 400)
  })
  output$tab_klaster <- DT::renderDT(dt_hasil(profil, digit = 2))


  output$tab_moran <- shiny::renderTable({
    d <- moran %>% dplyr::transmute(Variabel = info$nama[match(Variabel, info$v)], `Moran's I` = I,
                                   `E[I]` = E_I, `p-value` = p, `p Holm` = p_holm, Kesimpulan)
    siapkan_tabel_statistik(d, kolom_p = c("p-value", "p Holm"))
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%",
  digits = 3, na = "—", rownames = FALSE)
  output$tab_kw <- shiny::renderTable({
    d <- kw_prov %>% dplyr::transmute(Variabel = info$nama[match(variabel, info$v)], H, df,
                                     `p-value` = p, `p Holm` = p_holm, `ε²` = epsilon2,
                                     Kesimpulan = kesimpulan)
    siapkan_tabel_statistik(d, kolom_p = c("p-value", "p Holm"))
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%",
  digits = 3, na = "—", rownames = FALSE)
  output$plot_moran <- plotly::renderPlotly({
    d <- moran; d$nama <- info$nama[match(d$Variabel, info$v)]; d$signif <- factor(ifelse(d$p_holm < 0.05, "Signifikan (Holm)", "Tidak signifikan"), levels = c("Tidak signifikan", "Signifikan (Holm)"))
    d$teks <- sprintf("%s<br>Moran's I = %s<br>p Holm = %s<br>%s", d$nama, fmt_id(d$I, 3), fmt_p_id(d$p_holm), d$Kesimpulan)
    ke_plotly(ggplot(d, aes(reorder(nama, I), I, fill = signif, text = teks)) + geom_col() + coord_flip() +
      scale_fill_manual(values = c(`Tidak signifikan` = kol_netral, `Signifikan (Holm)` = kol_aksen), name = NULL, drop = FALSE) +
      labs(x = NULL, y = "Moran's I") + tema)
  })
  output$plot_kw <- plotly::renderPlotly({
    d <- kw_prov; d$nama <- info$nama[match(d$variabel, info$v)]; d$signif <- factor(ifelse(d$p_holm < 0.05, "Signifikan (Holm)", "Tidak signifikan"), levels = c("Tidak signifikan", "Signifikan (Holm)"))
    d$teks <- sprintf("%s<br>H = %s; ε² = %s<br>p Holm = %s<br>%s", d$nama, fmt_id(d$H, 2), fmt_id(d$epsilon2, 3), fmt_p_id(d$p_holm), d$kesimpulan)
    ke_plotly(ggplot(d, aes(reorder(nama, epsilon2), epsilon2, fill = signif, text = teks)) + geom_col() + coord_flip() +
      scale_fill_manual(values = c(`Tidak signifikan` = kol_netral, `Signifikan (Holm)` = kol_aksen), name = NULL, drop = FALSE) +
      labs(x = NULL, y = "Ukuran efek ε²") + tema)
  })

  gambar_oni <- reactive({
    d <- oni %>% filter(tahun >= input$tahun[1], tahun <= input$tahun[2]) %>%
      mutate(teks = sprintf("%s %d<br>ONI: %s °C<br>Fase: %s", bln_lab[bulan], tahun, fmt_id(oni), as.character(fase)))
    ggplot(d, aes(tanggal, oni, fill = fase, text = teks)) + geom_col(width = 25) +
      geom_hline(yintercept = c(-0.5, 0.5), linetype = "dashed", colour = "#64748B") +
      scale_fill_manual(values = pal_fase, name = "Fase ENSO", drop = FALSE) +
      labs(title = "Oceanic Nino Index (ONI) dan fase episode ENSO", x = "Waktu", y = "ONI (°C)") + tema
  })
  output$plot_oni <- plotly::renderPlotly(ke_plotly(gambar_oni()))
  output$unduh_oni <- unduh_png(gambar_oni, "oni")

  output$plot_oni_sc <- plotly::renderPlotly({
    v <- input$var
    d <- regional %>% filter(variabel == v, tahun >= input$tahun[1], tahun <= input$tahun[2])
    d$y <- if (v == "CH") d$anom_pct else d$anom
    d$teks <- sprintf("%s %d<br>ONI: %s °C<br>Anomali: %s<br>Fase: %s", bln_lab[d$bulan], d$tahun, fmt_id(d$oni), fmt_id(d$y), as.character(d$fase))
    ke_plotly(ggplot(d, aes(oni, y)) + geom_hline(yintercept = 0, colour = "grey60") + geom_vline(xintercept = 0, colour = "grey60") +
      geom_point(aes(colour = fase, text = teks), size = 2.2, alpha = 0.85) + geom_smooth(method = "lm", se = FALSE, colour = "#9DB4D3", formula = y ~ x) +
      scale_colour_manual(values = pal_fase, name = "Fase ENSO", drop = FALSE) +
      labs(title = paste("ONI dan anomali", tolower(info$nama[info$v == v]), "regional (lag 0)"),
           subtitle = "Titik berdekatan waktu tidak independen",
           x = "ONI (°C)", y = ifelse(v == "CH", "Anomali (%)", paste0("Anomali (", info$satuan[info$v == v], ")"))) + tema)
  })
  gambar_lag <- reactive({
    d <- enso_lag %>% filter(variabel == input$var)
    d$signif <- factor(ifelse(d$p_holm < 0.05, "p Holm < 0,05", "p Holm ≥ 0,05"), levels = c("p Holm ≥ 0,05", "p Holm < 0,05"))
    d$teks <- sprintf("Lag %d bulan<br>ρ = %s<br>p Holm = %s<br>%s", d$lag, fmt_id(d$rho, 3), fmt_p_id(d$p_holm),
                      ifelse(d$signif == "p Holm < 0,05", "signifikan", "tidak signifikan"))
    ggplot(d, aes(lag, rho)) + geom_hline(yintercept = 0, colour = "grey60") +
      geom_line(colour = kol_primer) + geom_point(aes(shape = signif, text = teks), size = 3, colour = kol_aksen) +
      scale_x_continuous(breaks = 0:6) +
      scale_shape_manual(values = c(`p Holm ≥ 0,05` = 1, `p Holm < 0,05` = 16), name = NULL, drop = FALSE) +
      labs(title = paste("Korelasi anomali", tolower(info$nama[info$v == input$var]), "dengan ONI"),
           x = "Lag ONI (bulan)", y = "Korelasi Spearman (ρ)") + tema
  })
  output$plot_lag <- plotly::renderPlotly(ke_plotly(gambar_lag()))
  output$unduh_lag <- unduh_png(gambar_lag, "korelasi_lag")
  output$tab_lag <- shiny::renderTable({
    d <- enso_lag %>% dplyr::filter(variabel == input$var) %>%
      dplyr::transmute(`Lag (bulan)` = lag, n, `Spearman ρ` = rho, `n efektif` = n_eff,
                       `p naif` = p_naif, `p (n efektif)` = p_adj, `p Holm (42 uji)` = p_holm)
    siapkan_tabel_statistik(d, kolom_p = c("p naif", "p (n efektif)", "p Holm (42 uji)"))
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%",
  digits = 3, na = "—", rownames = FALSE)
  output$tab_fase <- shiny::renderTable({
    d <- enso_fase %>% dplyr::transmute(Variabel = info$nama[match(variabel, info$v)], H, df,
                                       `p-value` = p, `p Holm` = p_holm, `ε²` = epsilon2,
                                       `Rerata La Nina`, `Rerata Netral`, `Rerata El Nino`)
    siapkan_tabel_statistik(d, kolom_p = c("p-value", "p Holm"))
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%",
  digits = 3, na = "—", rownames = FALSE)

  gambar_scatter <- reactive({
    xv <- input$xv; yv <- input$yv
    shiny::validate(shiny::need(xv != yv, "Pilih dua variabel yang berbeda."))
    d <- dat()
    if (input$agg == "klim") {
      dx <- tahunan_titik(d, xv) %>% group_by(id_titik, provinsi) %>% summarise(x = mean(x), .groups = "drop")
      dy <- tahunan_titik(d, yv) %>% group_by(id_titik) %>% summarise(y = mean(x), .groups = "drop")
      p <- inner_join(dx, dy, by = "id_titik"); kolom <- "provinsi"
      lx <- if (xv == "CH") nama_thn[[xv]] else nama_var[[xv]]; ly <- if (yv == "CH") nama_thn[[yv]] else nama_var[[yv]]
      p$teks <- sprintf("Titik %s (%s)<br>%s: %s<br>%s: %s", p$id_titik, p$provinsi, lx, fmt_id(p$x), ly, fmt_id(p$y))
    } else {
      p <- d %>% transmute(id_titik, x = .data[[xv]], y = .data[[yv]], provinsi, musim, fase, tahun, bulan)
      kolom <- input$warna; lx <- nama_var[[xv]]; ly <- nama_var[[yv]]
      p$teks <- sprintf("Titik %s (%s)<br>%s %d<br>%s: %s<br>%s: %s", p$id_titik, p$provinsi, bln_lab[p$bulan], p$tahun,
                        lx, fmt_id(p$x), ly, fmt_id(p$y))
    }
    shiny::validate(shiny::need(nrow(p) >= 3, "Data terlalu sedikit untuk ditampilkan."))
    p$grup <- p[[kolom]]
    rho <- suppressWarnings(cor(p$x, p$y, method = "spearman"))
    skala <- switch(kolom,
      provinsi = scale_colour_manual(values = pal_prov, name = "Provinsi"),
      musim = scale_colour_manual(values = pal_musim, name = "Musim"),
      fase = scale_colour_manual(values = pal_fase, name = "Fase ENSO", na.value = "grey70"))
    ggplot(p, aes(x, y, colour = grup)) +
      geom_point(aes(text = teks), size = ifelse(input$agg == "klim", 3, 1.4), alpha = ifelse(input$agg == "klim", 0.9, 0.5)) +
      geom_smooth(aes(group = 1), method = "lm", se = FALSE, colour = "#9DB4D3", linewidth = 0.6, formula = y ~ x) +
      skala +
      labs(title = paste(ly, "terhadap", tolower(lx)),
           subtitle = sprintf("n = %d; Spearman ρ = %.2f (deskriptif; observasi tidak independen)", nrow(p), rho),
           x = lx, y = ly) + tema
  })
  output$plot_scatter <- plotly::renderPlotly(ke_plotly(gambar_scatter()))
  output$unduh_scatter <- unduh_png(gambar_scatter, "hubungan")
  eks3d <- function(judul) list(title = list(text = judul, font = list(color = "#CBD8E8")), color = "#CBD8E8", gridcolor = "rgba(160,190,230,.25)",
                                zerolinecolor = "rgba(160,190,230,.35)", backgroundcolor = "rgba(8,20,44,.55)", showbackground = TRUE)
  output$plot_3d <- plotly::renderPlotly({
    xv <- input$xv; yv <- input$yv; zv <- input$zv
    shiny::validate(shiny::need(length(unique(c(xv, yv, zv))) == 3, "Pilih tiga variabel yang berbeda (sumbu X, Y, dan Z)."))
    d <- dat()
    rata <- function(v) tahunan_titik(d, v) %>% group_by(id_titik) %>% summarise(!!v := mean(x), .groups = "drop")
    p <- distinct(d, id_titik, provinsi) %>% inner_join(rata(xv), by = "id_titik") %>%
      inner_join(rata(yv), by = "id_titik") %>% inner_join(rata(zv), by = "id_titik")
    lab <- function(v) if (v == "CH") nama_thn[[v]] else nama_var[[v]]
    p$teks <- sprintf("Titik %s (%s)<br>%s: %s<br>%s: %s<br>%s: %s", p$id_titik, p$provinsi,
                      lab(xv), fmt_id(p[[xv]]), lab(yv), fmt_id(p[[yv]]), lab(zv), fmt_id(p[[zv]]))
    g <- plotly::plot_ly(p, x = p[[xv]], y = p[[yv]], z = p[[zv]], type = "scatter3d", mode = "markers",
                         color = ~provinsi, colors = pal_prov, text = ~teks, hoverinfo = "text",
                         marker = list(size = 6, opacity = 0.9, line = list(color = "#FFFFFF", width = 0.5)),
                         height = 520)
    g <- plotly::layout(g, scene = list(xaxis = eks3d(lab(xv)), yaxis = eks3d(lab(yv)), zaxis = eks3d(lab(zv)),
                                     aspectmode = "cube", camera = list(eye = list(x = 1.7, y = -1.7, z = 0.9))),
                        legend = list(orientation = "h", x = 0, y = -0.02, itemsizing = "constant", font = list(color = "#CBD8E8")),
                        paper_bgcolor = "rgba(0,0,0,0)", margin = list(t = 10, r = 10, b = 10, l = 10))
    plotly::config(g, displaylogo = FALSE)
  })
  output$tab_reg <- shiny::renderTable({
    siapkan_tabel_statistik(koef, kolom_p = "p-value")
  }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "s", width = "100%",
  digits = 4, na = "—", rownames = FALSE)
  output$plot_scree <- plotly::renderPlotly({
    d <- pca_eig
    d$teks <- sprintf("%s<br>Eigenvalue: %s", d$Komponen, fmt_id(d$Eigenvalue, 3))
    ke_plotly(ggplot(d, aes(Komponen, Eigenvalue, group = 1)) + geom_col(aes(text = teks), fill = kol_lembut) +
      geom_line(colour = kol_aksen) + geom_point(aes(text = teks), colour = kol_aksen, size = 2.5) +
      geom_hline(yintercept = 1, linetype = "dashed", colour = "#64748B") +
      labs(title = "Scree plot PCA", subtitle = "Garis putus-putus: eigenvalue = 1 (kriteria Kaiser)", x = NULL, y = "Eigenvalue") + tema)
  })
  output$tab_eig <- DT::renderDT(dt_hasil(pca_eig, digit = 3))
  output$tab_pca <- DT::renderDT({
    d <- pca_load; names(d)[1] <- "Variabel"; dt_hasil(d, digit = 3)
  })


  mat_korelasi <- reactive({
    d <- dat()
    if (input$agg == "klim") {
      w <- distinct(d, id_titik)
      for (v in vars) w <- inner_join(w, tahunan_titik(d, v) %>% group_by(id_titik) %>% summarise(!!v := mean(x), .groups = "drop"), by = "id_titik")
      m <- w[vars]
    } else m <- d[vars]
    shiny::validate(shiny::need(nrow(m) >= 3, "Data terlalu sedikit untuk menghitung korelasi."))
    suppressWarnings(cor(m, method = "spearman"))
  })
  gambar_korelasi <- reactive({
    r <- mat_korelasi()
    d <- expand.grid(a = vars, b = vars, stringsAsFactors = FALSE)
    d$rho <- mapply(function(a, b) r[a, b], d$a, d$b)
    d$a <- factor(d$a, levels = vars); d$b <- factor(d$b, levels = rev(vars))
    d$teks <- sprintf("%s × %s<br>Spearman ρ = %s", nama_pendek[as.character(d$a)], nama_pendek[as.character(d$b)], fmt_id(d$rho, 2))
    ggplot(d, aes(a, b, fill = rho, text = teks)) + geom_tile(colour = "white") +
      geom_text(aes(label = sprintf("%.2f", rho)), size = 3.4) +
      scale_fill_gradient2(low = "#0072B2", mid = "#F7F7F7", high = "#D55E00", limits = c(-1, 1), name = "ρ") +
      scale_x_discrete(labels = nama_pendek) + scale_y_discrete(labels = nama_pendek) +
      labs(title = "Korelasi Spearman antarvariabel", x = NULL, y = NULL) + tema + theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 35, hjust = 1))
  })
  output$plot_korelasi <- plotly::renderPlotly(ke_plotly(gambar_korelasi()))
  output$unduh_korelasi <- unduh_png(gambar_korelasi, "korelasi")


  gambar_biplot <- reactive({
    lv <- sort(unique(titik$klaster))
    s <- titik; s$aktif <- s$provinsi %in% input$prov
    s$alpha <- ifelse(s$aktif, 0.95, 0.25)
    s$teks <- sprintf("Titik %s (%s)<br>%s<br>PC1 = %s; PC2 = %s%s", s$id_titik, s$provinsi, s$klaster, fmt_id(s$PC1), fmt_id(s$PC2),
                      ifelse(s$aktif, "", "<br>(di luar filter provinsi)"))
    ld <- data.frame(v = pca_load$variabel, x = pca_load$PC1, y = pca_load$PC2)
    fk <- max(abs(c(s$PC1, s$PC2))) / max(abs(c(ld$x, ld$y))) * 0.85
    ld$xe <- ld$x * fk; ld$ye <- ld$y * fk; ld$nama <- nama_pendek[ld$v]
    ld$teks <- sprintf("%s<br>Loading PC1 = %s; PC2 = %s", nama_var[ld$v], fmt_id(ld$x, 3), fmt_id(ld$y, 3))
    ve <- pca_eig[["Varians (%)"]]
    ggplot() + geom_hline(yintercept = 0, colour = "#8FA3BD") + geom_vline(xintercept = 0, colour = "#8FA3BD") +
      geom_point(data = s, aes(PC1, PC2, colour = klaster, alpha = alpha, text = teks), size = 3) +
      geom_segment(data = ld, aes(x = 0, y = 0, xend = xe, yend = ye, text = teks), colour = "#5C86C4",
                   arrow = grid::arrow(length = grid::unit(0.15, "cm"))) +
      geom_text(data = ld, aes(xe * 1.1, ye * 1.1, label = nama), size = 3.3, colour = "#5C86C4") +
      scale_alpha_identity() +
      scale_colour_manual(values = setNames(pal_klaster[seq_along(lv)], lv), name = "Klaster") +
      labs(title = "Biplot PCA", x = sprintf("PC1 (%s%%)", fmt_id(ve[1], 1)), y = sprintf("PC2 (%s%%)", fmt_id(ve[2], 1))) + tema
  })
  output$plot_biplot <- plotly::renderPlotly(ke_plotly(gambar_biplot()))
  output$unduh_biplot <- unduh_png(gambar_biplot, "biplot_pca")


  gambar_dendro <- reactive({
    sg <- segmen_dendro(hc_titik)
    ur <- hc_titik$order
    lf <- data.frame(x = seq_along(ur), id_titik = hc_titik$labels[ur])
    lf <- left_join(lf, titik[c("id_titik", "provinsi", "klaster")], by = "id_titik")
    lf$teks <- sprintf("Titik %s (%s)<br>%s", lf$id_titik, lf$provinsi, lf$klaster)
    lv <- sort(unique(titik$klaster))
    ggplot() + geom_segment(data = sg, aes(x = x, y = y, xend = xend, yend = yend), colour = "#64748B") +
      geom_point(data = lf, aes(x, 0, colour = klaster, text = teks), size = 3) +
      scale_colour_manual(values = setNames(pal_klaster[seq_along(lv)], lv), name = "Klaster k-means") +
      scale_x_continuous(breaks = lf$x, labels = lf$id_titik) +
      labs(title = "Dendrogram titik grid (Ward.D2)", x = "Titik grid", y = "Jarak penggabungan") + tema +
      theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 8), panel.grid.major.x = element_blank())
  })
  output$plot_dendro <- plotly::renderPlotly(ke_plotly(gambar_dendro()))
  output$unduh_dendro <- unduh_png(gambar_dendro, "dendrogram")


  kunci_unggah <- reactiveVal(0)
  output$ui_berkas <- renderUI(fileInput(paste0("berkas_", kunci_unggah()), "Pilih berkas CSV", accept = c(".csv", "text/csv"),
                                         buttonLabel = "Telusuri", placeholder = "Belum ada berkas", width = "100%"))
  observeEvent(input$hapus_unggahan, kunci_unggah(kunci_unggah() + 1))

  unggah <- reactive({
    f <- input[[paste0("berkas_", kunci_unggah())]]
    req(f)
    cek <- list(); tambah <- function(n, s, k) cek[[length(cek) + 1]] <<- data.frame(Pemeriksaan = n, Status = s, Keterangan = k)
    if (!grepl("\\.csv$", f$name, ignore.case = TRUE)) {
      return(list(ok = FALSE, cek = data.frame(Pemeriksaan = "Format berkas", Status = "Gagal", Keterangan = "Berkas harus berekstensi .csv."), nama = f$name))
    }
    x <- tryCatch(utils::read.csv(f$datapath, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8"), error = function(e) NULL)
    if (is.null(x) || ncol(x) < 2 || nrow(x) == 0) {
      return(list(ok = FALSE, cek = data.frame(Pemeriksaan = "Pembacaan berkas", Status = "Gagal",
                                               Keterangan = "Berkas tidak dapat dibaca sebagai CSV (pemisah koma, UTF-8) atau kosong."), nama = f$name))
    }
    tambah("Pembacaan berkas", "Lolos", sprintf("%s baris, %s kolom.", format(nrow(x), big.mark = "."), ncol(x)))
    wajib <- c("tahun", "bulan", vars)
    kurang <- setdiff(wajib, names(x))
    tambah("Kolom wajib", if (length(kurang)) "Gagal" else "Lolos",
           if (length(kurang)) paste("Kolom tidak ditemukan:", paste(kurang, collapse = ", ")) else "Semua kolom wajib tersedia.")
    anjuran <- setdiff(c("id_titik", "provinsi"), names(x))
    tambah("Kolom anjuran", if (length(anjuran)) "Peringatan" else "Lolos",
           if (length(anjuran)) paste("Tidak ada kolom:", paste(anjuran, collapse = ", ")) else "id_titik dan provinsi tersedia.")
    if (length(kurang)) return(list(ok = FALSE, cek = do.call(rbind, cek), nama = f$name))
    bukan_num <- wajib[!vapply(x[wajib], is.numeric, logical(1))]
    tambah("Tipe data", if (length(bukan_num)) "Gagal" else "Lolos",
           if (length(bukan_num)) paste("Kolom harus numerik:", paste(bukan_num, collapse = ", ")) else "Seluruh kolom wajib bertipe numerik.")
    if (length(bukan_num)) return(list(ok = FALSE, cek = do.call(rbind, cek), nama = f$name))
    bln_salah <- sum(!(x$bulan %in% 1:12))
    tambah("Rentang bulan", if (bln_salah) "Gagal" else "Lolos", if (bln_salah) paste(bln_salah, "baris memiliki bulan di luar 1-12.") else "Semua bulan berada pada 1-12.")
    thn <- range(x$tahun, na.rm = TRUE)
    tambah("Rentang tahun", if (thn[1] < 2015 || thn[2] > 2025) "Peringatan" else "Lolos",
           sprintf("%d-%d (dataset utama: 2015-2025).", thn[1], thn[2]))
    na_n <- sum(is.na(x[wajib]))
    tambah("Data hilang (kolom wajib)", if (na_n) "Peringatan" else "Lolos", paste(na_n, "sel kosong."))
    kk <- intersect(c("id_titik", "tahun", "bulan"), names(x))
    dup <- sum(duplicated(x[kk]))
    tambah("Duplikasi", if (dup) "Peringatan" else "Lolos", sprintf("%d baris duplikat menurut %s.", dup, paste(kk, collapse = ", ")))
    ok <- bln_salah == 0
    list(ok = ok, cek = do.call(rbind, cek), data = x, nama = f$name)
  })
  output$hasil_unggahan <- renderUI({
    u <- tryCatch(unggah(), error = function(e) NULL)
    if (is.null(u)) {
      return(div(class = "kosong", strong("Belum ada dataset unggahan."), p("Pilih berkas CSV untuk memeriksa kolom, tipe data, struktur, dan membandingkannya dengan dataset utama.")))
    }
    tagList(
      bagian(paste("Hasil pemeriksaan:", u$nama)),
      figur("Pemeriksaan validasi", tabel_dt("tab_unggah_cek"),
            ket = if (u$ok) "Berkas memenuhi syarat struktur dasar. Dataset ini TIDAK menggantikan dataset utama; hanya dibandingkan."
                  else "Berkas tidak memenuhi syarat sehingga tidak dibandingkan. Dataset utama tetap dipakai."),
      if (u$ok) tagList(bagian("Perbandingan dengan dataset utama"), figur("Ringkasan variabel", tabel_dt("tab_unggah_banding"),
                                                                           ket = "Dataset utama = seluruh data tanpa filter. Selisih rerata = unggahan − utama.")))
  })
  output$tab_unggah_cek <- DT::renderDT({
    u <- unggah(); k <- u$cek
    DT::formatStyle(dt_hasil(k, digit = 0), "Status", fontWeight = "700",
                    color = DT::styleEqual(c("Lolos", "Peringatan", "Gagal"), c("#4ADE9A", "#FFB366", "#FF8A80")))
  })
  output$tab_unggah_banding <- DT::renderDT({
    u <- unggah(); req(u$ok); x <- u$data
    do.call(rbind, lapply(vars, function(v) {
      data.frame(Variabel = nama_var[[v]], `n unggahan` = sum(!is.na(x[[v]])), `Rerata unggahan` = mean(x[[v]], na.rm = TRUE),
                 `Rerata utama` = mean(bulanan[[v]]), `Selisih rerata` = mean(x[[v]], na.rm = TRUE) - mean(bulanan[[v]]),
                 `SD unggahan` = sd(x[[v]], na.rm = TRUE), `SD utama` = sd(bulanan[[v]]), check.names = FALSE)
    })) %>% dt_hasil(digit = 2)
  })


  ket_efek <- function(e) if (is.na(e)) "tidak tersedia" else if (e < 0.08) "kecil" else if (e < 0.26) "sedang" else "besar"
  nm_v <- reactive(info$nama[info$v == input$var])
  sat_v <- reactive(info$satuan[info$v == input$var])
  txt_prov <- reactive(if (length(input$prov) == length(prov_ada)) "seluruh provinsi" else paste(input$prov, collapse = ", "))

  output$interp_desk <- renderUI({
    d <- dat(); v <- input$var; x <- d[[v]]; nm <- tolower(nm_v()); sat <- sat_v()
    pm <- d %>% group_by(provinsi) %>% summarise(m = mean(.data[[v]]), .groups = "drop") %>% arrange(desc(m))
    kw <- kw_prov[kw_prov$variabel == v, ]
    fo <- flag_out[flag_out$provinsi %in% input$prov & flag_out$tahun >= input$tahun[1] & flag_out$tahun <= input$tahun[2], ]
    g <- sum(fo[[paste0("g_", v)]]); k <- sum(fo[[paste0("k_", v)]])
    sk <- if (abs(mean(x) - median(x)) < 0.05 * sd(x)) "hampir simetris (rerata dan median berdekatan)" else if (mean(x) > median(x)) "sedikit condong ke nilai tinggi (rerata di atas median)" else "sedikit condong ke nilai rendah (rerata di bawah median)"
    tagList(
      h3("Karakteristik distribusi"),
      p(sprintf("Untuk %s pada %s selama %d-%d terdapat %s observasi bulanan. Rerata %s %s dengan median %s %s; simpangan baku %s %s. Nilai berkisar dari %s hingga %s %s. Sebarannya %s.",
                nm, txt_prov(), input$tahun[1], input$tahun[2], format(length(x), big.mark = "."), fmt_id(mean(x)), sat, fmt_id(median(x)), sat,
                fmt_id(sd(x)), sat, fmt_id(min(x)), fmt_id(max(x)), sat, sk)),
      if (nrow(pm) > 1) p(sprintf("Antarprovinsi, rerata tertinggi terdapat di %s (%s %s) dan terendah di %s (%s %s).",
                                  pm$provinsi[1], fmt_id(pm$m[1]), sat, pm$provinsi[nrow(pm)], fmt_id(pm$m[nrow(pm)]), sat)),
      if (nrow(kw) == 1) p(sprintf("Uji Kruskal-Wallis pada seluruh provinsi (tanpa filter) memberi H = %s, p Holm %s, ukuran efek ε² = %s (%s). %s Banten (2 titik) dan DI Yogyakarta (1 titik) berukuran sangat kecil, sehingga perbedaannya perlu dibaca hati-hati.",
                                   fmt_id(kw$H, 1), fmt_p_id(kw$p_holm), fmt_id(kw$epsilon2, 3), ket_efek(kw$epsilon2), kw$kesimpulan)),
      p(sprintf("Menurut aturan IQR 1,5, terdapat %s nilai di luar batas terhadap seluruh data (global) dan %s nilai terhadap bulan kalender yang sama (kondisional) pada data terfilter. Nilai-nilai ini dipertahankan karena mencerminkan variasi iklim, bukan kesalahan pengukuran.", g, k)))
  })

  output$interp_temp <- renderUI({
    d <- dat(); v <- input$var; nm <- tolower(nm_v()); sat <- sat_v()
    ms <- d %>% group_by(bulan) %>% summarise(m = mean(.data[[v]]), .groups = "drop")
    th <- tahunan_titik(d, v) %>% group_by(tahun) %>% summarise(m = mean(x), .groups = "drop")
    tr <- tren[tren$variabel == v, ]
    rg <- regional %>% filter(variabel == v, tahun >= input$tahun[1], tahun <= input$tahun[2])
    an <- if (v == "CH") rg$anom_pct else rg$anom
    ia <- which.max(abs(an))
    tagList(
      h3("Pola musiman"),
      p(sprintf("Rerata %s paling tinggi pada bulan %s (%s %s) dan paling rendah pada bulan %s (%s %s) pada provinsi terpilih.",
                nm, bln_lab[ms$bulan[which.max(ms$m)]], fmt_id(max(ms$m)), sat, bln_lab[ms$bulan[which.min(ms$m)]], fmt_id(min(ms$m)), sat)),
      h3("Perubahan antartahun"),
      p(sprintf("Nilai tahunan (%s) tertinggi tercatat pada %d (%s) dan terendah pada %d (%s) dalam rentang yang dipilih.",
                if (v == "CH") "jumlah per tahun" else "rerata", th$tahun[which.max(th$m)], fmt_id(max(th$m)), th$tahun[which.min(th$m)], fmt_id(min(th$m)))),
      if (nrow(tr) == 1) p(sprintf("Uji tren Mann-Kendall regional pada 11 nilai tahunan 2015-2025 memberi τ = %s dengan p Holm %s; kemiringan Sen setara %s%% per dekade. %s Dengan hanya 11 titik waktu, daya uji rendah dan hasil ini tidak mengikuti filter tahun.",
                                   fmt_id(tr$tau, 2), fmt_p_id(tr$p_holm), fmt_id(tr$persen_dekade), tr$kesimpulan)),
      h3("Anomali"),
      if (length(an) > 0) p(sprintf("Anomali regional diukur terhadap klimatologi 2015-2025 pada bulan kalender yang sama%s. Penyimpangan terbesar pada rentang yang dipilih terjadi pada %s %d (%s%s).",
                                    if (v == "CH") " (dalam persen)" else "", bln_lab[rg$bulan[ia]], rg$tahun[ia], fmt_id(an[ia]), if (v == "CH") "%" else paste("", sat))))
  })

  output$interp_spasial <- renderUI({
    d <- data_peta(); v <- input$var; nm <- tolower(nm_v()); sat <- ifelse(v == "CH", "mm/tahun", sat_v())
    d <- d[order(-d$x), ]
    mo <- moran[moran$Variabel == v, ]
    kl <- profil[, c("klaster", "Jumlah titik")]
    tagList(
      h3("Sebaran nilai antartitik grid"),
      p(sprintf("Pada %s titik grid terpilih, rerata %s %s-%s berkisar dari %s hingga %s %s. Nilai tertinggi di titik %s (%s) dan terendah di titik %s (%s). Peta menampilkan nilai titik grid tanpa interpolasi, dan DKI Jakarta tidak memiliki titik grid daratan.",
                nrow(d), nm, input$tahun[1], input$tahun[2], fmt_id(min(d$x)), fmt_id(max(d$x)), sat, d$id_titik[1], d$provinsi[1], d$id_titik[nrow(d)], d$provinsi[nrow(d)])),
      if (nrow(mo) == 1) p(sprintf("Autokorelasi spasial (seluruh titik, klimatologi): Moran's I = %s, p Holm %s. %s Artinya titik yang berdekatan cenderung%s memiliki nilai yang mirip.",
                                   fmt_id(mo$I, 3), fmt_p_id(mo$p_holm), mo$Kesimpulan, if (isTRUE(mo$p_holm < 0.05) && mo$I > 0) "" else " belum terbukti")),
      h3("Klaster iklim"),
      p(sprintf("Analisis k-means pada karakteristik iklim membagi 34 titik grid menjadi %d klaster (%s). Klaster merangkum kemiripan nilai rerata variabel, bukan batas administratif.",
                nrow(kl), paste0(kl$klaster, ": ", kl$`Jumlah titik`, " titik", collapse = "; "))),
      p("Radiasi gelombang pendek tersedia pada resolusi 1°×1° sehingga beberapa titik berbagi nilai yang sama."))
  })

  output$interp_enso <- renderUI({
    v <- input$var; nm <- tolower(nm_v())
    el <- enso_lag[enso_lag$variabel == v, ]; ib <- which.max(abs(el$rho))
    ef <- enso_fase[enso_fase$variabel == v, ]
    rg <- regional %>% filter(tahun >= input$tahun[1], tahun <= input$tahun[2])
    fs <- table(factor(oni$fase[oni$tahun >= input$tahun[1] & oni$tahun <= input$tahun[2]], levels = fase_lv))
    tagList(
      h3("Fase ENSO pada rentang tahun terpilih"),
      p(sprintf("Berdasarkan ONI, rentang %d-%d memuat %d bulan La Nina, %d bulan Netral, dan %d bulan El Nino. Fase ditetapkan bila ONI melewati ±0,5 °C selama sedikitnya 5 musim tiga-bulanan berturut-turut.",
                input$tahun[1], input$tahun[2], fs[["La Nina"]], fs[["Netral"]], fs[["El Nino"]])),
      h3(paste("Keterkaitan ONI dengan anomali", nm)),
      if (nrow(el) > 0) p(sprintf("Korelasi Spearman terkuat antara ONI dan anomali regional terjadi pada lag %d bulan (ρ = %s; p Holm %s; n efektif %s). %s",
                                  el$lag[ib], fmt_id(el$rho[ib], 2), fmt_p_id(el$p_holm[ib]), fmt_id(el$n_eff[ib], 0),
                                  if (isTRUE(el$p_holm[ib] < 0.05)) "Asosiasi ini signifikan setelah koreksi Holm." else "Asosiasi ini tidak signifikan setelah koreksi Holm.")),
      if (nrow(ef) == 1) p(sprintf("Anomali rerata menurut fase: La Nina %s, Netral %s, El Nino %s. Uji Kruskal-Wallis memberi p Holm %s dengan ε² = %s (%s).",
                                   fmt_id(ef$`Rerata La Nina`, 2), fmt_id(ef$`Rerata Netral`, 2), fmt_id(ef$`Rerata El Nino`, 2), fmt_p_id(ef$p_holm), fmt_id(ef$epsilon2, 3), ket_efek(ef$epsilon2))),
      p("Hasil ini menunjukkan asosiasi statistik, bukan bukti sebab-akibat: kurun 11 tahun hanya memuat sedikit episode, dan pengamatan bulanan yang berdekatan tidak independen."))
  })

  output$interp_multi <- renderUI({
    xv <- input$xv; yv <- input$yv
    ve <- pca_eig[["Varians (%)"]]
    ld1 <- pca_load[order(-abs(pca_load$PC1)), ]
    rho <- if (xv != yv) {
      r <- tryCatch(mat_korelasi(), error = function(e) NULL)
      if (is.null(r)) NA else r[xv, yv]
    } else NA
    tagList(
      h3("Hubungan antarvariabel"),
      if (!is.na(rho)) p(sprintf("Pada unit analisis \"%s\", korelasi Spearman %s dengan %s adalah ρ = %s (%s). Nilai ini menggambarkan keselarasan urutan data dan tidak menunjukkan sebab-akibat; pengamatan saling bergantung secara spasial dan temporal.",
                                 if (input$agg == "klim") "klimatologi titik grid" else "nilai bulanan titik", tolower(info$nama[info$v == xv]), tolower(info$nama[info$v == yv]),
                                 fmt_id(rho, 2), if (abs(rho) >= 0.7) "kuat" else if (abs(rho) >= 0.4) "sedang" else "lemah")) else p("Pilih dua variabel berbeda pada panel kontrol untuk melihat ringkasan hubungannya."),
      h3("PCA dan klaster"),
      p(sprintf("PC1 menjelaskan %s%% dan PC2 %s%% varians (kumulatif %s%%). Variabel dengan loading terbesar pada PC1: %s (%s) dan %s (%s).",
                fmt_id(ve[1], 1), fmt_id(ve[2], 1), fmt_id(ve[1] + ve[2], 1),
                tolower(info$nama[info$v == ld1$variabel[1]]), fmt_id(ld1$PC1[1], 2), tolower(info$nama[info$v == ld1$variabel[2]]), fmt_id(ld1$PC1[2], 2))),
      p("Dendrogram Ward.D2 dan klaster k-means dihitung pada variabel yang sama setelah standardisasi, sehingga keduanya merupakan dua cara melihat kemiripan antartitik grid. Model regresi pada tab Visualisasi bersifat deskriptif (unit titik grid, n kecil) dan koefisiennya tidak boleh dibaca sebagai pengaruh kausal."))
  })

  output$interp_batas <- renderUI(tagList(
    h3("Hal yang perlu diperhatikan"),
    tags$ul(
      tags$li("Data adalah reanalisis (MERRA-2) dan satelit (CERES) bulanan, bukan pengamatan stasiun; peta tidak diinterpolasi."),
      tags$li("Curah hujan dinyatakan sebagai akumulasi bulanan (mm/bulan) dan tahunan (mm/tahun)."),
      tags$li("Anomali dihitung terhadap klimatologi 2015-2025, bukan normal 30 tahun."),
      tags$li("Hanya 34 titik grid daratan; DKI Jakarta tidak memiliki titik, Banten 2 titik, dan DI Yogyakarta 1 titik."),
      tags$li("Uji tren memakai 11 nilai tahunan sehingga daya ujinya rendah."),
      tags$li("Ketergantungan spasial dan temporal membuat p-value cenderung optimistis; seluruh hubungan bersifat asosiatif."),
      tags$li("Dataset unggahan hanya diperiksa dan dibandingkan; seluruh hasil memakai dataset utama."))))
}


shinyApp(ui, server)
