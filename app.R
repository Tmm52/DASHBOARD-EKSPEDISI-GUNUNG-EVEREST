# =====================================================================
#  DASHBOARD DATA EKSPEDISI GUNUNG EVEREST  (multi-halaman, dwibahasa)
#  Shiny + shinydashboard  |  Tema: Light-blue "glass" dashboard
#
#  Halaman:
#    1. Beranda                 -> sambutan + ringkasan singkat
#    2. Pendakian & Keselamatan -> grafik + analisis regresi
#    3. Pariwisata & Ekonomi    -> grafik + analisis regresi
#    4. Lingkungan & SDM        -> grafik + analisis regresi
#    5. Data & Regresi Kustom   -> tabel data, korelasi + regresi bebas
#    6. Peluang Bisnis  (BARU)  -> peluang usaha berbasis data + simulator
#
#  Bahasa: tombol "ID | EN" di pojok kanan atas header.
#   - Teks statis  : kamus TR + fungsi tx()  (diganti di browser via JS)
#   - Teks dinamis : fungsi tr(key, lang)    (dirender ulang oleh server)
#   Untuk menambah bahasa/teks baru, cukup tambah add("kunci", id, en).
#
#  Cara pakai:
#   1. Taruh app.R dan dataset_mt_everest.csv di folder yang sama
#   2. install.packages(c("shiny","shinydashboard","plotly","dplyr","readr"))
#   3. shiny::runApp("app.R")   atau klik "Run App" di RStudio
# =====================================================================

library(shiny)
library(shinydashboard)
library(plotly)
library(dplyr)
library(readr)

# ---------------------------------------------------------------------
# 1. DATA
# ---------------------------------------------------------------------
DATA_NAME <- "dataset_mt_everest"   # nama file, boleh dengan/tanpa ekstensi .csv

cari_dirs <- c(getwd())
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  ctx <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
  if (nzchar(ctx)) cari_dirs <- c(dirname(ctx), cari_dirs)
}
kandidat <- unlist(lapply(unique(cari_dirs), function(d)
  file.path(d, c(paste0(DATA_NAME, ".csv"), DATA_NAME))))
DATA_FILE <- kandidat[file.exists(kandidat)][1]

if (is.na(DATA_FILE)) {
  stop("File dataset tidak ditemukan / Dataset file not found. Dicari / Searched:\n  ",
       paste(kandidat, collapse = "\n  "),
       "\nSolusi: letakkan 'dataset_mt_everest.csv' di folder yang sama dengan app.R, ",
       "lalu jalankan setwd('<folder tsb>') atau buka app.R lewat RStudio.")
}

raw <- read_csv(DATA_FILE, col_types = cols(.default = col_character()),
                show_col_types = FALSE)

names(raw) <- c("tahun", "percobaan", "summit", "kematian", "sukses", "rate_mati",
                "biaya", "izin_biaya", "wisatawan", "izin_pendaki", "kematian_th",
                "sampah", "gagal_wisatawan", "pekerja", "porter", "pendapatan",
                "limbah", "staf", "klien")

# "1,006" -> 1006 ; "81.5%" -> 81.5 ; "-" -> NA
df <- raw %>%
  mutate(across(everything(), ~ suppressWarnings(parse_number(.x)))) %>%
  arrange(tahun)

YEARS <- sort(df$tahun)

# Label variabel per bahasa (dipakai untuk pilihan regresi, legenda & interpretasi)
VAR_LAB <- list(
  id = c(
    tahun = "Tahun", percobaan = "Jumlah Percobaan", summit = "Jumlah Summit",
    kematian = "Jumlah Kematian", sukses = "Tingkat Keberhasilan (%)",
    rate_mati = "Tingkat Kematian (%)", biaya = "Total Biaya Ekspedisi (USD)",
    wisatawan = "Wisatawan Kawasan Everest", izin_pendaki = "Izin Pendaki Asing - Nepal",
    gagal_wisatawan = "Wisatawan Gagal ke Puncak", sampah = "Sampah Diangkut (ton)",
    pekerja = "Jumlah Pekerja", porter = "Penghasilan Porter Sherpa (USD)",
    pendapatan = "Pendapatan Nepal (juta USD)", limbah = "Total Estimasi Limbah Musiman",
    staf = "Staf Pendukung (Sherpa/Pemandu)", klien = "Klien Asing"),
  en = c(
    tahun = "Year", percobaan = "Number of Attempts", summit = "Number of Summits",
    kematian = "Number of Deaths", sukses = "Success Rate (%)",
    rate_mati = "Death Rate (%)", biaya = "Total Expedition Cost (USD)",
    wisatawan = "Everest Region Tourists", izin_pendaki = "Foreign Climbing Permits - Nepal",
    gagal_wisatawan = "Tourists Who Did Not Summit", sampah = "Waste Removed (tons)",
    pekerja = "Number of Workers", porter = "Sherpa Porter Income (USD)",
    pendapatan = "Nepal Revenue (million USD)", limbah = "Total Estimated Seasonal Waste",
    staf = "Support Staff (Sherpa/Guides)", klien = "Foreign Clients")
)
SHORT <- list(
  id = c(percobaan = "Percobaan", summit = "Summit", kematian = "Kematian",
         sukses = "Keberhasilan", wisatawan = "Wisatawan", izin_pendaki = "Izin",
         sampah = "Sampah", pekerja = "Pekerja", porter = "Porter",
         pendapatan = "Pend. Nepal", limbah = "Limbah", staf = "Staf", klien = "Klien"),
  en = c(percobaan = "Attempts", summit = "Summits", kematian = "Deaths",
         sukses = "Success", wisatawan = "Tourists", izin_pendaki = "Permits",
         sampah = "Waste", pekerja = "Workers", porter = "Porters",
         pendapatan = "Nepal Rev.", limbah = "Waste Est.", staf = "Staff", klien = "Clients")
)
# label variabel untuk bahasa tambahan
VAR_LAB$ne <- c(tahun = "\u0935\u0930\u094d\u0937", percobaan = "\u092a\u094d\u0930\u092f\u093e\u0938 \u0938\u0902\u0916\u094d\u092f\u093e", summit = "\u0936\u093f\u0916\u0930 \u0906\u0930\u094b\u0939\u0923 \u0938\u0902\u0916\u094d\u092f\u093e", kematian = "\u092e\u0943\u0924\u094d\u092f\u0941 \u0938\u0902\u0916\u094d\u092f\u093e", sukses = "\u0938\u092b\u0932\u0924\u093e \u0926\u0930 (%)", rate_mati = "\u092e\u0943\u0924\u094d\u092f\u0941 \u0926\u0930 (%)", biaya = "\u0915\u0941\u0932 \u0905\u092d\u093f\u092f\u093e\u0928 \u0916\u0930\u094d\u091a (USD)", wisatawan = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0915\u094d\u0937\u0947\u0924\u094d\u0930\u0915\u093e \u092a\u0930\u094d\u092f\u091f\u0915", izin_pendaki = "\u0935\u093f\u0926\u0947\u0936\u0940 \u0906\u0930\u094b\u0939\u0923 \u0905\u0928\u0941\u092e\u0924\u093f - \u0928\u0947\u092a\u093e\u0932", gagal_wisatawan = "\u0936\u093f\u0916\u0930 \u0928\u092a\u0941\u0917\u0947\u0915\u093e \u092a\u0930\u094d\u092f\u091f\u0915", sampah = "\u0909\u0920\u093e\u0907\u090f\u0915\u094b \u092b\u094b\u0939\u094b\u0930 (\u091f\u0928)", pekerja = "\u0915\u093e\u092e\u0926\u093e\u0930 \u0938\u0902\u0916\u094d\u092f\u093e", porter = "\u0936\u0947\u0930\u094d\u092a\u093e \u092d\u0930\u093f\u092f\u093e\u0915\u094b \u0906\u092e\u094d\u0926\u093e\u0928\u0940 (USD)", pendapatan = "\u0928\u0947\u092a\u093e\u0932\u0915\u094b \u0930\u093e\u091c\u0938\u094d\u0935 (\u092e\u093f\u0932\u093f\u092f\u0928 USD)", limbah = "\u0915\u0941\u0932 \u0905\u0928\u0941\u092e\u093e\u0928\u093f\u0924 \u092e\u094c\u0938\u092e\u0940 \u092b\u094b\u0939\u094b\u0930", staf = "\u0938\u0939\u092f\u094b\u0917\u0940 \u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 (\u0936\u0947\u0930\u094d\u092a\u093e/\u0917\u093e\u0907\u0921)", klien = "\u0935\u093f\u0926\u0947\u0936\u0940 \u0917\u094d\u0930\u093e\u0939\u0915")
VAR_LAB$zh <- c(tahun = "\u5e74\u4efd", percobaan = "\u6500\u767b\u5c1d\u8bd5\u6b21\u6570", summit = "\u767b\u9876\u4eba\u6570", kematian = "\u6b7b\u4ea1\u4eba\u6570", sukses = "\u6210\u529f\u7387\uff08%\uff09", rate_mati = "\u6b7b\u4ea1\u7387\uff08%\uff09", biaya = "\u63a2\u9669\u603b\u8d39\u7528\uff08\u7f8e\u5143\uff09", wisatawan = "\u73e0\u5cf0\u5730\u533a\u6e38\u5ba2", izin_pendaki = "\u5916\u56fd\u767b\u5c71\u8bb8\u53ef\u8bc1 - \u5c3c\u6cca\u5c14", gagal_wisatawan = "\u672a\u767b\u9876\u6e38\u5ba2", sampah = "\u6e05\u8fd0\u5783\u573e\uff08\u5428\uff09", pekerja = "\u5de5\u4f5c\u4eba\u5458\u6570", porter = "\u590f\u5c14\u5df4\u80cc\u592b\u6536\u5165\uff08\u7f8e\u5143\uff09", pendapatan = "\u5c3c\u6cca\u5c14\u6536\u5165\uff08\u767e\u4e07\u7f8e\u5143\uff09", limbah = "\u4f30\u8ba1\u5b63\u8282\u6027\u5783\u573e\u603b\u91cf", staf = "\u540e\u52e4\u4eba\u5458\uff08\u590f\u5c14\u5df4/\u5411\u5bfc\uff09", klien = "\u5916\u56fd\u5ba2\u6237")
VAR_LAB$ja <- c(tahun = "\u5e74", percobaan = "\u6311\u6226\u6570", summit = "\u767b\u9802\u6570", kematian = "\u6b7b\u4ea1\u8005\u6570", sukses = "\u6210\u529f\u7387\uff08%\uff09", rate_mati = "\u6b7b\u4ea1\u7387\uff08%\uff09", biaya = "\u9060\u5f81\u7dcf\u8cbb\u7528\uff08USD\uff09", wisatawan = "\u30a8\u30d9\u30ec\u30b9\u30c8\u5730\u57df\u306e\u89b3\u5149\u5ba2", izin_pendaki = "\u5916\u56fd\u4eba\u767b\u5c71\u8a31\u53ef - \u30cd\u30d1\u30fc\u30eb", gagal_wisatawan = "\u767b\u9802\u3057\u306a\u304b\u3063\u305f\u89b3\u5149\u5ba2", sampah = "\u56de\u53ce\u3054\u307f\uff08\u30c8\u30f3\uff09", pekerja = "\u52b4\u50cd\u8005\u6570", porter = "\u30b7\u30a7\u30eb\u30d1\u30fb\u30dd\u30fc\u30bf\u30fc\u306e\u53ce\u5165\uff08USD\uff09", pendapatan = "\u30cd\u30d1\u30fc\u30eb\u306e\u53ce\u5165\uff08\u767e\u4e07USD\uff09", limbah = "\u5b63\u7bc0\u3054\u307f\u306e\u63a8\u5b9a\u7dcf\u91cf", staf = "\u30b5\u30dd\u30fc\u30c8\u30b9\u30bf\u30c3\u30d5\uff08\u30b7\u30a7\u30eb\u30d1/\u30ac\u30a4\u30c9\uff09", klien = "\u5916\u56fd\u4eba\u9867\u5ba2")
VAR_LAB$ar <- c(tahun = "\u0627\u0644\u0633\u0646\u0629", percobaan = "\u0639\u062f\u062f \u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a", summit = "\u0639\u062f\u062f \u0628\u0644\u0648\u063a \u0627\u0644\u0642\u0645\u0629", kematian = "\u0639\u062f\u062f \u0627\u0644\u0648\u0641\u064a\u0627\u062a", sukses = "\u0646\u0633\u0628\u0629 \u0627\u0644\u0646\u062c\u0627\u062d (%)", rate_mati = "\u0645\u0639\u062f\u0644 \u0627\u0644\u0648\u0641\u064a\u0627\u062a (%)", biaya = "\u0625\u062c\u0645\u0627\u0644\u064a \u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u0628\u0639\u062b\u0629 (\u062f\u0648\u0644\u0627\u0631)", wisatawan = "\u0633\u064a\u0627\u062d \u0645\u0646\u0637\u0642\u0629 \u0625\u064a\u0641\u0631\u0633\u062a", izin_pendaki = "\u062a\u0635\u0627\u0631\u064a\u062d \u0627\u0644\u062a\u0633\u0644\u0642 \u0627\u0644\u0623\u062c\u0646\u0628\u064a\u0629 - \u0646\u064a\u0628\u0627\u0644", gagal_wisatawan = "\u0633\u064a\u0627\u062d \u0644\u0645 \u064a\u0628\u0644\u063a\u0648\u0627 \u0627\u0644\u0642\u0645\u0629", sampah = "\u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u064f\u0632\u0627\u0644\u0629 (\u0637\u0646)", pekerja = "\u0639\u062f\u062f \u0627\u0644\u0639\u0645\u0627\u0644", porter = "\u062f\u062e\u0644 \u062d\u0645\u0651\u0627\u0644\u064a \u0627\u0644\u0634\u064a\u0631\u0628\u0627 (\u062f\u0648\u0644\u0627\u0631)", pendapatan = "\u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0646\u064a\u0628\u0627\u0644 (\u0645\u0644\u064a\u0648\u0646 \u062f\u0648\u0644\u0627\u0631)", limbah = "\u0625\u062c\u0645\u0627\u0644\u064a \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u0648\u0633\u0645\u064a\u0629 \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629", staf = "\u0637\u0627\u0642\u0645 \u0627\u0644\u062f\u0639\u0645 (\u0634\u064a\u0631\u0628\u0627/\u0645\u0631\u0634\u062f\u0648\u0646)", klien = "\u0627\u0644\u0639\u0645\u0644\u0627\u0621 \u0627\u0644\u0623\u062c\u0627\u0646\u0628")
SHORT$ne <- c(percobaan = "\u092a\u094d\u0930\u092f\u093e\u0938", summit = "\u0936\u093f\u0916\u0930", kematian = "\u092e\u0943\u0924\u094d\u092f\u0941", sukses = "\u0938\u092b\u0932\u0924\u093e", wisatawan = "\u092a\u0930\u094d\u092f\u091f\u0915", izin_pendaki = "\u0905\u0928\u0941\u092e\u0924\u093f", sampah = "\u092b\u094b\u0939\u094b\u0930", pekerja = "\u0915\u093e\u092e\u0926\u093e\u0930", porter = "\u092d\u0930\u093f\u092f\u093e", pendapatan = "\u0930\u093e\u091c\u0938\u094d\u0935", limbah = "\u092b\u094b\u0939\u094b\u0930 \u0905\u0928\u0941.", staf = "\u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940", klien = "\u0917\u094d\u0930\u093e\u0939\u0915")
SHORT$zh <- c(percobaan = "\u5c1d\u8bd5", summit = "\u767b\u9876", kematian = "\u6b7b\u4ea1", sukses = "\u6210\u529f\u7387", wisatawan = "\u6e38\u5ba2", izin_pendaki = "\u8bb8\u53ef\u8bc1", sampah = "\u5783\u573e", pekerja = "\u5de5\u4f5c\u4eba\u5458", porter = "\u80cc\u592b", pendapatan = "\u5c3c\u6cca\u5c14\u6536\u5165", limbah = "\u4f30\u8ba1\u5783\u573e", staf = "\u5458\u5de5", klien = "\u5ba2\u6237")
SHORT$ja <- c(percobaan = "\u6311\u6226", summit = "\u767b\u9802", kematian = "\u6b7b\u4ea1", sukses = "\u6210\u529f\u7387", wisatawan = "\u89b3\u5149\u5ba2", izin_pendaki = "\u8a31\u53ef", sampah = "\u3054\u307f", pekerja = "\u52b4\u50cd\u8005", porter = "\u30dd\u30fc\u30bf\u30fc", pendapatan = "\u30cd\u30d1\u30fc\u30eb\u53ce\u5165", limbah = "\u3054\u307f\u63a8\u5b9a", staf = "\u30b9\u30bf\u30c3\u30d5", klien = "\u9867\u5ba2")
SHORT$ar <- c(percobaan = "\u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a", summit = "\u0627\u0644\u0642\u0645\u0645", kematian = "\u0627\u0644\u0648\u0641\u064a\u0627\u062a", sukses = "\u0627\u0644\u0646\u062c\u0627\u062d", wisatawan = "\u0627\u0644\u0633\u064a\u0627\u062d", izin_pendaki = "\u0627\u0644\u062a\u0635\u0627\u0631\u064a\u062d", sampah = "\u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a", pekerja = "\u0627\u0644\u0639\u0645\u0627\u0644", porter = "\u0627\u0644\u062d\u0645\u0651\u0627\u0644\u0648\u0646", pendapatan = "\u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0646\u064a\u0628\u0627\u0644", limbah = "\u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629", staf = "\u0627\u0644\u0637\u0627\u0642\u0645", klien = "\u0627\u0644\u0639\u0645\u0644\u0627\u0621")
DEC <- c(sukses = 1, rate_mati = 2, pendapatan = 2, limbah = 1)   # jumlah desimal tampilan

# label variabel; bahasa yang belum punya label memakai bahasa Inggris
vlab <- function(keys, l = "id") { tb <- VAR_LAB[[l]]; if (is.null(tb)) tb <- VAR_LAB$en; unname(tb[keys]) }
slab <- function(keys, l = "id") { tb <- SHORT[[l]]; if (is.null(tb)) tb <- SHORT$en; unname(tb[keys]) }
vc   <- function(keys, l = "id") setNames(keys, vlab(keys, l))

# ---------------------------------------------------------------------
# 2. KAMUS BAHASA (Indonesia, English, Nepali, Mandarin, Jepang, Arab)
# ---------------------------------------------------------------------
LANGS <- c("id", "en", "ne", "zh", "ja", "ar")
TR <- list()
add  <- function(k, id, en) { TR[[k]] <<- list(id = id, en = en); invisible(NULL) }
# tambah terjemahan bahasa lain untuk key yang sudah ada: addx("key", ne = "...", zh = "...")
addx <- function(k, ...) { x <- list(...); for (n in names(x)) TR[[k]][[n]] <<- x[[n]]; invisible(NULL) }
tr  <- function(k, l = "id") {
  if (is.null(k) || length(k) != 1) return("")
  v <- TR[[k]]; if (is.null(v)) return(k)
  x <- v[[l]]; if (is.null(x)) v$en else x      # belum diterjemahkan -> pakai bahasa Inggris
}
# kalimat dinamis dengan angka: S(l, "key", angka1, angka2, ...)
S   <- function(l, k, ...) sprintf(tr(k, l), ...)
# teks statis di UI: tampil Indonesia dulu, lalu diganti JS saat bahasa berubah
tx  <- function(k) span(class = "i18n", `data-k` = k, HTML(TR[[k]]$id))

# --- umum ---
add("doc_title",    "Dashboard Ekspedisi Gunung Everest", "Mount Everest Expedition Dashboard")
add("banner_title", "DASHBOARD EKSPEDISI GUNUNG EVEREST", "MOUNT EVEREST EXPEDITION DASHBOARD")
add("banner_sub",   "RINGKASAN EKSPEDISI EVEREST", "EVEREST EXPEDITION OVERVIEW")
add("hdr_nepal",    "Nepal \u00b7 8.849 m", "Nepal \u00b7 8,849 m")
add("nav_home",     "Beranda", "Home")
add("nav_climb",    "Pendakian & Keselamatan", "Climbing & Safety")
add("nav_econ",     "Pariwisata & Ekonomi", "Tourism & Economy")
add("nav_env",      "Lingkungan & SDM", "Environment & Workforce")
add("nav_data",     "Data & Regresi Kustom", "Data & Custom Regression")
add("nav_biz",      "Peluang Bisnis", "Business Opportunities")
add("lbl_range",    "RENTANG TAHUN", "YEAR RANGE")
add("side_note",
    "Filter ini berlaku untuk semua halaman (kecuali Peluang Bisnis). Tahun akhir rentang dipakai sebagai 'tahun fokus' pada indikator & radar.",
    "This filter applies to all pages (except Business Opportunities). The end year of the range is used as the 'focus year' for indicators & radar.")
add("lang_title",   "Pilih bahasa", "Choose language")

# --- beranda ---
add("hero_h",  "Selamat Datang di Dashboard Ekspedisi Gunung Everest",
    "Welcome to the Mount Everest Expedition Dashboard")
add("hero_p1",
    "Halo, pengunjung! Dashboard ini merangkum data ekspedisi pendakian Gunung Everest (Nepal) periode %s\u2013%s: mulai dari jumlah percobaan dan keberhasilan mencapai puncak, keselamatan pendaki, dampak ekonomi dan pariwisata, hingga lingkungan serta peran tenaga pendukung (Sherpa).",
    "Hello, visitor! This dashboard summarizes Mount Everest (Nepal) expedition data for %s\u2013%s: from attempts and summit success, climber safety, economic and tourism impact, to the environment and the role of support staff (Sherpa).")
add("hero_p2",
    "Gunakan menu di sebelah kiri untuk menjelajahi setiap topik. Setiap halaman dilengkapi analisis regresi linear sederhana yang dapat Anda atur sendiri variabelnya, dan halaman Peluang Bisnis mengubah angka-angka ini menjadi gagasan usaha. <b>Catatan:</b> tahun 2020 mencatat aktivitas sangat rendah akibat pandemi COVID-19.",
    "Use the menu on the left to explore each topic. Every page includes a simple linear regression you can configure yourself, and the Business Opportunities page turns these numbers into business ideas. <b>Note:</b> 2020 recorded very low activity because of the COVID-19 pandemic.")
add("kpi_attempts", "Total Percobaan", "Total Attempts")
add("kpi_summit",   "Total Summit", "Total Summits")
add("kpi_deaths",   "Total Kematian", "Total Deaths")
add("kpi_revenue",  "Pendapatan Nepal (jt USD)", "Nepal Revenue (M USD)")
add("pn_donut",     "Komposisi Hasil Percobaan Pendakian", "Climbing Attempt Outcomes")
add("pn_trend",     "Tren Percobaan vs Summit", "Attempts vs Summits Trend")
add("pn_highlights","Sorotan Data", "Data Highlights")
add("pn_guide",     "Panduan Halaman", "Page Guide")
add("g_climb", "Percobaan, summit, tingkat keberhasilan dan kematian.", "Attempts, summits, success rate and deaths.")
add("g_econ",  "Wisatawan, biaya ekspedisi, penghasilan porter, pendapatan Nepal.", "Tourists, expedition cost, porter income, Nepal revenue.")
add("g_env",   "Sampah, limbah, pekerja, staf pendukung dan klien asing.", "Waste, pollution, workers, support staff and foreign clients.")
add("g_data",  "Tabel data lengkap, matriks korelasi, regresi bebas pilih variabel.", "Full data table, correlation matrix, free-choice regression.")
add("g_biz",   "Peluang usaha berbasis data, simulator operator ekspedisi, dan risiko.", "Data-driven business ideas, expedition-operator simulator, and risks.")
add("d_success", "Berhasil Summit", "Reached Summit")
add("d_fail",    "Tidak Summit", "Did Not Summit")
add("d_center",  "sukses", "success")
add("so_best",   "Summit terbanyak: ", "Most summits: ")
add("so_rate",   "Tingkat keberhasilan tertinggi: ", "Highest success rate: ")
add("so_death",  "Kematian terbanyak: ", "Most deaths: ")
add("so_rev",    "Pendapatan Nepal tertinggi: ", "Highest Nepal revenue: ")
add("so_avg",    "Rata-rata keberhasilan periode ini: ", "Average success rate for this period: ")
add("so_avg_n",  " (total summit / total percobaan)", " (total summits / total attempts)")
add("u_climbers","pendaki", "climbers")
add("u_deaths",  "jiwa", "deaths")
add("u_musd",    "juta USD", "million USD")

# --- pendakian ---
add("pn_summit", "Jumlah Summit & Tingkat Keberhasilan", "Summits & Success Rate")
add("pn_death",  "Jumlah Kematian & Tingkat Kematian", "Deaths & Death Rate")
add("pn_rank",   "Peringkat Tahun Berdasarkan Jumlah Summit", "Year Ranking by Number of Summits")
add("th_rank", "Rank", "Rank"); add("th_year", "Tahun", "Year")
add("th_attempts", "Percobaan", "Attempts"); add("th_summit", "Summit", "Summits")
add("th_success", "Keberhasilan", "Success"); add("th_deaths", "Kematian", "Deaths")
add("th_status", "Status", "Status")
add("st_covid", "Terbatas (COVID-19)", "Limited (COVID-19)")
add("st_warn",  "Waspada", "Caution")
add("st_great", "Sangat Baik", "Excellent")
add("st_good",  "Baik", "Good")

# --- ekonomi ---
add("pn_tourists", "Wisatawan Kawasan Everest & Tingkat Keberhasilan", "Everest Region Tourists & Success Rate")
add("pn_indic",    "Indikator Utama (Tahun Akhir Rentang)", "Key Indicators (End Year of Range)")
add("pn_cost",     "Total Biaya Ekspedisi vs Penghasilan Porter Sherpa (USD)", "Total Expedition Cost vs Sherpa Porter Income (USD)")
add("pn_cost_n",   "Celah pada grafik = data biaya ekspedisi tidak tersedia ('-' pada dataset).", "Gaps in the chart = expedition cost data not available ('-' in the dataset).")
add("pn_revenue",  "Pendapatan Nepal (juta USD) & Izin Pendaki Asing", "Nepal Revenue (million USD) & Foreign Climbing Permits")
add("ind_year",    "Tahun %s", "Year %s")
add("ind_vs",      "vs %s", "vs %s")
add("ind_noprev",  "tidak ada tahun sebelumnya", "no previous year")
add("ind_success", "Tingkat Keberhasilan", "Success Rate")
add("ind_death",   "Tingkat Kematian", "Death Rate")
add("ind_rev",     "Pendapatan Nepal (jt USD)", "Nepal Revenue (M USD)")
add("ind_fail",    "Wisatawan Gagal ke Puncak", "Tourists Who Did Not Summit")

# --- lingkungan & SDM ---
add("pn_waste",  "Sampah Diangkut & Total Estimasi Limbah", "Waste Removed & Total Estimated Waste")
add("pn_people", "Klien Asing, Staf Pendukung & Izin Pendaki", "Foreign Clients, Support Staff & Climbing Permits")
add("pn_radar",  "Profil Tahun Fokus vs Rata-rata Rentang", "Focus-Year Profile vs Range Average")
add("pn_radar_n","Skala 0-100 (relatif terhadap nilai tertinggi pada seluruh data)", "Scale 0-100 (relative to the highest value in the whole dataset)")
add("pn_envsum", "Ringkasan Lingkungan & SDM", "Environment & Workforce Summary")
add("rd_summit", "Summit", "Summits"); add("rd_pekerja", "Pekerja", "Workers")
add("rd_staf", "Staf Pendukung", "Support Staff"); add("rd_klien", "Klien Asing", "Foreign Clients")
add("rd_sampah", "Sampah Diangkut", "Waste Removed"); add("rd_pend", "Pendapatan Nepal", "Nepal Revenue")
add("rd_avg",  "Rata-rata rentang", "Range average")
add("rd_year", "Tahun %s", "Year %s")
add("env_waste", "Total sampah diangkut (ton)", "Total waste removed (tons)")
add("env_limbah","Rata-rata estimasi limbah musiman", "Average estimated seasonal waste")
add("env_workers","Jumlah pekerja %s", "Number of workers %s")
add("env_ratio", "Rasio staf : klien %s", "Staff : client ratio %s")
add("env_note",  "Rasio staf : klien menunjukkan berapa staf pendukung (Sherpa/pemandu) untuk setiap satu klien asing.",
    "The staff : client ratio shows how many support staff (Sherpa/guides) there are for each foreign client.")

# --- data ---
add("pn_table", "Tabel Data Lengkap (rentang terpilih)", "Complete Data Table (selected range)")
add("pn_heat",  "Matriks Korelasi Pearson (rentang terpilih)", "Pearson Correlation Matrix (selected range)")
add("heat_note","Biru = korelasi positif, merah = negatif. Dihitung dari pasangan data yang tersedia.",
    "Blue = positive correlation, red = negative. Computed from available data pairs.")
add("tbl_var",  "Variabel", "Variable")
add("tbl_note", "Tanda '-' = data tidak tersedia.", "'-' = data not available.")

# --- regresi ---
add("reg_title", "Analisis Regresi Linear Sederhana  (Y = \u03b2\u2080 + \u03b2\u2081 X)", "Simple Linear Regression Analysis  (Y = \u03b2\u2080 + \u03b2\u2081 X)")
add("lbl_y",     "Variabel Y (dependen)", "Y variable (dependent)")
add("lbl_x",     "Variabel X (independen)", "X variable (independent)")
add("lbl_ex2020","Kecualikan 2020 (anomali COVID-19)", "Exclude 2020 (COVID-19 anomaly)")
add("msg_same",  "Variabel X dan Y tidak boleh sama. Pilih variabel yang berbeda.", "X and Y variables must differ. Please choose different variables.")
add("msg_few",   "Data tidak cukup (minimal 3 tahun). Perlebar rentang tahun atau ganti variabel.", "Not enough data (at least 3 years). Widen the year range or change variables.")
add("msg_const", "Salah satu variabel bernilai konstan pada data terpilih, regresi tidak dapat dihitung.", "One of the variables is constant in the selected data, so the regression cannot be computed.")
add("reg_ci",    "Interval kepercayaan 95%", "95% confidence interval")
add("reg_line",  "Garis regresi", "Regression line")
add("reg_pts",   "Data tahunan", "Yearly data")
add("reg_year",  "Tahun", "Year")
add("reg_resid", "Residual vs Nilai Prediksi", "Residuals vs Fitted Values")
add("reg_fitted","Prediksi", "Fitted")
add("reg_resid1","Residual", "Residual")
add("m_cor",  "Korelasi (r)", "Correlation (r)")
add("m_n",    "n (tahun)", "n (years)")
add("m_p",    "p-value model", "model p-value")
add("c_coef", "Koefisien", "Coefficient"); add("c_est", "Estimasi", "Estimate")
add("c_se",   "Std. Error", "Std. Error"); add("c_t", "t", "t"); add("c_p", "p-value", "p-value")
add("c_int",  "Intersep (\u03b2\u2080)", "Intercept (\u03b2\u2080)")
add("c_slope","Slope (\u03b2\u2081)", "Slope (\u03b2\u2081)")
add("i_eq",   "Persamaan: ", "Equation: ")
add("i_int",  "Interpretasi: ", "Interpretation: ")
add("i_effect",
    "Setiap kenaikan 1 satuan %s, %s diperkirakan %s sebesar %s satuan (hubungan %s). ",
    "For every 1-unit increase in %s, %s is expected to %s by %s units (%s relationship). ")
add("i_up", "naik", "rise"); add("i_down", "turun", "fall")
add("i_pos", "positif", "positive"); add("i_neg", "negatif", "negative")
add("i_sig",
    "Pengaruh X terhadap Y %s pada taraf 5%% (p = %s). ",
    "The effect of X on Y is %s at the 5%% level (p = %s). ")
add("i_sigw", "signifikan", "statistically significant")
add("i_nsigw","tidak signifikan", "not statistically significant")
add("i_r2",   "Model menjelaskan %s%% variasi %s.", "The model explains %s%% of the variation in %s.")
add("i_note",
    "Catatan: n = %s (sampel kecil), sehingga hasil bersifat indikatif. Korelasi tidak otomatis berarti hubungan sebab-akibat.",
    "Note: n = %s (small sample), so results are indicative only. Correlation does not necessarily imply causation.")

# --- peluang bisnis ---
add("biz_title", "Peluang Bisnis dari Data Ekspedisi Everest", "Business Opportunities from Everest Expedition Data")
add("biz_intro",
    "Halaman ini menerjemahkan angka-angka dashboard menjadi gagasan usaha di ekosistem Everest: dari ekspedisi premium, pariwisata kawasan, pengelolaan sampah, hingga SDM dan keselamatan. Setiap kartu memuat sinyal data yang dihitung langsung dari dataset, sehingga ikut berubah bila data diperbarui.",
    "This page turns the dashboard numbers into business ideas in the Everest ecosystem: from premium expeditions, regional tourism and waste management to workforce and safety. Each card shows a data signal computed directly from the dataset, so it updates when the data is updated.")
add("biz_scope",
    "Cakupan: halaman ini selalu memakai seluruh data (%s\u2013%s) agar tren jangka panjang terbaca, jadi tidak terpengaruh filter tahun. KPI menampilkan nilai terbaru yang tersedia. Seluruh angka bersifat indikatif (n kecil, hanya sisi Nepal) dan bukan nasihat investasi.",
    "Scope: this page always uses the full dataset (%s\u2013%s) so long-term trends stay visible, so the year filter does not apply. KPIs show the latest available value. All figures are indicative (small n, Nepal side only) and are not investment advice.")
add("biz_k_market", "Estimasi Nilai Pasar Ekspedisi (juta USD)", "Est. Expedition Market Value (M USD)")
add("biz_k_price",  "Harga Ekspedisi per Klien (USD)", "Expedition Price per Client (USD)")
add("biz_k_waste",  "Sampah Diangkut (ton)", "Waste Removed (tons)")
add("biz_k_ratio",  "Rasio Staf : Klien", "Staff : Client Ratio")
add("biz_c1", "Estimasi Nilai Pasar Ekspedisi & Harga per Klien", "Estimated Expedition Market Value & Price per Client")
add("biz_c1_n",
    "Nilai pasar = klien asing \u00d7 total biaya ekspedisi per klien (estimasi kasar, mengasumsikan biaya dihitung per klien). Celah = biaya tidak tersedia ('-').",
    "Market value = foreign clients \u00d7 total expedition cost per client (rough estimate, assuming cost is per client). Gaps = cost not available ('-').")
add("biz_c2", "Struktur Harga: Biaya Izin vs Biaya Layanan (USD)", "Price Structure: Permit Fee vs Service Cost (USD)")
add("biz_c2_n",
    "Biaya izin tetap sepanjang data, sehingga kenaikan harga paket jatuh pada komponen layanan, yaitu ruang nilai tambah bagi operator.",
    "The permit fee is constant across the data, so package price increases fall on the service component, which is where operators can add value.")
add("biz_c3", "Kebutuhan Tenaga Pendukung: Staf, Klien & Rasio", "Support Workforce Demand: Staff, Clients & Ratio")
add("biz_c4", "Sampah Diangkut & Penghasilan Porter Sherpa", "Waste Removed & Sherpa Porter Income")
add("sr_value",  "Estimasi nilai pasar (juta USD)", "Estimated market value (M USD)")
add("sr_permit", "Biaya izin", "Permit fee")
add("sr_service","Biaya layanan (di luar izin)", "Service cost (excl. permit)")
add("sr_share",  "Porsi layanan (%)", "Service share (%)")
add("sr_ratio",  "Rasio staf : klien", "Staff : client ratio")
add("opp_h",     "Peta Peluang Usaha", "Business Opportunity Map")
add("opp_note",  "Tingkat potensi dan risiko adalah penilaian kualitatif berdasarkan sinyal data di atas, bukan hasil perhitungan model.",
    "Potential and risk levels are qualitative judgments based on the data signals above, not model outputs.")
add("opp_sig",   "Sinyal data:", "Data signal:")
add("opp_idea",  "Peluang:", "Opportunity:")
add("opp_target","Target pasar:", "Target market:")
add("opp_pot",   "Potensi", "Potential")
add("opp_risk",  "Risiko", "Risk")
add("lvl_high",  "Tinggi", "High"); add("lvl_mid", "Sedang", "Medium"); add("lvl_low", "Rendah", "Low")

add("oa_t", "Ekspedisi Premium & Layanan Lengkap", "Premium Expeditions & Full-Service Packages")
add("oa_i", "Paket pendampingan penuh (oksigen, kemah privat, dukungan medis, concierge) untuk klien yang bersedia membayar lebih demi keselamatan dan kenyamanan.",
    "Full-support packages (oxygen, private camps, medical support, concierge) for clients willing to pay more for safety and comfort.")
add("oa_g", "Pendaki berpenghasilan tinggi, ekspedisi privat dan korporat.", "High-income climbers, private and corporate expeditions.")
add("ob_t", "Wisata Kawasan & Trekking Alternatif", "Regional Tourism & Alternative Treks")
add("ob_i", "Paket trekking kawasan Everest, penginapan (teahouse/homestay), pengalaman budaya Sherpa, dan produk alternatif bagi pendaki yang gagal ke puncak.",
    "Everest-region trekking packages, lodging (teahouse/homestay), Sherpa cultural experiences, and alternative products for climbers who miss the summit.")
add("ob_g", "Wisatawan petualang, pendaki yang gagal summit, keluarga dan pelancong budaya.", "Adventure tourists, climbers who miss the summit, families and cultural travellers.")
add("oc_t", "Pengelolaan Sampah & Ekonomi Sirkular", "Waste Management & Circular Economy")
add("oc_i", "Jasa pengangkutan dan pemilahan sampah, daur ulang/upcycling (kerajinan, material), skema deposit sampah, dan kemitraan ESG/CSR dengan operator ekspedisi.",
    "Waste hauling and sorting services, recycling/upcycling (crafts, materials), waste deposit schemes, and ESG/CSR partnerships with expedition operators.")
add("oc_g", "Operator ekspedisi, pemerintah daerah, sponsor ESG, merek outdoor.", "Expedition operators, local government, ESG sponsors, outdoor brands.")
add("od_t", "Pelatihan & Kesejahteraan SDM Sherpa", "Sherpa Workforce Training & Welfare")
add("od_i", "Pelatihan dan sertifikasi pemandu/porter (K3, pertolongan pertama, bahasa), penyewaan dan perawatan peralatan, serta produk keuangan/asuransi untuk pekerja.",
    "Guide/porter training and certification (safety, first aid, languages), equipment rental and maintenance, and financial/insurance products for workers.")
add("od_g", "Operator ekspedisi, asosiasi pemandu, lembaga donor dan pendidikan.", "Expedition operators, guide associations, donor and education institutions.")
add("oe_t", "Keselamatan, Kesehatan & Evakuasi", "Safety, Health & Evacuation")
add("oe_i", "Asuransi dan evakuasi, telemedisin ketinggian, prakiraan cuaca khusus, serta perangkat pemantau kesehatan (wearable) untuk menekan risiko insiden.",
    "Insurance and evacuation, altitude telemedicine, specialised weather forecasting, and wearable health monitors to reduce incident risk.")
add("oe_g", "Pendaki, operator, perusahaan asuransi, penyedia layanan helikopter/medis.", "Climbers, operators, insurers, helicopter/medical service providers.")
add("of_t", "Platform Digital & Konten", "Digital Platform & Content")
add("of_i", "Platform pemesanan dan koordinasi izin/logistik, pelacakan ekspedisi, produksi dokumentasi/konten, dan tur virtual bagi audiens yang tidak mendaki.",
    "Booking and permit/logistics coordination platforms, expedition tracking, documentary/content production, and virtual tours for audiences who do not climb.")
add("of_g", "Operator ekspedisi, pelancong global, merek dan media.", "Expedition operators, global travellers, brands and media.")

add("biz_sim", "Simulasi Sederhana: Ekonomi Satu Operator Ekspedisi (ilustrasi)", "Simple Simulation: Economics of One Expedition Operator (illustration)")
add("sim_n",   "Jumlah klien per musim", "Clients per season")
add("sim_price","Harga paket per klien (USD)", "Package price per client (USD)")
add("sim_var", "Biaya operasional variabel (% dari harga setelah izin)", "Variable operating cost (% of price after permit)")
add("sim_fix", "Biaya tetap per musim (USD)", "Fixed cost per season (USD)")
add("sim_note",
    "Harga awal dan biaya izin diambil dari data terbaru. Persentase biaya variabel dan biaya tetap hanyalah asumsi contoh yang bisa Anda ubah, bukan data dari dataset. Hasil bersifat ilustrasi, bukan proyeksi.",
    "The starting price and permit fee come from the latest data. The variable-cost percentage and fixed cost are example assumptions you can change, not dataset values. Results are illustrative, not a forecast.")
add("sim_invalid", "Isi semua kolom dengan angka nol atau lebih.", "Fill every field with a number of zero or more.")
add("sim_rev",  "Pendapatan (USD)", "Revenue (USD)")
add("sim_perm", "Biaya izin (USD)", "Permit fees (USD)")
add("sim_vcost","Biaya variabel (USD)", "Variable cost (USD)")
add("sim_prof", "Laba bersih (USD)", "Net profit (USD)")
add("sim_marg", "Margin laba", "Profit margin")
add("sim_be",   "Titik impas (klien)", "Break-even (clients)")
add("biz_risk_h", "Risiko & Keterbatasan", "Risks & Limitations")

# --- elemen dekoratif (header halaman, ticker, rute, fakta) ---
add("ph_climb_t", "Pendakian & Keselamatan", "Climbing & Safety")
add("ph_climb_s", "Seberapa banyak pendaki yang mencoba, berhasil, dan pulang dengan selamat setiap musim.",
    "How many climbers attempt, succeed and return safely each season.")
add("ph_econ_t",  "Pariwisata & Ekonomi", "Tourism & Economy")
add("ph_econ_s",  "Aliran wisatawan, biaya ekspedisi, dan dampaknya bagi pendapatan Nepal serta porter Sherpa.",
    "Tourist flows, expedition costs and their impact on Nepal's revenue and Sherpa porters.")
add("ph_env_t",   "Lingkungan & SDM", "Environment & Workforce")
add("ph_env_s",   "Jejak sampah di lereng gunung dan orang-orang yang membuat setiap ekspedisi berjalan.",
    "The waste footprint on the slopes and the people who keep every expedition running.")
add("ph_data_t",  "Data & Regresi Kustom", "Data & Custom Regression")
add("ph_data_s",  "Jelajahi angka mentah, pola korelasi, dan uji hubungan antarvariabel sesuka Anda.",
    "Explore the raw numbers, correlation patterns, and test any relationship you like.")
add("tk1", "Puncak Everest: 8.849 m di atas permukaan laut", "Everest summit: 8,849 m above sea level")
add("tk2", "Nama lokal: Sagarmatha (Nepal) \u00b7 Chomolungma (Tibet)", "Local names: Sagarmatha (Nepal) \u00b7 Chomolungma (Tibet)")
add("tk3", "Pendakian pertama: Edmund Hillary & Tenzing Norgay, 29 Mei 1953", "First ascent: Edmund Hillary & Tenzing Norgay, 29 May 1953")
add("tk4", "Di atas 8.000 m disebut 'zona maut': oksigen tinggal sekitar sepertiga", "Above 8,000 m is the 'death zone': only about a third of the oxygen")
add("tk5", "Musim pendakian utama: April \u2013 Mei, sebelum monsun tiba", "Main climbing season: April \u2013 May, before the monsoon")
add("tk6", "Rute terpopuler dari Nepal: South Col / Tenggara", "Most popular route from Nepal: South Col / Southeast Ridge")
add("pn_route",  "Rute Pendakian South Col (Base Camp \u2192 Puncak)", "South Col Climbing Route (Base Camp \u2192 Summit)")
add("route_note","Ketinggian kamp bersifat perkiraan umum. Persentase di bendera puncak = tingkat keberhasilan pada rentang tahun terpilih.",
    "Camp altitudes are common approximations. The percentage on the summit flag = success rate for the selected year range.")
add("pn_facts",  "Fakta Gunung Everest", "Mount Everest Facts")
add("f1_l", "Tinggi puncak (survei 2020)", "Summit height (2020 survey)")
add("f2_l", "Kadar oksigen di puncak dibanding permukaan laut", "Oxygen at the summit vs sea level")
add("f3_l", "Rata-rata suhu puncak (Juli / Januari)", "Average summit temperature (July / January)")
add("f4_l", "Pendakian pertama yang tercatat", "First recorded ascent")
add("sc_sub", "Puncak tertinggi di dunia", "The world's highest peak")

add("bs_period", "Periode data", "Data period")
add("bs_focus",  "Tahun fokus", "Focus year")
add("bs_rate",   "Keberhasilan periode", "Period success rate")
add("bs_permit", "Izin pendaki %s", "Climbing permits %s")

add("sb_menu",  "MENU UTAMA", "MAIN MENU")
add("sb_filter","FILTER DATA", "DATA FILTER")
add("sb_snap",  "SNAPSHOT PERIODE", "PERIOD SNAPSHOT")
add("sb_succ",  "berhasil", "success")
add("sb_sum",   "Summit", "Summits")
add("sb_dead",  "Kematian", "Deaths")
add("sb_try",   "Percobaan", "Attempts")
add("sb_time",  "WAKTU HIMALAYA", "HIMALAYA TIME")
add("sb_route", "JALUR KE PUNCAK", "ROUTE TO THE SUMMIT")

add("sb_temp",   "SUHU HIMALAYA", "HIMALAYA TEMPERATURE")
add("sb_tsum",   "Puncak Everest \u00b7 8.849 m", "Everest summit \u00b7 8,849 m")
add("sb_tbc",    "Base Camp \u00b7 5.364 m", "Base Camp \u00b7 5,364 m")
add("sb_wind",   "Angin di puncak", "Summit wind")
add("sb_tnote",  "Data langsung Open-Meteo (model cuaca), diperbarui tiap 15 menit.", "Live Open-Meteo data (weather model), refreshed every 15 minutes.")


# --- kalimat dinamis halaman Peluang Bisnis ---
add("sig_a",
    "Harga paket berubah %s (USD %s pada %s menjadi USD %s pada %s); estimasi nilai pasar berubah %s menjadi USD %s juta. Porsi biaya layanan di luar izin bergeser dari %s%% ke %s%%.",
    "Package price changed by %s (USD %s in %s to USD %s in %s); estimated market value changed by %s to USD %s million. The service share outside permits moved from %s%% to %s%%.")
add("sig_b",
    "Wisatawan kawasan Everest tercatat %s pada %s, sekitar %s\u00d7 jumlah percobaan pendakian; %s dibanding puncaknya (%s pada %s). Wisatawan yang gagal ke puncak: %s.",
    "Everest-region tourists totalled %s in %s, about %s\u00d7 the number of climbing attempts; %s versus the peak (%s in %s). Tourists who did not summit: %s.")
add("sig_c",
    "Sampah diangkut berubah dari %s ton (%s) menjadi %s ton (%s), atau sekitar %s kali lipat; estimasi limbah musiman %s.",
    "Waste removed changed from %s tons (%s) to %s tons (%s), about %s times; estimated seasonal waste is %s.")
add("sig_d",
    "Jumlah pekerja berubah %s (%s \u2192 %s, %s\u2013%s) dan penghasilan porter Sherpa berubah %s (USD %s \u2192 USD %s). Rata-rata ada %s staf pendukung per klien asing.",
    "The number of workers changed by %s (%s \u2192 %s, %s\u2013%s) and Sherpa porter income changed by %s (USD %s \u2192 USD %s). On average there are %s support staff per foreign client.")
add("sig_e",
    "Kematian %s jiwa (%s%%) pada %s, dibanding puncak %s jiwa (%s%%) pada %s; percobaan pendakian berubah %s sejak %s.",
    "Deaths were %s (%s%%) in %s, versus a peak of %s (%s%%) in %s; climbing attempts changed by %s since %s.")
add("sig_f",
    "Percobaan pendakian berubah %s (%s \u2192 %s, %s\u2013%s) dan izin pendaki asing berubah %s; volume yang makin besar menuntut koordinasi izin, logistik, dan komunikasi yang lebih terstruktur.",
    "Climbing attempts changed by %s (%s \u2192 %s, %s\u2013%s) and foreign climbing permits changed by %s; growing volume calls for more structured permit, logistics and communication coordination.")
add("rk_1",
    "Regulasi: biaya izin tetap USD %s per orang sepanjang data; perubahan kebijakan izin atau kuota dapat langsung mengubah struktur biaya dan permintaan.",
    "Regulation: the permit fee stays at USD %s per person throughout the data; changes to permit or quota policy can immediately reshape costs and demand.")
add("rk_2",
    "Guncangan eksternal: pada 2020 hanya ada %s percobaan dan pendapatan Nepal USD %s juta (pandemi COVID-19). Bisnis sangat bergantung pada satu destinasi dan satu musim.",
    "External shocks: in 2020 there were only %s attempts and Nepal revenue of USD %s million (COVID-19 pandemic). The business depends heavily on a single destination and season.")
add("rk_3",
    "Keselamatan & reputasi: puncak kematian %s jiwa (%s%%) pada %s dapat memukul kepercayaan pelanggan dan biaya asuransi.",
    "Safety & reputation: the peak of %s deaths (%s%%) in %s can hurt customer trust and raise insurance costs.")
add("rk_4",
    "Keterbatasan data: hanya %s tahun (sisi Nepal), sebagian biaya ekspedisi kosong ('-'), dan data wisatawan 2019\u20132021 tampak tidak konsisten dengan tahun lain. Anggap semua angka indikatif, bukan nasihat investasi.",
    "Data limitations: only %s years (Nepal side), some expedition costs are blank ('-'), and the 2019\u20132021 tourist figures look inconsistent with other years. Treat all numbers as indicative, not investment advice.")

# --- teks tambahan ---
add("tk_lbl", "FAKTA", "FACTS")
add("rt_summit", "Puncak", "Summit")
add("rt_dz", "ZONA MAUT \u00b7 8.000 m+", "DEATH ZONE \u00b7 8,000 m+")
add("ph_dawn", "Fajar", "Dawn")
add("ph_morning", "Pagi", "Morning")
add("ph_day", "Siang", "Midday")
add("ph_afternoon", "Sore", "Afternoon")
add("ph_dusk", "Senja", "Sunset")
add("ph_night", "Malam", "Night")
add("ph_lbl", "Waktu Himalaya", "Himalaya time")
add("u_kmh", "km/j", "km/h")

# =====================================================================
# BAHASA TAMBAHAN: Nepali (ne), Mandarin (zh), Jepang (ja), Arab (ar)
# Teks yang belum ada terjemahannya otomatis memakai bahasa Inggris.
# =====================================================================
addx("doc_title",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0905\u092d\u093f\u092f\u093e\u0928 \u0921\u094d\u092f\u093e\u0938\u092c\u094b\u0930\u094d\u0921",
     zh = "\u73e0\u7a46\u6717\u739b\u5cf0\u767b\u5c71\u63a2\u9669\u4eea\u8868\u677f",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u9060\u5f81\u30c0\u30c3\u30b7\u30e5\u30dc\u30fc\u30c9",
     ar = "\u0644\u0648\u062d\u0629 \u0628\u064a\u0627\u0646\u0627\u062a \u0628\u0639\u062b\u0627\u062a \u062c\u0628\u0644 \u0625\u064a\u0641\u0631\u0633\u062a")
addx("banner_title",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0905\u092d\u093f\u092f\u093e\u0928 \u0921\u094d\u092f\u093e\u0938\u092c\u094b\u0930\u094d\u0921",
     zh = "\u73e0\u7a46\u6717\u739b\u5cf0\u767b\u5c71\u63a2\u9669\u4eea\u8868\u677f",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u9060\u5f81\u30c0\u30c3\u30b7\u30e5\u30dc\u30fc\u30c9",
     ar = "\u0644\u0648\u062d\u0629 \u0628\u064a\u0627\u0646\u0627\u062a \u0628\u0639\u062b\u0627\u062a \u062c\u0628\u0644 \u0625\u064a\u0641\u0631\u0633\u062a")
addx("banner_sub",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0905\u092d\u093f\u092f\u093e\u0928\u0915\u094b \u0938\u093e\u0930\u093e\u0902\u0936",
     zh = "\u73e0\u5cf0\u63a2\u9669\u6982\u89c8",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u9060\u5f81\u306e\u6982\u8981",
     ar = "\u0646\u0638\u0631\u0629 \u0639\u0627\u0645\u0629 \u0639\u0644\u0649 \u0628\u0639\u062b\u0627\u062a \u0625\u064a\u0641\u0631\u0633\u062a")
addx("hdr_nepal",
     ne = "\u0928\u0947\u092a\u093e\u0932 \u00b7 \u096e,\u096e\u096a\u096f \u092e\u093f",
     zh = "\u5c3c\u6cca\u5c14 \u00b7 8,849 \u7c73",
     ja = "\u30cd\u30d1\u30fc\u30eb \u00b7 8,849 m",
     ar = "\u0646\u064a\u0628\u0627\u0644 \u00b7 8,849 \u0645")
addx("nav_home",
     ne = "\u0917\u0943\u0939\u092a\u0943\u0937\u094d\u0920",
     zh = "\u9996\u9875",
     ja = "\u30db\u30fc\u30e0",
     ar = "\u0627\u0644\u0631\u0626\u064a\u0633\u064a\u0629")
addx("nav_climb",
     ne = "\u0906\u0930\u094b\u0939\u0923 \u0930 \u0938\u0941\u0930\u0915\u094d\u0937\u093e",
     zh = "\u6500\u767b\u4e0e\u5b89\u5168",
     ja = "\u767b\u5c71\u3068\u5b89\u5168",
     ar = "\u0627\u0644\u062a\u0633\u0644\u0642 \u0648\u0627\u0644\u0633\u0644\u0627\u0645\u0629")
addx("nav_econ",
     ne = "\u092a\u0930\u094d\u092f\u091f\u0928 \u0930 \u0905\u0930\u094d\u0925\u0924\u0928\u094d\u0924\u094d\u0930",
     zh = "\u65c5\u6e38\u4e0e\u7ecf\u6d4e",
     ja = "\u89b3\u5149\u3068\u7d4c\u6e08",
     ar = "\u0627\u0644\u0633\u064a\u0627\u062d\u0629 \u0648\u0627\u0644\u0627\u0642\u062a\u0635\u0627\u062f")
addx("nav_env",
     ne = "\u0935\u093e\u0924\u093e\u0935\u0930\u0923 \u0930 \u091c\u0928\u0936\u0915\u094d\u0924\u093f",
     zh = "\u73af\u5883\u4e0e\u4eba\u529b",
     ja = "\u74b0\u5883\u3068\u4eba\u6750",
     ar = "\u0627\u0644\u0628\u064a\u0626\u0629 \u0648\u0627\u0644\u0642\u0648\u0649 \u0627\u0644\u0639\u0627\u0645\u0644\u0629")
addx("nav_data",
     ne = "\u0921\u093e\u091f\u093e \u0930 \u0905\u0928\u0941\u0915\u0942\u0932 \u0930\u093f\u0917\u094d\u0930\u0947\u0938\u0928",
     zh = "\u6570\u636e\u4e0e\u81ea\u5b9a\u4e49\u56de\u5f52",
     ja = "\u30c7\u30fc\u30bf\u3068\u56de\u5e30\u5206\u6790",
     ar = "\u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0648\u0627\u0644\u0627\u0646\u062d\u062f\u0627\u0631 \u0627\u0644\u0645\u062e\u0635\u0635")
addx("nav_biz",
     ne = "\u0935\u094d\u092f\u093e\u092a\u093e\u0930\u093f\u0915 \u0905\u0935\u0938\u0930",
     zh = "\u5546\u4e1a\u673a\u4f1a",
     ja = "\u30d3\u30b8\u30cd\u30b9\u6a5f\u4f1a",
     ar = "\u0641\u0631\u0635 \u0627\u0644\u0623\u0639\u0645\u0627\u0644")
addx("lbl_range",
     ne = "\u0935\u0930\u094d\u0937\u0915\u094b \u0926\u093e\u092f\u0930\u093e",
     zh = "\u5e74\u4efd\u8303\u56f4",
     ja = "\u5e74\u306e\u7bc4\u56f2",
     ar = "\u0646\u0637\u0627\u0642 \u0627\u0644\u0633\u0646\u0648\u0627\u062a")
addx("side_note",
     ne = "\u092f\u094b \u092b\u093f\u0932\u094d\u091f\u0930 \u0938\u092c\u0948 \u092a\u0943\u0937\u094d\u0920\u092e\u093e \u0932\u093e\u0917\u0942 \u0939\u0941\u0928\u094d\u091b (\u0935\u094d\u092f\u093e\u092a\u093e\u0930\u093f\u0915 \u0905\u0935\u0938\u0930 \u092c\u093e\u0939\u0947\u0915)\u0964 \u0926\u093e\u092f\u0930\u093e\u0915\u094b \u0905\u0928\u094d\u0924\u093f\u092e \u0935\u0930\u094d\u0937\u0932\u093e\u0908 \u0938\u0942\u091a\u0915 \u0930 \u0930\u0921\u093e\u0930\u0915\u093e \u0932\u093e\u0917\u093f '\u092e\u0941\u0916\u094d\u092f \u0935\u0930\u094d\u0937' \u092e\u093e\u0928\u093f\u0928\u094d\u091b\u0964",
     zh = "\u6b64\u7b5b\u9009\u9002\u7528\u4e8e\u6240\u6709\u9875\u9762\uff08\u5546\u4e1a\u673a\u4f1a\u9875\u9664\u5916\uff09\u3002\u8303\u56f4\u7684\u6700\u540e\u4e00\u5e74\u4f5c\u4e3a\u6307\u6807\u548c\u96f7\u8fbe\u56fe\u7684\u201c\u7126\u70b9\u5e74\u4efd\u201d\u3002",
     ja = "\u3053\u306e\u30d5\u30a3\u30eb\u30bf\u30fc\u306f\u5168\u30da\u30fc\u30b8\u306b\u9069\u7528\u3055\u308c\u307e\u3059\uff08\u30d3\u30b8\u30cd\u30b9\u6a5f\u4f1a\u3092\u9664\u304f\uff09\u3002\u7bc4\u56f2\u306e\u6700\u7d42\u5e74\u306f\u6307\u6a19\u3068\u30ec\u30fc\u30c0\u30fc\u306e\u300c\u6ce8\u76ee\u5e74\u300d\u3068\u3057\u3066\u4f7f\u308f\u308c\u307e\u3059\u3002",
     ar = "\u064a\u0646\u0637\u0628\u0642 \u0647\u0630\u0627 \u0627\u0644\u0645\u0631\u0634\u062d \u0639\u0644\u0649 \u062c\u0645\u064a\u0639 \u0627\u0644\u0635\u0641\u062d\u0627\u062a (\u0628\u0627\u0633\u062a\u062b\u0646\u0627\u0621 \u0641\u0631\u0635 \u0627\u0644\u0623\u0639\u0645\u0627\u0644). \u062a\u064f\u0633\u062a\u062e\u062f\u0645 \u0627\u0644\u0633\u0646\u0629 \u0627\u0644\u0623\u062e\u064a\u0631\u0629 \u0645\u0646 \u0627\u0644\u0646\u0637\u0627\u0642 \u0643\u0640\u00ab\u0633\u0646\u0629 \u0627\u0644\u062a\u0631\u0643\u064a\u0632\u00bb \u0644\u0644\u0645\u0624\u0634\u0631\u0627\u062a \u0648\u0627\u0644\u0631\u0627\u062f\u0627\u0631.")
addx("lang_title",
     ne = "\u092d\u093e\u0937\u093e \u091b\u093e\u0928\u094d\u0928\u0941\u0939\u094b\u0938\u094d",
     zh = "\u9009\u62e9\u8bed\u8a00",
     ja = "\u8a00\u8a9e\u3092\u9078\u629e",
     ar = "\u0627\u062e\u062a\u0631 \u0627\u0644\u0644\u063a\u0629")
addx("hero_h",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0905\u092d\u093f\u092f\u093e\u0928 \u0921\u094d\u092f\u093e\u0938\u092c\u094b\u0930\u094d\u0921\u092e\u093e \u0938\u094d\u0935\u093e\u0917\u0924 \u091b",
     zh = "\u6b22\u8fce\u6765\u5230\u73e0\u7a46\u6717\u739b\u5cf0\u767b\u5c71\u63a2\u9669\u4eea\u8868\u677f",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u9060\u5f81\u30c0\u30c3\u30b7\u30e5\u30dc\u30fc\u30c9\u3078\u3088\u3046\u3053\u305d",
     ar = "\u0645\u0631\u062d\u0628\u064b\u0627 \u0628\u0643\u0645 \u0641\u064a \u0644\u0648\u062d\u0629 \u0628\u064a\u0627\u0646\u0627\u062a \u0628\u0639\u062b\u0627\u062a \u062c\u0628\u0644 \u0625\u064a\u0641\u0631\u0633\u062a")
addx("hero_p1",
     ne = "\u0928\u092e\u0938\u094d\u0924\u0947! \u092f\u094b \u0921\u094d\u092f\u093e\u0938\u092c\u094b\u0930\u094d\u0921\u0932\u0947 %s\u2013%s \u0905\u0935\u0927\u093f\u0915\u094b \u0938\u0917\u0930\u092e\u093e\u0925\u093e (\u0928\u0947\u092a\u093e\u0932) \u0906\u0930\u094b\u0939\u0923 \u0905\u092d\u093f\u092f\u093e\u0928\u0915\u094b \u0921\u093e\u091f\u093e \u0938\u092e\u0947\u091f\u094d\u091b: \u092a\u094d\u0930\u092f\u093e\u0938 \u0930 \u0936\u093f\u0916\u0930 \u0938\u092b\u0932\u0924\u093e, \u0906\u0930\u094b\u0939\u0940\u0915\u094b \u0938\u0941\u0930\u0915\u094d\u0937\u093e, \u0906\u0930\u094d\u0925\u093f\u0915 \u0930 \u092a\u0930\u094d\u092f\u091f\u0928 \u092a\u094d\u0930\u092d\u093e\u0935, \u0935\u093e\u0924\u093e\u0935\u0930\u0923 \u0924\u0925\u093e \u0938\u0939\u092f\u094b\u0917\u0940 \u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 (\u0936\u0947\u0930\u094d\u092a\u093e) \u0915\u094b \u092d\u0942\u092e\u093f\u0915\u093e\u0938\u092e\u094d\u092e\u0964",
     zh = "\u60a8\u597d\uff01\u672c\u4eea\u8868\u677f\u6c47\u603b\u4e86 %s\u2013%s \u5e74\u73e0\u7a46\u6717\u739b\u5cf0\uff08\u5c3c\u6cca\u5c14\uff09\u767b\u5c71\u63a2\u9669\u6570\u636e\uff1a\u4ece\u6500\u767b\u5c1d\u8bd5\u4e0e\u767b\u9876\u6210\u529f\u3001\u767b\u5c71\u8005\u5b89\u5168\u3001\u7ecf\u6d4e\u4e0e\u65c5\u6e38\u5f71\u54cd\uff0c\u5230\u73af\u5883\u4ee5\u53ca\u540e\u52e4\u4eba\u5458\uff08\u590f\u5c14\u5df4\u4eba\uff09\u7684\u4f5c\u7528\u3002",
     ja = "\u3053\u3093\u306b\u3061\u306f\uff01\u3053\u306e\u30c0\u30c3\u30b7\u30e5\u30dc\u30fc\u30c9\u306f %s\u2013%s \u5e74\u306e\u30a8\u30d9\u30ec\u30b9\u30c8\uff08\u30cd\u30d1\u30fc\u30eb\uff09\u9060\u5f81\u30c7\u30fc\u30bf\u3092\u307e\u3068\u3081\u305f\u3082\u306e\u3067\u3059\u3002\u6311\u6226\u6570\u3068\u767b\u9802\u6210\u529f\u3001\u767b\u5c71\u8005\u306e\u5b89\u5168\u3001\u7d4c\u6e08\u30fb\u89b3\u5149\u3078\u306e\u5f71\u97ff\u3001\u74b0\u5883\u3001\u305d\u3057\u3066\u30b5\u30dd\u30fc\u30c8\u30b9\u30bf\u30c3\u30d5\uff08\u30b7\u30a7\u30eb\u30d1\uff09\u306e\u5f79\u5272\u307e\u3067\u6271\u3044\u307e\u3059\u3002",
     ar = "\u0645\u0631\u062d\u0628\u064b\u0627 \u0623\u064a\u0647\u0627 \u0627\u0644\u0632\u0627\u0626\u0631! \u062a\u0644\u062e\u0635 \u0647\u0630\u0647 \u0627\u0644\u0644\u0648\u062d\u0629 \u0628\u064a\u0627\u0646\u0627\u062a \u0628\u0639\u062b\u0627\u062a \u062a\u0633\u0644\u0642 \u062c\u0628\u0644 \u0625\u064a\u0641\u0631\u0633\u062a (\u0646\u064a\u0628\u0627\u0644) \u0644\u0644\u0641\u062a\u0631\u0629 %s\u2013%s: \u0645\u0646 \u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a \u0648\u0646\u062c\u0627\u062d \u0628\u0644\u0648\u063a \u0627\u0644\u0642\u0645\u0629 \u0648\u0633\u0644\u0627\u0645\u0629 \u0627\u0644\u0645\u062a\u0633\u0644\u0642\u064a\u0646\u060c \u0625\u0644\u0649 \u0627\u0644\u0623\u062b\u0631 \u0627\u0644\u0627\u0642\u062a\u0635\u0627\u062f\u064a \u0648\u0627\u0644\u0633\u064a\u0627\u062d\u064a \u0648\u0627\u0644\u0628\u064a\u0626\u0629 \u0648\u062f\u0648\u0631 \u0637\u0627\u0642\u0645 \u0627\u0644\u062f\u0639\u0645 (\u0627\u0644\u0634\u064a\u0631\u0628\u0627).")
addx("hero_p2",
     ne = "\u092a\u094d\u0930\u0924\u094d\u092f\u0947\u0915 \u0935\u093f\u0937\u092f \u0939\u0947\u0930\u094d\u0928 \u092c\u093e\u092f\u093e\u0901\u0915\u094b \u092e\u0947\u0928\u0941 \u092a\u094d\u0930\u092f\u094b\u0917 \u0917\u0930\u094d\u0928\u0941\u0939\u094b\u0938\u094d\u0964 \u0939\u0930\u0947\u0915 \u092a\u0943\u0937\u094d\u0920\u092e\u093e \u0924\u092a\u093e\u0908\u0902 \u0906\u092b\u0948\u0902 \u092e\u093f\u0932\u093e\u0909\u0928 \u0938\u0915\u094d\u0928\u0947 \u0938\u0930\u0932 \u0930\u0947\u0916\u0940\u092f \u0930\u093f\u0917\u094d\u0930\u0947\u0938\u0928 \u091b, \u0930 \u0935\u094d\u092f\u093e\u092a\u093e\u0930\u093f\u0915 \u0905\u0935\u0938\u0930 \u092a\u0943\u0937\u094d\u0920\u0932\u0947 \u092f\u0940 \u0905\u0902\u0915\u0932\u093e\u0908 \u0935\u094d\u092f\u0935\u0938\u093e\u092f\u093f\u0915 \u0935\u093f\u091a\u093e\u0930\u092e\u093e \u092c\u0926\u0932\u094d\u091b\u0964 <b>\u091f\u093f\u092a\u094d\u092a\u0923\u0940:</b> \u0915\u094b\u092d\u093f\u0921-\u0967\u096f \u092e\u0939\u093e\u092e\u093e\u0930\u0940\u0915\u093e \u0915\u093e\u0930\u0923 \u0968\u0966\u0968\u0966 \u092e\u093e \u0917\u0924\u093f\u0935\u093f\u0927\u093f \u0928\u093f\u0915\u0948 \u0915\u092e \u0925\u093f\u092f\u094b\u0964",
     zh = "\u4f7f\u7528\u5de6\u4fa7\u83dc\u5355\u6d4f\u89c8\u5404\u4e2a\u4e3b\u9898\u3002\u6bcf\u4e2a\u9875\u9762\u90fd\u5305\u542b\u53ef\u81ea\u884c\u914d\u7f6e\u7684\u7b80\u5355\u7ebf\u6027\u56de\u5f52\uff0c\u5546\u4e1a\u673a\u4f1a\u9875\u9762\u5219\u5c06\u8fd9\u4e9b\u6570\u5b57\u8f6c\u5316\u4e3a\u5546\u4e1a\u6784\u60f3\u3002<b>\u6ce8\u610f\uff1a</b>\u53d7\u65b0\u51a0\u75ab\u60c5\u5f71\u54cd\uff0c2020 \u5e74\u7684\u6d3b\u52a8\u975e\u5e38\u5c11\u3002",
     ja = "\u5de6\u306e\u30e1\u30cb\u30e5\u30fc\u304b\u3089\u5404\u30c8\u30d4\u30c3\u30af\u3092\u898b\u3066\u307f\u307e\u3057\u3087\u3046\u3002\u5404\u30da\u30fc\u30b8\u306b\u306f\u81ea\u5206\u3067\u8a2d\u5b9a\u3067\u304d\u308b\u5358\u56de\u5e30\u5206\u6790\u304c\u3042\u308a\u3001\u30d3\u30b8\u30cd\u30b9\u6a5f\u4f1a\u306e\u30da\u30fc\u30b8\u3067\u306f\u3053\u308c\u3089\u306e\u6570\u5b57\u3092\u30d3\u30b8\u30cd\u30b9\u306e\u30a2\u30a4\u30c7\u30a2\u306b\u5909\u3048\u307e\u3059\u3002<b>\u6ce8\uff1a</b>2020 \u5e74\u306f\u65b0\u578b\u30b3\u30ed\u30ca\u306e\u5f71\u97ff\u3067\u6d3b\u52d5\u304c\u975e\u5e38\u306b\u5c11\u306a\u304f\u306a\u3063\u3066\u3044\u307e\u3059\u3002",
     ar = "\u0627\u0633\u062a\u062e\u062f\u0645 \u0627\u0644\u0642\u0627\u0626\u0645\u0629 \u0627\u0644\u062c\u0627\u0646\u0628\u064a\u0629 \u0644\u0627\u0633\u062a\u0643\u0634\u0627\u0641 \u0643\u0644 \u0645\u0648\u0636\u0648\u0639. \u062a\u062a\u0636\u0645\u0646 \u0643\u0644 \u0635\u0641\u062d\u0629 \u0627\u0646\u062d\u062f\u0627\u0631\u064b\u0627 \u062e\u0637\u064a\u064b\u0627 \u0628\u0633\u064a\u0637\u064b\u0627 \u064a\u0645\u0643\u0646\u0643 \u0636\u0628\u0637\u0647 \u0628\u0646\u0641\u0633\u0643\u060c \u0648\u062a\u062d\u0648\u0651\u0644 \u0635\u0641\u062d\u0629 \u0641\u0631\u0635 \u0627\u0644\u0623\u0639\u0645\u0627\u0644 \u0647\u0630\u0647 \u0627\u0644\u0623\u0631\u0642\u0627\u0645 \u0625\u0644\u0649 \u0623\u0641\u0643\u0627\u0631 \u062a\u062c\u0627\u0631\u064a\u0629. <b>\u0645\u0644\u0627\u062d\u0638\u0629:</b> \u0634\u0647\u062f \u0639\u0627\u0645 2020 \u0646\u0634\u0627\u0637\u064b\u0627 \u0645\u0646\u062e\u0641\u0636\u064b\u0627 \u062c\u062f\u064b\u0627 \u0628\u0633\u0628\u0628 \u062c\u0627\u0626\u062d\u0629 \u0643\u0648\u0641\u064a\u062f-19.")
addx("kpi_attempts",
     ne = "\u0915\u0941\u0932 \u092a\u094d\u0930\u092f\u093e\u0938",
     zh = "\u6500\u767b\u5c1d\u8bd5\u603b\u6570",
     ja = "\u6311\u6226\u7dcf\u6570",
     ar = "\u0625\u062c\u0645\u0627\u0644\u064a \u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a")
addx("kpi_summit",
     ne = "\u0915\u0941\u0932 \u0936\u093f\u0916\u0930 \u0906\u0930\u094b\u0939\u0923",
     zh = "\u767b\u9876\u603b\u6570",
     ja = "\u767b\u9802\u7dcf\u6570",
     ar = "\u0625\u062c\u0645\u0627\u0644\u064a \u0628\u0644\u0648\u063a \u0627\u0644\u0642\u0645\u0629")
addx("kpi_deaths",
     ne = "\u0915\u0941\u0932 \u092e\u0943\u0924\u094d\u092f\u0941",
     zh = "\u6b7b\u4ea1\u603b\u6570",
     ja = "\u6b7b\u4ea1\u8005\u7dcf\u6570",
     ar = "\u0625\u062c\u0645\u0627\u0644\u064a \u0627\u0644\u0648\u0641\u064a\u0627\u062a")
addx("kpi_revenue",
     ne = "\u0928\u0947\u092a\u093e\u0932\u0915\u094b \u0930\u093e\u091c\u0938\u094d\u0935 (\u092e\u093f. USD)",
     zh = "\u5c3c\u6cca\u5c14\u6536\u5165\uff08\u767e\u4e07\u7f8e\u5143\uff09",
     ja = "\u30cd\u30d1\u30fc\u30eb\u306e\u53ce\u5165\uff08\u767e\u4e07USD\uff09",
     ar = "\u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0646\u064a\u0628\u0627\u0644 (\u0645\u0644\u064a\u0648\u0646 \u062f\u0648\u0644\u0627\u0631)")
addx("pn_donut",
     ne = "\u0906\u0930\u094b\u0939\u0923 \u092a\u094d\u0930\u092f\u093e\u0938\u0915\u094b \u0928\u0924\u093f\u091c\u093e",
     zh = "\u6500\u767b\u5c1d\u8bd5\u7ed3\u679c",
     ja = "\u6311\u6226\u306e\u7d50\u679c",
     ar = "\u0646\u062a\u0627\u0626\u062c \u0645\u062d\u0627\u0648\u0644\u0627\u062a \u0627\u0644\u062a\u0633\u0644\u0642")
addx("pn_trend",
     ne = "\u092a\u094d\u0930\u092f\u093e\u0938 \u0930 \u0936\u093f\u0916\u0930 \u0906\u0930\u094b\u0939\u0923\u0915\u094b \u092a\u094d\u0930\u0935\u0943\u0924\u094d\u0924\u093f",
     zh = "\u6500\u767b\u5c1d\u8bd5\u4e0e\u767b\u9876\u8d8b\u52bf",
     ja = "\u6311\u6226\u6570\u3068\u767b\u9802\u6570\u306e\u63a8\u79fb",
     ar = "\u0627\u062a\u062c\u0627\u0647 \u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a \u0645\u0642\u0627\u0628\u0644 \u0628\u0644\u0648\u063a \u0627\u0644\u0642\u0645\u0629")
addx("pn_highlights",
     ne = "\u092e\u0941\u0916\u094d\u092f \u0924\u0925\u094d\u092f",
     zh = "\u6570\u636e\u4eae\u70b9",
     ja = "\u30c7\u30fc\u30bf\u306e\u30cf\u30a4\u30e9\u30a4\u30c8",
     ar = "\u0623\u0628\u0631\u0632 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a")
addx("pn_guide",
     ne = "\u092a\u0943\u0937\u094d\u0920 \u0928\u093f\u0930\u094d\u0926\u0947\u0936\u093f\u0915\u093e",
     zh = "\u9875\u9762\u6307\u5357",
     ja = "\u30da\u30fc\u30b8\u30ac\u30a4\u30c9",
     ar = "\u062f\u0644\u064a\u0644 \u0627\u0644\u0635\u0641\u062d\u0627\u062a")
addx("g_climb",
     ne = "\u092a\u094d\u0930\u092f\u093e\u0938, \u0936\u093f\u0916\u0930 \u0906\u0930\u094b\u0939\u0923, \u0938\u092b\u0932\u0924\u093e \u0926\u0930 \u0930 \u092e\u0943\u0924\u094d\u092f\u0941\u0964",
     zh = "\u5c1d\u8bd5\u3001\u767b\u9876\u3001\u6210\u529f\u7387\u4e0e\u6b7b\u4ea1\u4eba\u6570\u3002",
     ja = "\u6311\u6226\u6570\u3001\u767b\u9802\u6570\u3001\u6210\u529f\u7387\u3001\u6b7b\u4ea1\u8005\u6570\u3002",
     ar = "\u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a \u0648\u0628\u0644\u0648\u063a \u0627\u0644\u0642\u0645\u0629 \u0648\u0646\u0633\u0628\u0629 \u0627\u0644\u0646\u062c\u0627\u062d \u0648\u0627\u0644\u0648\u0641\u064a\u0627\u062a.")
addx("g_econ",
     ne = "\u092a\u0930\u094d\u092f\u091f\u0915, \u0905\u092d\u093f\u092f\u093e\u0928 \u0916\u0930\u094d\u091a, \u092d\u0930\u093f\u092f\u093e\u0915\u094b \u0906\u092e\u094d\u0926\u093e\u0928\u0940, \u0928\u0947\u092a\u093e\u0932\u0915\u094b \u0930\u093e\u091c\u0938\u094d\u0935\u0964",
     zh = "\u6e38\u5ba2\u3001\u63a2\u9669\u8d39\u7528\u3001\u80cc\u592b\u6536\u5165\u3001\u5c3c\u6cca\u5c14\u6536\u5165\u3002",
     ja = "\u89b3\u5149\u5ba2\u3001\u9060\u5f81\u8cbb\u7528\u3001\u30dd\u30fc\u30bf\u30fc\u306e\u53ce\u5165\u3001\u30cd\u30d1\u30fc\u30eb\u306e\u53ce\u5165\u3002",
     ar = "\u0627\u0644\u0633\u064a\u0627\u062d \u0648\u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u0628\u0639\u062b\u0627\u062a \u0648\u062f\u062e\u0644 \u0627\u0644\u062d\u0645\u0651\u0627\u0644\u064a\u0646 \u0648\u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0646\u064a\u0628\u0627\u0644.")
addx("g_env",
     ne = "\u092b\u094b\u0939\u094b\u0930, \u092a\u094d\u0930\u0926\u0942\u0937\u0923, \u0915\u093e\u092e\u0926\u093e\u0930, \u0938\u0939\u092f\u094b\u0917\u0940 \u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 \u0930 \u0935\u093f\u0926\u0947\u0936\u0940 \u0917\u094d\u0930\u093e\u0939\u0915\u0964",
     zh = "\u5783\u573e\u3001\u6c61\u67d3\u3001\u5de5\u4f5c\u4eba\u5458\u3001\u540e\u52e4\u4eba\u5458\u4e0e\u5916\u56fd\u5ba2\u6237\u3002",
     ja = "\u3054\u307f\u3001\u6c5a\u67d3\u3001\u52b4\u50cd\u8005\u3001\u30b5\u30dd\u30fc\u30c8\u30b9\u30bf\u30c3\u30d5\u3001\u5916\u56fd\u4eba\u9867\u5ba2\u3002",
     ar = "\u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0648\u0627\u0644\u062a\u0644\u0648\u062b \u0648\u0627\u0644\u0639\u0645\u0627\u0644 \u0648\u0637\u0627\u0642\u0645 \u0627\u0644\u062f\u0639\u0645 \u0648\u0627\u0644\u0639\u0645\u0644\u0627\u0621 \u0627\u0644\u0623\u062c\u0627\u0646\u0628.")
addx("g_data",
     ne = "\u092a\u0942\u0930\u094d\u0923 \u0921\u093e\u091f\u093e \u0924\u093e\u0932\u093f\u0915\u093e, \u0938\u0939\u0938\u092e\u094d\u092c\u0928\u094d\u0927 \u092e\u094d\u092f\u093e\u091f\u094d\u0930\u093f\u0915\u094d\u0938, \u0938\u094d\u0935\u0924\u0928\u094d\u0924\u094d\u0930 \u0930\u093f\u0917\u094d\u0930\u0947\u0938\u0928\u0964",
     zh = "\u5b8c\u6574\u6570\u636e\u8868\u3001\u76f8\u5173\u77e9\u9635\u3001\u81ea\u9009\u53d8\u91cf\u56de\u5f52\u3002",
     ja = "\u5168\u30c7\u30fc\u30bf\u8868\u3001\u76f8\u95a2\u884c\u5217\u3001\u81ea\u7531\u306b\u9078\u3079\u308b\u56de\u5e30\u5206\u6790\u3002",
     ar = "\u062c\u062f\u0648\u0644 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0627\u0644\u0643\u0627\u0645\u0644 \u0648\u0645\u0635\u0641\u0648\u0641\u0629 \u0627\u0644\u0627\u0631\u062a\u0628\u0627\u0637 \u0648\u0627\u0646\u062d\u062f\u0627\u0631 \u0628\u0645\u062a\u063a\u064a\u0631\u0627\u062a \u062d\u0631\u0629.")
addx("g_biz",
     ne = "\u0921\u093e\u091f\u093e\u092e\u093e \u0906\u0927\u093e\u0930\u093f\u0924 \u0935\u094d\u092f\u093e\u092a\u093e\u0930\u093f\u0915 \u0935\u093f\u091a\u093e\u0930, \u0905\u092d\u093f\u092f\u093e\u0928 \u0938\u091e\u094d\u091a\u093e\u0932\u0915 \u0938\u093f\u092e\u0941\u0932\u0947\u091f\u0930 \u0930 \u091c\u094b\u0916\u093f\u092e\u0964",
     zh = "\u57fa\u4e8e\u6570\u636e\u7684\u5546\u4e1a\u6784\u60f3\u3001\u63a2\u9669\u8fd0\u8425\u5546\u6a21\u62df\u5668\u4e0e\u98ce\u9669\u3002",
     ja = "\u30c7\u30fc\u30bf\u306b\u57fa\u3065\u304f\u30d3\u30b8\u30cd\u30b9\u6848\u3001\u9060\u5f81\u4f1a\u793e\u30b7\u30df\u30e5\u30ec\u30fc\u30bf\u30fc\u3001\u30ea\u30b9\u30af\u3002",
     ar = "\u0623\u0641\u0643\u0627\u0631 \u0623\u0639\u0645\u0627\u0644 \u0645\u0628\u0646\u064a\u0629 \u0639\u0644\u0649 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0648\u0645\u062d\u0627\u0643\u064a \u0645\u0634\u063a\u0651\u0644 \u0627\u0644\u0628\u0639\u062b\u0627\u062a \u0648\u0627\u0644\u0645\u062e\u0627\u0637\u0631.")
addx("d_success",
     ne = "\u0936\u093f\u0916\u0930\u092e\u093e \u092a\u0941\u0917\u0947",
     zh = "\u6210\u529f\u767b\u9876",
     ja = "\u767b\u9802\u6210\u529f",
     ar = "\u0628\u0644\u063a\u0648\u0627 \u0627\u0644\u0642\u0645\u0629")
addx("d_fail",
     ne = "\u0936\u093f\u0916\u0930\u092e\u093e \u092a\u0941\u0917\u0947\u0928\u0928\u094d",
     zh = "\u672a\u767b\u9876",
     ja = "\u767b\u9802\u305b\u305a",
     ar = "\u0644\u0645 \u064a\u0628\u0644\u063a\u0648\u0627 \u0627\u0644\u0642\u0645\u0629")
addx("d_center",
     ne = "\u0938\u092b\u0932\u0924\u093e",
     zh = "\u6210\u529f\u7387",
     ja = "\u6210\u529f",
     ar = "\u0646\u062c\u0627\u062d")
addx("so_best",
     ne = "\u0938\u092c\u0948\u092d\u0928\u094d\u0926\u093e \u0927\u0947\u0930\u0948 \u0936\u093f\u0916\u0930 \u0906\u0930\u094b\u0939\u0923: ",
     zh = "\u767b\u9876\u6700\u591a\uff1a",
     ja = "\u767b\u9802\u6570\u304c\u6700\u591a\uff1a",
     ar = "\u0623\u0643\u062b\u0631 \u0639\u062f\u062f \u0644\u0628\u0644\u0648\u063a \u0627\u0644\u0642\u0645\u0629: ")
addx("so_rate",
     ne = "\u0909\u091a\u094d\u091a\u0924\u092e \u0938\u092b\u0932\u0924\u093e \u0926\u0930: ",
     zh = "\u6700\u9ad8\u6210\u529f\u7387\uff1a",
     ja = "\u6700\u9ad8\u6210\u529f\u7387\uff1a",
     ar = "\u0623\u0639\u0644\u0649 \u0646\u0633\u0628\u0629 \u0646\u062c\u0627\u062d: ")
addx("so_death",
     ne = "\u0938\u092c\u0948\u092d\u0928\u094d\u0926\u093e \u0927\u0947\u0930\u0948 \u092e\u0943\u0924\u094d\u092f\u0941: ",
     zh = "\u6b7b\u4ea1\u6700\u591a\uff1a",
     ja = "\u6b7b\u4ea1\u8005\u304c\u6700\u591a\uff1a",
     ar = "\u0623\u0643\u062b\u0631 \u0639\u062f\u062f \u0644\u0644\u0648\u0641\u064a\u0627\u062a: ")
addx("so_rev",
     ne = "\u0928\u0947\u092a\u093e\u0932\u0915\u094b \u0909\u091a\u094d\u091a\u0924\u092e \u0930\u093e\u091c\u0938\u094d\u0935: ",
     zh = "\u5c3c\u6cca\u5c14\u6536\u5165\u6700\u9ad8\uff1a",
     ja = "\u30cd\u30d1\u30fc\u30eb\u306e\u53ce\u5165\u304c\u6700\u9ad8\uff1a",
     ar = "\u0623\u0639\u0644\u0649 \u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0644\u0646\u064a\u0628\u0627\u0644: ")
addx("so_avg",
     ne = "\u092f\u0938 \u0905\u0935\u0927\u093f\u0915\u094b \u0914\u0938\u0924 \u0938\u092b\u0932\u0924\u093e \u0926\u0930: ",
     zh = "\u672c\u671f\u5e73\u5747\u6210\u529f\u7387\uff1a",
     ja = "\u3053\u306e\u671f\u9593\u306e\u5e73\u5747\u6210\u529f\u7387\uff1a",
     ar = "\u0645\u062a\u0648\u0633\u0637 \u0646\u0633\u0628\u0629 \u0627\u0644\u0646\u062c\u0627\u062d \u0644\u0647\u0630\u0647 \u0627\u0644\u0641\u062a\u0631\u0629: ")
addx("so_avg_n",
     ne = " (\u0915\u0941\u0932 \u0936\u093f\u0916\u0930 / \u0915\u0941\u0932 \u092a\u094d\u0930\u092f\u093e\u0938)",
     zh = "\uff08\u767b\u9876\u603b\u6570 / \u5c1d\u8bd5\u603b\u6570\uff09",
     ja = "\uff08\u767b\u9802\u7dcf\u6570 / \u6311\u6226\u7dcf\u6570\uff09",
     ar = " (\u0625\u062c\u0645\u0627\u0644\u064a \u0627\u0644\u0642\u0645\u0645 / \u0625\u062c\u0645\u0627\u0644\u064a \u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a)")
addx("u_climbers",
     ne = "\u0906\u0930\u094b\u0939\u0940",
     zh = "\u540d\u767b\u5c71\u8005",
     ja = "\u4eba",
     ar = "\u0645\u062a\u0633\u0644\u0642\u064b\u0627")
addx("u_deaths",
     ne = "\u091c\u0928\u093e",
     zh = "\u4eba",
     ja = "\u4eba",
     ar = "\u0648\u0641\u0627\u0629")
addx("u_musd",
     ne = "\u092e\u093f\u0932\u093f\u092f\u0928 USD",
     zh = "\u767e\u4e07\u7f8e\u5143",
     ja = "\u767e\u4e07USD",
     ar = "\u0645\u0644\u064a\u0648\u0646 \u062f\u0648\u0644\u0627\u0631")
addx("pn_summit",
     ne = "\u0936\u093f\u0916\u0930 \u0906\u0930\u094b\u0939\u0923 \u0930 \u0938\u092b\u0932\u0924\u093e \u0926\u0930",
     zh = "\u767b\u9876\u4eba\u6570\u4e0e\u6210\u529f\u7387",
     ja = "\u767b\u9802\u6570\u3068\u6210\u529f\u7387",
     ar = "\u0628\u0644\u0648\u063a \u0627\u0644\u0642\u0645\u0629 \u0648\u0646\u0633\u0628\u0629 \u0627\u0644\u0646\u062c\u0627\u062d")
addx("pn_death",
     ne = "\u092e\u0943\u0924\u094d\u092f\u0941 \u0930 \u092e\u0943\u0924\u094d\u092f\u0941 \u0926\u0930",
     zh = "\u6b7b\u4ea1\u4eba\u6570\u4e0e\u6b7b\u4ea1\u7387",
     ja = "\u6b7b\u4ea1\u8005\u6570\u3068\u6b7b\u4ea1\u7387",
     ar = "\u0627\u0644\u0648\u0641\u064a\u0627\u062a \u0648\u0645\u0639\u062f\u0644 \u0627\u0644\u0648\u0641\u064a\u0627\u062a")
addx("pn_rank",
     ne = "\u0936\u093f\u0916\u0930 \u0906\u0930\u094b\u0939\u0923 \u0938\u0902\u0916\u094d\u092f\u093e\u0915\u093e \u0906\u0927\u093e\u0930\u092e\u093e \u0935\u0930\u094d\u0937\u0915\u094b \u0915\u094d\u0930\u092e",
     zh = "\u6309\u767b\u9876\u4eba\u6570\u7684\u5e74\u4efd\u6392\u540d",
     ja = "\u767b\u9802\u6570\u306b\u3088\u308b\u5e74\u5225\u30e9\u30f3\u30ad\u30f3\u30b0",
     ar = "\u062a\u0631\u062a\u064a\u0628 \u0627\u0644\u0633\u0646\u0648\u0627\u062a \u062d\u0633\u0628 \u0639\u062f\u062f \u0628\u0644\u0648\u063a \u0627\u0644\u0642\u0645\u0629")
addx("th_rank",
     ne = "\u0915\u094d\u0930\u092e",
     zh = "\u6392\u540d",
     ja = "\u9806\u4f4d",
     ar = "\u0627\u0644\u062a\u0631\u062a\u064a\u0628")
addx("th_year",
     ne = "\u0935\u0930\u094d\u0937",
     zh = "\u5e74\u4efd",
     ja = "\u5e74",
     ar = "\u0627\u0644\u0633\u0646\u0629")
addx("th_attempts",
     ne = "\u092a\u094d\u0930\u092f\u093e\u0938",
     zh = "\u5c1d\u8bd5",
     ja = "\u6311\u6226",
     ar = "\u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a")
addx("th_summit",
     ne = "\u0936\u093f\u0916\u0930",
     zh = "\u767b\u9876",
     ja = "\u767b\u9802",
     ar = "\u0627\u0644\u0642\u0645\u0629")
addx("th_success",
     ne = "\u0938\u092b\u0932\u0924\u093e",
     zh = "\u6210\u529f\u7387",
     ja = "\u6210\u529f\u7387",
     ar = "\u0627\u0644\u0646\u062c\u0627\u062d")
addx("th_deaths",
     ne = "\u092e\u0943\u0924\u094d\u092f\u0941",
     zh = "\u6b7b\u4ea1",
     ja = "\u6b7b\u4ea1",
     ar = "\u0627\u0644\u0648\u0641\u064a\u0627\u062a")
addx("th_status",
     ne = "\u0938\u094d\u0925\u093f\u0924\u093f",
     zh = "\u72b6\u6001",
     ja = "\u72b6\u614b",
     ar = "\u0627\u0644\u062d\u0627\u0644\u0629")
addx("st_covid",
     ne = "\u0938\u0940\u092e\u093f\u0924 (\u0915\u094b\u092d\u093f\u0921-\u0967\u096f)",
     zh = "\u53d7\u9650\uff08\u65b0\u51a0\u75ab\u60c5\uff09",
     ja = "\u9650\u5b9a\u7684\uff08\u30b3\u30ed\u30ca\uff09",
     ar = "\u0645\u062d\u062f\u0648\u062f (\u0643\u0648\u0641\u064a\u062f-19)")
addx("st_warn",
     ne = "\u0938\u093e\u0935\u0927\u093e\u0928",
     zh = "\u8b66\u60d5",
     ja = "\u6ce8\u610f",
     ar = "\u062a\u062d\u0630\u064a\u0631")
addx("st_great",
     ne = "\u0909\u0924\u094d\u0915\u0943\u0937\u094d\u091f",
     zh = "\u4f18\u79c0",
     ja = "\u975e\u5e38\u306b\u826f\u3044",
     ar = "\u0645\u0645\u062a\u0627\u0632")
addx("st_good",
     ne = "\u0930\u093e\u092e\u094d\u0930\u094b",
     zh = "\u826f\u597d",
     ja = "\u826f\u3044",
     ar = "\u062c\u064a\u062f")
addx("pn_tourists",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0915\u094d\u0937\u0947\u0924\u094d\u0930\u0915\u093e \u092a\u0930\u094d\u092f\u091f\u0915 \u0930 \u0938\u092b\u0932\u0924\u093e \u0926\u0930",
     zh = "\u73e0\u5cf0\u5730\u533a\u6e38\u5ba2\u4e0e\u6210\u529f\u7387",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u5730\u57df\u306e\u89b3\u5149\u5ba2\u3068\u6210\u529f\u7387",
     ar = "\u0633\u064a\u0627\u062d \u0645\u0646\u0637\u0642\u0629 \u0625\u064a\u0641\u0631\u0633\u062a \u0648\u0646\u0633\u0628\u0629 \u0627\u0644\u0646\u062c\u0627\u062d")
addx("pn_indic",
     ne = "\u092e\u0941\u0916\u094d\u092f \u0938\u0942\u091a\u0915 (\u0926\u093e\u092f\u0930\u093e\u0915\u094b \u0905\u0928\u094d\u0924\u093f\u092e \u0935\u0930\u094d\u0937)",
     zh = "\u5173\u952e\u6307\u6807\uff08\u8303\u56f4\u6700\u540e\u4e00\u5e74\uff09",
     ja = "\u4e3b\u8981\u6307\u6a19\uff08\u7bc4\u56f2\u306e\u6700\u7d42\u5e74\uff09",
     ar = "\u0627\u0644\u0645\u0624\u0634\u0631\u0627\u062a \u0627\u0644\u0631\u0626\u064a\u0633\u064a\u0629 (\u0627\u0644\u0633\u0646\u0629 \u0627\u0644\u0623\u062e\u064a\u0631\u0629 \u0645\u0646 \u0627\u0644\u0646\u0637\u0627\u0642)")
addx("pn_cost",
     ne = "\u0915\u0941\u0932 \u0905\u092d\u093f\u092f\u093e\u0928 \u0916\u0930\u094d\u091a \u092c\u0928\u093e\u092e \u0936\u0947\u0930\u094d\u092a\u093e \u092d\u0930\u093f\u092f\u093e\u0915\u094b \u0906\u092e\u094d\u0926\u093e\u0928\u0940 (USD)",
     zh = "\u63a2\u9669\u603b\u8d39\u7528 vs \u590f\u5c14\u5df4\u80cc\u592b\u6536\u5165\uff08\u7f8e\u5143\uff09",
     ja = "\u9060\u5f81\u7dcf\u8cbb\u7528\u3068\u30b7\u30a7\u30eb\u30d1\u30fb\u30dd\u30fc\u30bf\u30fc\u306e\u53ce\u5165\uff08USD\uff09",
     ar = "\u0625\u062c\u0645\u0627\u0644\u064a \u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u0628\u0639\u062b\u0629 \u0645\u0642\u0627\u0628\u0644 \u062f\u062e\u0644 \u062d\u0645\u0651\u0627\u0644\u064a \u0627\u0644\u0634\u064a\u0631\u0628\u0627 (\u062f\u0648\u0644\u0627\u0631)")
addx("pn_cost_n",
     ne = "\u091a\u093e\u0930\u094d\u091f\u092e\u093e \u0916\u093e\u0932\u0940 \u0920\u093e\u0909\u0901 = \u0905\u092d\u093f\u092f\u093e\u0928 \u0916\u0930\u094d\u091a\u0915\u094b \u0921\u093e\u091f\u093e \u0909\u092a\u0932\u092c\u094d\u0927 \u091b\u0948\u0928 (\u0921\u093e\u091f\u093e\u0938\u0947\u091f\u092e\u093e '-')\u0964",
     zh = "\u56fe\u4e2d\u7a7a\u7f3a = \u65e0\u63a2\u9669\u8d39\u7528\u6570\u636e\uff08\u6570\u636e\u96c6\u4e2d\u4e3a\u201c-\u201d\uff09\u3002",
     ja = "\u30b0\u30e9\u30d5\u306e\u7a7a\u767d = \u9060\u5f81\u8cbb\u7528\u306e\u30c7\u30fc\u30bf\u306a\u3057\uff08\u30c7\u30fc\u30bf\u30bb\u30c3\u30c8\u3067\u306f\u300c-\u300d\uff09\u3002",
     ar = "\u0627\u0644\u0641\u062c\u0648\u0627\u062a \u0641\u064a \u0627\u0644\u0631\u0633\u0645 = \u0644\u0627 \u062a\u062a\u0648\u0641\u0631 \u0628\u064a\u0627\u0646\u0627\u062a \u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u0628\u0639\u062b\u0629 ('-' \u0641\u064a \u0645\u062c\u0645\u0648\u0639\u0629 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a).")
addx("pn_revenue",
     ne = "\u0928\u0947\u092a\u093e\u0932\u0915\u094b \u0930\u093e\u091c\u0938\u094d\u0935 (\u092e\u093f\u0932\u093f\u092f\u0928 USD) \u0930 \u0935\u093f\u0926\u0947\u0936\u0940 \u0906\u0930\u094b\u0939\u0923 \u0905\u0928\u0941\u092e\u0924\u093f",
     zh = "\u5c3c\u6cca\u5c14\u6536\u5165\uff08\u767e\u4e07\u7f8e\u5143\uff09\u4e0e\u5916\u56fd\u767b\u5c71\u8bb8\u53ef\u8bc1",
     ja = "\u30cd\u30d1\u30fc\u30eb\u306e\u53ce\u5165\uff08\u767e\u4e07USD\uff09\u3068\u5916\u56fd\u4eba\u767b\u5c71\u8a31\u53ef",
     ar = "\u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0646\u064a\u0628\u0627\u0644 (\u0645\u0644\u064a\u0648\u0646 \u062f\u0648\u0644\u0627\u0631) \u0648\u062a\u0635\u0627\u0631\u064a\u062d \u0627\u0644\u062a\u0633\u0644\u0642 \u0627\u0644\u0623\u062c\u0646\u0628\u064a\u0629")
addx("ind_year",
     ne = "\u0935\u0930\u094d\u0937 %s",
     zh = "%s \u5e74",
     ja = "%s \u5e74",
     ar = "\u0633\u0646\u0629 %s")
addx("ind_vs",
     ne = "%s \u0915\u094b \u0924\u0941\u0932\u0928\u093e\u092e\u093e",
     zh = "\u5bf9\u6bd4 %s",
     ja = "%s \u6bd4",
     ar = "\u0645\u0642\u0627\u0631\u0646\u0629 \u0628\u0640 %s")
addx("ind_noprev",
     ne = "\u0905\u0918\u093f\u0932\u094d\u0932\u094b \u0935\u0930\u094d\u0937 \u091b\u0948\u0928",
     zh = "\u65e0\u4e0a\u4e00\u5e74\u6570\u636e",
     ja = "\u524d\u5e74\u306a\u3057",
     ar = "\u0644\u0627 \u062a\u0648\u062c\u062f \u0633\u0646\u0629 \u0633\u0627\u0628\u0642\u0629")
addx("ind_success",
     ne = "\u0938\u092b\u0932\u0924\u093e \u0926\u0930",
     zh = "\u6210\u529f\u7387",
     ja = "\u6210\u529f\u7387",
     ar = "\u0646\u0633\u0628\u0629 \u0627\u0644\u0646\u062c\u0627\u062d")
addx("ind_death",
     ne = "\u092e\u0943\u0924\u094d\u092f\u0941 \u0926\u0930",
     zh = "\u6b7b\u4ea1\u7387",
     ja = "\u6b7b\u4ea1\u7387",
     ar = "\u0645\u0639\u062f\u0644 \u0627\u0644\u0648\u0641\u064a\u0627\u062a")
addx("ind_rev",
     ne = "\u0928\u0947\u092a\u093e\u0932\u0915\u094b \u0930\u093e\u091c\u0938\u094d\u0935 (\u092e\u093f. USD)",
     zh = "\u5c3c\u6cca\u5c14\u6536\u5165\uff08\u767e\u4e07\u7f8e\u5143\uff09",
     ja = "\u30cd\u30d1\u30fc\u30eb\u306e\u53ce\u5165\uff08\u767e\u4e07USD\uff09",
     ar = "\u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0646\u064a\u0628\u0627\u0644 (\u0645\u0644\u064a\u0648\u0646 \u062f\u0648\u0644\u0627\u0631)")
addx("ind_fail",
     ne = "\u0936\u093f\u0916\u0930\u092e\u093e \u0928\u092a\u0941\u0917\u0947\u0915\u093e \u092a\u0930\u094d\u092f\u091f\u0915",
     zh = "\u672a\u767b\u9876\u6e38\u5ba2",
     ja = "\u767b\u9802\u3067\u304d\u306a\u304b\u3063\u305f\u89b3\u5149\u5ba2",
     ar = "\u0633\u064a\u0627\u062d \u0644\u0645 \u064a\u0628\u0644\u063a\u0648\u0627 \u0627\u0644\u0642\u0645\u0629")
addx("pn_waste",
     ne = "\u0909\u0920\u093e\u0907\u090f\u0915\u094b \u092b\u094b\u0939\u094b\u0930 \u0930 \u0915\u0941\u0932 \u0905\u0928\u0941\u092e\u093e\u0928\u093f\u0924 \u092b\u094b\u0939\u094b\u0930",
     zh = "\u6e05\u8fd0\u5783\u573e\u4e0e\u4f30\u8ba1\u5783\u573e\u603b\u91cf",
     ja = "\u56de\u53ce\u3055\u308c\u305f\u3054\u307f\u3068\u63a8\u5b9a\u3054\u307f\u7dcf\u91cf",
     ar = "\u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u064f\u0632\u0627\u0644\u0629 \u0648\u0625\u062c\u0645\u0627\u0644\u064a \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629")
addx("pn_people",
     ne = "\u0935\u093f\u0926\u0947\u0936\u0940 \u0917\u094d\u0930\u093e\u0939\u0915, \u0938\u0939\u092f\u094b\u0917\u0940 \u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 \u0930 \u0906\u0930\u094b\u0939\u0923 \u0905\u0928\u0941\u092e\u0924\u093f",
     zh = "\u5916\u56fd\u5ba2\u6237\u3001\u540e\u52e4\u4eba\u5458\u4e0e\u767b\u5c71\u8bb8\u53ef\u8bc1",
     ja = "\u5916\u56fd\u4eba\u9867\u5ba2\u3001\u30b5\u30dd\u30fc\u30c8\u30b9\u30bf\u30c3\u30d5\u3001\u767b\u5c71\u8a31\u53ef",
     ar = "\u0627\u0644\u0639\u0645\u0644\u0627\u0621 \u0627\u0644\u0623\u062c\u0627\u0646\u0628 \u0648\u0637\u0627\u0642\u0645 \u0627\u0644\u062f\u0639\u0645 \u0648\u062a\u0635\u0627\u0631\u064a\u062d \u0627\u0644\u062a\u0633\u0644\u0642")
addx("pn_radar",
     ne = "\u092e\u0941\u0916\u094d\u092f \u0935\u0930\u094d\u0937\u0915\u094b \u092a\u094d\u0930\u094b\u092b\u093e\u0907\u0932 \u092c\u0928\u093e\u092e \u0926\u093e\u092f\u0930\u093e\u0915\u094b \u0914\u0938\u0924",
     zh = "\u7126\u70b9\u5e74\u4efd\u6982\u51b5 vs \u8303\u56f4\u5e73\u5747",
     ja = "\u6ce8\u76ee\u5e74\u306e\u30d7\u30ed\u30d5\u30a3\u30fc\u30eb\u3068\u7bc4\u56f2\u5e73\u5747",
     ar = "\u0645\u0644\u0641 \u0633\u0646\u0629 \u0627\u0644\u062a\u0631\u0643\u064a\u0632 \u0645\u0642\u0627\u0628\u0644 \u0645\u062a\u0648\u0633\u0637 \u0627\u0644\u0646\u0637\u0627\u0642")
addx("pn_radar_n",
     ne = "\u0938\u094d\u0915\u0947\u0932 \u0966-\u0967\u0966\u0966 (\u092a\u0942\u0930\u093e \u0921\u093e\u091f\u093e\u0915\u094b \u0909\u091a\u094d\u091a\u0924\u092e \u092e\u093e\u0928\u0915\u094b \u0938\u093e\u092a\u0947\u0915\u094d\u0937)",
     zh = "\u6bd4\u4f8b 0-100\uff08\u76f8\u5bf9\u4e8e\u5168\u90e8\u6570\u636e\u4e2d\u7684\u6700\u9ad8\u503c\uff09",
     ja = "\u30b9\u30b1\u30fc\u30eb 0-100\uff08\u5168\u30c7\u30fc\u30bf\u306e\u6700\u9ad8\u5024\u306b\u5bfe\u3059\u308b\u76f8\u5bfe\u5024\uff09",
     ar = "\u0627\u0644\u0645\u0642\u064a\u0627\u0633 0-100 (\u0646\u0633\u0628\u0629\u064b \u0625\u0644\u0649 \u0623\u0639\u0644\u0649 \u0642\u064a\u0645\u0629 \u0641\u064a \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0643\u0627\u0645\u0644\u0629)")
addx("pn_envsum",
     ne = "\u0935\u093e\u0924\u093e\u0935\u0930\u0923 \u0930 \u091c\u0928\u0936\u0915\u094d\u0924\u093f\u0915\u094b \u0938\u093e\u0930\u093e\u0902\u0936",
     zh = "\u73af\u5883\u4e0e\u4eba\u529b\u6982\u8981",
     ja = "\u74b0\u5883\u3068\u4eba\u6750\u306e\u307e\u3068\u3081",
     ar = "\u0645\u0644\u062e\u0635 \u0627\u0644\u0628\u064a\u0626\u0629 \u0648\u0627\u0644\u0642\u0648\u0649 \u0627\u0644\u0639\u0627\u0645\u0644\u0629")
addx("rd_summit",
     ne = "\u0936\u093f\u0916\u0930",
     zh = "\u767b\u9876",
     ja = "\u767b\u9802",
     ar = "\u0627\u0644\u0642\u0645\u0629")
addx("rd_pekerja",
     ne = "\u0915\u093e\u092e\u0926\u093e\u0930",
     zh = "\u5de5\u4f5c\u4eba\u5458",
     ja = "\u52b4\u50cd\u8005",
     ar = "\u0627\u0644\u0639\u0645\u0627\u0644")
addx("rd_staf",
     ne = "\u0938\u0939\u092f\u094b\u0917\u0940 \u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940",
     zh = "\u540e\u52e4\u4eba\u5458",
     ja = "\u30b5\u30dd\u30fc\u30c8\u30b9\u30bf\u30c3\u30d5",
     ar = "\u0637\u0627\u0642\u0645 \u0627\u0644\u062f\u0639\u0645")
addx("rd_klien",
     ne = "\u0935\u093f\u0926\u0947\u0936\u0940 \u0917\u094d\u0930\u093e\u0939\u0915",
     zh = "\u5916\u56fd\u5ba2\u6237",
     ja = "\u5916\u56fd\u4eba\u9867\u5ba2",
     ar = "\u0627\u0644\u0639\u0645\u0644\u0627\u0621 \u0627\u0644\u0623\u062c\u0627\u0646\u0628")
addx("rd_sampah",
     ne = "\u0909\u0920\u093e\u0907\u090f\u0915\u094b \u092b\u094b\u0939\u094b\u0930",
     zh = "\u6e05\u8fd0\u5783\u573e",
     ja = "\u56de\u53ce\u3054\u307f",
     ar = "\u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u064f\u0632\u0627\u0644\u0629")
addx("rd_pend",
     ne = "\u0928\u0947\u092a\u093e\u0932\u0915\u094b \u0930\u093e\u091c\u0938\u094d\u0935",
     zh = "\u5c3c\u6cca\u5c14\u6536\u5165",
     ja = "\u30cd\u30d1\u30fc\u30eb\u306e\u53ce\u5165",
     ar = "\u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0646\u064a\u0628\u0627\u0644")
addx("rd_avg",
     ne = "\u0926\u093e\u092f\u0930\u093e\u0915\u094b \u0914\u0938\u0924",
     zh = "\u8303\u56f4\u5e73\u5747",
     ja = "\u7bc4\u56f2\u5e73\u5747",
     ar = "\u0645\u062a\u0648\u0633\u0637 \u0627\u0644\u0646\u0637\u0627\u0642")
addx("rd_year",
     ne = "\u0935\u0930\u094d\u0937 %s",
     zh = "%s \u5e74",
     ja = "%s \u5e74",
     ar = "\u0633\u0646\u0629 %s")
addx("env_waste",
     ne = "\u0909\u0920\u093e\u0907\u090f\u0915\u094b \u0915\u0941\u0932 \u092b\u094b\u0939\u094b\u0930 (\u091f\u0928)",
     zh = "\u6e05\u8fd0\u5783\u573e\u603b\u91cf\uff08\u5428\uff09",
     ja = "\u56de\u53ce\u3054\u307f\u7dcf\u91cf\uff08\u30c8\u30f3\uff09",
     ar = "\u0625\u062c\u0645\u0627\u0644\u064a \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u064f\u0632\u0627\u0644\u0629 (\u0637\u0646)")
addx("env_limbah",
     ne = "\u092e\u094c\u0938\u092e\u0940 \u092b\u094b\u0939\u094b\u0930\u0915\u094b \u0914\u0938\u0924 \u0905\u0928\u0941\u092e\u093e\u0928",
     zh = "\u5b63\u8282\u6027\u5783\u573e\u5e73\u5747\u4f30\u8ba1",
     ja = "\u5b63\u7bc0\u3054\u307f\u306e\u5e73\u5747\u63a8\u5b9a",
     ar = "\u0645\u062a\u0648\u0633\u0637 \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u0648\u0633\u0645\u064a\u0629 \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629")
addx("env_workers",
     ne = "\u0915\u093e\u092e\u0926\u093e\u0930 \u0938\u0902\u0916\u094d\u092f\u093e %s",
     zh = "%s \u5e74\u5de5\u4f5c\u4eba\u5458\u6570",
     ja = "%s \u5e74\u306e\u52b4\u50cd\u8005\u6570",
     ar = "\u0639\u062f\u062f \u0627\u0644\u0639\u0645\u0627\u0644 %s")
addx("env_ratio",
     ne = "\u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 : \u0917\u094d\u0930\u093e\u0939\u0915 \u0905\u0928\u0941\u092a\u093e\u0924 %s",
     zh = "%s \u5e74\u5458\u5de5 : \u5ba2\u6237\u6bd4",
     ja = "%s \u5e74\u306e\u30b9\u30bf\u30c3\u30d5 : \u9867\u5ba2\u6bd4",
     ar = "\u0646\u0633\u0628\u0629 \u0627\u0644\u0637\u0627\u0642\u0645 : \u0627\u0644\u0639\u0645\u0644\u0627\u0621 %s")
addx("env_note",
     ne = "\u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 : \u0917\u094d\u0930\u093e\u0939\u0915 \u0905\u0928\u0941\u092a\u093e\u0924\u0932\u0947 \u092a\u094d\u0930\u0924\u094d\u092f\u0947\u0915 \u0935\u093f\u0926\u0947\u0936\u0940 \u0917\u094d\u0930\u093e\u0939\u0915\u0915\u093e \u0932\u093e\u0917\u093f \u0915\u0924\u093f \u0938\u0939\u092f\u094b\u0917\u0940 \u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 (\u0936\u0947\u0930\u094d\u092a\u093e/\u0917\u093e\u0907\u0921) \u091b\u0928\u094d \u092d\u0928\u0947\u0930 \u0926\u0947\u0916\u093e\u0909\u0901\u091b\u0964",
     zh = "\u5458\u5de5 : \u5ba2\u6237\u6bd4\u8868\u793a\u6bcf\u4f4d\u5916\u56fd\u5ba2\u6237\u914d\u5907\u591a\u5c11\u540d\u540e\u52e4\u4eba\u5458\uff08\u590f\u5c14\u5df4/\u5411\u5bfc\uff09\u3002",
     ja = "\u30b9\u30bf\u30c3\u30d5 : \u9867\u5ba2\u6bd4\u306f\u3001\u5916\u56fd\u4eba\u9867\u5ba2 1 \u4eba\u3042\u305f\u308a\u306e\u30b5\u30dd\u30fc\u30c8\u30b9\u30bf\u30c3\u30d5\uff08\u30b7\u30a7\u30eb\u30d1/\u30ac\u30a4\u30c9\uff09\u306e\u4eba\u6570\u3092\u793a\u3057\u307e\u3059\u3002",
     ar = "\u062a\u0648\u0636\u062d \u0646\u0633\u0628\u0629 \u0627\u0644\u0637\u0627\u0642\u0645 : \u0627\u0644\u0639\u0645\u0644\u0627\u0621 \u0639\u062f\u062f \u0623\u0641\u0631\u0627\u062f \u0637\u0627\u0642\u0645 \u0627\u0644\u062f\u0639\u0645 (\u0627\u0644\u0634\u064a\u0631\u0628\u0627/\u0627\u0644\u0645\u0631\u0634\u062f\u064a\u0646) \u0644\u0643\u0644 \u0639\u0645\u064a\u0644 \u0623\u062c\u0646\u0628\u064a.")
addx("pn_table",
     ne = "\u092a\u0942\u0930\u094d\u0923 \u0921\u093e\u091f\u093e \u0924\u093e\u0932\u093f\u0915\u093e (\u091b\u093e\u0928\u093f\u090f\u0915\u094b \u0926\u093e\u092f\u0930\u093e)",
     zh = "\u5b8c\u6574\u6570\u636e\u8868\uff08\u6240\u9009\u8303\u56f4\uff09",
     ja = "\u5168\u30c7\u30fc\u30bf\u8868\uff08\u9078\u629e\u7bc4\u56f2\uff09",
     ar = "\u062c\u062f\u0648\u0644 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0627\u0644\u0643\u0627\u0645\u0644 (\u0627\u0644\u0646\u0637\u0627\u0642 \u0627\u0644\u0645\u062d\u062f\u062f)")
addx("pn_heat",
     ne = "\u092a\u093f\u092f\u0930\u094d\u0938\u0928 \u0938\u0939\u0938\u092e\u094d\u092c\u0928\u094d\u0927 \u092e\u094d\u092f\u093e\u091f\u094d\u0930\u093f\u0915\u094d\u0938 (\u091b\u093e\u0928\u093f\u090f\u0915\u094b \u0926\u093e\u092f\u0930\u093e)",
     zh = "\u76ae\u5c14\u900a\u76f8\u5173\u77e9\u9635\uff08\u6240\u9009\u8303\u56f4\uff09",
     ja = "\u30d4\u30a2\u30bd\u30f3\u76f8\u95a2\u884c\u5217\uff08\u9078\u629e\u7bc4\u56f2\uff09",
     ar = "\u0645\u0635\u0641\u0648\u0641\u0629 \u0627\u0631\u062a\u0628\u0627\u0637 \u0628\u064a\u0631\u0633\u0648\u0646 (\u0627\u0644\u0646\u0637\u0627\u0642 \u0627\u0644\u0645\u062d\u062f\u062f)")
addx("heat_note",
     ne = "\u0928\u0940\u0932\u094b = \u0938\u0915\u093e\u0930\u093e\u0924\u094d\u092e\u0915 \u0938\u0939\u0938\u092e\u094d\u092c\u0928\u094d\u0927, \u0930\u093e\u0924\u094b = \u0928\u0915\u093e\u0930\u093e\u0924\u094d\u092e\u0915\u0964 \u0909\u092a\u0932\u092c\u094d\u0927 \u0921\u093e\u091f\u093e \u091c\u094b\u0921\u0940\u092c\u093e\u091f \u0917\u0923\u0928\u093e \u0917\u0930\u093f\u090f\u0915\u094b\u0964",
     zh = "\u84dd\u8272 = \u6b63\u76f8\u5173\uff0c\u7ea2\u8272 = \u8d1f\u76f8\u5173\u3002\u6309\u53ef\u7528\u6570\u636e\u5bf9\u8ba1\u7b97\u3002",
     ja = "\u9752 = \u6b63\u306e\u76f8\u95a2\u3001\u8d64 = \u8ca0\u306e\u76f8\u95a2\u3002\u5229\u7528\u53ef\u80fd\u306a\u30c7\u30fc\u30bf\u306e\u7d44\u304b\u3089\u7b97\u51fa\u3002",
     ar = "\u0627\u0644\u0623\u0632\u0631\u0642 = \u0627\u0631\u062a\u0628\u0627\u0637 \u0645\u0648\u062c\u0628\u060c \u0627\u0644\u0623\u062d\u0645\u0631 = \u0633\u0627\u0644\u0628. \u0645\u062d\u0633\u0648\u0628 \u0645\u0646 \u0623\u0632\u0648\u0627\u062c \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0627\u0644\u0645\u062a\u0627\u062d\u0629.")
addx("tbl_var",
     ne = "\u091a\u0930",
     zh = "\u53d8\u91cf",
     ja = "\u5909\u6570",
     ar = "\u0627\u0644\u0645\u062a\u063a\u064a\u0631")
addx("tbl_note",
     ne = "'-' = \u0921\u093e\u091f\u093e \u0909\u092a\u0932\u092c\u094d\u0927 \u091b\u0948\u0928\u0964",
     zh = "\u201c-\u201d = \u65e0\u6570\u636e\u3002",
     ja = "\u300c-\u300d= \u30c7\u30fc\u30bf\u306a\u3057\u3002",
     ar = "'-' = \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u063a\u064a\u0631 \u0645\u062a\u0648\u0641\u0631\u0629.")
addx("reg_title",
     ne = "\u0938\u0930\u0932 \u0930\u0947\u0916\u0940\u092f \u0930\u093f\u0917\u094d\u0930\u0947\u0938\u0928 \u0935\u093f\u0936\u094d\u0932\u0947\u0937\u0923  (Y = \u03b2\u2080 + \u03b2\u2081 X)",
     zh = "\u7b80\u5355\u7ebf\u6027\u56de\u5f52\u5206\u6790  (Y = \u03b2\u2080 + \u03b2\u2081 X)",
     ja = "\u5358\u56de\u5e30\u5206\u6790  (Y = \u03b2\u2080 + \u03b2\u2081 X)",
     ar = "\u062a\u062d\u0644\u064a\u0644 \u0627\u0644\u0627\u0646\u062d\u062f\u0627\u0631 \u0627\u0644\u062e\u0637\u064a \u0627\u0644\u0628\u0633\u064a\u0637  (Y = \u03b2\u2080 + \u03b2\u2081 X)")
addx("lbl_y",
     ne = "Y \u091a\u0930 (\u0906\u0936\u094d\u0930\u093f\u0924)",
     zh = "Y \u53d8\u91cf\uff08\u56e0\u53d8\u91cf\uff09",
     ja = "Y \u5909\u6570\uff08\u5f93\u5c5e\u5909\u6570\uff09",
     ar = "\u0627\u0644\u0645\u062a\u063a\u064a\u0631 Y (\u0627\u0644\u062a\u0627\u0628\u0639)")
addx("lbl_x",
     ne = "X \u091a\u0930 (\u0938\u094d\u0935\u0924\u0928\u094d\u0924\u094d\u0930)",
     zh = "X \u53d8\u91cf\uff08\u81ea\u53d8\u91cf\uff09",
     ja = "X \u5909\u6570\uff08\u72ec\u7acb\u5909\u6570\uff09",
     ar = "\u0627\u0644\u0645\u062a\u063a\u064a\u0631 X (\u0627\u0644\u0645\u0633\u062a\u0642\u0644)")
addx("lbl_ex2020",
     ne = "\u0968\u0966\u0968\u0966 \u0939\u091f\u093e\u0909\u0928\u0941\u0939\u094b\u0938\u094d (\u0915\u094b\u092d\u093f\u0921-\u0967\u096f \u0905\u0938\u093e\u092e\u093e\u0928\u094d\u092f\u0924\u093e)",
     zh = "\u6392\u9664 2020 \u5e74\uff08\u65b0\u51a0\u5f02\u5e38\uff09",
     ja = "2020 \u5e74\u3092\u9664\u5916\uff08\u30b3\u30ed\u30ca\u306b\u3088\u308b\u7570\u5e38\u5024\uff09",
     ar = "\u0627\u0633\u062a\u0628\u0639\u0627\u062f 2020 (\u0634\u0630\u0648\u0630 \u0643\u0648\u0641\u064a\u062f-19)")
addx("msg_same",
     ne = "X \u0930 Y \u091a\u0930 \u092b\u0930\u0915 \u0939\u0941\u0928\u0941\u092a\u0930\u094d\u091b\u0964 \u0915\u0943\u092a\u092f\u093e \u092b\u0930\u0915 \u091a\u0930 \u091b\u093e\u0928\u094d\u0928\u0941\u0939\u094b\u0938\u094d\u0964",
     zh = "X \u548c Y \u53d8\u91cf\u4e0d\u80fd\u76f8\u540c\uff0c\u8bf7\u9009\u62e9\u4e0d\u540c\u7684\u53d8\u91cf\u3002",
     ja = "X \u3068 Y \u306f\u7570\u306a\u308b\u5909\u6570\u306b\u3057\u3066\u304f\u3060\u3055\u3044\u3002",
     ar = "\u064a\u062c\u0628 \u0623\u0646 \u064a\u062e\u062a\u0644\u0641 \u0627\u0644\u0645\u062a\u063a\u064a\u0631\u0627\u0646 X \u0648Y. \u064a\u0631\u062c\u0649 \u0627\u062e\u062a\u064a\u0627\u0631 \u0645\u062a\u063a\u064a\u0631\u064a\u0646 \u0645\u062e\u062a\u0644\u0641\u064a\u0646.")
addx("msg_few",
     ne = "\u0921\u093e\u091f\u093e \u0905\u092a\u0930\u094d\u092f\u093e\u092a\u094d\u0924 (\u0915\u092e\u094d\u0924\u0940\u092e\u093e \u0969 \u0935\u0930\u094d\u0937)\u0964 \u0935\u0930\u094d\u0937\u0915\u094b \u0926\u093e\u092f\u0930\u093e \u092c\u0922\u093e\u0909\u0928\u0941\u0939\u094b\u0938\u094d \u0935\u093e \u091a\u0930 \u092c\u0926\u0932\u094d\u0928\u0941\u0939\u094b\u0938\u094d\u0964",
     zh = "\u6570\u636e\u4e0d\u8db3\uff08\u81f3\u5c11 3 \u5e74\uff09\u3002\u8bf7\u6269\u5927\u5e74\u4efd\u8303\u56f4\u6216\u66f4\u6362\u53d8\u91cf\u3002",
     ja = "\u30c7\u30fc\u30bf\u304c\u4e0d\u8db3\u3057\u3066\u3044\u307e\u3059\uff08\u6700\u4f4e 3 \u5e74\uff09\u3002\u5e74\u306e\u7bc4\u56f2\u3092\u5e83\u3052\u308b\u304b\u5909\u6570\u3092\u5909\u3048\u3066\u304f\u3060\u3055\u3044\u3002",
     ar = "\u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u063a\u064a\u0631 \u0643\u0627\u0641\u064a\u0629 (3 \u0633\u0646\u0648\u0627\u062a \u0639\u0644\u0649 \u0627\u0644\u0623\u0642\u0644). \u0648\u0633\u0651\u0639 \u0646\u0637\u0627\u0642 \u0627\u0644\u0633\u0646\u0648\u0627\u062a \u0623\u0648 \u063a\u064a\u0651\u0631 \u0627\u0644\u0645\u062a\u063a\u064a\u0631\u0627\u062a.")
addx("msg_const",
     ne = "\u091b\u093e\u0928\u093f\u090f\u0915\u094b \u0921\u093e\u091f\u093e\u092e\u093e \u090f\u0909\u091f\u093e \u091a\u0930 \u0938\u094d\u0925\u093f\u0930 \u091b, \u0924\u094d\u092f\u0938\u0948\u0932\u0947 \u0930\u093f\u0917\u094d\u0930\u0947\u0938\u0928 \u0917\u0923\u0928\u093e \u0917\u0930\u094d\u0928 \u0938\u0915\u093f\u0901\u0926\u0948\u0928\u0964",
     zh = "\u6240\u9009\u6570\u636e\u4e2d\u6709\u4e00\u4e2a\u53d8\u91cf\u4e3a\u5e38\u6570\uff0c\u65e0\u6cd5\u8ba1\u7b97\u56de\u5f52\u3002",
     ja = "\u9078\u629e\u30c7\u30fc\u30bf\u3067\u4e00\u65b9\u306e\u5909\u6570\u304c\u4e00\u5b9a\u306e\u305f\u3081\u3001\u56de\u5e30\u3092\u8a08\u7b97\u3067\u304d\u307e\u305b\u3093\u3002",
     ar = "\u0623\u062d\u062f \u0627\u0644\u0645\u062a\u063a\u064a\u0631\u064a\u0646 \u062b\u0627\u0628\u062a \u0641\u064a \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0627\u0644\u0645\u062d\u062f\u062f\u0629\u060c \u0644\u0630\u0627 \u0644\u0627 \u064a\u0645\u0643\u0646 \u062d\u0633\u0627\u0628 \u0627\u0644\u0627\u0646\u062d\u062f\u0627\u0631.")
addx("reg_ci",
     ne = "\u096f\u096b% \u0935\u093f\u0936\u094d\u0935\u093e\u0938 \u0905\u0928\u094d\u0924\u0930\u093e\u0932",
     zh = "95% \u7f6e\u4fe1\u533a\u95f4",
     ja = "95% \u4fe1\u983c\u533a\u9593",
     ar = "\u0641\u062a\u0631\u0629 \u062b\u0642\u0629 95%")
addx("reg_line",
     ne = "\u0930\u093f\u0917\u094d\u0930\u0947\u0938\u0928 \u0930\u0947\u0916\u093e",
     zh = "\u56de\u5f52\u7ebf",
     ja = "\u56de\u5e30\u76f4\u7dda",
     ar = "\u062e\u0637 \u0627\u0644\u0627\u0646\u062d\u062f\u0627\u0631")
addx("reg_pts",
     ne = "\u0935\u093e\u0930\u094d\u0937\u093f\u0915 \u0921\u093e\u091f\u093e",
     zh = "\u5e74\u5ea6\u6570\u636e",
     ja = "\u5e74\u6b21\u30c7\u30fc\u30bf",
     ar = "\u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0627\u0644\u0633\u0646\u0648\u064a\u0629")
addx("reg_year",
     ne = "\u0935\u0930\u094d\u0937",
     zh = "\u5e74\u4efd",
     ja = "\u5e74",
     ar = "\u0627\u0644\u0633\u0646\u0629")
addx("reg_resid",
     ne = "\u0905\u0935\u0936\u0947\u0937 \u092c\u0928\u093e\u092e \u0905\u0928\u0941\u092e\u093e\u0928\u093f\u0924 \u092e\u093e\u0928",
     zh = "\u6b8b\u5dee vs \u62df\u5408\u503c",
     ja = "\u6b8b\u5dee\u3068\u4e88\u6e2c\u5024",
     ar = "\u0627\u0644\u0628\u0648\u0627\u0642\u064a \u0645\u0642\u0627\u0628\u0644 \u0627\u0644\u0642\u064a\u0645 \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629")
addx("reg_fitted",
     ne = "\u0905\u0928\u0941\u092e\u093e\u0928\u093f\u0924",
     zh = "\u62df\u5408\u503c",
     ja = "\u4e88\u6e2c\u5024",
     ar = "\u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629")
addx("reg_resid1",
     ne = "\u0905\u0935\u0936\u0947\u0937",
     zh = "\u6b8b\u5dee",
     ja = "\u6b8b\u5dee",
     ar = "\u0627\u0644\u0628\u0648\u0627\u0642\u064a")
addx("m_cor",
     ne = "\u0938\u0939\u0938\u092e\u094d\u092c\u0928\u094d\u0927 (r)",
     zh = "\u76f8\u5173\u7cfb\u6570 (r)",
     ja = "\u76f8\u95a2\u4fc2\u6570 (r)",
     ar = "\u0627\u0644\u0627\u0631\u062a\u0628\u0627\u0637 (r)")
addx("m_n",
     ne = "n (\u0935\u0930\u094d\u0937)",
     zh = "n\uff08\u5e74\uff09",
     ja = "n\uff08\u5e74\uff09",
     ar = "n (\u0633\u0646\u0648\u0627\u062a)")
addx("m_p",
     ne = "\u092e\u094b\u0921\u0947\u0932 p-\u092e\u093e\u0928",
     zh = "\u6a21\u578b p \u503c",
     ja = "\u30e2\u30c7\u30eb\u306e p \u5024",
     ar = "\u0642\u064a\u0645\u0629 p \u0644\u0644\u0646\u0645\u0648\u0630\u062c")
addx("c_coef",
     ne = "\u0917\u0941\u0923\u093e\u0902\u0915",
     zh = "\u7cfb\u6570",
     ja = "\u4fc2\u6570",
     ar = "\u0627\u0644\u0645\u0639\u0627\u0645\u0644")
addx("c_est",
     ne = "\u0905\u0928\u0941\u092e\u093e\u0928",
     zh = "\u4f30\u8ba1\u503c",
     ja = "\u63a8\u5b9a\u5024",
     ar = "\u0627\u0644\u062a\u0642\u062f\u064a\u0631")
addx("c_se",
     ne = "\u092e\u093e\u0928\u0915 \u0924\u094d\u0930\u0941\u091f\u093f",
     zh = "\u6807\u51c6\u8bef",
     ja = "\u6a19\u6e96\u8aa4\u5dee",
     ar = "\u0627\u0644\u062e\u0637\u0623 \u0627\u0644\u0645\u0639\u064a\u0627\u0631\u064a")
addx("c_t",
     ne = "t",
     zh = "t",
     ja = "t",
     ar = "t")
addx("c_p",
     ne = "p-\u092e\u093e\u0928",
     zh = "p \u503c",
     ja = "p \u5024",
     ar = "\u0642\u064a\u0645\u0629 p")
addx("c_int",
     ne = "\u0905\u0928\u094d\u0924\u0903\u0916\u0923\u094d\u0921 (\u03b2\u2080)",
     zh = "\u622a\u8ddd (\u03b2\u2080)",
     ja = "\u5207\u7247 (\u03b2\u2080)",
     ar = "\u0627\u0644\u062b\u0627\u0628\u062a (\u03b2\u2080)")
addx("c_slope",
     ne = "\u0922\u0932\u093e\u0928 (\u03b2\u2081)",
     zh = "\u659c\u7387 (\u03b2\u2081)",
     ja = "\u50be\u304d (\u03b2\u2081)",
     ar = "\u0627\u0644\u0645\u064a\u0644 (\u03b2\u2081)")
addx("i_eq",
     ne = "\u0938\u092e\u0940\u0915\u0930\u0923: ",
     zh = "\u65b9\u7a0b\uff1a",
     ja = "\u5f0f\uff1a",
     ar = "\u0627\u0644\u0645\u0639\u0627\u062f\u0644\u0629: ")
addx("i_int",
     ne = "\u0935\u094d\u092f\u093e\u0916\u094d\u092f\u093e: ",
     zh = "\u89e3\u8bfb\uff1a",
     ja = "\u89e3\u91c8\uff1a",
     ar = "\u0627\u0644\u062a\u0641\u0633\u064a\u0631: ")
addx("i_effect",
     ne = "%s \u092e\u093e \u092a\u094d\u0930\u0924\u094d\u092f\u0947\u0915 \u0967 \u090f\u0915\u093e\u0907 \u0935\u0943\u0926\u094d\u0927\u093f\u092e\u093e, %s %s \u0939\u0941\u0928\u0947 \u0905\u0928\u0941\u092e\u093e\u0928 \u091b, %s \u090f\u0915\u093e\u0907\u0932\u0947 (%s \u0938\u092e\u094d\u092c\u0928\u094d\u0927)\u0964 ",
     zh = "%s \u6bcf\u589e\u52a0 1 \u4e2a\u5355\u4f4d\uff0c%s \u9884\u8ba1\u4f1a%s\uff0c\u5e45\u5ea6\u4e3a %s \u4e2a\u5355\u4f4d\uff08%s\u5173\u7cfb\uff09\u3002",
     ja = "%s \u304c 1 \u5358\u4f4d\u5897\u3048\u308b\u3054\u3068\u306b\u3001%s \u306f%s\u3068\u4e88\u6e2c\u3055\u308c\u3001\u305d\u306e\u5927\u304d\u3055\u306f %s \u5358\u4f4d\u3067\u3059\uff08%s\u306e\u95a2\u4fc2\uff09\u3002",
     ar = "\u0645\u0639 \u0643\u0644 \u0632\u064a\u0627\u062f\u0629 \u0628\u0645\u0642\u062f\u0627\u0631 \u0648\u062d\u062f\u0629 \u0648\u0627\u062d\u062f\u0629 \u0641\u064a %s\u060c \u064a\u064f\u062a\u0648\u0642\u0639 \u0623\u0646 %s %s \u0628\u0645\u0642\u062f\u0627\u0631 %s \u0648\u062d\u062f\u0629 (\u0639\u0644\u0627\u0642\u0629 %s). ")
addx("i_up",
     ne = "\u092c\u0922\u094d\u0928\u0947",
     zh = "\u4e0a\u5347",
     ja = "\u5897\u3048\u308b",
     ar = "\u064a\u0631\u062a\u0641\u0639")
addx("i_down",
     ne = "\u0918\u091f\u094d\u0928\u0947",
     zh = "\u4e0b\u964d",
     ja = "\u6e1b\u308b",
     ar = "\u064a\u0646\u062e\u0641\u0636")
addx("i_pos",
     ne = "\u0938\u0915\u093e\u0930\u093e\u0924\u094d\u092e\u0915",
     zh = "\u6b63",
     ja = "\u6b63",
     ar = "\u0645\u0648\u062c\u0628\u0629")
addx("i_neg",
     ne = "\u0928\u0915\u093e\u0930\u093e\u0924\u094d\u092e\u0915",
     zh = "\u8d1f",
     ja = "\u8ca0",
     ar = "\u0633\u0627\u0644\u0628\u0629")
addx("i_sig",
     ne = "Y \u092e\u093e X \u0915\u094b \u092a\u094d\u0930\u092d\u093e\u0935 \u096b%% \u0938\u094d\u0924\u0930\u092e\u093e %s \u091b (p = %s)\u0964 ",
     zh = "X \u5bf9 Y \u7684\u5f71\u54cd\u5728 5%% \u6c34\u5e73\u4e0a%s\uff08p = %s\uff09\u3002",
     ja = "X \u306e Y \u3078\u306e\u5f71\u97ff\u306f 5%% \u6c34\u6e96\u3067%s\uff08p = %s\uff09\u3002",
     ar = "\u062a\u0623\u062b\u064a\u0631 X \u0639\u0644\u0649 Y %s \u0639\u0646\u062f \u0645\u0633\u062a\u0648\u0649 5%% (p = %s). ")
addx("i_sigw",
     ne = "\u0924\u0925\u094d\u092f\u093e\u0919\u094d\u0915\u0940\u092f \u0930\u0942\u092a\u092e\u093e \u092e\u0939\u0924\u094d\u0924\u094d\u0935\u092a\u0942\u0930\u094d\u0923",
     zh = "\u5177\u6709\u7edf\u8ba1\u663e\u8457\u6027",
     ja = "\u7d71\u8a08\u7684\u306b\u6709\u610f\u3067\u3059",
     ar = "\u0630\u0648 \u062f\u0644\u0627\u0644\u0629 \u0625\u062d\u0635\u0627\u0626\u064a\u0629")
addx("i_nsigw",
     ne = "\u0924\u0925\u094d\u092f\u093e\u0919\u094d\u0915\u0940\u092f \u0930\u0942\u092a\u092e\u093e \u092e\u0939\u0924\u094d\u0924\u094d\u0935\u092a\u0942\u0930\u094d\u0923 \u091b\u0948\u0928",
     zh = "\u4e0d\u5177\u6709\u7edf\u8ba1\u663e\u8457\u6027",
     ja = "\u7d71\u8a08\u7684\u306b\u6709\u610f\u3067\u306f\u3042\u308a\u307e\u305b\u3093",
     ar = "\u0644\u064a\u0633 \u0630\u0627 \u062f\u0644\u0627\u0644\u0629 \u0625\u062d\u0635\u0627\u0626\u064a\u0629")
addx("i_r2",
     ne = "\u092e\u094b\u0921\u0947\u0932\u0932\u0947 %s%% \u092d\u093f\u0928\u094d\u0928\u0924\u093e\u0915\u094b \u0935\u094d\u092f\u093e\u0916\u094d\u092f\u093e \u0917\u0930\u094d\u091b (%s)\u0964",
     zh = "\u8be5\u6a21\u578b\u89e3\u91ca\u4e86 %s%% \u7684%s\u53d8\u5316\u3002",
     ja = "\u3053\u306e\u30e2\u30c7\u30eb\u306f %s%% \u306e%s\u306e\u5909\u52d5\u3092\u8aac\u660e\u3057\u307e\u3059\u3002",
     ar = "\u064a\u0641\u0633\u0651\u0631 \u0627\u0644\u0646\u0645\u0648\u0630\u062c %s%% \u0645\u0646 \u0627\u0644\u062a\u0628\u0627\u064a\u0646 \u0641\u064a %s.")
addx("i_note",
     ne = "\u091f\u093f\u092a\u094d\u092a\u0923\u0940: n = %s (\u0938\u093e\u0928\u094b \u0928\u092e\u0941\u0928\u093e), \u0924\u094d\u092f\u0938\u0948\u0932\u0947 \u0928\u0924\u093f\u091c\u093e \u0938\u0902\u0915\u0947\u0924 \u092e\u093e\u0924\u094d\u0930 \u0939\u094b\u0964 \u0938\u0939\u0938\u092e\u094d\u092c\u0928\u094d\u0927\u0932\u0947 \u0938\u0927\u0948\u0902 \u0915\u093e\u0930\u0923-\u092a\u0930\u093f\u0923\u093e\u092e \u091c\u0928\u093e\u0909\u0901\u0926\u0948\u0928\u0964",
     zh = "\u6ce8\u610f\uff1an = %s\uff08\u6837\u672c\u8f83\u5c0f\uff09\uff0c\u7ed3\u679c\u4ec5\u4f9b\u53c2\u8003\u3002\u76f8\u5173\u4e0d\u4e00\u5b9a\u610f\u5473\u7740\u56e0\u679c\u3002",
     ja = "\u6ce8\uff1an = %s\uff08\u5c0f\u6a19\u672c\uff09\u306e\u305f\u3081\u3001\u7d50\u679c\u306f\u53c2\u8003\u5024\u3067\u3059\u3002\u76f8\u95a2\u306f\u5fc5\u305a\u3057\u3082\u56e0\u679c\u95a2\u4fc2\u3092\u610f\u5473\u3057\u307e\u305b\u3093\u3002",
     ar = "\u0645\u0644\u0627\u062d\u0638\u0629: n = %s (\u0639\u064a\u0646\u0629 \u0635\u063a\u064a\u0631\u0629)\u060c \u0644\u0630\u0627 \u0627\u0644\u0646\u062a\u0627\u0626\u062c \u0625\u0631\u0634\u0627\u062f\u064a\u0629 \u0641\u0642\u0637. \u0627\u0644\u0627\u0631\u062a\u0628\u0627\u0637 \u0644\u0627 \u064a\u0639\u0646\u064a \u0628\u0627\u0644\u0636\u0631\u0648\u0631\u0629 \u0627\u0644\u0633\u0628\u0628\u064a\u0629.")
addx("biz_title",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0905\u092d\u093f\u092f\u093e\u0928 \u0921\u093e\u091f\u093e\u092c\u093e\u091f \u0935\u094d\u092f\u093e\u092a\u093e\u0930\u093f\u0915 \u0905\u0935\u0938\u0930",
     zh = "\u6765\u81ea\u73e0\u5cf0\u63a2\u9669\u6570\u636e\u7684\u5546\u4e1a\u673a\u4f1a",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u9060\u5f81\u30c7\u30fc\u30bf\u304b\u3089\u898b\u308b\u30d3\u30b8\u30cd\u30b9\u6a5f\u4f1a",
     ar = "\u0641\u0631\u0635 \u0627\u0644\u0623\u0639\u0645\u0627\u0644 \u0645\u0646 \u0628\u064a\u0627\u0646\u0627\u062a \u0628\u0639\u062b\u0627\u062a \u0625\u064a\u0641\u0631\u0633\u062a")
addx("biz_intro",
     ne = "\u092f\u094b \u092a\u0943\u0937\u094d\u0920\u0932\u0947 \u0921\u094d\u092f\u093e\u0938\u092c\u094b\u0930\u094d\u0921\u0915\u093e \u0905\u0902\u0915\u0932\u093e\u0908 \u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0915\u094d\u0937\u0947\u0924\u094d\u0930\u0915\u093e \u0935\u094d\u092f\u093e\u092a\u093e\u0930\u093f\u0915 \u0935\u093f\u091a\u093e\u0930\u092e\u093e \u092c\u0926\u0932\u094d\u091b: \u092a\u094d\u0930\u093f\u092e\u093f\u092f\u092e \u0905\u092d\u093f\u092f\u093e\u0928, \u0915\u094d\u0937\u0947\u0924\u094d\u0930\u0940\u092f \u092a\u0930\u094d\u092f\u091f\u0928, \u092b\u094b\u0939\u094b\u0930 \u0935\u094d\u092f\u0935\u0938\u094d\u0925\u093e\u092a\u0928\u0926\u0947\u0916\u093f \u091c\u0928\u0936\u0915\u094d\u0924\u093f \u0930 \u0938\u0941\u0930\u0915\u094d\u0937\u093e\u0938\u092e\u094d\u092e\u0964 \u092a\u094d\u0930\u0924\u094d\u092f\u0947\u0915 \u0915\u093e\u0930\u094d\u0921\u092e\u093e \u0921\u093e\u091f\u093e\u0938\u0947\u091f\u092c\u093e\u091f \u0938\u093f\u0927\u0948 \u0917\u0923\u0928\u093e \u0917\u0930\u093f\u090f\u0915\u094b \u0938\u0902\u0915\u0947\u0924 \u091b, \u0924\u094d\u092f\u0938\u0948\u0932\u0947 \u0921\u093e\u091f\u093e \u0905\u0926\u094d\u092f\u093e\u0935\u0927\u093f\u0915 \u0939\u0941\u0901\u0926\u093e \u092f\u094b \u092a\u0928\u093f \u092c\u0926\u0932\u093f\u0928\u094d\u091b\u0964",
     zh = "\u672c\u9875\u5c06\u4eea\u8868\u677f\u4e2d\u7684\u6570\u5b57\u8f6c\u5316\u4e3a\u73e0\u5cf0\u751f\u6001\u4e2d\u7684\u5546\u4e1a\u6784\u60f3\uff1a\u4ece\u9ad8\u7aef\u63a2\u9669\u3001\u533a\u57df\u65c5\u6e38\u3001\u5783\u573e\u7ba1\u7406\u5230\u4eba\u529b\u4e0e\u5b89\u5168\u3002\u6bcf\u5f20\u5361\u7247\u90fd\u663e\u793a\u76f4\u63a5\u7531\u6570\u636e\u96c6\u8ba1\u7b97\u7684\u6570\u636e\u4fe1\u53f7\uff0c\u6570\u636e\u66f4\u65b0\u65f6\u4f1a\u968f\u4e4b\u53d8\u5316\u3002",
     ja = "\u3053\u306e\u30da\u30fc\u30b8\u3067\u306f\u3001\u30c0\u30c3\u30b7\u30e5\u30dc\u30fc\u30c9\u306e\u6570\u5b57\u3092\u30a8\u30d9\u30ec\u30b9\u30c8\u5468\u8fba\u306e\u30d3\u30b8\u30cd\u30b9\u6848\u306b\u5909\u63db\u3057\u307e\u3059\u3002\u9ad8\u7d1a\u9060\u5f81\u3001\u5730\u57df\u89b3\u5149\u3001\u3054\u307f\u7ba1\u7406\u304b\u3089\u4eba\u6750\u3084\u5b89\u5168\u307e\u3067\u3002\u5404\u30ab\u30fc\u30c9\u306b\u306f\u30c7\u30fc\u30bf\u30bb\u30c3\u30c8\u304b\u3089\u76f4\u63a5\u8a08\u7b97\u3057\u305f\u30b7\u30b0\u30ca\u30eb\u304c\u8868\u793a\u3055\u308c\u3001\u30c7\u30fc\u30bf\u304c\u66f4\u65b0\u3055\u308c\u308b\u3068\u5909\u308f\u308a\u307e\u3059\u3002",
     ar = "\u062a\u062d\u0648\u0651\u0644 \u0647\u0630\u0647 \u0627\u0644\u0635\u0641\u062d\u0629 \u0623\u0631\u0642\u0627\u0645 \u0627\u0644\u0644\u0648\u062d\u0629 \u0625\u0644\u0649 \u0623\u0641\u0643\u0627\u0631 \u0623\u0639\u0645\u0627\u0644 \u0641\u064a \u0645\u0646\u0638\u0648\u0645\u0629 \u0625\u064a\u0641\u0631\u0633\u062a: \u0645\u0646 \u0627\u0644\u0628\u0639\u062b\u0627\u062a \u0627\u0644\u0641\u0627\u062e\u0631\u0629 \u0648\u0627\u0644\u0633\u064a\u0627\u062d\u0629 \u0627\u0644\u0625\u0642\u0644\u064a\u0645\u064a\u0629 \u0648\u0625\u062f\u0627\u0631\u0629 \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0625\u0644\u0649 \u0627\u0644\u0642\u0648\u0649 \u0627\u0644\u0639\u0627\u0645\u0644\u0629 \u0648\u0627\u0644\u0633\u0644\u0627\u0645\u0629. \u062a\u0639\u0631\u0636 \u0643\u0644 \u0628\u0637\u0627\u0642\u0629 \u0625\u0634\u0627\u0631\u0629 \u0645\u062d\u0633\u0648\u0628\u0629 \u0645\u0628\u0627\u0634\u0631\u0629 \u0645\u0646 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a\u060c \u0641\u062a\u062a\u063a\u064a\u0631 \u0639\u0646\u062f \u062a\u062d\u062f\u064a\u062b\u0647\u0627.")
addx("biz_scope",
     ne = "\u0926\u093e\u092f\u0930\u093e: \u0926\u0940\u0930\u094d\u0918\u0915\u093e\u0932\u0940\u0928 \u092a\u094d\u0930\u0935\u0943\u0924\u094d\u0924\u093f \u0926\u0947\u0916\u093f\u0928\u0947 \u0917\u0930\u0940 \u092f\u094b \u092a\u0943\u0937\u094d\u0920\u0932\u0947 \u0938\u0927\u0948\u0902 \u092a\u0942\u0930\u093e \u0921\u093e\u091f\u093e (%s\u2013%s) \u092a\u094d\u0930\u092f\u094b\u0917 \u0917\u0930\u094d\u091b, \u0924\u094d\u092f\u0938\u0948\u0932\u0947 \u0935\u0930\u094d\u0937 \u092b\u093f\u0932\u094d\u091f\u0930 \u0932\u093e\u0917\u0942 \u0939\u0941\u0901\u0926\u0948\u0928\u0964 KPI \u0932\u0947 \u0909\u092a\u0932\u092c\u094d\u0927 \u092a\u091b\u093f\u0932\u094d\u0932\u094b \u092e\u093e\u0928 \u0926\u0947\u0916\u093e\u0909\u0901\u091b\u0964 \u0938\u092c\u0948 \u0905\u0902\u0915 \u0938\u0902\u0915\u0947\u0924 \u092e\u093e\u0924\u094d\u0930 \u0939\u0941\u0928\u094d (\u0938\u093e\u0928\u094b n, \u0928\u0947\u092a\u093e\u0932 \u092a\u0915\u094d\u0937 \u092e\u093e\u0924\u094d\u0930) \u0930 \u0932\u0917\u093e\u0928\u0940 \u0938\u0932\u094d\u0932\u093e\u0939 \u0939\u094b\u0907\u0928\u0928\u094d\u0964",
     zh = "\u8303\u56f4\uff1a\u672c\u9875\u59cb\u7ec8\u4f7f\u7528\u5b8c\u6574\u6570\u636e\uff08%s\u2013%s\uff09\u4ee5\u5448\u73b0\u957f\u671f\u8d8b\u52bf\uff0c\u56e0\u6b64\u4e0d\u53d7\u5e74\u4efd\u7b5b\u9009\u5f71\u54cd\u3002KPI \u663e\u793a\u6700\u65b0\u53ef\u7528\u503c\u3002\u6240\u6709\u6570\u5b57\u4ec5\u4f9b\u53c2\u8003\uff08\u6837\u672c\u5c0f\uff0c\u4ec5\u5c3c\u6cca\u5c14\u4e00\u4fa7\uff09\uff0c\u4e0d\u6784\u6210\u6295\u8d44\u5efa\u8bae\u3002",
     ja = "\u5bfe\u8c61\u7bc4\u56f2\uff1a\u9577\u671f\u7684\u306a\u50be\u5411\u304c\u898b\u3048\u308b\u3088\u3046\u3001\u3053\u306e\u30da\u30fc\u30b8\u306f\u5e38\u306b\u5168\u30c7\u30fc\u30bf\uff08%s\u2013%s\uff09\u3092\u4f7f\u7528\u3059\u308b\u305f\u3081\u3001\u5e74\u30d5\u30a3\u30eb\u30bf\u30fc\u306f\u9069\u7528\u3055\u308c\u307e\u305b\u3093\u3002KPI \u306f\u6700\u65b0\u306e\u5024\u3092\u8868\u793a\u3057\u307e\u3059\u3002\u6570\u5b57\u306f\u3059\u3079\u3066\u53c2\u8003\u5024\uff08\u5c0f\u6a19\u672c\u30fb\u30cd\u30d1\u30fc\u30eb\u5074\u306e\u307f\uff09\u3067\u3001\u6295\u8cc7\u52a9\u8a00\u3067\u306f\u3042\u308a\u307e\u305b\u3093\u3002",
     ar = "\u0627\u0644\u0646\u0637\u0627\u0642: \u062a\u0633\u062a\u062e\u062f\u0645 \u0647\u0630\u0647 \u0627\u0644\u0635\u0641\u062d\u0629 \u062f\u0627\u0626\u0645\u064b\u0627 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0643\u0627\u0645\u0644\u0629 (%s\u2013%s) \u0644\u0625\u0638\u0647\u0627\u0631 \u0627\u0644\u0627\u062a\u062c\u0627\u0647\u0627\u062a \u0637\u0648\u064a\u0644\u0629 \u0627\u0644\u0645\u062f\u0649\u060c \u0644\u0630\u0627 \u0644\u0627 \u064a\u0646\u0637\u0628\u0642 \u0639\u0644\u064a\u0647\u0627 \u0645\u0631\u0634\u062d \u0627\u0644\u0633\u0646\u0648\u0627\u062a. \u062a\u0639\u0631\u0636 \u0627\u0644\u0645\u0624\u0634\u0631\u0627\u062a \u0623\u062d\u062f\u062b \u0642\u064a\u0645\u0629 \u0645\u062a\u0627\u062d\u0629. \u062c\u0645\u064a\u0639 \u0627\u0644\u0623\u0631\u0642\u0627\u0645 \u0625\u0631\u0634\u0627\u062f\u064a\u0629 (\u0639\u064a\u0646\u0629 \u0635\u063a\u064a\u0631\u0629\u060c \u0627\u0644\u062c\u0627\u0646\u0628 \u0627\u0644\u0646\u064a\u0628\u0627\u0644\u064a \u0641\u0642\u0637) \u0648\u0644\u064a\u0633\u062a \u0646\u0635\u064a\u062d\u0629 \u0627\u0633\u062a\u062b\u0645\u0627\u0631\u064a\u0629.")
addx("biz_k_market",
     ne = "\u0905\u0928\u0941\u092e\u093e\u0928\u093f\u0924 \u0905\u092d\u093f\u092f\u093e\u0928 \u092c\u091c\u093e\u0930 \u092e\u0942\u0932\u094d\u092f (\u092e\u093f. USD)",
     zh = "\u4f30\u8ba1\u63a2\u9669\u5e02\u573a\u4ef7\u503c\uff08\u767e\u4e07\u7f8e\u5143\uff09",
     ja = "\u9060\u5f81\u5e02\u5834\u898f\u6a21\u306e\u63a8\u5b9a\uff08\u767e\u4e07USD\uff09",
     ar = "\u0627\u0644\u0642\u064a\u0645\u0629 \u0627\u0644\u0633\u0648\u0642\u064a\u0629 \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629 \u0644\u0644\u0628\u0639\u062b\u0627\u062a (\u0645\u0644\u064a\u0648\u0646 \u062f\u0648\u0644\u0627\u0631)")
addx("biz_k_price",
     ne = "\u092a\u094d\u0930\u0924\u093f \u0917\u094d\u0930\u093e\u0939\u0915 \u0905\u092d\u093f\u092f\u093e\u0928 \u092e\u0942\u0932\u094d\u092f (USD)",
     zh = "\u6bcf\u4f4d\u5ba2\u6237\u63a2\u9669\u4ef7\u683c\uff08\u7f8e\u5143\uff09",
     ja = "\u9867\u5ba2 1 \u4eba\u3042\u305f\u308a\u306e\u9060\u5f81\u4fa1\u683c\uff08USD\uff09",
     ar = "\u0633\u0639\u0631 \u0627\u0644\u0628\u0639\u062b\u0629 \u0644\u0643\u0644 \u0639\u0645\u064a\u0644 (\u062f\u0648\u0644\u0627\u0631)")
addx("biz_k_waste",
     ne = "\u0909\u0920\u093e\u0907\u090f\u0915\u094b \u092b\u094b\u0939\u094b\u0930 (\u091f\u0928)",
     zh = "\u6e05\u8fd0\u5783\u573e\uff08\u5428\uff09",
     ja = "\u56de\u53ce\u3054\u307f\uff08\u30c8\u30f3\uff09",
     ar = "\u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u064f\u0632\u0627\u0644\u0629 (\u0637\u0646)")
addx("biz_k_ratio",
     ne = "\u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 : \u0917\u094d\u0930\u093e\u0939\u0915 \u0905\u0928\u0941\u092a\u093e\u0924",
     zh = "\u5458\u5de5 : \u5ba2\u6237\u6bd4",
     ja = "\u30b9\u30bf\u30c3\u30d5 : \u9867\u5ba2\u6bd4",
     ar = "\u0646\u0633\u0628\u0629 \u0627\u0644\u0637\u0627\u0642\u0645 : \u0627\u0644\u0639\u0645\u0644\u0627\u0621")
addx("biz_c1",
     ne = "\u0905\u0928\u0941\u092e\u093e\u0928\u093f\u0924 \u0905\u092d\u093f\u092f\u093e\u0928 \u092c\u091c\u093e\u0930 \u092e\u0942\u0932\u094d\u092f \u0930 \u092a\u094d\u0930\u0924\u093f \u0917\u094d\u0930\u093e\u0939\u0915 \u092e\u0942\u0932\u094d\u092f",
     zh = "\u4f30\u8ba1\u63a2\u9669\u5e02\u573a\u4ef7\u503c\u4e0e\u6bcf\u4f4d\u5ba2\u6237\u4ef7\u683c",
     ja = "\u9060\u5f81\u5e02\u5834\u898f\u6a21\u306e\u63a8\u5b9a\u3068\u9867\u5ba2 1 \u4eba\u3042\u305f\u308a\u4fa1\u683c",
     ar = "\u0627\u0644\u0642\u064a\u0645\u0629 \u0627\u0644\u0633\u0648\u0642\u064a\u0629 \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629 \u0648\u0633\u0639\u0631 \u0627\u0644\u0628\u0639\u062b\u0629 \u0644\u0643\u0644 \u0639\u0645\u064a\u0644")
addx("biz_c1_n",
     ne = "\u092c\u091c\u093e\u0930 \u092e\u0942\u0932\u094d\u092f = \u0935\u093f\u0926\u0947\u0936\u0940 \u0917\u094d\u0930\u093e\u0939\u0915 \u00d7 \u092a\u094d\u0930\u0924\u093f \u0917\u094d\u0930\u093e\u0939\u0915 \u0915\u0941\u0932 \u0905\u092d\u093f\u092f\u093e\u0928 \u0916\u0930\u094d\u091a (\u092e\u094b\u091f\u094b \u0905\u0928\u0941\u092e\u093e\u0928, \u0916\u0930\u094d\u091a \u092a\u094d\u0930\u0924\u093f \u0917\u094d\u0930\u093e\u0939\u0915 \u092e\u093e\u0928\u093f\u090f\u0915\u094b)\u0964 \u0916\u093e\u0932\u0940 = \u0916\u0930\u094d\u091a \u0909\u092a\u0932\u092c\u094d\u0927 \u091b\u0948\u0928 ('-')\u0964",
     zh = "\u5e02\u573a\u4ef7\u503c = \u5916\u56fd\u5ba2\u6237 \u00d7 \u6bcf\u4f4d\u5ba2\u6237\u63a2\u9669\u603b\u8d39\u7528\uff08\u7c97\u7565\u4f30\u8ba1\uff0c\u5047\u8bbe\u8d39\u7528\u6309\u5ba2\u6237\u8ba1\uff09\u3002\u7a7a\u7f3a = \u65e0\u8d39\u7528\u6570\u636e\uff08\u201c-\u201d\uff09\u3002",
     ja = "\u5e02\u5834\u898f\u6a21 = \u5916\u56fd\u4eba\u9867\u5ba2\u6570 \u00d7 \u9867\u5ba2 1 \u4eba\u3042\u305f\u308a\u306e\u9060\u5f81\u7dcf\u8cbb\u7528\uff08\u8cbb\u7528\u304c\u9867\u5ba2\u5358\u4f4d\u3068\u4eee\u5b9a\u3057\u305f\u6982\u7b97\uff09\u3002\u7a7a\u767d = \u8cbb\u7528\u30c7\u30fc\u30bf\u306a\u3057\uff08\u300c-\u300d\uff09\u3002",
     ar = "\u0627\u0644\u0642\u064a\u0645\u0629 \u0627\u0644\u0633\u0648\u0642\u064a\u0629 = \u0627\u0644\u0639\u0645\u0644\u0627\u0621 \u0627\u0644\u0623\u062c\u0627\u0646\u0628 \u00d7 \u0625\u062c\u0645\u0627\u0644\u064a \u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u0628\u0639\u062b\u0629 \u0644\u0643\u0644 \u0639\u0645\u064a\u0644 (\u062a\u0642\u062f\u064a\u0631 \u062a\u0642\u0631\u064a\u0628\u064a \u0628\u0627\u0641\u062a\u0631\u0627\u0636 \u0623\u0646 \u0627\u0644\u062a\u0643\u0644\u0641\u0629 \u0644\u0643\u0644 \u0639\u0645\u064a\u0644). \u0627\u0644\u0641\u062c\u0648\u0627\u062a = \u0644\u0627 \u062a\u062a\u0648\u0641\u0631 \u0627\u0644\u062a\u0643\u0644\u0641\u0629 ('-').")
addx("biz_c2",
     ne = "\u092e\u0942\u0932\u094d\u092f \u0938\u0902\u0930\u091a\u0928\u093e: \u0905\u0928\u0941\u092e\u0924\u093f \u0936\u0941\u0932\u094d\u0915 \u092c\u0928\u093e\u092e \u0938\u0947\u0935\u093e \u0916\u0930\u094d\u091a (USD)",
     zh = "\u4ef7\u683c\u7ed3\u6784\uff1a\u8bb8\u53ef\u8bc1\u8d39 vs \u670d\u52a1\u8d39\u7528\uff08\u7f8e\u5143\uff09",
     ja = "\u4fa1\u683c\u69cb\u6210\uff1a\u8a31\u53ef\u6599\u3068\u30b5\u30fc\u30d3\u30b9\u8cbb\u7528\uff08USD\uff09",
     ar = "\u0647\u064a\u0643\u0644 \u0627\u0644\u0633\u0639\u0631: \u0631\u0633\u0648\u0645 \u0627\u0644\u062a\u0635\u0631\u064a\u062d \u0645\u0642\u0627\u0628\u0644 \u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u062e\u062f\u0645\u0629 (\u062f\u0648\u0644\u0627\u0631)")
addx("biz_c2_n",
     ne = "\u0905\u0928\u0941\u092e\u0924\u093f \u0936\u0941\u0932\u094d\u0915 \u092a\u0942\u0930\u093e \u0921\u093e\u091f\u093e\u092e\u093e \u0938\u094d\u0925\u093f\u0930 \u091b, \u0924\u094d\u092f\u0938\u0948\u0932\u0947 \u092a\u094d\u092f\u093e\u0915\u0947\u091c \u092e\u0942\u0932\u094d\u092f\u0915\u094b \u0935\u0943\u0926\u094d\u0927\u093f \u0938\u0947\u0935\u093e \u092d\u093e\u0917\u092e\u093e \u092a\u0930\u094d\u091b, \u091c\u0939\u093e\u0901 \u0938\u091e\u094d\u091a\u093e\u0932\u0915\u0932\u0947 \u092e\u0942\u0932\u094d\u092f \u0925\u092a\u094d\u0928 \u0938\u0915\u094d\u091b\u0928\u094d\u0964",
     zh = "\u8bb8\u53ef\u8bc1\u8d39\u5728\u6574\u4e2a\u6570\u636e\u4e2d\u4fdd\u6301\u4e0d\u53d8\uff0c\u56e0\u6b64\u5957\u9910\u6da8\u4ef7\u90fd\u843d\u5728\u670d\u52a1\u90e8\u5206\uff0c\u8fd9\u6b63\u662f\u8fd0\u8425\u5546\u53ef\u4ee5\u589e\u52a0\u4ef7\u503c\u4e4b\u5904\u3002",
     ja = "\u8a31\u53ef\u6599\u306f\u30c7\u30fc\u30bf\u5168\u4f53\u3067\u4e00\u5b9a\u306e\u305f\u3081\u3001\u30d1\u30c3\u30b1\u30fc\u30b8\u4fa1\u683c\u306e\u4e0a\u6607\u306f\u30b5\u30fc\u30d3\u30b9\u90e8\u5206\u306b\u751f\u3058\u307e\u3059\u3002\u3053\u3053\u304c\u904b\u55b6\u4f1a\u793e\u304c\u4ed8\u52a0\u4fa1\u5024\u3092\u751f\u307f\u51fa\u305b\u308b\u9818\u57df\u3067\u3059\u3002",
     ar = "\u0631\u0633\u0648\u0645 \u0627\u0644\u062a\u0635\u0631\u064a\u062d \u062b\u0627\u0628\u062a\u0629 \u0641\u064a \u062c\u0645\u064a\u0639 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a\u060c \u0644\u0630\u0627 \u062a\u0642\u0639 \u0632\u064a\u0627\u062f\u0627\u062a \u0633\u0639\u0631 \u0627\u0644\u0628\u0627\u0642\u0629 \u0639\u0644\u0649 \u0645\u0643\u0648\u0651\u0646 \u0627\u0644\u062e\u062f\u0645\u0629\u060c \u0648\u0647\u0648 \u0627\u0644\u0645\u062c\u0627\u0644 \u0627\u0644\u0630\u064a \u064a\u0645\u0643\u0646 \u0644\u0644\u0645\u0634\u063a\u0651\u0644\u064a\u0646 \u0625\u0636\u0627\u0641\u0629 \u0642\u064a\u0645\u0629 \u0641\u064a\u0647.")
addx("biz_c3",
     ne = "\u0938\u0939\u092f\u094b\u0917\u0940 \u091c\u0928\u0936\u0915\u094d\u0924\u093f\u0915\u094b \u092e\u093e\u0917: \u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940, \u0917\u094d\u0930\u093e\u0939\u0915 \u0930 \u0905\u0928\u0941\u092a\u093e\u0924",
     zh = "\u540e\u52e4\u4eba\u529b\u9700\u6c42\uff1a\u5458\u5de5\u3001\u5ba2\u6237\u4e0e\u6bd4\u4f8b",
     ja = "\u30b5\u30dd\u30fc\u30c8\u4eba\u6750\u306e\u9700\u8981\uff1a\u30b9\u30bf\u30c3\u30d5\u3001\u9867\u5ba2\u3001\u6bd4\u7387",
     ar = "\u0627\u0644\u0637\u0644\u0628 \u0639\u0644\u0649 \u0637\u0627\u0642\u0645 \u0627\u0644\u062f\u0639\u0645: \u0627\u0644\u0637\u0627\u0642\u0645 \u0648\u0627\u0644\u0639\u0645\u0644\u0627\u0621 \u0648\u0627\u0644\u0646\u0633\u0628\u0629")
addx("biz_c4",
     ne = "\u0909\u0920\u093e\u0907\u090f\u0915\u094b \u092b\u094b\u0939\u094b\u0930 \u0930 \u0936\u0947\u0930\u094d\u092a\u093e \u092d\u0930\u093f\u092f\u093e\u0915\u094b \u0906\u092e\u094d\u0926\u093e\u0928\u0940",
     zh = "\u6e05\u8fd0\u5783\u573e\u4e0e\u590f\u5c14\u5df4\u80cc\u592b\u6536\u5165",
     ja = "\u56de\u53ce\u3054\u307f\u3068\u30b7\u30a7\u30eb\u30d1\u30fb\u30dd\u30fc\u30bf\u30fc\u306e\u53ce\u5165",
     ar = "\u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u064f\u0632\u0627\u0644\u0629 \u0648\u062f\u062e\u0644 \u062d\u0645\u0651\u0627\u0644\u064a \u0627\u0644\u0634\u064a\u0631\u0628\u0627")
addx("sr_value",
     ne = "\u0905\u0928\u0941\u092e\u093e\u0928\u093f\u0924 \u092c\u091c\u093e\u0930 \u092e\u0942\u0932\u094d\u092f (\u092e\u093f. USD)",
     zh = "\u4f30\u8ba1\u5e02\u573a\u4ef7\u503c\uff08\u767e\u4e07\u7f8e\u5143\uff09",
     ja = "\u5e02\u5834\u898f\u6a21\u306e\u63a8\u5b9a\uff08\u767e\u4e07USD\uff09",
     ar = "\u0627\u0644\u0642\u064a\u0645\u0629 \u0627\u0644\u0633\u0648\u0642\u064a\u0629 \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629 (\u0645\u0644\u064a\u0648\u0646 \u062f\u0648\u0644\u0627\u0631)")
addx("sr_permit",
     ne = "\u0905\u0928\u0941\u092e\u0924\u093f \u0936\u0941\u0932\u094d\u0915",
     zh = "\u8bb8\u53ef\u8bc1\u8d39",
     ja = "\u8a31\u53ef\u6599",
     ar = "\u0631\u0633\u0648\u0645 \u0627\u0644\u062a\u0635\u0631\u064a\u062d")
addx("sr_service",
     ne = "\u0938\u0947\u0935\u093e \u0916\u0930\u094d\u091a (\u0905\u0928\u0941\u092e\u0924\u093f \u092c\u093e\u0939\u0947\u0915)",
     zh = "\u670d\u52a1\u8d39\u7528\uff08\u4e0d\u542b\u8bb8\u53ef\u8bc1\uff09",
     ja = "\u30b5\u30fc\u30d3\u30b9\u8cbb\u7528\uff08\u8a31\u53ef\u6599\u9664\u304f\uff09",
     ar = "\u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u062e\u062f\u0645\u0629 (\u062f\u0648\u0646 \u0627\u0644\u062a\u0635\u0631\u064a\u062d)")
addx("sr_share",
     ne = "\u0938\u0947\u0935\u093e\u0915\u094b \u0939\u093f\u0938\u094d\u0938\u093e (%)",
     zh = "\u670d\u52a1\u5360\u6bd4\uff08%\uff09",
     ja = "\u30b5\u30fc\u30d3\u30b9\u306e\u5272\u5408\uff08%\uff09",
     ar = "\u062d\u0635\u0629 \u0627\u0644\u062e\u062f\u0645\u0629 (%)")
addx("sr_ratio",
     ne = "\u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 : \u0917\u094d\u0930\u093e\u0939\u0915 \u0905\u0928\u0941\u092a\u093e\u0924",
     zh = "\u5458\u5de5 : \u5ba2\u6237\u6bd4",
     ja = "\u30b9\u30bf\u30c3\u30d5 : \u9867\u5ba2\u6bd4",
     ar = "\u0646\u0633\u0628\u0629 \u0627\u0644\u0637\u0627\u0642\u0645 : \u0627\u0644\u0639\u0645\u0644\u0627\u0621")
addx("opp_h",
     ne = "\u0935\u094d\u092f\u093e\u092a\u093e\u0930\u093f\u0915 \u0905\u0935\u0938\u0930\u0915\u094b \u0928\u0915\u094d\u0938\u093e",
     zh = "\u5546\u4e1a\u673a\u4f1a\u5730\u56fe",
     ja = "\u30d3\u30b8\u30cd\u30b9\u6a5f\u4f1a\u30de\u30c3\u30d7",
     ar = "\u062e\u0631\u064a\u0637\u0629 \u0641\u0631\u0635 \u0627\u0644\u0623\u0639\u0645\u0627\u0644")
addx("opp_note",
     ne = "\u0938\u092e\u094d\u092d\u093e\u0935\u0928\u093e \u0930 \u091c\u094b\u0916\u093f\u092e\u0915\u094b \u0938\u094d\u0924\u0930 \u092e\u093e\u0925\u093f\u0915\u093e \u0921\u093e\u091f\u093e \u0938\u0902\u0915\u0947\u0924\u092e\u093e \u0906\u0927\u093e\u0930\u093f\u0924 \u0917\u0941\u0923\u093e\u0924\u094d\u092e\u0915 \u092e\u0942\u0932\u094d\u092f\u093e\u0919\u094d\u0915\u0928 \u0939\u094b, \u092e\u094b\u0921\u0947\u0932\u0915\u094b \u0928\u0924\u093f\u091c\u093e \u0939\u094b\u0907\u0928\u0964",
     zh = "\u6f5c\u529b\u4e0e\u98ce\u9669\u7b49\u7ea7\u662f\u57fa\u4e8e\u4e0a\u8ff0\u6570\u636e\u4fe1\u53f7\u7684\u5b9a\u6027\u5224\u65ad\uff0c\u5e76\u975e\u6a21\u578b\u8f93\u51fa\u3002",
     ja = "\u53ef\u80fd\u6027\u3068\u30ea\u30b9\u30af\u306e\u30ec\u30d9\u30eb\u306f\u3001\u4e0a\u8a18\u306e\u30c7\u30fc\u30bf\u30b7\u30b0\u30ca\u30eb\u306b\u57fa\u3065\u304f\u5b9a\u6027\u7684\u306a\u5224\u65ad\u3067\u3042\u308a\u3001\u30e2\u30c7\u30eb\u306e\u51fa\u529b\u3067\u306f\u3042\u308a\u307e\u305b\u3093\u3002",
     ar = "\u0645\u0633\u062a\u0648\u064a\u0627\u062a \u0627\u0644\u0625\u0645\u0643\u0627\u0646\u0627\u062a \u0648\u0627\u0644\u0645\u062e\u0627\u0637\u0631 \u062a\u0642\u064a\u064a\u0645\u0627\u062a \u0646\u0648\u0639\u064a\u0629 \u0645\u0628\u0646\u064a\u0629 \u0639\u0644\u0649 \u0625\u0634\u0627\u0631\u0627\u062a \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0623\u0639\u0644\u0627\u0647\u060c \u0648\u0644\u064a\u0633\u062a \u0645\u062e\u0631\u062c\u0627\u062a \u0646\u0645\u0648\u0630\u062c.")
addx("opp_sig",
     ne = "\u0921\u093e\u091f\u093e \u0938\u0902\u0915\u0947\u0924:",
     zh = "\u6570\u636e\u4fe1\u53f7\uff1a",
     ja = "\u30c7\u30fc\u30bf\u30b7\u30b0\u30ca\u30eb\uff1a",
     ar = "\u0625\u0634\u0627\u0631\u0629 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a:")
addx("opp_idea",
     ne = "\u0905\u0935\u0938\u0930:",
     zh = "\u673a\u4f1a\uff1a",
     ja = "\u6a5f\u4f1a\uff1a",
     ar = "\u0627\u0644\u0641\u0631\u0635\u0629:")
addx("opp_target",
     ne = "\u0932\u0915\u094d\u0937\u093f\u0924 \u092c\u091c\u093e\u0930:",
     zh = "\u76ee\u6807\u5e02\u573a\uff1a",
     ja = "\u30bf\u30fc\u30b2\u30c3\u30c8\u5e02\u5834\uff1a",
     ar = "\u0627\u0644\u0633\u0648\u0642 \u0627\u0644\u0645\u0633\u062a\u0647\u062f\u0641\u0629:")
addx("opp_pot",
     ne = "\u0938\u092e\u094d\u092d\u093e\u0935\u0928\u093e",
     zh = "\u6f5c\u529b",
     ja = "\u53ef\u80fd\u6027",
     ar = "\u0627\u0644\u0625\u0645\u0643\u0627\u0646\u0627\u062a")
addx("opp_risk",
     ne = "\u091c\u094b\u0916\u093f\u092e",
     zh = "\u98ce\u9669",
     ja = "\u30ea\u30b9\u30af",
     ar = "\u0627\u0644\u0645\u062e\u0627\u0637\u0631")
addx("lvl_high",
     ne = "\u0909\u091a\u094d\u091a",
     zh = "\u9ad8",
     ja = "\u9ad8",
     ar = "\u0645\u0631\u062a\u0641\u0639\u0629")
addx("lvl_mid",
     ne = "\u092e\u0927\u094d\u092f\u092e",
     zh = "\u4e2d",
     ja = "\u4e2d",
     ar = "\u0645\u062a\u0648\u0633\u0637\u0629")
addx("lvl_low",
     ne = "\u0928\u094d\u092f\u0942\u0928",
     zh = "\u4f4e",
     ja = "\u4f4e",
     ar = "\u0645\u0646\u062e\u0641\u0636\u0629")
addx("oa_t",
     ne = "\u092a\u094d\u0930\u093f\u092e\u093f\u092f\u092e \u0905\u092d\u093f\u092f\u093e\u0928 \u0930 \u092a\u0942\u0930\u094d\u0923 \u0938\u0947\u0935\u093e \u092a\u094d\u092f\u093e\u0915\u0947\u091c",
     zh = "\u9ad8\u7aef\u63a2\u9669\u4e0e\u5168\u5305\u670d\u52a1\u5957\u9910",
     ja = "\u9ad8\u7d1a\u9060\u5f81\u3068\u30d5\u30eb\u30b5\u30fc\u30d3\u30b9\u30d1\u30c3\u30b1\u30fc\u30b8",
     ar = "\u0628\u0639\u062b\u0627\u062a \u0641\u0627\u062e\u0631\u0629 \u0648\u0628\u0627\u0642\u0627\u062a \u062e\u062f\u0645\u0629 \u0643\u0627\u0645\u0644\u0629")
addx("oa_i",
     ne = "\u0938\u0941\u0930\u0915\u094d\u0937\u093e \u0930 \u0938\u0941\u0935\u093f\u0927\u093e\u0915\u093e \u0932\u093e\u0917\u093f \u092c\u0922\u0940 \u0924\u093f\u0930\u094d\u0928 \u0907\u091a\u094d\u091b\u0941\u0915 \u0917\u094d\u0930\u093e\u0939\u0915\u0915\u093e \u0932\u093e\u0917\u093f \u092a\u0942\u0930\u094d\u0923 \u0938\u0939\u092f\u094b\u0917 \u092a\u094d\u092f\u093e\u0915\u0947\u091c (\u0905\u0915\u094d\u0938\u093f\u091c\u0928, \u0928\u093f\u091c\u0940 \u0936\u093f\u0935\u093f\u0930, \u091a\u093f\u0915\u093f\u0924\u094d\u0938\u093e \u0938\u0939\u092f\u094b\u0917, \u0915\u0928\u094d\u0938\u093f\u092f\u0930\u094d\u091c)\u0964",
     zh = "\u4e3a\u613f\u610f\u4e3a\u5b89\u5168\u4e0e\u8212\u9002\u591a\u4ed8\u8d39\u7684\u5ba2\u6237\u63d0\u4f9b\u5168\u7a0b\u652f\u6301\u5957\u9910\uff08\u6c27\u6c14\u3001\u79c1\u4eba\u8425\u5730\u3001\u533b\u7597\u652f\u6301\u3001\u793c\u5bbe\u670d\u52a1\uff09\u3002",
     ja = "\u5b89\u5168\u3068\u5feb\u9069\u3055\u306e\u305f\u3081\u306b\u591a\u304f\u652f\u6255\u3046\u9867\u5ba2\u5411\u3051\u306e\u30d5\u30eb\u30b5\u30dd\u30fc\u30c8\u30d1\u30c3\u30b1\u30fc\u30b8\uff08\u9178\u7d20\u3001\u5c02\u7528\u30ad\u30e3\u30f3\u30d7\u3001\u533b\u7642\u652f\u63f4\u3001\u30b3\u30f3\u30b7\u30a7\u30eb\u30b8\u30e5\uff09\u3002",
     ar = "\u0628\u0627\u0642\u0627\u062a \u062f\u0639\u0645 \u0643\u0627\u0645\u0644\u0629 (\u0623\u0643\u0633\u062c\u064a\u0646\u060c \u0645\u062e\u064a\u0645\u0627\u062a \u062e\u0627\u0635\u0629\u060c \u062f\u0639\u0645 \u0637\u0628\u064a\u060c \u062e\u062f\u0645\u0629 \u0643\u0648\u0646\u0633\u064a\u0631\u062c) \u0644\u0644\u0639\u0645\u0644\u0627\u0621 \u0627\u0644\u0645\u0633\u062a\u0639\u062f\u064a\u0646 \u0644\u062f\u0641\u0639 \u0627\u0644\u0645\u0632\u064a\u062f \u0645\u0642\u0627\u0628\u0644 \u0627\u0644\u0633\u0644\u0627\u0645\u0629 \u0648\u0627\u0644\u0631\u0627\u062d\u0629.")
addx("oa_g",
     ne = "\u0909\u091a\u094d\u091a \u0906\u092f \u092d\u090f\u0915\u093e \u0906\u0930\u094b\u0939\u0940, \u0928\u093f\u091c\u0940 \u0930 \u0915\u0930\u094d\u092a\u094b\u0930\u0947\u091f \u0905\u092d\u093f\u092f\u093e\u0928\u0964",
     zh = "\u9ad8\u6536\u5165\u767b\u5c71\u8005\u3001\u79c1\u4eba\u53ca\u4f01\u4e1a\u63a2\u9669\u3002",
     ja = "\u9ad8\u6240\u5f97\u306e\u767b\u5c71\u8005\u3001\u30d7\u30e9\u30a4\u30d9\u30fc\u30c8\u30fb\u4f01\u696d\u9060\u5f81\u3002",
     ar = "\u0627\u0644\u0645\u062a\u0633\u0644\u0642\u0648\u0646 \u0630\u0648\u0648 \u0627\u0644\u062f\u062e\u0644 \u0627\u0644\u0645\u0631\u062a\u0641\u0639 \u0648\u0627\u0644\u0628\u0639\u062b\u0627\u062a \u0627\u0644\u062e\u0627\u0635\u0629 \u0648\u0627\u0644\u0645\u0624\u0633\u0633\u064a\u0629.")
addx("ob_t",
     ne = "\u0915\u094d\u0937\u0947\u0924\u094d\u0930\u0940\u092f \u092a\u0930\u094d\u092f\u091f\u0928 \u0930 \u0935\u0948\u0915\u0932\u094d\u092a\u093f\u0915 \u091f\u094d\u0930\u0947\u0915",
     zh = "\u533a\u57df\u65c5\u6e38\u4e0e\u66ff\u4ee3\u5f92\u6b65\u7ebf\u8def",
     ja = "\u5730\u57df\u89b3\u5149\u3068\u4ee3\u66ff\u30c8\u30ec\u30c3\u30ad\u30f3\u30b0",
     ar = "\u0627\u0644\u0633\u064a\u0627\u062d\u0629 \u0627\u0644\u0625\u0642\u0644\u064a\u0645\u064a\u0629 \u0648\u0645\u0633\u0627\u0631\u0627\u062a \u0628\u062f\u064a\u0644\u0629")
addx("ob_i",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0915\u094d\u0937\u0947\u0924\u094d\u0930\u0915\u093e \u091f\u094d\u0930\u0947\u0915\u093f\u0919 \u092a\u094d\u092f\u093e\u0915\u0947\u091c, \u092c\u093e\u0938 (\u091f\u093f\u0939\u093e\u0909\u0938/\u0939\u094b\u092e\u0938\u094d\u091f\u0947), \u0936\u0947\u0930\u094d\u092a\u093e \u0938\u093e\u0902\u0938\u094d\u0915\u0943\u0924\u093f\u0915 \u0905\u0928\u0941\u092d\u0935, \u0930 \u0936\u093f\u0916\u0930 \u0928\u092a\u0941\u0917\u0947\u0915\u093e \u0906\u0930\u094b\u0939\u0940\u0915\u093e \u0932\u093e\u0917\u093f \u0935\u0948\u0915\u0932\u094d\u092a\u093f\u0915 \u0909\u0924\u094d\u092a\u093e\u0926\u0928\u0964",
     zh = "\u73e0\u5cf0\u5730\u533a\u5f92\u6b65\u5957\u9910\u3001\u4f4f\u5bbf\uff08\u8336\u9986/\u6c11\u5bbf\uff09\u3001\u590f\u5c14\u5df4\u6587\u5316\u4f53\u9a8c\uff0c\u4ee5\u53ca\u4e3a\u672a\u80fd\u767b\u9876\u8005\u63d0\u4f9b\u7684\u66ff\u4ee3\u4ea7\u54c1\u3002",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u5730\u57df\u306e\u30c8\u30ec\u30c3\u30ad\u30f3\u30b0\u30d1\u30c3\u30b1\u30fc\u30b8\u3001\u5bbf\u6cca\uff08\u30c6\u30a3\u30fc\u30cf\u30a6\u30b9/\u30db\u30fc\u30e0\u30b9\u30c6\u30a4\uff09\u3001\u30b7\u30a7\u30eb\u30d1\u6587\u5316\u4f53\u9a13\u3001\u767b\u9802\u3067\u304d\u306a\u304b\u3063\u305f\u767b\u5c71\u8005\u5411\u3051\u306e\u4ee3\u66ff\u5546\u54c1\u3002",
     ar = "\u0628\u0627\u0642\u0627\u062a \u0631\u062d\u0644\u0627\u062a \u0645\u0634\u064a \u0641\u064a \u0645\u0646\u0637\u0642\u0629 \u0625\u064a\u0641\u0631\u0633\u062a\u060c \u0648\u0625\u0642\u0627\u0645\u0629 (\u0628\u064a\u0648\u062a \u0627\u0644\u0634\u0627\u064a/\u0627\u0644\u0625\u0642\u0627\u0645\u0629 \u0627\u0644\u0645\u0646\u0632\u0644\u064a\u0629)\u060c \u0648\u062a\u062c\u0627\u0631\u0628 \u062b\u0642\u0627\u0641\u064a\u0629 \u0645\u0639 \u0627\u0644\u0634\u064a\u0631\u0628\u0627\u060c \u0648\u0645\u0646\u062a\u062c\u0627\u062a \u0628\u062f\u064a\u0644\u0629 \u0644\u0645\u0646 \u0644\u0645 \u064a\u0628\u0644\u063a\u0648\u0627 \u0627\u0644\u0642\u0645\u0629.")
addx("ob_g",
     ne = "\u0938\u093e\u0939\u0938\u093f\u0915 \u092a\u0930\u094d\u092f\u091f\u0915, \u0936\u093f\u0916\u0930 \u0928\u092a\u0941\u0917\u0947\u0915\u093e \u0906\u0930\u094b\u0939\u0940, \u092a\u0930\u093f\u0935\u093e\u0930 \u0930 \u0938\u093e\u0902\u0938\u094d\u0915\u0943\u0924\u093f\u0915 \u092f\u093e\u0924\u094d\u0930\u0940\u0964",
     zh = "\u63a2\u9669\u6e38\u5ba2\u3001\u672a\u767b\u9876\u7684\u767b\u5c71\u8005\u3001\u5bb6\u5ead\u53ca\u6587\u5316\u65c5\u884c\u8005\u3002",
     ja = "\u5192\u967a\u65c5\u884c\u8005\u3001\u767b\u9802\u3067\u304d\u306a\u304b\u3063\u305f\u767b\u5c71\u8005\u3001\u5bb6\u65cf\u9023\u308c\u3001\u6587\u5316\u65c5\u884c\u8005\u3002",
     ar = "\u0633\u064a\u0627\u062d \u0627\u0644\u0645\u063a\u0627\u0645\u0631\u0627\u062a \u0648\u0627\u0644\u0645\u062a\u0633\u0644\u0642\u0648\u0646 \u0627\u0644\u0630\u064a\u0646 \u0644\u0645 \u064a\u0628\u0644\u063a\u0648\u0627 \u0627\u0644\u0642\u0645\u0629 \u0648\u0627\u0644\u0639\u0627\u0626\u0644\u0627\u062a \u0648\u0627\u0644\u0645\u0633\u0627\u0641\u0631\u0648\u0646 \u0627\u0644\u062b\u0642\u0627\u0641\u064a\u0648\u0646.")
addx("oc_t",
     ne = "\u092b\u094b\u0939\u094b\u0930 \u0935\u094d\u092f\u0935\u0938\u094d\u0925\u093e\u092a\u0928 \u0930 \u091a\u0915\u094d\u0930\u0940\u092f \u0905\u0930\u094d\u0925\u0924\u0928\u094d\u0924\u094d\u0930",
     zh = "\u5783\u573e\u7ba1\u7406\u4e0e\u5faa\u73af\u7ecf\u6d4e",
     ja = "\u3054\u307f\u7ba1\u7406\u3068\u5faa\u74b0\u578b\u7d4c\u6e08",
     ar = "\u0625\u062f\u0627\u0631\u0629 \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0648\u0627\u0644\u0627\u0642\u062a\u0635\u0627\u062f \u0627\u0644\u062f\u0627\u0626\u0631\u064a")
addx("oc_i",
     ne = "\u092b\u094b\u0939\u094b\u0930 \u0922\u0941\u0935\u093e\u0928\u0940 \u0930 \u091b\u0941\u091f\u094d\u092f\u093e\u0909\u0928\u0947 \u0938\u0947\u0935\u093e, \u092a\u0941\u0928\u0903\u092a\u094d\u0930\u092f\u094b\u0917/\u0905\u092a\u0938\u093e\u0907\u0915\u094d\u0932\u093f\u0919 (\u0939\u0938\u094d\u0924\u0915\u0932\u093e, \u0938\u093e\u092e\u0917\u094d\u0930\u0940), \u092b\u094b\u0939\u094b\u0930 \u0927\u0930\u094c\u091f\u0940 \u092f\u094b\u091c\u0928\u093e, \u0930 \u0905\u092d\u093f\u092f\u093e\u0928 \u0938\u091e\u094d\u091a\u093e\u0932\u0915\u0938\u0901\u0917 ESG/CSR \u0938\u093e\u091d\u0947\u0926\u093e\u0930\u0940\u0964",
     zh = "\u5783\u573e\u8fd0\u8f93\u4e0e\u5206\u62e3\u670d\u52a1\u3001\u56de\u6536/\u5347\u7ea7\u518d\u9020\uff08\u624b\u5de5\u827a\u54c1\u3001\u6750\u6599\uff09\u3001\u5783\u573e\u62bc\u91d1\u5236\u5ea6\uff0c\u4ee5\u53ca\u4e0e\u63a2\u9669\u8fd0\u8425\u5546\u7684 ESG/CSR \u5408\u4f5c\u3002",
     ja = "\u3054\u307f\u306e\u904b\u642c\u30fb\u5206\u5225\u30b5\u30fc\u30d3\u30b9\u3001\u30ea\u30b5\u30a4\u30af\u30eb/\u30a2\u30c3\u30d7\u30b5\u30a4\u30af\u30eb\uff08\u5de5\u82b8\u54c1\u3001\u7d20\u6750\uff09\u3001\u3054\u307f\u30c7\u30dd\u30b8\u30c3\u30c8\u5236\u5ea6\u3001\u9060\u5f81\u4f1a\u793e\u3068\u306e ESG/CSR \u63d0\u643a\u3002",
     ar = "\u062e\u062f\u0645\u0627\u062a \u0646\u0642\u0644 \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0648\u0641\u0631\u0632\u0647\u0627\u060c \u0648\u0625\u0639\u0627\u062f\u0629 \u0627\u0644\u062a\u062f\u0648\u064a\u0631 \u0648\u0627\u0644\u062a\u062f\u0648\u064a\u0631 \u0627\u0644\u0625\u0628\u062f\u0627\u0639\u064a (\u062d\u0650\u0631\u0641\u060c \u0645\u0648\u0627\u062f)\u060c \u0648\u0623\u0646\u0638\u0645\u0629 \u0625\u064a\u062f\u0627\u0639 \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a\u060c \u0648\u0634\u0631\u0627\u0643\u0627\u062a ESG/\u0627\u0644\u0645\u0633\u0624\u0648\u0644\u064a\u0629 \u0627\u0644\u0627\u062c\u062a\u0645\u0627\u0639\u064a\u0629 \u0645\u0639 \u0645\u0634\u063a\u0651\u0644\u064a \u0627\u0644\u0628\u0639\u062b\u0627\u062a.")
addx("oc_g",
     ne = "\u0905\u092d\u093f\u092f\u093e\u0928 \u0938\u091e\u094d\u091a\u093e\u0932\u0915, \u0938\u094d\u0925\u093e\u0928\u0940\u092f \u0938\u0930\u0915\u093e\u0930, ESG \u092a\u094d\u0930\u093e\u092f\u094b\u091c\u0915, \u0906\u0909\u091f\u0921\u094b\u0930 \u092c\u094d\u0930\u093e\u0928\u094d\u0921\u0964",
     zh = "\u63a2\u9669\u8fd0\u8425\u5546\u3001\u5730\u65b9\u653f\u5e9c\u3001ESG \u8d5e\u52a9\u5546\u3001\u6237\u5916\u54c1\u724c\u3002",
     ja = "\u9060\u5f81\u4f1a\u793e\u3001\u5730\u65b9\u81ea\u6cbb\u4f53\u3001ESG \u30b9\u30dd\u30f3\u30b5\u30fc\u3001\u30a2\u30a6\u30c8\u30c9\u30a2\u30d6\u30e9\u30f3\u30c9\u3002",
     ar = "\u0645\u0634\u063a\u0651\u0644\u0648 \u0627\u0644\u0628\u0639\u062b\u0627\u062a \u0648\u0627\u0644\u062d\u0643\u0648\u0645\u0629 \u0627\u0644\u0645\u062d\u0644\u064a\u0629 \u0648\u0631\u0639\u0627\u0629 ESG \u0648\u0639\u0644\u0627\u0645\u0627\u062a \u0627\u0644\u0645\u0639\u062f\u0627\u062a \u0627\u0644\u062e\u0627\u0631\u062c\u064a\u0629.")
addx("od_t",
     ne = "\u0936\u0947\u0930\u094d\u092a\u093e \u091c\u0928\u0936\u0915\u094d\u0924\u093f \u0924\u093e\u0932\u093f\u092e \u0930 \u0915\u0932\u094d\u092f\u093e\u0923",
     zh = "\u590f\u5c14\u5df4\u4eba\u529b\u57f9\u8bad\u4e0e\u798f\u5229",
     ja = "\u30b7\u30a7\u30eb\u30d1\u4eba\u6750\u306e\u80b2\u6210\u3068\u798f\u7949",
     ar = "\u062a\u062f\u0631\u064a\u0628 \u0627\u0644\u0634\u064a\u0631\u0628\u0627 \u0648\u0631\u0641\u0627\u0647\u0647\u0645")
addx("od_i",
     ne = "\u0917\u093e\u0907\u0921/\u092d\u0930\u093f\u092f\u093e \u0924\u093e\u0932\u093f\u092e \u0930 \u092a\u094d\u0930\u092e\u093e\u0923\u0940\u0915\u0930\u0923 (\u0938\u0941\u0930\u0915\u094d\u0937\u093e, \u092a\u094d\u0930\u093e\u0925\u092e\u093f\u0915 \u0909\u092a\u091a\u093e\u0930, \u092d\u093e\u0937\u093e), \u0909\u092a\u0915\u0930\u0923 \u092d\u093e\u0921\u093e \u0930 \u092e\u0930\u094d\u092e\u0924, \u0930 \u0915\u093e\u092e\u0926\u093e\u0930\u0915\u093e \u0932\u093e\u0917\u093f \u0935\u093f\u0924\u094d\u0924\u0940\u092f/\u092c\u0940\u092e\u093e \u0909\u0924\u094d\u092a\u093e\u0926\u0928\u0964",
     zh = "\u5411\u5bfc/\u80cc\u592b\u57f9\u8bad\u4e0e\u8ba4\u8bc1\uff08\u5b89\u5168\u3001\u6025\u6551\u3001\u8bed\u8a00\uff09\u3001\u88c5\u5907\u79df\u8d41\u4e0e\u7ef4\u62a4\uff0c\u4ee5\u53ca\u9762\u5411\u5de5\u4f5c\u8005\u7684\u91d1\u878d/\u4fdd\u9669\u4ea7\u54c1\u3002",
     ja = "\u30ac\u30a4\u30c9/\u30dd\u30fc\u30bf\u30fc\u306e\u7814\u4fee\u3068\u8cc7\u683c\u8a8d\u5b9a\uff08\u5b89\u5168\u3001\u5fdc\u6025\u51e6\u7f6e\u3001\u8a9e\u5b66\uff09\u3001\u88c5\u5099\u306e\u30ec\u30f3\u30bf\u30eb\u3068\u6574\u5099\u3001\u52b4\u50cd\u8005\u5411\u3051\u306e\u91d1\u878d\u30fb\u4fdd\u967a\u5546\u54c1\u3002",
     ar = "\u062a\u062f\u0631\u064a\u0628 \u0627\u0644\u0645\u0631\u0634\u062f\u064a\u0646 \u0648\u0627\u0644\u062d\u0645\u0651\u0627\u0644\u064a\u0646 \u0648\u062a\u0623\u0647\u064a\u0644\u0647\u0645 (\u0627\u0644\u0633\u0644\u0627\u0645\u0629\u060c \u0627\u0644\u0625\u0633\u0639\u0627\u0641\u0627\u062a \u0627\u0644\u0623\u0648\u0644\u064a\u0629\u060c \u0627\u0644\u0644\u063a\u0627\u062a)\u060c \u0648\u062a\u0623\u062c\u064a\u0631 \u0627\u0644\u0645\u0639\u062f\u0627\u062a \u0648\u0635\u064a\u0627\u0646\u062a\u0647\u0627\u060c \u0648\u0645\u0646\u062a\u062c\u0627\u062a \u0645\u0627\u0644\u064a\u0629/\u062a\u0623\u0645\u064a\u0646\u064a\u0629 \u0644\u0644\u0639\u0627\u0645\u0644\u064a\u0646.")
addx("od_g",
     ne = "\u0905\u092d\u093f\u092f\u093e\u0928 \u0938\u091e\u094d\u091a\u093e\u0932\u0915, \u0917\u093e\u0907\u0921 \u0938\u0902\u0918, \u0926\u093e\u0924\u093e \u0930 \u0936\u0948\u0915\u094d\u0937\u093f\u0915 \u0938\u0902\u0938\u094d\u0925\u093e\u0964",
     zh = "\u63a2\u9669\u8fd0\u8425\u5546\u3001\u5411\u5bfc\u534f\u4f1a\u3001\u6350\u52a9\u4e0e\u6559\u80b2\u673a\u6784\u3002",
     ja = "\u9060\u5f81\u4f1a\u793e\u3001\u30ac\u30a4\u30c9\u5354\u4f1a\u3001\u652f\u63f4\u56e3\u4f53\u30fb\u6559\u80b2\u6a5f\u95a2\u3002",
     ar = "\u0645\u0634\u063a\u0651\u0644\u0648 \u0627\u0644\u0628\u0639\u062b\u0627\u062a \u0648\u062c\u0645\u0639\u064a\u0627\u062a \u0627\u0644\u0645\u0631\u0634\u062f\u064a\u0646 \u0648\u0627\u0644\u062c\u0647\u0627\u062a \u0627\u0644\u0645\u0627\u0646\u062d\u0629 \u0648\u0627\u0644\u062a\u0639\u0644\u064a\u0645\u064a\u0629.")
addx("oe_t",
     ne = "\u0938\u0941\u0930\u0915\u094d\u0937\u093e, \u0938\u094d\u0935\u093e\u0938\u094d\u0925\u094d\u092f \u0930 \u0909\u0926\u094d\u0927\u093e\u0930",
     zh = "\u5b89\u5168\u3001\u5065\u5eb7\u4e0e\u6551\u63f4",
     ja = "\u5b89\u5168\u30fb\u5065\u5eb7\u30fb\u6551\u52a9",
     ar = "\u0627\u0644\u0633\u0644\u0627\u0645\u0629 \u0648\u0627\u0644\u0635\u062d\u0629 \u0648\u0627\u0644\u0625\u062e\u0644\u0627\u0621")
addx("oe_i",
     ne = "\u0926\u0941\u0930\u094d\u0918\u091f\u0928\u093e\u0915\u094b \u091c\u094b\u0916\u093f\u092e \u0918\u091f\u093e\u0909\u0928 \u092c\u0940\u092e\u093e \u0930 \u0909\u0926\u094d\u0927\u093e\u0930, \u0909\u091a\u094d\u091a \u0909\u091a\u093e\u0907 \u091f\u0947\u0932\u093f\u092e\u0947\u0921\u093f\u0938\u093f\u0928, \u0935\u093f\u0936\u0947\u0937 \u092e\u094c\u0938\u092e \u092a\u0942\u0930\u094d\u0935\u093e\u0928\u0941\u092e\u093e\u0928, \u0930 \u0938\u094d\u0935\u093e\u0938\u094d\u0925\u094d\u092f \u0928\u093f\u0917\u0930\u093e\u0928\u0940 \u0917\u0930\u094d\u0928\u0947 \u0935\u0947\u092f\u0930\u0947\u092c\u0932\u0964",
     zh = "\u4fdd\u9669\u4e0e\u6551\u63f4\u3001\u9ad8\u6d77\u62d4\u8fdc\u7a0b\u533b\u7597\u3001\u4e13\u4e1a\u5929\u6c14\u9884\u62a5\uff0c\u4ee5\u53ca\u53ef\u7a7f\u6234\u5065\u5eb7\u76d1\u6d4b\u8bbe\u5907\uff0c\u4ee5\u964d\u4f4e\u4e8b\u6545\u98ce\u9669\u3002",
     ja = "\u4e8b\u6545\u30ea\u30b9\u30af\u3092\u4e0b\u3052\u308b\u4fdd\u967a\u3068\u6551\u52a9\u3001\u9ad8\u6240\u9060\u9694\u533b\u7642\u3001\u5c02\u9580\u306e\u5929\u6c17\u4e88\u5831\u3001\u30a6\u30a7\u30a2\u30e9\u30d6\u30eb\u5065\u5eb7\u30e2\u30cb\u30bf\u30fc\u3002",
     ar = "\u0627\u0644\u062a\u0623\u0645\u064a\u0646 \u0648\u0627\u0644\u0625\u062e\u0644\u0627\u0621\u060c \u0648\u0627\u0644\u0637\u0628 \u0639\u0646 \u0628\u064f\u0639\u062f \u0641\u064a \u0627\u0644\u0645\u0631\u062a\u0641\u0639\u0627\u062a\u060c \u0648\u062a\u0646\u0628\u0624\u0627\u062a \u062c\u0648\u064a\u0629 \u0645\u062a\u062e\u0635\u0635\u0629\u060c \u0648\u0623\u062c\u0647\u0632\u0629 \u0645\u0631\u0627\u0642\u0628\u0629 \u0635\u062d\u064a\u0629 \u0642\u0627\u0628\u0644\u0629 \u0644\u0644\u0627\u0631\u062a\u062f\u0627\u0621 \u0644\u0644\u062d\u062f \u0645\u0646 \u0645\u062e\u0627\u0637\u0631 \u0627\u0644\u062d\u0648\u0627\u062f\u062b.")
addx("oe_g",
     ne = "\u0906\u0930\u094b\u0939\u0940, \u0938\u091e\u094d\u091a\u093e\u0932\u0915, \u092c\u0940\u092e\u093e \u0915\u092e\u094d\u092a\u0928\u0940, \u0939\u0947\u0932\u093f\u0915\u092a\u094d\u091f\u0930/\u091a\u093f\u0915\u093f\u0924\u094d\u0938\u093e \u0938\u0947\u0935\u093e \u092a\u094d\u0930\u0926\u093e\u092f\u0915\u0964",
     zh = "\u767b\u5c71\u8005\u3001\u8fd0\u8425\u5546\u3001\u4fdd\u9669\u516c\u53f8\u3001\u76f4\u5347\u673a/\u533b\u7597\u670d\u52a1\u5546\u3002",
     ja = "\u767b\u5c71\u8005\u3001\u904b\u55b6\u4f1a\u793e\u3001\u4fdd\u967a\u4f1a\u793e\u3001\u30d8\u30ea\u30b3\u30d7\u30bf\u30fc\u30fb\u533b\u7642\u30b5\u30fc\u30d3\u30b9\u4e8b\u696d\u8005\u3002",
     ar = "\u0627\u0644\u0645\u062a\u0633\u0644\u0642\u0648\u0646 \u0648\u0627\u0644\u0645\u0634\u063a\u0651\u0644\u0648\u0646 \u0648\u0634\u0631\u0643\u0627\u062a \u0627\u0644\u062a\u0623\u0645\u064a\u0646 \u0648\u0645\u0642\u062f\u0645\u0648 \u062e\u062f\u0645\u0627\u062a \u0627\u0644\u0645\u0631\u0648\u062d\u064a\u0627\u062a \u0648\u0627\u0644\u062e\u062f\u0645\u0627\u062a \u0627\u0644\u0637\u0628\u064a\u0629.")
addx("of_t",
     ne = "\u0921\u093f\u091c\u093f\u091f\u0932 \u092a\u094d\u0932\u0947\u091f\u092b\u0930\u094d\u092e \u0930 \u0938\u093e\u092e\u0917\u094d\u0930\u0940",
     zh = "\u6570\u5b57\u5e73\u53f0\u4e0e\u5185\u5bb9",
     ja = "\u30c7\u30b8\u30bf\u30eb\u30d7\u30e9\u30c3\u30c8\u30d5\u30a9\u30fc\u30e0\u3068\u30b3\u30f3\u30c6\u30f3\u30c4",
     ar = "\u0627\u0644\u0645\u0646\u0635\u0627\u062a \u0627\u0644\u0631\u0642\u0645\u064a\u0629 \u0648\u0627\u0644\u0645\u062d\u062a\u0648\u0649")
addx("of_i",
     ne = "\u092c\u0941\u0915\u093f\u0919 \u0930 \u0905\u0928\u0941\u092e\u0924\u093f/\u0932\u091c\u093f\u0938\u094d\u091f\u093f\u0915 \u0938\u092e\u0928\u094d\u0935\u092f \u092a\u094d\u0932\u0947\u091f\u092b\u0930\u094d\u092e, \u0905\u092d\u093f\u092f\u093e\u0928 \u091f\u094d\u0930\u094d\u092f\u093e\u0915\u093f\u0919, \u0935\u0943\u0924\u094d\u0924\u091a\u093f\u0924\u094d\u0930/\u0938\u093e\u092e\u0917\u094d\u0930\u0940 \u0909\u0924\u094d\u092a\u093e\u0926\u0928, \u0930 \u0906\u0930\u094b\u0939\u0923 \u0928\u0917\u0930\u094d\u0928\u0947 \u0926\u0930\u094d\u0936\u0915\u0915\u093e \u0932\u093e\u0917\u093f \u092d\u0930\u094d\u091a\u0941\u0905\u0932 \u092d\u094d\u0930\u092e\u0923\u0964",
     zh = "\u9884\u8ba2\u53ca\u8bb8\u53ef\u8bc1/\u7269\u6d41\u534f\u8c03\u5e73\u53f0\u3001\u63a2\u9669\u8ffd\u8e2a\u3001\u7eaa\u5f55\u7247/\u5185\u5bb9\u5236\u4f5c\uff0c\u4ee5\u53ca\u9762\u5411\u4e0d\u767b\u5c71\u89c2\u4f17\u7684\u865a\u62df\u6e38\u89c8\u3002",
     ja = "\u4e88\u7d04\u30fb\u8a31\u53ef\u30fb\u7269\u6d41\u306e\u8abf\u6574\u30d7\u30e9\u30c3\u30c8\u30d5\u30a9\u30fc\u30e0\u3001\u9060\u5f81\u30c8\u30e9\u30c3\u30ad\u30f3\u30b0\u3001\u30c9\u30ad\u30e5\u30e1\u30f3\u30bf\u30ea\u30fc/\u30b3\u30f3\u30c6\u30f3\u30c4\u5236\u4f5c\u3001\u767b\u5c71\u3057\u306a\u3044\u4eba\u5411\u3051\u306e\u30d0\u30fc\u30c1\u30e3\u30eb\u30c4\u30a2\u30fc\u3002",
     ar = "\u0645\u0646\u0635\u0627\u062a \u0627\u0644\u062d\u062c\u0632 \u0648\u062a\u0646\u0633\u064a\u0642 \u0627\u0644\u062a\u0635\u0627\u0631\u064a\u062d \u0648\u0627\u0644\u062e\u062f\u0645\u0627\u062a \u0627\u0644\u0644\u0648\u062c\u0633\u062a\u064a\u0629\u060c \u0648\u062a\u062a\u0628\u0651\u0639 \u0627\u0644\u0628\u0639\u062b\u0627\u062a\u060c \u0648\u0625\u0646\u062a\u0627\u062c \u0627\u0644\u0623\u0641\u0644\u0627\u0645 \u0627\u0644\u0648\u062b\u0627\u0626\u0642\u064a\u0629 \u0648\u0627\u0644\u0645\u062d\u062a\u0648\u0649\u060c \u0648\u062c\u0648\u0644\u0627\u062a \u0627\u0641\u062a\u0631\u0627\u0636\u064a\u0629 \u0644\u0645\u0646 \u0644\u0627 \u064a\u062a\u0633\u0644\u0642\u0648\u0646.")
addx("of_g",
     ne = "\u0905\u092d\u093f\u092f\u093e\u0928 \u0938\u091e\u094d\u091a\u093e\u0932\u0915, \u0935\u093f\u0936\u094d\u0935\u0935\u094d\u092f\u093e\u092a\u0940 \u092f\u093e\u0924\u094d\u0930\u0940, \u092c\u094d\u0930\u093e\u0928\u094d\u0921 \u0930 \u0938\u091e\u094d\u091a\u093e\u0930\u092e\u093e\u0927\u094d\u092f\u092e\u0964",
     zh = "\u63a2\u9669\u8fd0\u8425\u5546\u3001\u5168\u7403\u65c5\u884c\u8005\u3001\u54c1\u724c\u4e0e\u5a92\u4f53\u3002",
     ja = "\u9060\u5f81\u4f1a\u793e\u3001\u4e16\u754c\u306e\u65c5\u884c\u8005\u3001\u30d6\u30e9\u30f3\u30c9\u3001\u30e1\u30c7\u30a3\u30a2\u3002",
     ar = "\u0645\u0634\u063a\u0651\u0644\u0648 \u0627\u0644\u0628\u0639\u062b\u0627\u062a \u0648\u0627\u0644\u0645\u0633\u0627\u0641\u0631\u0648\u0646 \u062d\u0648\u0644 \u0627\u0644\u0639\u0627\u0644\u0645 \u0648\u0627\u0644\u0639\u0644\u0627\u0645\u0627\u062a \u0627\u0644\u062a\u062c\u0627\u0631\u064a\u0629 \u0648\u0648\u0633\u0627\u0626\u0644 \u0627\u0644\u0625\u0639\u0644\u0627\u0645.")
addx("biz_sim",
     ne = "\u0938\u0930\u0932 \u0938\u093f\u092e\u0941\u0932\u0947\u0938\u0928: \u090f\u0909\u091f\u093e \u0905\u092d\u093f\u092f\u093e\u0928 \u0938\u091e\u094d\u091a\u093e\u0932\u0915\u0915\u094b \u0905\u0930\u094d\u0925\u0936\u093e\u0938\u094d\u0924\u094d\u0930 (\u0909\u0926\u093e\u0939\u0930\u0923)",
     zh = "\u7b80\u5355\u6a21\u62df\uff1a\u4e00\u5bb6\u63a2\u9669\u8fd0\u8425\u5546\u7684\u7ecf\u6d4e\u8d26\uff08\u793a\u4f8b\uff09",
     ja = "\u7c21\u6613\u30b7\u30df\u30e5\u30ec\u30fc\u30b7\u30e7\u30f3\uff1a\u9060\u5f81\u4f1a\u793e 1 \u793e\u306e\u53ce\u652f\uff08\u4f8b\u793a\uff09",
     ar = "\u0645\u062d\u0627\u0643\u0627\u0629 \u0628\u0633\u064a\u0637\u0629: \u0627\u0642\u062a\u0635\u0627\u062f\u064a\u0627\u062a \u0645\u0634\u063a\u0651\u0644 \u0628\u0639\u062b\u0627\u062a \u0648\u0627\u062d\u062f (\u062a\u0648\u0636\u064a\u062d\u064a\u0629)")
addx("sim_n",
     ne = "\u092a\u094d\u0930\u0924\u093f \u0938\u093f\u091c\u0928 \u0917\u094d\u0930\u093e\u0939\u0915",
     zh = "\u6bcf\u5b63\u5ba2\u6237\u6570",
     ja = "1 \u30b7\u30fc\u30ba\u30f3\u306e\u9867\u5ba2\u6570",
     ar = "\u0627\u0644\u0639\u0645\u0644\u0627\u0621 \u0641\u064a \u0627\u0644\u0645\u0648\u0633\u0645")
addx("sim_price",
     ne = "\u092a\u094d\u0930\u0924\u093f \u0917\u094d\u0930\u093e\u0939\u0915 \u092a\u094d\u092f\u093e\u0915\u0947\u091c \u092e\u0942\u0932\u094d\u092f (USD)",
     zh = "\u6bcf\u4f4d\u5ba2\u6237\u5957\u9910\u4ef7\u683c\uff08\u7f8e\u5143\uff09",
     ja = "\u9867\u5ba2 1 \u4eba\u3042\u305f\u308a\u306e\u30d1\u30c3\u30b1\u30fc\u30b8\u4fa1\u683c\uff08USD\uff09",
     ar = "\u0633\u0639\u0631 \u0627\u0644\u0628\u0627\u0642\u0629 \u0644\u0643\u0644 \u0639\u0645\u064a\u0644 (\u062f\u0648\u0644\u0627\u0631)")
addx("sim_var",
     ne = "\u092a\u0930\u093f\u0935\u0930\u094d\u0924\u0928\u0936\u0940\u0932 \u0938\u091e\u094d\u091a\u093e\u0932\u0928 \u0916\u0930\u094d\u091a (\u0905\u0928\u0941\u092e\u0924\u093f\u092a\u091b\u093f\u0915\u094b \u092e\u0942\u0932\u094d\u092f\u0915\u094b %)",
     zh = "\u53ef\u53d8\u8fd0\u8425\u6210\u672c\uff08\u6263\u9664\u8bb8\u53ef\u8bc1\u540e\u4ef7\u683c\u7684 %\uff09",
     ja = "\u5909\u52d5\u904b\u55b6\u8cbb\uff08\u8a31\u53ef\u6599\u63a7\u9664\u5f8c\u306e\u4fa1\u683c\u306b\u5bfe\u3059\u308b %\uff09",
     ar = "\u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u062a\u0634\u063a\u064a\u0644 \u0627\u0644\u0645\u062a\u063a\u064a\u0631\u0629 (% \u0645\u0646 \u0627\u0644\u0633\u0639\u0631 \u0628\u0639\u062f \u0627\u0644\u062a\u0635\u0631\u064a\u062d)")
addx("sim_fix",
     ne = "\u092a\u094d\u0930\u0924\u093f \u0938\u093f\u091c\u0928 \u0938\u094d\u0925\u093f\u0930 \u0916\u0930\u094d\u091a (USD)",
     zh = "\u6bcf\u5b63\u56fa\u5b9a\u6210\u672c\uff08\u7f8e\u5143\uff09",
     ja = "1 \u30b7\u30fc\u30ba\u30f3\u306e\u56fa\u5b9a\u8cbb\uff08USD\uff09",
     ar = "\u0627\u0644\u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u062b\u0627\u0628\u062a\u0629 \u0644\u0644\u0645\u0648\u0633\u0645 (\u062f\u0648\u0644\u0627\u0631)")
addx("sim_note",
     ne = "\u0938\u0941\u0930\u0941\u0915\u094b \u092e\u0942\u0932\u094d\u092f \u0930 \u0905\u0928\u0941\u092e\u0924\u093f \u0936\u0941\u0932\u094d\u0915 \u092a\u091b\u093f\u0932\u094d\u0932\u094b \u0921\u093e\u091f\u093e\u092c\u093e\u091f \u0932\u093f\u0907\u090f\u0915\u094b \u0939\u094b\u0964 \u092a\u0930\u093f\u0935\u0930\u094d\u0924\u0928\u0936\u0940\u0932 \u0916\u0930\u094d\u091a\u0915\u094b \u092a\u094d\u0930\u0924\u093f\u0936\u0924 \u0930 \u0938\u094d\u0925\u093f\u0930 \u0916\u0930\u094d\u091a \u0924\u092a\u093e\u0908\u0902\u0932\u0947 \u092c\u0926\u0932\u094d\u0928 \u0938\u0915\u094d\u0928\u0947 \u0909\u0926\u093e\u0939\u0930\u0923 \u0905\u0928\u0941\u092e\u093e\u0928 \u092e\u093e\u0924\u094d\u0930 \u0939\u0941\u0928\u094d, \u0921\u093e\u091f\u093e\u0938\u0947\u091f\u0915\u094b \u092e\u093e\u0928 \u0939\u094b\u0907\u0928\u0928\u094d\u0964 \u0928\u0924\u093f\u091c\u093e \u0909\u0926\u093e\u0939\u0930\u0923 \u0939\u094b, \u092a\u0942\u0930\u094d\u0935\u093e\u0928\u0941\u092e\u093e\u0928 \u0939\u094b\u0907\u0928\u0964",
     zh = "\u521d\u59cb\u4ef7\u683c\u4e0e\u8bb8\u53ef\u8bc1\u8d39\u6765\u81ea\u6700\u65b0\u6570\u636e\u3002\u53ef\u53d8\u6210\u672c\u767e\u5206\u6bd4\u4e0e\u56fa\u5b9a\u6210\u672c\u53ea\u662f\u53ef\u4fee\u6539\u7684\u793a\u4f8b\u5047\u8bbe\uff0c\u5e76\u975e\u6570\u636e\u96c6\u6570\u503c\u3002\u7ed3\u679c\u4ec5\u4f5c\u793a\u610f\uff0c\u5e76\u975e\u9884\u6d4b\u3002",
     ja = "\u521d\u671f\u4fa1\u683c\u3068\u8a31\u53ef\u6599\u306f\u6700\u65b0\u30c7\u30fc\u30bf\u304b\u3089\u53d6\u5f97\u3057\u3066\u3044\u307e\u3059\u3002\u5909\u52d5\u8cbb\u306e\u5272\u5408\u3068\u56fa\u5b9a\u8cbb\u306f\u5909\u66f4\u3067\u304d\u308b\u4eee\u5b9a\u306e\u4f8b\u3067\u3001\u30c7\u30fc\u30bf\u30bb\u30c3\u30c8\u306e\u5024\u3067\u306f\u3042\u308a\u307e\u305b\u3093\u3002\u7d50\u679c\u306f\u4f8b\u793a\u3067\u3042\u308a\u3001\u4e88\u6e2c\u3067\u306f\u3042\u308a\u307e\u305b\u3093\u3002",
     ar = "\u0627\u0644\u0633\u0639\u0631 \u0627\u0644\u0627\u0628\u062a\u062f\u0627\u0626\u064a \u0648\u0631\u0633\u0648\u0645 \u0627\u0644\u062a\u0635\u0631\u064a\u062d \u0645\u0623\u062e\u0648\u0630\u0629 \u0645\u0646 \u0623\u062d\u062f\u062b \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a. \u0623\u0645\u0627 \u0646\u0633\u0628\u0629 \u0627\u0644\u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u0645\u062a\u063a\u064a\u0631\u0629 \u0648\u0627\u0644\u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u062b\u0627\u0628\u062a\u0629 \u0641\u0647\u064a \u0627\u0641\u062a\u0631\u0627\u0636\u0627\u062a \u062a\u0648\u0636\u064a\u062d\u064a\u0629 \u064a\u0645\u0643\u0646\u0643 \u062a\u063a\u064a\u064a\u0631\u0647\u0627 \u0648\u0644\u064a\u0633\u062a \u0642\u064a\u0645\u064b\u0627 \u0645\u0646 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a. \u0627\u0644\u0646\u062a\u0627\u0626\u062c \u062a\u0648\u0636\u064a\u062d\u064a\u0629 \u0648\u0644\u064a\u0633\u062a \u062a\u0648\u0642\u0639\u064b\u0627.")
addx("sim_invalid",
     ne = "\u0939\u0930\u0947\u0915 \u0915\u094d\u0937\u0947\u0924\u094d\u0930\u092e\u093e \u0936\u0942\u0928\u094d\u092f \u0935\u093e \u0938\u094b\u092d\u0928\u094d\u0926\u093e \u092c\u0922\u0940 \u0938\u0902\u0916\u094d\u092f\u093e \u092d\u0930\u094d\u0928\u0941\u0939\u094b\u0938\u094d\u0964",
     zh = "\u8bf7\u5728\u6bcf\u4e2a\u5b57\u6bb5\u586b\u5165\u96f6\u6216\u66f4\u5927\u7684\u6570\u5b57\u3002",
     ja = "\u3059\u3079\u3066\u306e\u6b04\u306b 0 \u4ee5\u4e0a\u306e\u6570\u5024\u3092\u5165\u529b\u3057\u3066\u304f\u3060\u3055\u3044\u3002",
     ar = "\u0627\u0645\u0644\u0623 \u0643\u0644 \u062d\u0642\u0644 \u0628\u0631\u0642\u0645 \u064a\u0633\u0627\u0648\u064a \u0635\u0641\u0631\u064b\u0627 \u0623\u0648 \u0623\u0643\u062b\u0631.")
addx("sim_rev",
     ne = "\u0906\u092e\u094d\u0926\u093e\u0928\u0940 (USD)",
     zh = "\u6536\u5165\uff08\u7f8e\u5143\uff09",
     ja = "\u58f2\u4e0a\uff08USD\uff09",
     ar = "\u0627\u0644\u0625\u064a\u0631\u0627\u062f\u0627\u062a (\u062f\u0648\u0644\u0627\u0631)")
addx("sim_perm",
     ne = "\u0905\u0928\u0941\u092e\u0924\u093f \u0936\u0941\u0932\u094d\u0915 (USD)",
     zh = "\u8bb8\u53ef\u8bc1\u8d39\uff08\u7f8e\u5143\uff09",
     ja = "\u8a31\u53ef\u6599\uff08USD\uff09",
     ar = "\u0631\u0633\u0648\u0645 \u0627\u0644\u062a\u0635\u0627\u0631\u064a\u062d (\u062f\u0648\u0644\u0627\u0631)")
addx("sim_vcost",
     ne = "\u092a\u0930\u093f\u0935\u0930\u094d\u0924\u0928\u0936\u0940\u0932 \u0916\u0930\u094d\u091a (USD)",
     zh = "\u53ef\u53d8\u6210\u672c\uff08\u7f8e\u5143\uff09",
     ja = "\u5909\u52d5\u8cbb\uff08USD\uff09",
     ar = "\u0627\u0644\u062a\u0643\u0644\u0641\u0629 \u0627\u0644\u0645\u062a\u063a\u064a\u0631\u0629 (\u062f\u0648\u0644\u0627\u0631)")
addx("sim_prof",
     ne = "\u0916\u0941\u0926 \u0928\u093e\u092b\u093e (USD)",
     zh = "\u51c0\u5229\u6da6\uff08\u7f8e\u5143\uff09",
     ja = "\u7d14\u5229\u76ca\uff08USD\uff09",
     ar = "\u0635\u0627\u0641\u064a \u0627\u0644\u0631\u0628\u062d (\u062f\u0648\u0644\u0627\u0631)")
addx("sim_marg",
     ne = "\u0928\u093e\u092b\u093e \u092e\u093e\u0930\u094d\u091c\u093f\u0928",
     zh = "\u5229\u6da6\u7387",
     ja = "\u5229\u76ca\u7387",
     ar = "\u0647\u0627\u0645\u0634 \u0627\u0644\u0631\u0628\u062d")
addx("sim_be",
     ne = "\u092c\u094d\u0930\u0947\u0915-\u0907\u092d\u0928 (\u0917\u094d\u0930\u093e\u0939\u0915)",
     zh = "\u76c8\u4e8f\u5e73\u8861\uff08\u5ba2\u6237\u6570\uff09",
     ja = "\u640d\u76ca\u5206\u5c90\u70b9\uff08\u9867\u5ba2\u6570\uff09",
     ar = "\u0646\u0642\u0637\u0629 \u0627\u0644\u062a\u0639\u0627\u062f\u0644 (\u0639\u0645\u0644\u0627\u0621)")
addx("biz_risk_h",
     ne = "\u091c\u094b\u0916\u093f\u092e \u0930 \u0938\u0940\u092e\u093f\u0924\u0924\u093e",
     zh = "\u98ce\u9669\u4e0e\u5c40\u9650",
     ja = "\u30ea\u30b9\u30af\u3068\u9650\u754c",
     ar = "\u0627\u0644\u0645\u062e\u0627\u0637\u0631 \u0648\u0627\u0644\u0642\u064a\u0648\u062f")
addx("ph_climb_t",
     ne = "\u0906\u0930\u094b\u0939\u0923 \u0930 \u0938\u0941\u0930\u0915\u094d\u0937\u093e",
     zh = "\u6500\u767b\u4e0e\u5b89\u5168",
     ja = "\u767b\u5c71\u3068\u5b89\u5168",
     ar = "\u0627\u0644\u062a\u0633\u0644\u0642 \u0648\u0627\u0644\u0633\u0644\u0627\u0645\u0629")
addx("ph_climb_s",
     ne = "\u0939\u0930\u0947\u0915 \u0938\u093f\u091c\u0928 \u0915\u0924\u093f \u0906\u0930\u094b\u0939\u0940\u0932\u0947 \u092a\u094d\u0930\u092f\u093e\u0938 \u0917\u0930\u094d\u091b\u0928\u094d, \u0938\u092b\u0932 \u0939\u0941\u0928\u094d\u091b\u0928\u094d \u0930 \u0938\u0941\u0930\u0915\u094d\u0937\u093f\u0924 \u092b\u0930\u094d\u0915\u0928\u094d\u091b\u0928\u094d\u0964",
     zh = "\u6bcf\u4e2a\u5b63\u8282\u6709\u591a\u5c11\u767b\u5c71\u8005\u5c1d\u8bd5\u3001\u6210\u529f\u5e76\u5b89\u5168\u8fd4\u56de\u3002",
     ja = "\u6bce\u30b7\u30fc\u30ba\u30f3\u3001\u4f55\u4eba\u304c\u6311\u6226\u3057\u3001\u6210\u529f\u3057\u3001\u7121\u4e8b\u306b\u623b\u308b\u306e\u304b\u3002",
     ar = "\u0643\u0645 \u0645\u062a\u0633\u0644\u0642\u064b\u0627 \u064a\u062d\u0627\u0648\u0644 \u0648\u064a\u0646\u062c\u062d \u0648\u064a\u0639\u0648\u062f \u0633\u0627\u0644\u0645\u064b\u0627 \u0641\u064a \u0643\u0644 \u0645\u0648\u0633\u0645.")
addx("ph_econ_t",
     ne = "\u092a\u0930\u094d\u092f\u091f\u0928 \u0930 \u0905\u0930\u094d\u0925\u0924\u0928\u094d\u0924\u094d\u0930",
     zh = "\u65c5\u6e38\u4e0e\u7ecf\u6d4e",
     ja = "\u89b3\u5149\u3068\u7d4c\u6e08",
     ar = "\u0627\u0644\u0633\u064a\u0627\u062d\u0629 \u0648\u0627\u0644\u0627\u0642\u062a\u0635\u0627\u062f")
addx("ph_econ_s",
     ne = "\u092a\u0930\u094d\u092f\u091f\u0915 \u092a\u094d\u0930\u0935\u093e\u0939, \u0905\u092d\u093f\u092f\u093e\u0928 \u0916\u0930\u094d\u091a, \u0930 \u0928\u0947\u092a\u093e\u0932\u0915\u094b \u0930\u093e\u091c\u0938\u094d\u0935 \u0924\u0925\u093e \u0936\u0947\u0930\u094d\u092a\u093e \u092d\u0930\u093f\u092f\u093e\u092e\u093e \u0924\u093f\u0928\u0915\u094b \u092a\u094d\u0930\u092d\u093e\u0935\u0964",
     zh = "\u6e38\u5ba2\u6d41\u91cf\u3001\u63a2\u9669\u8d39\u7528\u53ca\u5176\u5bf9\u5c3c\u6cca\u5c14\u6536\u5165\u548c\u590f\u5c14\u5df4\u80cc\u592b\u7684\u5f71\u54cd\u3002",
     ja = "\u89b3\u5149\u5ba2\u306e\u6d41\u308c\u3001\u9060\u5f81\u8cbb\u7528\u3001\u305d\u3057\u3066\u30cd\u30d1\u30fc\u30eb\u306e\u53ce\u5165\u3084\u30b7\u30a7\u30eb\u30d1\u30fb\u30dd\u30fc\u30bf\u30fc\u3078\u306e\u5f71\u97ff\u3002",
     ar = "\u062a\u062f\u0641\u0642 \u0627\u0644\u0633\u064a\u0627\u062d \u0648\u062a\u0643\u0627\u0644\u064a\u0641 \u0627\u0644\u0628\u0639\u062b\u0627\u062a \u0648\u0623\u062b\u0631\u0647\u0627 \u0639\u0644\u0649 \u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0646\u064a\u0628\u0627\u0644 \u0648\u062d\u0645\u0651\u0627\u0644\u064a \u0627\u0644\u0634\u064a\u0631\u0628\u0627.")
addx("ph_env_t",
     ne = "\u0935\u093e\u0924\u093e\u0935\u0930\u0923 \u0930 \u091c\u0928\u0936\u0915\u094d\u0924\u093f",
     zh = "\u73af\u5883\u4e0e\u4eba\u529b",
     ja = "\u74b0\u5883\u3068\u4eba\u6750",
     ar = "\u0627\u0644\u0628\u064a\u0626\u0629 \u0648\u0627\u0644\u0642\u0648\u0649 \u0627\u0644\u0639\u0627\u0645\u0644\u0629")
addx("ph_env_s",
     ne = "\u092a\u0939\u093e\u0921\u0915\u093e \u092d\u093f\u0930\u092e\u093e \u092b\u094b\u0939\u094b\u0930\u0915\u094b \u091b\u093e\u092a \u0930 \u0939\u0930\u0947\u0915 \u0905\u092d\u093f\u092f\u093e\u0928 \u091a\u0932\u093e\u0909\u0928\u0947 \u092e\u093e\u0928\u093f\u0938\u0939\u0930\u0942\u0964",
     zh = "\u5c71\u5761\u4e0a\u7684\u5783\u573e\u8db3\u8ff9\uff0c\u4ee5\u53ca\u8ba9\u6bcf\u6b21\u63a2\u9669\u5f97\u4ee5\u8fdb\u884c\u7684\u4eba\u4eec\u3002",
     ja = "\u5c71\u808c\u306b\u6b8b\u308b\u3054\u307f\u306e\u8db3\u8de1\u3068\u3001\u3059\u3079\u3066\u306e\u9060\u5f81\u3092\u652f\u3048\u308b\u4eba\u3005\u3002",
     ar = "\u0623\u062b\u0631 \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0639\u0644\u0649 \u0627\u0644\u0645\u0646\u062d\u062f\u0631\u0627\u062a \u0648\u0627\u0644\u0623\u0634\u062e\u0627\u0635 \u0627\u0644\u0630\u064a\u0646 \u064a\u064f\u0628\u0642\u0648\u0646 \u0643\u0644 \u0628\u0639\u062b\u0629 \u0645\u0633\u062a\u0645\u0631\u0629.")
addx("ph_data_t",
     ne = "\u0921\u093e\u091f\u093e \u0930 \u0905\u0928\u0941\u0915\u0942\u0932 \u0930\u093f\u0917\u094d\u0930\u0947\u0938\u0928",
     zh = "\u6570\u636e\u4e0e\u81ea\u5b9a\u4e49\u56de\u5f52",
     ja = "\u30c7\u30fc\u30bf\u3068\u56de\u5e30\u5206\u6790",
     ar = "\u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a \u0648\u0627\u0644\u0627\u0646\u062d\u062f\u0627\u0631 \u0627\u0644\u0645\u062e\u0635\u0635")
addx("ph_data_s",
     ne = "\u0915\u091a\u094d\u091a\u093e \u0905\u0902\u0915, \u0938\u0939\u0938\u092e\u094d\u092c\u0928\u094d\u0927\u0915\u094b \u0922\u093e\u0901\u091a\u093e \u0939\u0947\u0930\u094d\u0928\u0941\u0939\u094b\u0938\u094d \u0930 \u092e\u0928\u092a\u0930\u094d\u0928\u0947 \u0938\u092e\u094d\u092c\u0928\u094d\u0927 \u092a\u0930\u0940\u0915\u094d\u0937\u0923 \u0917\u0930\u094d\u0928\u0941\u0939\u094b\u0938\u094d\u0964",
     zh = "\u63a2\u7d22\u539f\u59cb\u6570\u5b57\u3001\u76f8\u5173\u6a21\u5f0f\uff0c\u5e76\u68c0\u9a8c\u4efb\u4f55\u4f60\u611f\u5174\u8da3\u7684\u5173\u7cfb\u3002",
     ja = "\u751f\u306e\u6570\u5b57\u3084\u76f8\u95a2\u306e\u30d1\u30bf\u30fc\u30f3\u3092\u63a2\u308a\u3001\u597d\u304d\u306a\u95a2\u4fc2\u3092\u691c\u8a3c\u3057\u307e\u3057\u3087\u3046\u3002",
     ar = "\u0627\u0633\u062a\u0643\u0634\u0641 \u0627\u0644\u0623\u0631\u0642\u0627\u0645 \u0627\u0644\u062e\u0627\u0645 \u0648\u0623\u0646\u0645\u0627\u0637 \u0627\u0644\u0627\u0631\u062a\u0628\u0627\u0637 \u0648\u0627\u062e\u062a\u0628\u0631 \u0623\u064a \u0639\u0644\u0627\u0642\u0629 \u062a\u0631\u064a\u062f\u0647\u0627.")
addx("tk1",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e\u0915\u094b \u0936\u093f\u0916\u0930: \u0938\u092e\u0941\u0926\u094d\u0930 \u0938\u0924\u0939\u092c\u093e\u091f \u096e,\u096e\u096a\u096f \u092e\u093f\u091f\u0930",
     zh = "\u73e0\u5cf0\u5cf0\u9876\uff1a\u6d77\u62d4 8,849 \u7c73",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u5c71\u9802\uff1a\u6d77\u629c 8,849 m",
     ar = "\u0642\u0645\u0629 \u0625\u064a\u0641\u0631\u0633\u062a: 8,849 \u0645 \u0641\u0648\u0642 \u0633\u0637\u062d \u0627\u0644\u0628\u062d\u0631")
addx("tk2",
     ne = "\u0938\u094d\u0925\u093e\u0928\u0940\u092f \u0928\u093e\u092e: \u0938\u0917\u0930\u092e\u093e\u0925\u093e (\u0928\u0947\u092a\u093e\u0932) \u00b7 \u091a\u094b\u092e\u094b\u0932\u0941\u0919\u094d\u092e\u093e (\u0924\u093f\u092c\u094d\u092c\u0924)",
     zh = "\u5f53\u5730\u540d\u79f0\uff1a\u8428\u52a0\u739b\u5854\uff08\u5c3c\u6cca\u5c14\uff09\u00b7 \u73e0\u7a46\u6717\u739b\uff08\u897f\u85cf\uff09",
     ja = "\u73fe\u5730\u540d\uff1a\u30b5\u30ac\u30eb\u30de\u30fc\u30bf\uff08\u30cd\u30d1\u30fc\u30eb\uff09\u00b7 \u30c1\u30e7\u30e2\u30e9\u30f3\u30de\uff08\u30c1\u30d9\u30c3\u30c8\uff09",
     ar = "\u0627\u0644\u0623\u0633\u0645\u0627\u0621 \u0627\u0644\u0645\u062d\u0644\u064a\u0629: \u0633\u0627\u063a\u0627\u0631\u0645\u0627\u062b\u0627 (\u0646\u064a\u0628\u0627\u0644) \u00b7 \u062a\u0634\u0648\u0645\u0648\u0644\u0648\u0646\u063a\u0645\u0627 (\u0627\u0644\u062a\u0628\u062a)")
addx("tk3",
     ne = "\u092a\u0939\u093f\u0932\u094b \u0906\u0930\u094b\u0939\u0923: \u090f\u0921\u092e\u0928\u094d\u0921 \u0939\u093f\u0932\u093e\u0930\u0940 \u0930 \u0924\u0947\u0928\u094d\u091c\u093f\u0919 \u0928\u094b\u0930\u094d\u0917\u0947, \u0968\u096f \u092e\u0947 \u0967\u096f\u096b\u0969",
     zh = "\u9996\u6b21\u767b\u9876\uff1a\u57c3\u5fb7\u8499\u00b7\u5e0c\u62c9\u91cc\u4e0e\u4e39\u589e\u00b7\u8bfa\u5c14\u76d6\uff0c1953 \u5e74 5 \u6708 29 \u65e5",
     ja = "\u521d\u767b\u9802\uff1a\u30a8\u30c9\u30e2\u30f3\u30c9\u30fb\u30d2\u30e9\u30ea\u30fc\u3068\u30c6\u30f3\u30b8\u30f3\u30fb\u30ce\u30eb\u30b2\u30a4\u30011953 \u5e74 5 \u6708 29 \u65e5",
     ar = "\u0623\u0648\u0644 \u0635\u0639\u0648\u062f: \u0625\u062f\u0645\u0648\u0646\u062f \u0647\u064a\u0644\u0627\u0631\u064a \u0648\u062a\u064a\u0646\u0632\u064a\u0646\u063a \u0646\u0648\u0631\u063a\u0627\u064a\u060c 29 \u0645\u0627\u064a\u0648 1953")
addx("tk4",
     ne = "\u096e,\u0966\u0966\u0966 \u092e\u093f\u091f\u0930\u092e\u093e\u0925\u093f '\u092e\u0943\u0924\u094d\u092f\u0941 \u0915\u094d\u0937\u0947\u0924\u094d\u0930' \u0939\u094b: \u0905\u0915\u094d\u0938\u093f\u091c\u0928 \u0915\u0930\u093f\u092c \u090f\u0915 \u0924\u093f\u0939\u093e\u0907 \u092e\u093e\u0924\u094d\u0930",
     zh = "8,000 \u7c73\u4ee5\u4e0a\u4e3a\u201c\u6b7b\u4ea1\u5730\u5e26\u201d\uff1a\u6c27\u6c14\u53ea\u6709\u7ea6\u4e09\u5206\u4e4b\u4e00",
     ja = "8,000 m \u4ee5\u4e0a\u306f\u300c\u30c7\u30b9\u30be\u30fc\u30f3\u300d\uff1a\u9178\u7d20\u306f\u7d04 3 \u5206\u306e 1",
     ar = "\u0641\u0648\u0642 8,000 \u0645 \u00ab\u0645\u0646\u0637\u0642\u0629 \u0627\u0644\u0645\u0648\u062a\u00bb: \u0646\u062d\u0648 \u062b\u0644\u062b \u0627\u0644\u0623\u0643\u0633\u062c\u064a\u0646 \u0641\u0642\u0637")
addx("tk5",
     ne = "\u092e\u0941\u0916\u094d\u092f \u0906\u0930\u094b\u0939\u0923 \u0938\u093f\u091c\u0928: \u0905\u092a\u094d\u0930\u093f\u0932 \u2013 \u092e\u0947, \u092e\u0928\u0938\u0941\u0928 \u0905\u0918\u093f",
     zh = "\u4e3b\u8981\u6500\u767b\u5b63\uff1a4 \u6708 \u2013 5 \u6708\uff0c\u5b63\u98ce\u6765\u4e34\u524d",
     ja = "\u4e3b\u306a\u767b\u5c71\u30b7\u30fc\u30ba\u30f3\uff1a4 \u6708 \u2013 5 \u6708\uff08\u30e2\u30f3\u30b9\u30fc\u30f3\u524d\uff09",
     ar = "\u0645\u0648\u0633\u0645 \u0627\u0644\u062a\u0633\u0644\u0642 \u0627\u0644\u0631\u0626\u064a\u0633\u064a: \u0623\u0628\u0631\u064a\u0644 \u2013 \u0645\u0627\u064a\u0648\u060c \u0642\u0628\u0644 \u0627\u0644\u0631\u064a\u0627\u062d \u0627\u0644\u0645\u0648\u0633\u0645\u064a\u0629")
addx("tk6",
     ne = "\u0928\u0947\u092a\u093e\u0932\u092c\u093e\u091f \u0938\u092c\u0948\u092d\u0928\u094d\u0926\u093e \u0932\u094b\u0915\u092a\u094d\u0930\u093f\u092f \u092e\u093e\u0930\u094d\u0917: \u0938\u093e\u0909\u0925 \u0915\u094b\u0932 / \u0926\u0915\u094d\u0937\u093f\u0923\u092a\u0942\u0930\u094d\u0935\u0940 \u0930\u093f\u091c",
     zh = "\u5c3c\u6cca\u5c14\u4e00\u4fa7\u6700\u70ed\u95e8\u8def\u7ebf\uff1a\u5357\u5773 / \u4e1c\u5357\u5c71\u810a",
     ja = "\u30cd\u30d1\u30fc\u30eb\u5074\u3067\u6700\u3082\u4eba\u6c17\u306e\u30eb\u30fc\u30c8\uff1a\u30b5\u30a6\u30b9\u30b3\u30eb / \u5357\u6771\u7a1c",
     ar = "\u0623\u0634\u0647\u0631 \u0637\u0631\u064a\u0642 \u0645\u0646 \u0646\u064a\u0628\u0627\u0644: \u0627\u0644\u0645\u0645\u0631 \u0627\u0644\u062c\u0646\u0648\u0628\u064a / \u0627\u0644\u062d\u0627\u0641\u0629 \u0627\u0644\u062c\u0646\u0648\u0628\u064a\u0629 \u0627\u0644\u0634\u0631\u0642\u064a\u0629")
addx("pn_route",
     ne = "\u0938\u093e\u0909\u0925 \u0915\u094b\u0932 \u0906\u0930\u094b\u0939\u0923 \u092e\u093e\u0930\u094d\u0917 (\u092c\u0947\u0938 \u0915\u094d\u092f\u093e\u092e\u094d\u092a \u2192 \u0936\u093f\u0916\u0930)",
     zh = "\u5357\u5773\u6500\u767b\u8def\u7ebf\uff08\u5927\u672c\u8425 \u2192 \u5cf0\u9876\uff09",
     ja = "\u30b5\u30a6\u30b9\u30b3\u30eb\u30fb\u30eb\u30fc\u30c8\uff08\u30d9\u30fc\u30b9\u30ad\u30e3\u30f3\u30d7 \u2192 \u5c71\u9802\uff09",
     ar = "\u0645\u0633\u0627\u0631 \u0627\u0644\u0645\u0645\u0631 \u0627\u0644\u062c\u0646\u0648\u0628\u064a (\u0627\u0644\u0645\u0639\u0633\u0643\u0631 \u0627\u0644\u0623\u0633\u0627\u0633\u064a \u2190 \u0627\u0644\u0642\u0645\u0629)")
addx("route_note",
     ne = "\u0936\u093f\u0935\u093f\u0930\u0915\u094b \u0909\u091a\u093e\u0907 \u0938\u093e\u092e\u093e\u0928\u094d\u092f \u0905\u0928\u0941\u092e\u093e\u0928 \u0939\u094b\u0964 \u0936\u093f\u0916\u0930\u0915\u094b \u091d\u0923\u094d\u0921\u093e\u092e\u093e \u0930\u0939\u0947\u0915\u094b \u092a\u094d\u0930\u0924\u093f\u0936\u0924 = \u091b\u093e\u0928\u093f\u090f\u0915\u094b \u0935\u0930\u094d\u0937 \u0926\u093e\u092f\u0930\u093e\u0915\u094b \u0938\u092b\u0932\u0924\u093e \u0926\u0930\u0964",
     zh = "\u8425\u5730\u6d77\u62d4\u4e3a\u5e38\u7528\u8fd1\u4f3c\u503c\u3002\u5cf0\u9876\u65d7\u5e1c\u4e0a\u7684\u767e\u5206\u6bd4 = \u6240\u9009\u5e74\u4efd\u8303\u56f4\u7684\u6210\u529f\u7387\u3002",
     ja = "\u30ad\u30e3\u30f3\u30d7\u306e\u6a19\u9ad8\u306f\u4e00\u822c\u7684\u306a\u6982\u7b97\u5024\u3067\u3059\u3002\u5c71\u9802\u306e\u65d7\u306e\u5272\u5408 = \u9078\u629e\u3057\u305f\u5e74\u7bc4\u56f2\u306e\u6210\u529f\u7387\u3002",
     ar = "\u0627\u0631\u062a\u0641\u0627\u0639\u0627\u062a \u0627\u0644\u0645\u0639\u0633\u0643\u0631\u0627\u062a \u062a\u0642\u062f\u064a\u0631\u064a\u0629 \u0634\u0627\u0626\u0639\u0629. \u0627\u0644\u0646\u0633\u0628\u0629 \u0639\u0644\u0649 \u0639\u0644\u0645 \u0627\u0644\u0642\u0645\u0629 = \u0646\u0633\u0628\u0629 \u0627\u0644\u0646\u062c\u0627\u062d \u0644\u0646\u0637\u0627\u0642 \u0627\u0644\u0633\u0646\u0648\u0627\u062a \u0627\u0644\u0645\u062d\u062f\u062f.")
addx("pn_facts",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e\u0915\u093e \u0924\u0925\u094d\u092f",
     zh = "\u73e0\u7a46\u6717\u739b\u5cf0\u5c0f\u77e5\u8bc6",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u306e\u8c46\u77e5\u8b58",
     ar = "\u062d\u0642\u0627\u0626\u0642 \u0639\u0646 \u062c\u0628\u0644 \u0625\u064a\u0641\u0631\u0633\u062a")
addx("f1_l",
     ne = "\u0936\u093f\u0916\u0930\u0915\u094b \u0909\u091a\u093e\u0907 (\u0968\u0966\u0968\u0966 \u0938\u0930\u094d\u0935\u0947\u0915\u094d\u0937\u0923)",
     zh = "\u5cf0\u9876\u9ad8\u5ea6\uff082020 \u5e74\u6d4b\u91cf\uff09",
     ja = "\u5c71\u9802\u306e\u6a19\u9ad8\uff082020 \u5e74\u6e2c\u91cf\uff09",
     ar = "\u0627\u0631\u062a\u0641\u0627\u0639 \u0627\u0644\u0642\u0645\u0629 (\u0645\u0633\u062d 2020)")
addx("f2_l",
     ne = "\u0936\u093f\u0916\u0930\u092e\u093e \u0905\u0915\u094d\u0938\u093f\u091c\u0928, \u0938\u092e\u0941\u0926\u094d\u0930 \u0938\u0924\u0939\u0915\u094b \u0924\u0941\u0932\u0928\u093e\u092e\u093e",
     zh = "\u5cf0\u9876\u6c27\u6c14\u542b\u91cf\uff08\u4e0e\u6d77\u5e73\u9762\u76f8\u6bd4\uff09",
     ja = "\u5c71\u9802\u306e\u9178\u7d20\u91cf\uff08\u6d77\u9762\u6bd4\uff09",
     ar = "\u0627\u0644\u0623\u0643\u0633\u062c\u064a\u0646 \u0641\u064a \u0627\u0644\u0642\u0645\u0629 \u0645\u0642\u0627\u0631\u0646\u0629\u064b \u0628\u0633\u0637\u062d \u0627\u0644\u0628\u062d\u0631")
addx("f3_l",
     ne = "\u0936\u093f\u0916\u0930\u0915\u094b \u0914\u0938\u0924 \u0924\u093e\u092a\u0915\u094d\u0930\u092e (\u091c\u0941\u0932\u093e\u0908 / \u091c\u0928\u0935\u0930\u0940)",
     zh = "\u5cf0\u9876\u5e73\u5747\u6c14\u6e29\uff087 \u6708 / 1 \u6708\uff09",
     ja = "\u5c71\u9802\u306e\u5e73\u5747\u6c17\u6e29\uff087 \u6708 / 1 \u6708\uff09",
     ar = "\u0645\u062a\u0648\u0633\u0637 \u062d\u0631\u0627\u0631\u0629 \u0627\u0644\u0642\u0645\u0629 (\u064a\u0648\u0644\u064a\u0648 / \u064a\u0646\u0627\u064a\u0631)")
addx("f4_l",
     ne = "\u092a\u0939\u093f\u0932\u094b \u0905\u092d\u093f\u0932\u0947\u0916\u093f\u0924 \u0906\u0930\u094b\u0939\u0923",
     zh = "\u9996\u6b21\u6709\u8bb0\u5f55\u7684\u767b\u9876",
     ja = "\u8a18\u9332\u4e0a\u306e\u521d\u767b\u9802",
     ar = "\u0623\u0648\u0644 \u0635\u0639\u0648\u062f \u0645\u0633\u062c\u0651\u0644")
addx("sc_sub",
     ne = "\u0935\u093f\u0936\u094d\u0935\u0915\u094b \u0938\u0930\u094d\u0935\u094b\u091a\u094d\u091a \u0936\u093f\u0916\u0930",
     zh = "\u4e16\u754c\u6700\u9ad8\u5cf0",
     ja = "\u4e16\u754c\u6700\u9ad8\u5cf0",
     ar = "\u0623\u0639\u0644\u0649 \u0642\u0645\u0629 \u0641\u064a \u0627\u0644\u0639\u0627\u0644\u0645")
addx("bs_period",
     ne = "\u0921\u093e\u091f\u093e \u0905\u0935\u0927\u093f",
     zh = "\u6570\u636e\u671f\u95f4",
     ja = "\u30c7\u30fc\u30bf\u671f\u9593",
     ar = "\u0641\u062a\u0631\u0629 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a")
addx("bs_focus",
     ne = "\u092e\u0941\u0916\u094d\u092f \u0935\u0930\u094d\u0937",
     zh = "\u7126\u70b9\u5e74\u4efd",
     ja = "\u6ce8\u76ee\u5e74",
     ar = "\u0633\u0646\u0629 \u0627\u0644\u062a\u0631\u0643\u064a\u0632")
addx("bs_rate",
     ne = "\u0905\u0935\u0927\u093f\u0915\u094b \u0938\u092b\u0932\u0924\u093e \u0926\u0930",
     zh = "\u671f\u95f4\u6210\u529f\u7387",
     ja = "\u671f\u9593\u306e\u6210\u529f\u7387",
     ar = "\u0646\u0633\u0628\u0629 \u0646\u062c\u0627\u062d \u0627\u0644\u0641\u062a\u0631\u0629")
addx("bs_permit",
     ne = "\u0906\u0930\u094b\u0939\u0923 \u0905\u0928\u0941\u092e\u0924\u093f %s",
     zh = "%s \u5e74\u767b\u5c71\u8bb8\u53ef\u8bc1",
     ja = "%s \u5e74\u306e\u767b\u5c71\u8a31\u53ef",
     ar = "\u062a\u0635\u0627\u0631\u064a\u062d \u0627\u0644\u062a\u0633\u0644\u0642 %s")
addx("sb_menu",
     ne = "\u092e\u0941\u0916\u094d\u092f \u092e\u0947\u0928\u0941",
     zh = "\u4e3b\u83dc\u5355",
     ja = "\u30e1\u30a4\u30f3\u30e1\u30cb\u30e5\u30fc",
     ar = "\u0627\u0644\u0642\u0627\u0626\u0645\u0629 \u0627\u0644\u0631\u0626\u064a\u0633\u064a\u0629")
addx("sb_filter",
     ne = "\u0921\u093e\u091f\u093e \u092b\u093f\u0932\u094d\u091f\u0930",
     zh = "\u6570\u636e\u7b5b\u9009",
     ja = "\u30c7\u30fc\u30bf\u30d5\u30a3\u30eb\u30bf\u30fc",
     ar = "\u0645\u0631\u0634\u062d \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a")
addx("sb_snap",
     ne = "\u0905\u0935\u0927\u093f\u0915\u094b \u091d\u0932\u0915",
     zh = "\u671f\u95f4\u5feb\u7167",
     ja = "\u671f\u9593\u30b9\u30ca\u30c3\u30d7\u30b7\u30e7\u30c3\u30c8",
     ar = "\u0644\u0645\u062d\u0629 \u0639\u0646 \u0627\u0644\u0641\u062a\u0631\u0629")
addx("sb_succ",
     ne = "\u0938\u092b\u0932\u0924\u093e",
     zh = "\u6210\u529f\u7387",
     ja = "\u6210\u529f",
     ar = "\u0646\u062c\u0627\u062d")
addx("sb_sum",
     ne = "\u0936\u093f\u0916\u0930",
     zh = "\u767b\u9876",
     ja = "\u767b\u9802",
     ar = "\u0627\u0644\u0642\u0645\u0645")
addx("sb_dead",
     ne = "\u092e\u0943\u0924\u094d\u092f\u0941",
     zh = "\u6b7b\u4ea1",
     ja = "\u6b7b\u4ea1",
     ar = "\u0627\u0644\u0648\u0641\u064a\u0627\u062a")
addx("sb_try",
     ne = "\u092a\u094d\u0930\u092f\u093e\u0938",
     zh = "\u5c1d\u8bd5",
     ja = "\u6311\u6226",
     ar = "\u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a")
addx("sb_time",
     ne = "\u0939\u093f\u092e\u093e\u0932\u092f\u0915\u094b \u0938\u092e\u092f",
     zh = "\u559c\u9a6c\u62c9\u96c5\u65f6\u95f4",
     ja = "\u30d2\u30de\u30e9\u30e4\u6642\u9593",
     ar = "\u062a\u0648\u0642\u064a\u062a \u0627\u0644\u0647\u064a\u0645\u0627\u0644\u0627\u064a\u0627")
addx("sb_route",
     ne = "\u0936\u093f\u0916\u0930\u0938\u092e\u094d\u092e\u0915\u094b \u092e\u093e\u0930\u094d\u0917",
     zh = "\u767b\u9876\u8def\u7ebf",
     ja = "\u5c71\u9802\u3078\u306e\u30eb\u30fc\u30c8",
     ar = "\u0627\u0644\u0637\u0631\u064a\u0642 \u0625\u0644\u0649 \u0627\u0644\u0642\u0645\u0629")
addx("sb_temp",
     ne = "\u0939\u093f\u092e\u093e\u0932\u092f\u0915\u094b \u0924\u093e\u092a\u0915\u094d\u0930\u092e",
     zh = "\u559c\u9a6c\u62c9\u96c5\u6c14\u6e29",
     ja = "\u30d2\u30de\u30e9\u30e4\u306e\u6c17\u6e29",
     ar = "\u062d\u0631\u0627\u0631\u0629 \u0627\u0644\u0647\u064a\u0645\u0627\u0644\u0627\u064a\u0627")
addx("sb_tsum",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0936\u093f\u0916\u0930 \u00b7 \u096e,\u096e\u096a\u096f \u092e\u093f",
     zh = "\u73e0\u5cf0\u5cf0\u9876 \u00b7 8,849 \u7c73",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u5c71\u9802 \u00b7 8,849 m",
     ar = "\u0642\u0645\u0629 \u0625\u064a\u0641\u0631\u0633\u062a \u00b7 8,849 \u0645")
addx("sb_tbc",
     ne = "\u092c\u0947\u0938 \u0915\u094d\u092f\u093e\u092e\u094d\u092a \u00b7 \u096b,\u0969\u096c\u096a \u092e\u093f",
     zh = "\u5927\u672c\u8425 \u00b7 5,364 \u7c73",
     ja = "\u30d9\u30fc\u30b9\u30ad\u30e3\u30f3\u30d7 \u00b7 5,364 m",
     ar = "\u0627\u0644\u0645\u0639\u0633\u0643\u0631 \u0627\u0644\u0623\u0633\u0627\u0633\u064a \u00b7 5,364 \u0645")
addx("sb_wind",
     ne = "\u0936\u093f\u0916\u0930\u092e\u093e \u0939\u093e\u0935\u093e",
     zh = "\u5cf0\u9876\u98ce\u901f",
     ja = "\u5c71\u9802\u306e\u98a8",
     ar = "\u0631\u064a\u0627\u062d \u0627\u0644\u0642\u0645\u0629")
addx("sb_tnote",
     ne = "Open-Meteo \u0915\u094b \u092a\u094d\u0930\u0924\u094d\u092f\u0915\u094d\u0937 \u0921\u093e\u091f\u093e (\u092e\u094c\u0938\u092e \u092e\u094b\u0921\u0947\u0932), \u0939\u0930\u0947\u0915 \u0967\u096b \u092e\u093f\u0928\u0947\u091f\u092e\u093e \u0905\u0926\u094d\u092f\u093e\u0935\u0927\u093f\u0915\u0964",
     zh = "Open-Meteo \u5b9e\u65f6\u6570\u636e\uff08\u5929\u6c14\u6a21\u578b\uff09\uff0c\u6bcf 15 \u5206\u949f\u66f4\u65b0\u4e00\u6b21\u3002",
     ja = "Open-Meteo \u306e\u30e9\u30a4\u30d6\u30c7\u30fc\u30bf\uff08\u6c17\u8c61\u30e2\u30c7\u30eb\uff09\u300115 \u5206\u3054\u3068\u306b\u66f4\u65b0\u3002",
     ar = "\u0628\u064a\u0627\u0646\u0627\u062a \u0645\u0628\u0627\u0634\u0631\u0629 \u0645\u0646 Open-Meteo (\u0646\u0645\u0648\u0630\u062c \u0637\u0642\u0633)\u060c \u062a\u064f\u062d\u062f\u064e\u0651\u062b \u0643\u0644 15 \u062f\u0642\u064a\u0642\u0629.")
addx("sig_a",
     ne = "\u092a\u094d\u092f\u093e\u0915\u0947\u091c \u092e\u0942\u0932\u094d\u092f %s \u092a\u0930\u093f\u0935\u0930\u094d\u0924\u0928 \u092d\u092f\u094b (USD %s, %s \u092e\u093e \u2192 USD %s, %s \u092e\u093e); \u0905\u0928\u0941\u092e\u093e\u0928\u093f\u0924 \u092c\u091c\u093e\u0930 \u092e\u0942\u0932\u094d\u092f %s \u092a\u0930\u093f\u0935\u0930\u094d\u0924\u0928 \u092d\u0908 USD %s \u092e\u093f\u0932\u093f\u092f\u0928 \u092a\u0941\u0917\u094d\u092f\u094b\u0964 \u0905\u0928\u0941\u092e\u0924\u093f \u092c\u093e\u0939\u0947\u0915\u0915\u094b \u0938\u0947\u0935\u093e \u0939\u093f\u0938\u094d\u0938\u093e %s%% \u092c\u093e\u091f %s%% \u092e\u093e \u0938\u0930\u094d\u200d\u092f\u094b\u0964",
     zh = "\u5957\u9910\u4ef7\u683c\u53d8\u5316 %s\uff08%s \u7f8e\u5143\uff0c%s \u5e74 \u2192 %s \u7f8e\u5143\uff0c%s \u5e74\uff09\uff1b\u4f30\u8ba1\u5e02\u573a\u4ef7\u503c\u53d8\u5316 %s\uff0c\u8fbe\u5230 %s \u767e\u4e07\u7f8e\u5143\u3002\u8bb8\u53ef\u8bc1\u4ee5\u5916\u7684\u670d\u52a1\u5360\u6bd4\u4ece %s%% \u53d8\u4e3a %s%%\u3002",
     ja = "\u30d1\u30c3\u30b1\u30fc\u30b8\u4fa1\u683c\u306f %s \u5909\u5316\uff08USD %s\u30fb%s \u5e74 \u2192 USD %s\u30fb%s \u5e74\uff09\u3002\u63a8\u5b9a\u5e02\u5834\u898f\u6a21\u306f %s \u5909\u5316\u3057 USD %s \u767e\u4e07\u306b\u3002\u8a31\u53ef\u6599\u4ee5\u5916\u306e\u30b5\u30fc\u30d3\u30b9\u6bd4\u7387\u306f %s%% \u304b\u3089 %s%% \u3078\u3002",
     ar = "\u062a\u063a\u064a\u0651\u0631 \u0633\u0639\u0631 \u0627\u0644\u0628\u0627\u0642\u0629 \u0628\u0646\u0633\u0628\u0629 %s (\u0645\u0646 %s \u062f\u0648\u0644\u0627\u0631 \u0641\u064a %s \u0625\u0644\u0649 %s \u062f\u0648\u0644\u0627\u0631 \u0641\u064a %s)\u061b \u0648\u062a\u063a\u064a\u0651\u0631\u062a \u0627\u0644\u0642\u064a\u0645\u0629 \u0627\u0644\u0633\u0648\u0642\u064a\u0629 \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629 \u0628\u0646\u0633\u0628\u0629 %s \u0644\u062a\u0628\u0644\u063a %s \u0645\u0644\u064a\u0648\u0646 \u062f\u0648\u0644\u0627\u0631. \u0648\u0627\u0646\u062a\u0642\u0644\u062a \u062d\u0635\u0629 \u0627\u0644\u062e\u062f\u0645\u0629 \u062e\u0627\u0631\u062c \u0627\u0644\u062a\u0635\u0627\u0631\u064a\u062d \u0645\u0646 %s%% \u0625\u0644\u0649 %s%%.")
addx("sig_b",
     ne = "\u0938\u0917\u0930\u092e\u093e\u0925\u093e \u0915\u094d\u0937\u0947\u0924\u094d\u0930\u0915\u093e \u092a\u0930\u094d\u092f\u091f\u0915 %s (%s \u092e\u093e), \u0906\u0930\u094b\u0939\u0923 \u092a\u094d\u0930\u092f\u093e\u0938\u0915\u094b \u0915\u0930\u093f\u092c %s\u00d7 ; \u0909\u091a\u094d\u091a\u0924\u092e \u0905\u0935\u0938\u094d\u0925\u093e\u0915\u094b \u0924\u0941\u0932\u0928\u093e\u092e\u093e %s (%s, %s \u092e\u093e)\u0964 \u0936\u093f\u0916\u0930 \u0928\u092a\u0941\u0917\u0947\u0915\u093e \u092a\u0930\u094d\u092f\u091f\u0915: %s\u0964",
     zh = "\u73e0\u5cf0\u5730\u533a\u6e38\u5ba2\u5171 %s \u4eba\uff08%s \u5e74\uff09\uff0c\u7ea6\u4e3a\u6500\u767b\u5c1d\u8bd5\u6b21\u6570\u7684 %s \u500d\uff1b\u8f83\u5cf0\u503c\u53d8\u5316 %s\uff08%s \u4eba\uff0c%s \u5e74\uff09\u3002\u672a\u767b\u9876\u6e38\u5ba2\uff1a%s\u3002",
     ja = "\u30a8\u30d9\u30ec\u30b9\u30c8\u5730\u57df\u306e\u89b3\u5149\u5ba2\u306f %s \u4eba\uff08%s \u5e74\uff09\u3067\u3001\u767b\u5c71\u6311\u6226\u6570\u306e\u7d04 %s \u500d\u3002\u30d4\u30fc\u30af\u6bd4 %s\uff08%s \u4eba\u3001%s \u5e74\uff09\u3002\u767b\u9802\u3057\u306a\u304b\u3063\u305f\u89b3\u5149\u5ba2\uff1a%s \u4eba\u3002",
     ar = "\u0628\u0644\u063a \u0639\u062f\u062f \u0633\u064a\u0627\u062d \u0645\u0646\u0637\u0642\u0629 \u0625\u064a\u0641\u0631\u0633\u062a %s \u0641\u064a %s\u060c \u0623\u064a \u0646\u062d\u0648 %s\u00d7 \u0639\u062f\u062f \u0645\u062d\u0627\u0648\u0644\u0627\u062a \u0627\u0644\u062a\u0633\u0644\u0642\u061b \u0628\u062a\u063a\u064a\u0651\u0631 %s \u0645\u0642\u0627\u0631\u0646\u0629\u064b \u0628\u0627\u0644\u0630\u0631\u0648\u0629 (%s \u0641\u064a %s). \u0627\u0644\u0633\u064a\u0627\u062d \u0627\u0644\u0630\u064a\u0646 \u0644\u0645 \u064a\u0628\u0644\u063a\u0648\u0627 \u0627\u0644\u0642\u0645\u0629: %s.")
addx("sig_c",
     ne = "\u0909\u0920\u093e\u0907\u090f\u0915\u094b \u092b\u094b\u0939\u094b\u0930 %s \u091f\u0928 (%s) \u092c\u093e\u091f %s \u091f\u0928 (%s) \u092a\u0941\u0917\u094d\u092f\u094b, \u0915\u0930\u093f\u092c %s \u0917\u0941\u0923\u093e; \u0905\u0928\u0941\u092e\u093e\u0928\u093f\u0924 \u092e\u094c\u0938\u092e\u0940 \u092b\u094b\u0939\u094b\u0930 %s\u0964",
     zh = "\u6e05\u8fd0\u5783\u573e\u4ece %s \u5428\uff08%s \u5e74\uff09\u53d8\u4e3a %s \u5428\uff08%s \u5e74\uff09\uff0c\u7ea6 %s \u500d\uff1b\u4f30\u8ba1\u5b63\u8282\u6027\u5783\u573e\u4e3a %s\u3002",
     ja = "\u56de\u53ce\u3054\u307f\u306f %s \u30c8\u30f3\uff08%s \u5e74\uff09\u304b\u3089 %s \u30c8\u30f3\uff08%s \u5e74\uff09\u3078\u3001\u7d04 %s \u500d\u3002\u5b63\u7bc0\u3054\u307f\u306e\u63a8\u5b9a\u306f %s\u3002",
     ar = "\u062a\u063a\u064a\u0651\u0631\u062a \u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u064f\u0632\u0627\u0644\u0629 \u0645\u0646 %s \u0637\u0646 (%s) \u0625\u0644\u0649 %s \u0637\u0646 (%s)\u060c \u0623\u064a \u0646\u062d\u0648 %s \u0645\u0631\u0629\u061b \u0648\u0627\u0644\u0646\u0641\u0627\u064a\u0627\u062a \u0627\u0644\u0645\u0648\u0633\u0645\u064a\u0629 \u0627\u0644\u0645\u0642\u062f\u0651\u0631\u0629 %s.")
addx("sig_d",
     ne = "\u0915\u093e\u092e\u0926\u093e\u0930 \u0938\u0902\u0916\u094d\u092f\u093e %s \u0932\u0947 \u092c\u0926\u0932\u093f\u092f\u094b (%s \u2192 %s, %s\u2013%s) \u0930 \u0936\u0947\u0930\u094d\u092a\u093e \u092d\u0930\u093f\u092f\u093e\u0915\u094b \u0906\u092e\u094d\u0926\u093e\u0928\u0940 %s \u0932\u0947 \u092c\u0926\u0932\u093f\u092f\u094b (USD %s \u2192 USD %s)\u0964 \u0914\u0938\u0924\u092e\u093e \u092a\u094d\u0930\u0924\u093f \u0935\u093f\u0926\u0947\u0936\u0940 \u0917\u094d\u0930\u093e\u0939\u0915 %s \u0938\u0939\u092f\u094b\u0917\u0940 \u0915\u0930\u094d\u092e\u091a\u093e\u0930\u0940 \u091b\u0928\u094d\u0964",
     zh = "\u5de5\u4f5c\u4eba\u5458\u6570\u91cf\u53d8\u5316 %s\uff08%s \u2192 %s\uff0c%s\u2013%s \u5e74\uff09\uff0c\u590f\u5c14\u5df4\u80cc\u592b\u6536\u5165\u53d8\u5316 %s\uff08USD %s \u2192 USD %s\uff09\u3002\u5e73\u5747\u6bcf\u4f4d\u5916\u56fd\u5ba2\u6237\u914d\u5907 %s \u540d\u540e\u52e4\u4eba\u5458\u3002",
     ja = "\u52b4\u50cd\u8005\u6570\u306f %s \u5909\u5316\uff08%s \u2192 %s\u3001%s\u2013%s \u5e74\uff09\u3001\u30b7\u30a7\u30eb\u30d1\u30fb\u30dd\u30fc\u30bf\u30fc\u306e\u53ce\u5165\u306f %s \u5909\u5316\uff08USD %s \u2192 USD %s\uff09\u3002\u5916\u56fd\u4eba\u9867\u5ba2 1 \u4eba\u3042\u305f\u308a\u5e73\u5747 %s \u4eba\u306e\u30b5\u30dd\u30fc\u30c8\u30b9\u30bf\u30c3\u30d5\u304c\u3044\u307e\u3059\u3002",
     ar = "\u062a\u063a\u064a\u0651\u0631 \u0639\u062f\u062f \u0627\u0644\u0639\u0645\u0627\u0644 \u0628\u0646\u0633\u0628\u0629 %s (%s \u2190 %s\u060c %s\u2013%s) \u0648\u062a\u063a\u064a\u0651\u0631 \u062f\u062e\u0644 \u062d\u0645\u0651\u0627\u0644\u064a \u0627\u0644\u0634\u064a\u0631\u0628\u0627 \u0628\u0646\u0633\u0628\u0629 %s (%s \u062f\u0648\u0644\u0627\u0631 \u2190 %s \u062f\u0648\u0644\u0627\u0631). \u0648\u0641\u064a \u0627\u0644\u0645\u062a\u0648\u0633\u0637 \u0647\u0646\u0627\u0643 %s \u0645\u0646 \u0637\u0627\u0642\u0645 \u0627\u0644\u062f\u0639\u0645 \u0644\u0643\u0644 \u0639\u0645\u064a\u0644 \u0623\u062c\u0646\u0628\u064a.")
addx("sig_e",
     ne = "\u092e\u0943\u0924\u094d\u092f\u0941 %s \u091c\u0928\u093e (%s%%) \u092d\u092f\u094b (%s), \u0909\u091a\u094d\u091a\u0924\u092e %s \u091c\u0928\u093e (%s%%) \u0925\u093f\u092f\u094b (%s); \u0906\u0930\u094b\u0939\u0923 \u092a\u094d\u0930\u092f\u093e\u0938 %s \u0932\u0947 \u092c\u0926\u0932\u093f\u092f\u094b (%s \u0926\u0947\u0916\u093f)\u0964",
     zh = "\u6b7b\u4ea1 %s \u4eba\uff08%s%%\uff0c%s \u5e74\uff09\uff0c\u5cf0\u503c\u4e3a %s \u4eba\uff08%s%%\uff0c%s \u5e74\uff09\uff1b\u6500\u767b\u5c1d\u8bd5\u53d8\u5316 %s\uff08\u81ea %s \u5e74\u8d77\uff09\u3002",
     ja = "\u6b7b\u4ea1\u8005\u306f %s \u4eba\uff08%s%%\u3001%s \u5e74\uff09\u3001\u30d4\u30fc\u30af\u306f %s \u4eba\uff08%s%%\u3001%s \u5e74\uff09\u3002\u767b\u5c71\u6311\u6226\u6570\u306f %s \u5909\u5316\uff08%s \u5e74\u4ee5\u964d\uff09\u3002",
     ar = "\u0628\u0644\u063a\u062a \u0627\u0644\u0648\u0641\u064a\u0627\u062a %s (%s%%) \u0641\u064a %s\u060c \u0645\u0642\u0627\u0628\u0644 \u0630\u0631\u0648\u0629 %s (%s%%) \u0641\u064a %s\u061b \u0648\u062a\u063a\u064a\u0651\u0631\u062a \u0645\u062d\u0627\u0648\u0644\u0627\u062a \u0627\u0644\u062a\u0633\u0644\u0642 \u0628\u0646\u0633\u0628\u0629 %s \u0645\u0646\u0630 %s.")
addx("sig_f",
     ne = "\u0906\u0930\u094b\u0939\u0923 \u092a\u094d\u0930\u092f\u093e\u0938 %s \u0932\u0947 \u092c\u0926\u0932\u093f\u092f\u094b (%s \u2192 %s, %s\u2013%s) \u0930 \u0935\u093f\u0926\u0947\u0936\u0940 \u0906\u0930\u094b\u0939\u0923 \u0905\u0928\u0941\u092e\u0924\u093f %s \u0932\u0947 \u092c\u0926\u0932\u093f\u092f\u094b; \u092c\u0922\u094d\u0926\u094b \u0938\u0902\u0916\u094d\u092f\u093e\u0932\u0947 \u0905\u0928\u0941\u092e\u0924\u093f, \u0932\u091c\u093f\u0938\u094d\u091f\u093f\u0915 \u0930 \u0938\u091e\u094d\u091a\u093e\u0930\u0915\u094b \u0905\u091d \u0935\u094d\u092f\u0935\u0938\u094d\u0925\u093f\u0924 \u0938\u092e\u0928\u094d\u0935\u092f \u092e\u093e\u0917\u094d\u091b\u0964",
     zh = "\u6500\u767b\u5c1d\u8bd5\u53d8\u5316 %s\uff08%s \u2192 %s\uff0c%s\u2013%s \u5e74\uff09\uff0c\u5916\u56fd\u767b\u5c71\u8bb8\u53ef\u8bc1\u53d8\u5316 %s\uff1b\u89c4\u6a21\u6269\u5927\u9700\u8981\u66f4\u7cfb\u7edf\u7684\u8bb8\u53ef\u3001\u7269\u6d41\u4e0e\u6c9f\u901a\u534f\u8c03\u3002",
     ja = "\u767b\u5c71\u6311\u6226\u6570\u306f %s \u5909\u5316\uff08%s \u2192 %s\u3001%s\u2013%s \u5e74\uff09\u3001\u5916\u56fd\u4eba\u767b\u5c71\u8a31\u53ef\u306f %s \u5909\u5316\u3002\u898f\u6a21\u306e\u62e1\u5927\u306b\u3088\u308a\u3001\u8a31\u53ef\u30fb\u7269\u6d41\u30fb\u9023\u7d61\u306e\u3088\u308a\u4f53\u7cfb\u7684\u306a\u8abf\u6574\u304c\u6c42\u3081\u3089\u308c\u307e\u3059\u3002",
     ar = "\u062a\u063a\u064a\u0651\u0631\u062a \u0645\u062d\u0627\u0648\u0644\u0627\u062a \u0627\u0644\u062a\u0633\u0644\u0642 \u0628\u0646\u0633\u0628\u0629 %s (%s \u2190 %s\u060c %s\u2013%s) \u0648\u062a\u063a\u064a\u0651\u0631\u062a \u062a\u0635\u0627\u0631\u064a\u062d \u0627\u0644\u062a\u0633\u0644\u0642 \u0627\u0644\u0623\u062c\u0646\u0628\u064a\u0629 \u0628\u0646\u0633\u0628\u0629 %s\u061b \u0648\u064a\u062a\u0637\u0644\u0628 \u062a\u0632\u0627\u064a\u062f \u0627\u0644\u0623\u0639\u062f\u0627\u062f \u062a\u0646\u0633\u064a\u0642\u064b\u0627 \u0623\u0643\u062b\u0631 \u062a\u0646\u0638\u064a\u0645\u064b\u0627 \u0644\u0644\u062a\u0635\u0627\u0631\u064a\u062d \u0648\u0627\u0644\u062e\u062f\u0645\u0627\u062a \u0627\u0644\u0644\u0648\u062c\u0633\u062a\u064a\u0629 \u0648\u0627\u0644\u0627\u062a\u0635\u0627\u0644\u0627\u062a.")
addx("rk_1",
     ne = "\u0928\u093f\u092f\u092e\u0928: \u0905\u0928\u0941\u092e\u0924\u093f \u0936\u0941\u0932\u094d\u0915 \u092a\u0942\u0930\u093e \u0921\u093e\u091f\u093e\u092e\u093e \u092a\u094d\u0930\u0924\u093f \u0935\u094d\u092f\u0915\u094d\u0924\u093f USD %s \u092e\u093e \u0938\u094d\u0925\u093f\u0930 \u091b; \u0905\u0928\u0941\u092e\u0924\u093f \u0935\u093e \u0915\u094b\u091f\u093e \u0928\u0940\u0924\u093f\u092e\u093e \u092a\u0930\u093f\u0935\u0930\u094d\u0924\u0928\u0932\u0947 \u0924\u0941\u0930\u0941\u0928\u094d\u0924\u0948 \u0916\u0930\u094d\u091a \u0930 \u092e\u093e\u0917 \u092c\u0926\u0932\u094d\u0928 \u0938\u0915\u094d\u091b\u0964",
     zh = "\u76d1\u7ba1\uff1a\u8bb8\u53ef\u8bc1\u8d39\u5728\u6574\u4e2a\u6570\u636e\u4e2d\u4fdd\u6301\u6bcf\u4eba %s \u7f8e\u5143\uff1b\u8bb8\u53ef\u6216\u914d\u989d\u653f\u7b56\u7684\u53d8\u5316\u53ef\u80fd\u7acb\u5373\u6539\u53d8\u6210\u672c\u4e0e\u9700\u6c42\u3002",
     ja = "\u898f\u5236\uff1a\u8a31\u53ef\u6599\u306f\u30c7\u30fc\u30bf\u5168\u4f53\u3067 1 \u4eba\u3042\u305f\u308a USD %s \u3067\u4e00\u5b9a\u3067\u3059\u3002\u8a31\u53ef\u3084\u5272\u5f53\u653f\u7b56\u306e\u5909\u66f4\u306f\u3001\u3059\u3050\u306b\u30b3\u30b9\u30c8\u3068\u9700\u8981\u3092\u5909\u3048\u308b\u53ef\u80fd\u6027\u304c\u3042\u308a\u307e\u3059\u3002",
     ar = "\u0627\u0644\u062a\u0646\u0638\u064a\u0645: \u062a\u0628\u0642\u0649 \u0631\u0633\u0648\u0645 \u0627\u0644\u062a\u0635\u0631\u064a\u062d %s \u062f\u0648\u0644\u0627\u0631 \u0644\u0644\u0641\u0631\u062f \u0637\u0648\u0627\u0644 \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a\u061b \u0648\u0623\u064a \u062a\u063a\u064a\u064a\u0631 \u0641\u064a \u0633\u064a\u0627\u0633\u0629 \u0627\u0644\u062a\u0635\u0627\u0631\u064a\u062d \u0623\u0648 \u0627\u0644\u062d\u0635\u0635 \u0642\u062f \u064a\u0639\u064a\u062f \u062a\u0634\u0643\u064a\u0644 \u0627\u0644\u062a\u0643\u0627\u0644\u064a\u0641 \u0648\u0627\u0644\u0637\u0644\u0628 \u0641\u0648\u0631\u064b\u0627.")
addx("rk_2",
     ne = "\u092c\u093e\u0939\u094d\u092f \u091d\u091f\u094d\u0915\u093e: \u0968\u0966\u0968\u0966 \u092e\u093e \u0915\u0947\u0935\u0932 %s \u092a\u094d\u0930\u092f\u093e\u0938 \u0930 \u0928\u0947\u092a\u093e\u0932\u0915\u094b \u0930\u093e\u091c\u0938\u094d\u0935 USD %s \u092e\u093f\u0932\u093f\u092f\u0928 \u0925\u093f\u092f\u094b (\u0915\u094b\u092d\u093f\u0921-\u0967\u096f \u092e\u0939\u093e\u092e\u093e\u0930\u0940)\u0964 \u0935\u094d\u092f\u0935\u0938\u093e\u092f \u090f\u0909\u091f\u0948 \u0917\u0928\u094d\u0924\u0935\u094d\u092f \u0930 \u0938\u093f\u091c\u0928\u092e\u093e \u0927\u0947\u0930\u0948 \u0928\u093f\u0930\u094d\u092d\u0930 \u091b\u0964",
     zh = "\u5916\u90e8\u51b2\u51fb\uff1a2020 \u5e74\u4ec5\u6709 %s \u6b21\u6500\u767b\u5c1d\u8bd5\uff0c\u5c3c\u6cca\u5c14\u6536\u5165\u4e3a %s \u767e\u4e07\u7f8e\u5143\uff08\u65b0\u51a0\u75ab\u60c5\uff09\u3002\u4e1a\u52a1\u9ad8\u5ea6\u4f9d\u8d56\u5355\u4e00\u76ee\u7684\u5730\u548c\u5b63\u8282\u3002",
     ja = "\u5916\u7684\u30b7\u30e7\u30c3\u30af\uff1a2020 \u5e74\u306e\u6311\u6226\u6570\u306f\u308f\u305a\u304b %s\u3001\u30cd\u30d1\u30fc\u30eb\u306e\u53ce\u5165\u306f USD %s \u767e\u4e07\u3067\u3057\u305f\uff08\u65b0\u578b\u30b3\u30ed\u30ca\uff09\u3002\u4e8b\u696d\u306f\u5358\u4e00\u306e\u76ee\u7684\u5730\u3068\u30b7\u30fc\u30ba\u30f3\u306b\u5927\u304d\u304f\u4f9d\u5b58\u3057\u3066\u3044\u307e\u3059\u3002",
     ar = "\u0627\u0644\u0635\u062f\u0645\u0627\u062a \u0627\u0644\u062e\u0627\u0631\u062c\u064a\u0629: \u0641\u064a 2020 \u0644\u0645 \u062a\u062a\u062c\u0627\u0648\u0632 \u0627\u0644\u0645\u062d\u0627\u0648\u0644\u0627\u062a %s \u0648\u0628\u0644\u063a\u062a \u0625\u064a\u0631\u0627\u062f\u0627\u062a \u0646\u064a\u0628\u0627\u0644 %s \u0645\u0644\u064a\u0648\u0646 \u062f\u0648\u0644\u0627\u0631 (\u062c\u0627\u0626\u062d\u0629 \u0643\u0648\u0641\u064a\u062f-19). \u064a\u0639\u062a\u0645\u062f \u0627\u0644\u0646\u0634\u0627\u0637 \u0628\u0634\u062f\u0629 \u0639\u0644\u0649 \u0648\u062c\u0647\u0629 \u0648\u0627\u062d\u062f\u0629 \u0648\u0645\u0648\u0633\u0645 \u0648\u0627\u062d\u062f.")
addx("rk_3",
     ne = "\u0938\u0941\u0930\u0915\u094d\u0937\u093e \u0930 \u092a\u094d\u0930\u0924\u093f\u0937\u094d\u0920\u093e: %s \u091c\u0928\u093e\u0915\u094b \u0909\u091a\u094d\u091a\u0924\u092e \u092e\u0943\u0924\u094d\u092f\u0941 (%s%%, %s \u092e\u093e) \u0932\u0947 \u0917\u094d\u0930\u093e\u0939\u0915\u0915\u094b \u0935\u093f\u0936\u094d\u0935\u093e\u0938\u092e\u093e \u0905\u0938\u0930 \u092a\u093e\u0930\u094d\u0928 \u0930 \u092c\u0940\u092e\u093e \u0916\u0930\u094d\u091a \u092c\u0922\u093e\u0909\u0928 \u0938\u0915\u094d\u091b\u0964",
     zh = "\u5b89\u5168\u4e0e\u58f0\u8a89\uff1a\u6b7b\u4ea1\u4eba\u6570\u5cf0\u503c %s \u4eba\uff08%s%%\uff0c%s \u5e74\uff09\u53ef\u80fd\u635f\u5bb3\u5ba2\u6237\u4fe1\u4efb\u5e76\u63a8\u9ad8\u4fdd\u9669\u6210\u672c\u3002",
     ja = "\u5b89\u5168\u3068\u8a55\u5224\uff1a\u6b7b\u4ea1\u8005\u306e\u30d4\u30fc\u30af %s \u4eba\uff08%s%%\u3001%s \u5e74\uff09\u306f\u9867\u5ba2\u306e\u4fe1\u983c\u3092\u640d\u306d\u3001\u4fdd\u967a\u6599\u3092\u62bc\u3057\u4e0a\u3052\u308b\u304a\u305d\u308c\u304c\u3042\u308a\u307e\u3059\u3002",
     ar = "\u0627\u0644\u0633\u0644\u0627\u0645\u0629 \u0648\u0627\u0644\u0633\u0645\u0639\u0629: \u0642\u062f \u062a\u0624\u062f\u064a \u0630\u0631\u0648\u0629 \u0627\u0644\u0648\u0641\u064a\u0627\u062a \u0627\u0644\u0628\u0627\u0644\u063a\u0629 %s (%s%%) \u0641\u064a %s \u0625\u0644\u0649 \u0627\u0644\u0625\u0636\u0631\u0627\u0631 \u0628\u062b\u0642\u0629 \u0627\u0644\u0639\u0645\u0644\u0627\u0621 \u0648\u0631\u0641\u0639 \u062a\u0643\u0627\u0644\u064a\u0641 \u0627\u0644\u062a\u0623\u0645\u064a\u0646.")
addx("rk_4",
     ne = "\u0921\u093e\u091f\u093e\u0915\u094b \u0938\u0940\u092e\u093f\u0924\u0924\u093e: \u0915\u0947\u0935\u0932 %s \u0935\u0930\u094d\u0937 (\u0928\u0947\u092a\u093e\u0932 \u092a\u0915\u094d\u0937), \u0915\u0947\u0939\u0940 \u0905\u092d\u093f\u092f\u093e\u0928 \u0916\u0930\u094d\u091a \u0916\u093e\u0932\u0940 ('-') \u091b\u0928\u094d, \u0930 \u0968\u0966\u0967\u096f\u2013\u0968\u0966\u0968\u0967 \u0915\u093e \u092a\u0930\u094d\u092f\u091f\u0915 \u0905\u0902\u0915 \u0905\u0928\u094d\u092f \u0935\u0930\u094d\u0937\u0938\u0901\u0917 \u092e\u0947\u0932 \u0916\u093e\u0901\u0926\u0948\u0928\u0928\u094d\u0964 \u0938\u092c\u0948 \u0905\u0902\u0915\u0932\u093e\u0908 \u0938\u0902\u0915\u0947\u0924 \u092e\u093e\u0924\u094d\u0930 \u092e\u093e\u0928\u094d\u0928\u0941\u0939\u094b\u0938\u094d, \u0932\u0917\u093e\u0928\u0940 \u0938\u0932\u094d\u0932\u093e\u0939 \u0939\u094b\u0907\u0928\u0964",
     zh = "\u6570\u636e\u5c40\u9650\uff1a\u4ec5 %s \u5e74\u6570\u636e\uff08\u5c3c\u6cca\u5c14\u4e00\u4fa7\uff09\uff0c\u90e8\u5206\u63a2\u9669\u8d39\u7528\u7f3a\u5931\uff08\u201c-\u201d\uff09\uff0c\u4e14 2019\u20132021 \u5e74\u6e38\u5ba2\u6570\u636e\u4e0e\u5176\u4ed6\u5e74\u4efd\u4e0d\u4e00\u81f4\u3002\u6240\u6709\u6570\u5b57\u4ec5\u4f9b\u53c2\u8003\uff0c\u4e0d\u6784\u6210\u6295\u8d44\u5efa\u8bae\u3002",
     ja = "\u30c7\u30fc\u30bf\u306e\u9650\u754c\uff1a%s \u5e74\u5206\u306e\u307f\uff08\u30cd\u30d1\u30fc\u30eb\u5074\uff09\u3001\u4e00\u90e8\u306e\u9060\u5f81\u8cbb\u7528\u306f\u7a7a\u6b04\uff08\u300c-\u300d\uff09\u30012019\u20132021 \u5e74\u306e\u89b3\u5149\u5ba2\u6570\u306f\u4ed6\u306e\u5e74\u3068\u6574\u5408\u3057\u306a\u3044\u3088\u3046\u306b\u898b\u3048\u307e\u3059\u3002\u3059\u3079\u3066\u306e\u6570\u5b57\u306f\u53c2\u8003\u5024\u3067\u3042\u308a\u3001\u6295\u8cc7\u52a9\u8a00\u3067\u306f\u3042\u308a\u307e\u305b\u3093\u3002",
     ar = "\u0642\u064a\u0648\u062f \u0627\u0644\u0628\u064a\u0627\u0646\u0627\u062a: %s \u0633\u0646\u0648\u0627\u062a \u0641\u0642\u0637 (\u0627\u0644\u062c\u0627\u0646\u0628 \u0627\u0644\u0646\u064a\u0628\u0627\u0644\u064a)\u060c \u0648\u0628\u0639\u0636 \u062a\u0643\u0627\u0644\u064a\u0641 \u0627\u0644\u0628\u0639\u062b\u0627\u062a \u0641\u0627\u0631\u063a\u0629 ('-')\u060c \u0648\u062a\u0628\u062f\u0648 \u0623\u0631\u0642\u0627\u0645 \u0627\u0644\u0633\u064a\u0627\u062d 2019\u20132021 \u063a\u064a\u0631 \u0645\u062a\u0633\u0642\u0629 \u0645\u0639 \u0628\u0642\u064a\u0629 \u0627\u0644\u0633\u0646\u0648\u0627\u062a. \u0627\u0639\u062a\u0628\u0631 \u062c\u0645\u064a\u0639 \u0627\u0644\u0623\u0631\u0642\u0627\u0645 \u0625\u0631\u0634\u0627\u062f\u064a\u0629 \u0648\u0644\u064a\u0633\u062a \u0646\u0635\u064a\u062d\u0629 \u0627\u0633\u062a\u062b\u0645\u0627\u0631\u064a\u0629.")
addx("tk_lbl",
     ne = "\u0924\u0925\u094d\u092f",
     zh = "\u77e5\u8bc6",
     ja = "\u8c46\u77e5\u8b58",
     ar = "\u062d\u0642\u0627\u0626\u0642")
addx("rt_summit",
     ne = "\u0936\u093f\u0916\u0930",
     zh = "\u5cf0\u9876",
     ja = "\u5c71\u9802",
     ar = "\u0627\u0644\u0642\u0645\u0629")
addx("rt_dz",
     ne = "\u092e\u0943\u0924\u094d\u092f\u0941 \u0915\u094d\u0937\u0947\u0924\u094d\u0930 \u00b7 \u096e,\u0966\u0966\u0966 \u092e\u093f+",
     zh = "\u6b7b\u4ea1\u5730\u5e26 \u00b7 8,000 \u7c73\u4ee5\u4e0a",
     ja = "\u30c7\u30b9\u30be\u30fc\u30f3 \u00b7 8,000 m \u4ee5\u4e0a",
     ar = "\u0645\u0646\u0637\u0642\u0629 \u0627\u0644\u0645\u0648\u062a \u00b7 +8,000 \u0645")
addx("ph_dawn",
     ne = "\u092c\u093f\u0939\u093e\u0928\u0940",
     zh = "\u9ece\u660e",
     ja = "\u591c\u660e\u3051",
     ar = "\u0627\u0644\u0641\u062c\u0631")
addx("ph_morning",
     ne = "\u092c\u093f\u0939\u093e\u0928",
     zh = "\u4e0a\u5348",
     ja = "\u671d",
     ar = "\u0627\u0644\u0635\u0628\u0627\u062d")
addx("ph_day",
     ne = "\u092e\u0927\u094d\u092f\u093e\u0928\u094d\u0939",
     zh = "\u6b63\u5348",
     ja = "\u663c",
     ar = "\u0627\u0644\u0638\u0647\u064a\u0631\u0629")
addx("ph_afternoon",
     ne = "\u0926\u093f\u0909\u0901\u0938\u094b",
     zh = "\u4e0b\u5348",
     ja = "\u5348\u5f8c",
     ar = "\u0627\u0644\u0639\u0635\u0631")
addx("ph_dusk",
     ne = "\u0938\u093e\u0901\u091d",
     zh = "\u9ec4\u660f",
     ja = "\u5915\u66ae\u308c",
     ar = "\u0627\u0644\u063a\u0631\u0648\u0628")
addx("ph_night",
     ne = "\u0930\u093e\u0924",
     zh = "\u591c\u665a",
     ja = "\u591c",
     ar = "\u0627\u0644\u0644\u064a\u0644")
addx("ph_lbl",
     ne = "\u0939\u093f\u092e\u093e\u0932\u092f\u0915\u094b \u0938\u092e\u092f",
     zh = "\u559c\u9a6c\u62c9\u96c5\u65f6\u95f4",
     ja = "\u30d2\u30de\u30e9\u30e4\u6642\u9593",
     ar = "\u062a\u0648\u0642\u064a\u062a \u0627\u0644\u0647\u064a\u0645\u0627\u0644\u0627\u064a\u0627")
addx("u_kmh",
     ne = "\u0915\u093f.\u092e\u093f./\u0918",
     zh = "\u516c\u91cc/\u65f6",
     ja = "km/h",
     ar = "\u0643\u0645/\u0633")

# JSON kamus untuk dipakai JavaScript di browser
TR_JSON <- as.character(jsonlite::toJSON(TR, auto_unbox = TRUE))

# ---------------------------------------------------------------------
# 3. HELPER
# ---------------------------------------------------------------------
fmt <- function(x, d = 0) {
  ifelse(is.na(x), "-", formatC(x, format = "f", digits = d, big.mark = ","))
}
num  <- function(x) formatC(x, format = "g", digits = 4, big.mark = ",")
pfmt <- function(p) ifelse(is.na(p), "-", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 4)))
yr   <- function(x) as.character(as.integer(x))
# perubahan persen, aman terhadap NA/0
pc <- function(new, old) {
  if (length(new) != 1 || length(old) != 1 || is.na(new) || is.na(old) || old == 0) return(NA_real_)
  (new / old - 1) * 100
}
sg <- function(x, d = 1) ifelse(is.na(x), "-", paste0(ifelse(x >= 0, "+", ""), fmt(x, d), "%"))

# Palet "Salju Everest": batang terang (es/gletser), garis gelap (langit puncak)
COL <- list(blue   = "#4a90e2",   # biru langit
            teal   = "#7fd0f2",   # gletser
            violet = "#b3cdf2",   # es pucat
            yellow = "#0b2545",   # garis utama: biru malam puncak
            orange = "#1f4f9c",   # biru dalam
            navy   = "#13407e",   # biru navy
            red    = "#d9536f",   # bahaya (kematian) - satu-satunya aksen hangat
            grey   = "#d3e3f5")   # salju abu

# gradien ikon (dipakai di KPI, navigasi, kartu peluang)
GR <- list(
  royal   = "linear-gradient(135deg,#13407e 0%,#2f74d0 100%)",
  glacier = "linear-gradient(135deg,#1d7fc4 0%,#7fd0f2 100%)",
  summit  = "linear-gradient(135deg,#0b2545 0%,#2b5a9a 100%)",
  ice     = "linear-gradient(135deg,#4a7fc9 0%,#a9cff3 100%)",
  danger  = "linear-gradient(135deg,#b8405c 0%,#e8788f 100%)")

# Siluet pegunungan bersalju (SVG) untuk hero & latar
mtn_svg <- function(front = "rgba(255,255,255,.96)", mid = "rgba(185,220,247,.55)",
                    back = "rgba(255,255,255,.18)") {
  HTML(paste0(
    "<svg viewBox='0 0 1200 200' preserveAspectRatio='none' xmlns='http://www.w3.org/2000/svg' aria-hidden='true'>",
    "<polygon fill='", back, "' points='0,200 0,120 90,85 170,110 280,50 380,100 470,60 560,105 640,40 760,95 860,55 960,100 1060,45 1140,80 1200,70 1200,200'/>",
    "<polygon fill='", mid, "' points='0,200 0,150 120,115 230,140 360,90 450,120 600,18 700,95 790,70 900,130 1010,100 1110,135 1200,110 1200,200'/>",
    "<polygon fill='#ffffff' opacity='.95' points='566,52 600,18 636,55 622,62 610,54 598,66 584,57'/>",
    "<polygon fill='#ffffff' opacity='.85' points='340,104 360,90 381,104 370,109 360,104 350,110'/>",
    "<polygon fill='#ffffff' opacity='.85' points='772,80 790,70 808,82 798,86 790,81 781,87'/>",
    "<polygon fill='", front, "' points='0,200 0,178 140,160 260,172 420,150 560,168 700,148 860,170 1000,155 1200,172 1200,200'/>",
    "</svg>"))
}

# ---------------------------------------------------------------------
# Latar pemandangan Himalaya (SVG berlapis untuk efek parallax)
# ---------------------------------------------------------------------
scene_layer <- function(speed, inner, cls = "") {
  div(class = paste("layer", cls), `data-speed` = speed,
      HTML(paste0("<svg viewBox='0 0 1600 500' preserveAspectRatio='xMidYMax slice' xmlns:xlink='http://www.w3.org/1999/xlink' aria-hidden='true'>", inner, "</svg>")))
}
bg_scene <- function() {
  far <- paste0(
    "<defs><linearGradient id='bgFar' x1='0' y1='0' x2='0' y2='1'><stop offset='0' stop-color='#b3d0ef'/><stop offset='1' stop-color='#dcebfb'/></linearGradient></defs>",
    "<polygon fill='url(#bgFar)' points='0,320 80,290 170,305 260,250 350,280 430,230 520,265 610,215 700,250 790,200 880,240 960,190 1050,235 1150,185 1240,230 1330,195 1420,240 1510,210 1600,250 1600,500 0,500'/>",
    "<g fill='#ffffff' opacity='.75'>",
    "<polygon points='245,262 260,250 276,263 266,267 260,262 253,268'/>",
    "<polygon points='414,242 430,230 447,243 437,247 430,242 422,249'/>",
    "<polygon points='596,226 610,215 626,228 616,231 610,226 603,233'/>",
    "<polygon points='1134,197 1150,185 1166,198 1156,202 1150,197 1142,203'/>",
    "<polygon points='1314,207 1330,195 1346,208 1336,212 1330,207 1322,213'/>",
    "<polygon points='1494,222 1510,210 1525,222 1516,226 1510,221 1502,227'/></g>")
  massif <- paste0(
    "<defs>",
    "<linearGradient id='bgMas' x1='0' y1='0' x2='0' y2='1'><stop offset='0' stop-color='#ffffff'/><stop offset='.4' stop-color='#eaf3fd'/><stop offset='1' stop-color='#c6dcf3'/></linearGradient>",
    "<linearGradient id='bgShade' x1='0' y1='0' x2='0' y2='1'><stop offset='0' stop-color='#86abd8' stop-opacity='.8'/><stop offset='.6' stop-color='#a9c7e8' stop-opacity='.45'/><stop offset='1' stop-color='#cfe2f6' stop-opacity='0'/></linearGradient>",
    "<linearGradient id='bgPlume' x1='0' y1='0' x2='1' y2='0'><stop offset='0' stop-color='#ffffff' stop-opacity='.95'/><stop offset='1' stop-color='#ffffff' stop-opacity='0'/></linearGradient>",
    "<filter id='bgBlur' x='-20%' y='-50%' width='140%' height='200%'><feGaussianBlur stdDeviation='6'/></filter>",
    "</defs>",
    # kepulan salju di puncak Everest (plume) tertiup angin ke kanan
    "<path class='plume' d='M884,72 C970,34 1080,40 1220,18 C1120,72 1000,88 898,96 Z' fill='url(#bgPlume)' filter='url(#bgBlur)'/>",
    "<polygon fill='url(#bgMas)' points='0,420 120,380 260,360 380,300 470,270 560,210 650,170 720,200 790,150 880,70 940,130 1000,160 1080,120 1150,190 1230,230 1320,260 1420,300 1520,330 1600,350 1600,500 0,500'/>",
    # sisi gunung yang membelakangi matahari (bayangan, memudar ke bawah)
    "<g fill='url(#bgShade)'>",
    "<polygon points='880,70 940,130 1000,160 1022,280 985,440 872,440 876,220'/>",
    "<polygon points='1080,120 1150,190 1230,230 1252,330 1185,440 1098,440 1088,230'/>",
    "<polygon points='650,170 720,200 730,320 692,440 640,440 646,280'/>",
    "<polygon points='470,270 560,210 576,330 540,440 470,440 478,330'/></g>",
    "<g fill='none' stroke='#7fa6d1' stroke-width='1.5' stroke-linecap='round' opacity='.22'>",
    "<polyline points='880,70 868,140 850,212 828,292'/>",
    "<polyline points='880,70 906,150 932,232'/>",
    "<polyline points='1080,120 1068,190 1040,262'/>",
    "<polyline points='650,170 662,230 650,290'/></g>",
    "<g fill='#ffffff'><polygon points='862,96 880,70 900,98 890,104 880,96 870,106'/>",
    "<polygon points='1066,140 1080,120 1095,142 1086,146 1080,140 1073,148'/></g>",
    "<defs><g id='bgClimber'><circle cx='0' cy='-8.4' r='1.7' fill='#0b2545'/><rect x='-1.5' y='-6.6' width='3' height='5.2' rx='1' fill='#e8576f'/><rect x='-3' y='-6.2' width='1.7' height='3.6' rx='.6' fill='#f2b134'/><line x1='-.8' y1='-1.5' x2='-1.7' y2='1.6' stroke='#0b2545' stroke-width='1'/><line x1='.8' y1='-1.5' x2='1.7' y2='1.6' stroke='#0b2545' stroke-width='1'/><line x1='1.6' y1='-5' x2='3.4' y2='1.4' stroke='#3d5a80' stroke-width='.6'/></g></defs>",
    "<path id='bgTrail' d='M600,392 C640,350 690,318 742,272 C786,232 826,170 880,74' fill='none' stroke='#3d5a80' stroke-width='1.2' stroke-dasharray='2 4' opacity='.45'/>",
    "<use href='#bgClimber' xlink:href='#bgClimber'><animateMotion dur='84s' begin='0s' repeatCount='indefinite'><mpath href='#bgTrail' xlink:href='#bgTrail'/></animateMotion></use>",
    "<use href='#bgClimber' xlink:href='#bgClimber'><animateMotion dur='84s' begin='-14s' repeatCount='indefinite'><mpath href='#bgTrail' xlink:href='#bgTrail'/></animateMotion></use>",
    "<use href='#bgClimber' xlink:href='#bgClimber'><animateMotion dur='84s' begin='-28s' repeatCount='indefinite'><mpath href='#bgTrail' xlink:href='#bgTrail'/></animateMotion></use>",
    "<use href='#bgClimber' xlink:href='#bgClimber'><animateMotion dur='84s' begin='-42s' repeatCount='indefinite'><mpath href='#bgTrail' xlink:href='#bgTrail'/></animateMotion></use>",
    "<use href='#bgClimber' xlink:href='#bgClimber'><animateMotion dur='84s' begin='-56s' repeatCount='indefinite'><mpath href='#bgTrail' xlink:href='#bgTrail'/></animateMotion></use>",
    "<use href='#bgClimber' xlink:href='#bgClimber'><animateMotion dur='84s' begin='-70s' repeatCount='indefinite'><mpath href='#bgTrail' xlink:href='#bgTrail'/></animateMotion></use>",
    "<line x1='880' y1='72' x2='966' y2='140' stroke='#3d5a80' stroke-width='.7' opacity='.6'/><rect x='886.6' y='78.8' width='4' height='5' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='895.2' y='85.6' width='4' height='5' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='903.8' y='92.4' width='4' height='5' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/><rect x='912.4' y='99.2' width='4' height='5' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/><rect x='921.0' y='106.0' width='4' height='5' fill='#3b7bf0' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='929.6' y='112.8' width='4' height='5' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='938.2' y='119.6' width='4' height='5' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/><rect x='946.8' y='126.4' width='4' height='5' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='955.4' y='133.2' width='4' height='5' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/><line x1='880' y1='72' x2='806' y2='128' stroke='#3d5a80' stroke-width='.7' opacity='.6'/><rect x='869.8' y='78.2' width='4' height='5' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='861.6' y='84.4' width='4' height='5' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/><rect x='853.3' y='90.7' width='4' height='5' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/><rect x='845.1' y='96.9' width='4' height='5' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='836.9' y='103.1' width='4' height='5' fill='#3b7bf0' stroke='#c6dcf3' stroke-width='.3'/><rect x='828.7' y='109.3' width='4' height='5' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='820.4' y='115.6' width='4' height='5' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='812.2' y='121.8' width='4' height='5' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<line x1='880' y1='72' x2='880' y2='48' stroke='#0b2545' stroke-width='1.4'/><path class='sflag' d='M880,48 L896,52 L880,57 Z' fill='#e8576f'/>",
    "<g class='peak-lbl'>",
    "<line x1='872' y1='60' x2='842' y2='36' stroke='#3d5a80' stroke-width='.8' opacity='.6'/><text x='838' y='32' text-anchor='end'>EVEREST</text><text x='838' y='44' text-anchor='end' class='pk-alt'>8.849 m</text>",
    "<line x1='1088' y1='112' x2='1118' y2='90' stroke='#3d5a80' stroke-width='.8' opacity='.6'/><text x='1122' y='86'>LHOTSE</text><text x='1122' y='98' class='pk-alt'>8.516 m</text>",
    "<line x1='644' y1='164' x2='618' y2='142' stroke='#3d5a80' stroke-width='.8' opacity='.6'/><text x='614' y='138' text-anchor='end'>NUPTSE</text><text x='614' y='150' text-anchor='end' class='pk-alt'>7.861 m</text>",
    "</g>")
  mid <- paste0(
    "<defs><linearGradient id='bgMid' x1='0' y1='0' x2='0' y2='1'><stop offset='0' stop-color='#e8f2fd'/><stop offset='1' stop-color='#d7e8f9'/></linearGradient></defs>",
    "<polygon fill='url(#bgMid)' points='0,430 150,400 300,410 420,370 540,395 700,360 860,400 1000,370 1160,405 1300,375 1450,400 1600,380 1600,500 0,500'/>",
    # tenda-tenda base camp
    "<g class='tents' transform='matrix(.55 0 0 .55 261 176.4)'>",
    "<polygon points='520,398 530,384 540,398' fill='#f2b134'/><polygon points='546,400 557,385 568,400' fill='#e8576f'/>",
    "<polygon points='574,397 583,385 592,397' fill='#2f74d0'/><polygon points='598,401 608,388 618,401' fill='#f2b134'/>",
    "<polygon points='624,399 632,388 640,399' fill='#5fc39b'/>",
    "<line x1='518' y1='380' x2='642' y2='384' stroke='#7f95b8' stroke-width='.8'/>",
    "<g><rect x='528' y='380' width='6' height='5' fill='#4a90e2'/><rect x='548' y='381' width='6' height='5' fill='#ffffff'/>",
    "<rect x='568' y='381' width='6' height='5' fill='#e8576f'/><rect x='588' y='382' width='6' height='5' fill='#5fc39b'/>",
    "<rect x='608' y='382' width='6' height='5' fill='#f2c94c'/><rect x='626' y='383' width='6' height='5' fill='#4a90e2'/></g></g>")
  front <- paste0(
    "<defs><linearGradient id='bgFront' x1='0' y1='0' x2='0' y2='1'><stop offset='0' stop-color='#ffffff'/><stop offset='1' stop-color='#f3f8fe'/></linearGradient></defs>",
    "<polygon fill='url(#bgFront)' points='0,470 200,450 420,462 640,445 860,465 1080,448 1300,463 1600,450 1600,500 0,500'/>",
    "<path d='M0,472 C300,460 500,476 800,462 C1100,450 1300,470 1600,456' fill='none' stroke='#cfe2f6' stroke-width='2'/>",
    "<line x1='1380' y1='383' x2='1248' y2='455' stroke='#3d5a80' stroke-width='.7' opacity='.6'/><rect x='1368.7' y='387.8' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='1359.9' y='392.6' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1351.1' y='397.4' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1342.3' y='402.2' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/><rect x='1333.5' y='407.0' width='5' height='6' fill='#3b7bf0' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1324.7' y='411.8' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='1315.9' y='416.6' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1307.1' y='421.4' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1298.3' y='426.2' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/><rect x='1289.5' y='431.0' width='5' height='6' fill='#3b7bf0' stroke='#c6dcf3' stroke-width='.3'/><rect x='1280.7' y='435.8' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1271.9' y='440.6' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1263.1' y='445.4' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1254.3' y='450.2' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/>",
    "<line x1='1380' y1='383' x2='1512' y2='455' stroke='#3d5a80' stroke-width='.7' opacity='.6'/><rect x='1386.3' y='387.8' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='1395.1' y='392.6' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1403.9' y='397.4' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1412.7' y='402.2' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/><rect x='1421.5' y='407.0' width='5' height='6' fill='#3b7bf0' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1430.3' y='411.8' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='1439.1' y='416.6' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1447.9' y='421.4' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1456.7' y='426.2' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/><rect x='1465.5' y='431.0' width='5' height='6' fill='#3b7bf0' stroke='#c6dcf3' stroke-width='.3'/><rect x='1474.3' y='435.8' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1483.1' y='440.6' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1491.9' y='445.4' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1500.7' y='450.2' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/>",
    "<line x1='1380' y1='383' x2='1320' y2='458' stroke='#3d5a80' stroke-width='.7' opacity='.6'/><rect x='1371.5' y='390.5' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='1365.5' y='398.0' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1359.5' y='405.5' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1353.5' y='413.0' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/><rect x='1347.5' y='420.5' width='5' height='6' fill='#3b7bf0' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1341.5' y='428.0' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='1335.5' y='435.5' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1329.5' y='443.0' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1323.5' y='450.5' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/><line x1='1380' y1='383' x2='1442' y2='458' stroke='#3d5a80' stroke-width='.7' opacity='.6'/><rect x='1383.7' y='390.5' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1389.9' y='398.0' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1396.1' y='405.5' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1402.3' y='413.0' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1408.5' y='420.5' width='5' height='6' fill='#3b7bf0' stroke='#c6dcf3' stroke-width='.3'/><rect x='1414.7' y='428.0' width='5' height='6' fill='#ffffff' stroke='#c6dcf3' stroke-width='.3'/><rect x='1420.9' y='435.5' width='5' height='6' fill='#e8576f' stroke='#c6dcf3' stroke-width='.3'/>",
    "<rect x='1427.1' y='443.0' width='5' height='6' fill='#4fbf8f' stroke='#c6dcf3' stroke-width='.3'/><rect x='1433.3' y='450.5' width='5' height='6' fill='#f2c94c' stroke='#c6dcf3' stroke-width='.3'/>",
    "<g class='stupa' transform='translate(1380,455)'>",
    "<rect x='-36' y='-10' width='72' height='10' fill='#f7fbff' stroke='#c6dcf3'/>",
    "<rect x='-28' y='-18' width='56' height='8' fill='#ffffff' stroke='#c6dcf3'/>",
    "<path d='M-25,-18 A25,21 0 0 1 25,-18 Z' fill='#ffffff' stroke='#c6dcf3'/>",
    "<rect x='-8' y='-47' width='16' height='9' fill='#f2c94c' stroke='#d9a62e' stroke-width='.6'/>",
    "<path d='M-6,-43 q2,-2.4 4,0' fill='none' stroke='#0b2545' stroke-width='1'/><path d='M2,-43 q2,-2.4 4,0' fill='none' stroke='#0b2545' stroke-width='1'/>",
    "<path d='M-1,-41 q1,1.6 2,0' fill='none' stroke='#e8576f' stroke-width='.8'/>",
    "<polygon points='-6,-47 6,-47 0,-70' fill='#f2b134'/>",
    "<line x1='-4.5' y1='-52' x2='4.5' y2='-52' stroke='#d9a62e'/><line x1='-3.4' y1='-57' x2='3.4' y2='-57' stroke='#d9a62e'/><line x1='-2.3' y1='-62' x2='2.3' y2='-62' stroke='#d9a62e'/>",
    "<path d='M-6,-70 q6,-6 12,0 z' fill='#f2b134'/><circle cx='0' cy='-74' r='1.6' fill='#f2b134'/>",
    "</g>",
    "<defs><g id='bgYak'><ellipse cx='0' cy='-5' rx='7' ry='3.8' fill='#4a3b33'/><circle cx='7' cy='-6' r='2.4' fill='#4a3b33'/><path d='M7.4,-8 q1.2,-2.4 3,-1.6' stroke='#efe6da' stroke-width='.9' fill='none'/><rect x='-5.5' y='-2' width='1.4' height='4' fill='#4a3b33'/><rect x='3.6' y='-2' width='1.4' height='4' fill='#4a3b33'/><rect x='-3' y='-10' width='6' height='3.4' rx='.9' fill='#e8576f'/><rect x='-3' y='-10' width='6' height='1.2' fill='#f2c94c'/></g>",
    "<g id='bgHerder'><circle cx='0' cy='-9' r='1.7' fill='#0b2545'/><rect x='-1.6' y='-7.2' width='3.2' height='5.6' rx='1' fill='#2f74d0'/><line x1='-.8' y1='-1.6' x2='-1.4' y2='1.6' stroke='#0b2545'/><line x1='.8' y1='-1.6' x2='1.4' y2='1.6' stroke='#0b2545'/><line x1='-2.4' y1='-8' x2='-3.6' y2='1.6' stroke='#7f6a55' stroke-width='.7'/></g></defs>",
    "<path id='bgYakPath' d='M1640,458 C1450,446 1300,466 1100,452 C950,442 820,468 640,452' fill='none'/>",
    "<use href='#bgHerder' xlink:href='#bgHerder'><animateMotion dur='150s' begin='0s' repeatCount='indefinite' rotate='0'><mpath href='#bgYakPath' xlink:href='#bgYakPath'/></animateMotion></use>",
    "<use href='#bgYak' xlink:href='#bgYak'><animateMotion dur='150s' begin='-3.2s' repeatCount='indefinite' rotate='0'><mpath href='#bgYakPath' xlink:href='#bgYakPath'/></animateMotion></use>",
    "<use href='#bgYak' xlink:href='#bgYak'><animateMotion dur='150s' begin='-6.4s' repeatCount='indefinite' rotate='0'><mpath href='#bgYakPath' xlink:href='#bgYakPath'/></animateMotion></use>",
    "<use href='#bgYak' xlink:href='#bgYak'><animateMotion dur='150s' begin='-9.6s' repeatCount='indefinite' rotate='0'><mpath href='#bgYakPath' xlink:href='#bgYakPath'/></animateMotion></use>")
  tagList(
    div(class = "topo"),
    div(class = "sun"), div(class = "rays"),
    div(class = "birds", lapply(1:3, function(i)
      HTML("<svg viewBox='0 0 24 10' aria-hidden='true'><path d='M1,7 Q6,1 12,7 Q18,1 23,7' fill='none' stroke='#3d5a80' stroke-width='1.6' stroke-linecap='round'/></svg>"))),
    div(class = "heli", HTML(paste0(
      "<svg viewBox='0 0 60 26' aria-hidden='true'>",
      "<rect class='rotor' x='6' y='2' width='40' height='1.6' rx='.8' fill='#3d5a80'/>",
      "<rect x='25' y='3' width='2' height='4' fill='#3d5a80'/>",
      "<path d='M14,8 h18 a8,7 0 0 1 0,14 h-14 a6,6 0 0 1 -6,-6 z' fill='#e8576f'/>",
      "<path d='M30,10 h4 a5,5 0 0 1 4,5 h-8 z' fill='#cfe6fb'/>",
      "<rect x='38' y='12' width='16' height='3' rx='1.5' fill='#e8576f'/><rect x='52' y='8' width='2.4' height='8' rx='1' fill='#3d5a80'/>",
      "<line x1='14' y1='24' x2='34' y2='24' stroke='#3d5a80' stroke-width='1.4'/><line x1='18' y1='22' x2='18' y2='24' stroke='#3d5a80'/><line x1='30' y1='22' x2='30' y2='24' stroke='#3d5a80'/>",
      "<rect x='18' y='11' width='9' height='2' fill='#ffffff'/></svg>"))),
    div(class = "scene",
        scene_layer("0.04", far, "l-far"),
        div(class = "clouds", lapply(1:5, function(i) span(class = paste0("cloud c", i)))),
        scene_layer("0.09", massif, "l-mas"),
        scene_layer("0.16", mid, "l-mid"),
        scene_layer("0.24", front, "l-front")))
}

panel <- function(tkey, ...) {
  div(class = "glass",
      div(class = "ptitle", tx(tkey)),
      div(class = "pbody", ...))
}

kpi <- function(icon_name, label_key, value_id, color) {
  div(class = "kpi",
      div(class = "kpi-icon", style = paste0("background:", color, ";"), icon(icon_name)),
      div(class = "kpi-text",
          div(class = "kpi-label", tx(label_key)),
          div(class = "kpi-value", textOutput(value_id, inline = TRUE))),
      div(class = "kpi-spark", uiOutput(paste0(value_id, "_sp"), inline = TRUE)))
}

# sparkline mini (SVG) untuk kartu KPI
spark_svg <- function(v, col = "#2f74d0") {
  v <- v[!is.na(v)]
  if (length(v) < 2) return(NULL)
  w <- 96; h <- 34
  x <- seq(2, w - 4, length.out = length(v)); r <- range(v)
  y <- if (diff(r) == 0) rep(h / 2, length(v)) else (h - 4) - (v - r[1]) / diff(r) * (h - 10)
  pts <- paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
  gid <- paste0("sg", sample.int(1e8, 1))
  HTML(sprintf(paste0(
    "<svg width='%d' height='%d' viewBox='0 0 %d %d' aria-hidden='true'>",
    "<defs><linearGradient id='%s' x1='0' y1='0' x2='0' y2='1'>",
    "<stop offset='0' stop-color='%s' stop-opacity='.35'/><stop offset='1' stop-color='%s' stop-opacity='0'/>",
    "</linearGradient></defs>",
    "<polygon fill='url(#%s)' points='%.1f,%d %s %.1f,%d'/>",
    "<polyline class='spk-line' fill='none' stroke='%s' stroke-width='2' stroke-linejoin='round' stroke-linecap='round' points='%s'/>",
    "<circle cx='%.1f' cy='%.1f' r='3.2' fill='%s' stroke='#fff' stroke-width='1.5'/></svg>"),
    w, h, w, h, gid, col, col, gid, x[1], h, pts, x[length(x)], h, col, pts,
    x[length(x)], y[length(y)], col))
}

# header tiap halaman: ikon + judul + deskripsi + siluet gunung
page_head <- function(ic, tkey, skey) {
  div(class = "page-head",
      div(class = "ph-ic", icon(ic)),
      div(class = "ph-txt", h3(tx(tkey)), p(tx(skey))),
      div(class = "ph-mtn", mtn_svg(front = "rgba(228,241,253,.95)", mid = "rgba(127,208,242,.35)",
                                    back = "rgba(74,144,226,.14)")))
}

# hiasan hero: bendera doa Sherpa + kepingan salju melayang
prayer_flags <- function() div(class = "flags", lapply(1:15, function(i) span()))
# langit hero yang mengikuti waktu nyata Himalaya (diatur oleh time_js)
hero_sky <- function() tagList(div(class = "hero-stars"), div(class = "celestial"), div(class = "hero-glow"))
hero_time <- function() div(class = "hero-time", icon("clock"),
                            span(class = "ht-clock", "--:--"), span(class = "ht-phase", ""))
flakes <- function() div(class = "flakes", lapply(1:9, function(i) span(icon("snowflake"))))

mbox <- function(val, lab, color = NULL) {
  div(class = "mbox",
      tags$b(style = if (!is.null(color)) paste0("color:", color, ";") else NULL, val),
      span(lab))
}

delta_ui <- function(cur, prev, unit = "", higher_good = TRUE, dec = 1) {
  if (length(prev) == 0 || is.na(prev) || is.na(cur)) return(span(class = "delta", "-"))
  dlt  <- cur - prev
  up   <- dlt >= 0
  good <- if (higher_good) up else !up
  span(class = paste("delta", if (good) "good" else "bad"),
       HTML(if (up) "&#9650;" else "&#9660;"),
       paste0(" ", fmt(abs(dlt), dec), unit))
}

style_plot <- function(p, legend = TRUE, category = TRUE) {
  p %>%
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font   = list(family = "Plus Jakarta Sans, Segoe UI, sans-serif", size = 11, color = "#3d5a80"),
      hoverlabel = list(bgcolor = "#ffffff", bordercolor = "#b9dcf7",
                        font = list(color = "#0b2545", size = 12)),
      margin = list(l = 50, r = 20, t = 10, b = 35),
      showlegend = legend,
      legend = list(orientation = "h", x = 0, y = 1.18, font = list(size = 11)),
      xaxis  = list(type = if (category) "category" else "linear", fixedrange = TRUE,
                    showgrid = !category, gridcolor = "rgba(29,95,191,.09)",
                    linecolor = "rgba(29,95,191,.25)", title = ""),
      yaxis  = list(fixedrange = TRUE, gridcolor = "rgba(29,95,191,.09)",
                    zeroline = FALSE, title = "")
    ) %>%
    config(displayModeBar = FALSE)
}

# ---------------------------------------------------------------------
# 4. MODUL REGRESI LINEAR SEDERHANA
# ---------------------------------------------------------------------
regUI <- function(id, x_keys, y_keys, x_sel, y_sel) {
  ns <- NS(id)
  panel("reg_title",
        fluidRow(
          column(4, selectInput(ns("y"), tx("lbl_y"), choices = vc(y_keys), selected = y_sel)),
          column(4, selectInput(ns("x"), tx("lbl_x"), choices = vc(x_keys), selected = x_sel)),
          column(4, div(style = "margin-top: 26px;",
                        checkboxInput(ns("ex2020"), tx("lbl_ex2020"), TRUE)))
        ),
        fluidRow(
          column(7, plotlyOutput(ns("scatter"), height = "340px")),
          column(5, uiOutput(ns("metrics")), uiOutput(ns("coef")),
                 plotlyOutput(ns("resid"), height = "190px"))
        ),
        uiOutput(ns("interp")))
}

regServer <- function(id, data_r, lang, x_keys, y_keys) {
  moduleServer(id, function(input, output, session) {
    
    # ganti label pilihan variabel saat bahasa berubah (pilihan user dipertahankan)
    observeEvent(lang(), {
      l <- lang()
      updateSelectInput(session, "y", choices = vc(y_keys, l), selected = input$y)
      updateSelectInput(session, "x", choices = vc(x_keys, l), selected = input$x)
    }, ignoreInit = TRUE)
    
    reg <- reactive({
      req(input$x, input$y)
      if (input$x == input$y) return(list(ok = FALSE, msg = "msg_same"))
      dat <- data_r()
      if (isTRUE(input$ex2020)) dat <- dat[dat$tahun != 2020, , drop = FALSE]
      dd <- data.frame(tahun = dat$tahun, x = dat[[input$x]], y = dat[[input$y]])
      dd <- dd[complete.cases(dd), , drop = FALSE]
      if (nrow(dd) < 3) return(list(ok = FALSE, msg = "msg_few"))
      if (var(dd$x) == 0 || var(dd$y) == 0) return(list(ok = FALSE, msg = "msg_const"))
      fit <- lm(y ~ x, data = dd)
      list(ok = TRUE, dd = dd, fit = fit, sm = summary(fit), xk = input$x, yk = input$y)
    })
    
    output$scatter <- renderPlotly({
      l <- lang(); r <- reg(); validate(need(r$ok, tr(r$msg, l)))
      xl <- vlab(r$xk, l); yl <- vlab(r$yk, l)
      dd <- r$dd
      xs <- seq(min(dd$x), max(dd$x), length.out = 60)
      pr <- as.data.frame(predict(r$fit, newdata = data.frame(x = xs), interval = "confidence"))
      plot_ly() %>%
        add_ribbons(x = xs, ymin = pr$lwr, ymax = pr$upr, name = tr("reg_ci", l),
                    fillcolor = "rgba(127,208,242,.30)", line = list(color = "transparent")) %>%
        add_lines(x = xs, y = pr$fit, name = tr("reg_line", l),
                  line = list(color = COL$navy, width = 3)) %>%
        add_markers(x = dd$x, y = dd$y, text = dd$tahun, name = tr("reg_pts", l),
                    marker = list(color = COL$blue, size = 11, line = list(color = "#ffffff", width = 2)),
                    hovertemplate = paste0(tr("reg_year", l), " %{text}<br>", xl, ": %{x}<br>", yl, ": %{y}<extra></extra>")) %>%
        add_text(x = dd$x, y = dd$y, text = dd$tahun, textposition = "top center",
                 showlegend = FALSE, hoverinfo = "skip",
                 textfont = list(size = 10, color = "#13407e")) %>%
        style_plot(category = FALSE) %>%
        layout(xaxis = list(title = xl), yaxis = list(title = yl),
               margin = list(l = 65, r = 20, t = 10, b = 50),
               legend = list(orientation = "h", x = 0, y = 1.12))
    })
    
    output$resid <- renderPlotly({
      l <- lang(); r <- reg(); validate(need(r$ok, ""))
      fv <- fitted(r$fit); rs <- resid(r$fit)
      plot_ly(x = fv, y = rs, type = "scatter", mode = "markers", text = r$dd$tahun,
              marker = list(color = COL$blue, size = 8, line = list(color = "#fff", width = 1)),
              hovertemplate = paste0(tr("reg_year", l), " %{text}<br>", tr("reg_fitted", l),
                                     ": %{x}<br>", tr("reg_resid1", l), ": %{y}<extra></extra>")) %>%
        style_plot(legend = FALSE, category = FALSE) %>%
        layout(title = list(text = tr("reg_resid", l), font = list(size = 11), x = 0.02),
               xaxis = list(title = ""), yaxis = list(title = ""),
               margin = list(l = 50, r = 10, t = 30, b = 25),
               shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0,
                                  line = list(color = "#7fd0f2", dash = "dash"))))
    })
    
    output$metrics <- renderUI({
      l <- lang(); r <- reg()
      if (!r$ok) return(div(class = "note", tr(r$msg, l)))
      sm <- r$sm
      fs <- sm$fstatistic
      fp <- pf(fs[1], fs[2], fs[3], lower.tail = FALSE)
      div(class = "mgrid",
          mbox(fmt(sm$r.squared, 3), "R\u00b2"),
          mbox(fmt(sm$adj.r.squared, 3), "R\u00b2 Adj."),
          mbox(fmt(cor(r$dd$x, r$dd$y), 3), tr("m_cor", l)),
          mbox(num(sqrt(mean(resid(r$fit)^2))), "RMSE"),
          mbox(nrow(r$dd), tr("m_n", l)),
          mbox(pfmt(fp), tr("m_p", l)))
    })
    
    output$coef <- renderUI({
      l <- lang(); r <- reg(); req(r$ok)
      cf <- r$sm$coefficients
      baris <- function(i, lab) {
        sig <- cf[i, 4] < 0.05
        tags$tr(tags$td(lab), tags$td(num(cf[i, 1])), tags$td(num(cf[i, 2])),
                tags$td(fmt(cf[i, 3], 3)),
                tags$td(style = if (sig) "font-weight:800;color:#1d5fbf;" else "", pfmt(cf[i, 4])))
      }
      div(style = "margin: 8px 0;",
          tags$table(class = "rank",
                     tags$thead(tags$tr(lapply(c(tr("c_coef", l), tr("c_est", l), tr("c_se", l),
                                                 tr("c_t", l), tr("c_p", l)), tags$th))),
                     tags$tbody(baris(1, tr("c_int", l)), baris(2, tr("c_slope", l)))))
    })
    
    output$interp <- renderUI({
      l <- lang(); r <- reg()
      if (!r$ok) return(NULL)
      b  <- coef(r$fit); p <- r$sm$coefficients[2, 4]; r2 <- r$sm$r.squared
      xl <- vlab(r$xk, l); yl <- vlab(r$yk, l)
      sig <- p < 0.05
      persamaan <- paste0("\u0176 = ", num(b[1]), if (b[2] >= 0) " + " else " \u2212 ", num(abs(b[2])), " \u00b7 X")
      div(class = "interp",
          tags$b(tr("i_eq", l)), persamaan, tags$br(),
          tags$b(tr("i_int", l)),
          sprintf(tr("i_effect", l), xl, yl,
                  tr(if (b[2] >= 0) "i_up" else "i_down", l), num(abs(b[2])),
                  tr(if (b[2] >= 0) "i_pos" else "i_neg", l)),
          sprintf(tr("i_sig", l), tr(if (sig) "i_sigw" else "i_nsigw", l), pfmt(p)),
          sprintf(tr("i_r2", l), fmt(r2 * 100, 1), yl),
          tags$br(),
          tags$small(style = "color:#7f95b8;", sprintf(tr("i_note", l), nrow(r$dd))))
    })
  })
}

# ---------------------------------------------------------------------
# 5. CSS & JAVASCRIPT
# ---------------------------------------------------------------------
css <- "
/* =====================================================================
   TEMA: SALJU EVEREST  |  palet biru es + putih salju
   --summit  #0b2545  (langit malam puncak)     --deep   #13407e
   --royal   #1d5fbf  (biru es utama)            --sky    #4a90e2
   --glacier #7fd0f2  (gletser)                  --ice    #b9dcf7
   --frost   #e4f1fd  (embun beku)               --snow   #f7fbff
   ===================================================================== */
:root {
  --summit:#0b2545; --deep:#13407e; --royal:#1d5fbf; --sky:#4a90e2;
  --glacier:#7fd0f2; --ice:#b9dcf7; --frost:#e4f1fd; --snow:#f7fbff;
  --ink:#16325c; --muted:#5d7598; --soft:#8aa0bf; --danger:#d9536f;
  --shadow: 0 10px 30px rgba(19,64,126,.12), 0 2px 6px rgba(19,64,126,.06);
}
html, body { font-family: 'Plus Jakarta Sans', 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif;
  color: var(--ink); }
body, .content-wrapper, .right-side {
  background: linear-gradient(180deg, #b7d6f4 0%, #d4e8fb 28%, #eaf4fe 52%, #f5faff 75%, #ffffff 100%) !important;
  background-attachment: fixed !important;
}
.content-wrapper { position: relative; }
.content { position: relative; z-index: 2; padding: 14px 20px 120px 20px; }
h1, h2, h3, h4, .banner, .kpi-value, .ind-val, .mbox b { font-family: 'Outfit', 'Plus Jakarta Sans', sans-serif; }

/* ---------- Latar: pegunungan bersalju + salju turun ---------- */
.bg-mountains { position: fixed; left: 0; right: 0; bottom: 0; height: 260px; z-index: 0;
  pointer-events: none; }
.bg-mountains svg { width: 100%; height: 100%; display: block; }
.snowfall, .snowfall::after { position: fixed; inset: 0; z-index: 1; pointer-events: none;
  background-image:
    radial-gradient(2px 2px at 20px 30px, rgba(255,255,255,.95) 50%, transparent 51%),
    radial-gradient(2px 2px at 90px 120px, rgba(255,255,255,.9) 50%, transparent 51%),
    radial-gradient(3px 3px at 160px 60px, rgba(255,255,255,.85) 50%, transparent 51%),
    radial-gradient(2px 2px at 230px 180px, rgba(255,255,255,.9) 50%, transparent 51%),
    radial-gradient(3px 3px at 300px 90px, rgba(255,255,255,.8) 50%, transparent 51%);
  background-size: 320px 240px; animation: snow 22s linear infinite; opacity: .9;
  filter: drop-shadow(0 0 1px rgba(74,144,226,.45)); }
.snowfall::after { content: ''; background-size: 220px 200px; animation-duration: 34s; opacity: .6; }
@keyframes snow { from { background-position: 0 0; } to { background-position: 60px 240px; } }
@media (prefers-reduced-motion: reduce) { .snowfall, .snowfall::after { animation: none; } }

/* ---------- Header ---------- */
.skin-blue .main-header .navbar {
  background: linear-gradient(90deg, #0b2545 0%, #13407e 45%, #1d5fbf 100%) !important;
  box-shadow: 0 2px 14px rgba(11,37,69,.35); }
.skin-blue .main-header .logo { background: #0b2545 !important; font-family: 'Outfit', sans-serif;
  font-weight: 800; letter-spacing: 4px; color: #fff !important; }
.skin-blue .main-header .logo:hover { background: #0e2d55 !important; }
.skin-blue .main-header .logo .fa { color: var(--glacier); margin-right: 6px; }
.skin-blue .main-header .navbar .nav > li > a { color: #eaf4ff !important; font-weight: 600; }
.skin-blue .main-header .navbar .nav > li > a:hover { background: rgba(255,255,255,.08) !important; }
.skin-blue .main-header .navbar .sidebar-toggle:hover { background: rgba(255,255,255,.1) !important; }
#clock { font-variant-numeric: tabular-nums; }

/* ---------- Sidebar ---------- */
.skin-blue .main-sidebar, .skin-blue .left-side {
  background: linear-gradient(180deg, rgba(255,255,255,.88) 0%, rgba(232,243,254,.86) 100%) !important;
  backdrop-filter: blur(10px); border-right: 1px solid rgba(185,220,247,.9);
  box-shadow: 4px 0 20px rgba(19,64,126,.08); }
.skin-blue .sidebar a { color: var(--deep) !important; }
.skin-blue .sidebar-menu > li > a { font-weight: 600; margin: 3px 10px; border-radius: 10px;
  border-left: 0 !important; transition: all .18s ease; }
.skin-blue .sidebar-menu > li > a > .fa, .skin-blue .sidebar-menu > li > a > .fas { color: var(--sky); width: 22px; }
.skin-blue .sidebar-menu > li:hover > a { background: var(--frost) !important; color: var(--royal) !important; }
.skin-blue .sidebar-menu > li.active > a {
  color: #fff !important; background: linear-gradient(90deg, #13407e, #1d5fbf 60%, #4a90e2) !important;
  box-shadow: 0 6px 16px rgba(29,95,191,.3); }
.skin-blue .sidebar-menu > li.active > a > .fa, .skin-blue .sidebar-menu > li.active > a > .fas { color: #fff; }
.sidebar hr { border-color: rgba(74,144,226,.2) !important; margin: 12px 15px; }
.sidebar .form-group { padding: 6px 15px 0 15px; }
.sidebar label { color: var(--deep); font-size: 11px; font-weight: 800; letter-spacing: 1.5px; }
.sidebar .irs--shiny .irs-line { background: var(--frost); border: 1px solid var(--ice); }
.sidebar .irs--shiny .irs-bar { background: linear-gradient(90deg, #1d5fbf, #7fd0f2); border: 0; }
.sidebar .irs--shiny .irs-handle { border: 3px solid var(--royal); background: #fff;
  box-shadow: 0 2px 6px rgba(29,95,191,.35); }
.sidebar .irs--shiny .irs-from, .sidebar .irs--shiny .irs-to, .sidebar .irs--shiny .irs-single {
  background: var(--summit); font-weight: 700; }
.sidebar .irs--shiny .irs-min, .sidebar .irs--shiny .irs-max { background: var(--frost); color: var(--muted); }
.side-note { margin: 6px 15px; padding: 8px 10px; font-size: 11px; color: var(--muted); line-height: 1.5;
  background: rgba(255,255,255,.7); border: 1px solid var(--ice); border-radius: 8px; }

/* ---------- Pilihan bahasa (ID | EN) ---------- */
.lang-switch { padding: 10px 12px 0 6px; }
.lang-switch .form-group { margin: 0; padding: 0; }
.lang-switch .shiny-options-group { display: flex; background: rgba(255,255,255,.14);
  border: 1px solid rgba(255,255,255,.25); border-radius: 16px; padding: 2px; }
.lang-switch .radio-inline { margin: 0 !important; padding: 0 !important; }
.lang-switch .radio-inline input { position: absolute; opacity: 0; pointer-events: none; margin: 0 !important; }
.lang-switch .radio-inline span { display: inline-block; padding: 3px 13px; border-radius: 14px;
  color: #dcecfb; font-weight: 700; font-size: 12px; cursor: pointer; transition: all .15s; }
.lang-switch .radio-inline input:checked + span { background: #fff; color: var(--summit);
  box-shadow: 0 2px 8px rgba(0,0,0,.2); }

/* ---------- Banner ---------- */
.banner-wrap { display: flex; justify-content: center; margin: -14px -20px 16px -20px; }
.banner {
  min-width: 540px; text-align: center; color: #fff; font-size: 21px; font-weight: 800;
  letter-spacing: 3px; padding: 9px 80px 11px 80px;
  background: linear-gradient(180deg, #13407e 0%, #0b2545 100%);
  clip-path: polygon(0 0, 100% 0, 94% 100%, 6% 100%);
  box-shadow: 0 8px 22px rgba(11,37,69,.35); }
.banner .fa { color: var(--glacier); font-size: 15px; margin: 0 12px; vertical-align: 2px; }
.banner small { display: block; font-size: 10px; font-weight: 500; letter-spacing: 4px; color: var(--ice); }

/* ---------- Panel kaca beku ---------- */
.glass {
  background: rgba(255,255,255,.80); border: 1px solid rgba(255,255,255,.95);
  border-radius: 16px; margin-bottom: 16px; box-shadow: var(--shadow);
  backdrop-filter: blur(10px); overflow: hidden; transition: box-shadow .2s, transform .2s; }
.glass:hover { box-shadow: 0 14px 36px rgba(19,64,126,.16), 0 2px 6px rgba(19,64,126,.06); }
.ptitle {
  position: relative; color: var(--summit); font-weight: 800; font-size: 13.5px; letter-spacing: .2px;
  padding: 11px 16px 9px 34px; border-bottom: 1px solid var(--frost);
  background: linear-gradient(90deg, rgba(228,241,253,.95) 0%, rgba(255,255,255,0) 85%); }
.ptitle::before { content: ''; position: absolute; left: 14px; top: 50%; margin-top: -6px;
  width: 0; height: 0; border-left: 7px solid transparent; border-right: 7px solid transparent;
  border-bottom: 12px solid var(--royal); }
.ptitle::after { content: ''; position: absolute; left: 17.5px; top: 50%; margin-top: -6px;
  width: 0; height: 0; border-left: 3.5px solid transparent; border-right: 3.5px solid transparent;
  border-bottom: 5px solid #fff; }
.pbody { padding: 12px 16px 10px 16px; }
.pbody .form-group { margin-bottom: 6px; }
.pbody label { font-size: 12px; color: var(--muted); font-weight: 700; }
.pbody .form-control, .pbody .selectize-input {
  border-radius: 10px !important; border: 1px solid var(--ice) !important; box-shadow: none !important;
  background: var(--snow) !important; color: var(--ink); }
.pbody .selectize-input.focus, .pbody .form-control:focus { border-color: var(--sky) !important;
  box-shadow: 0 0 0 3px rgba(74,144,226,.18) !important; }
.selectize-dropdown { border-radius: 10px; border-color: var(--ice); }
.selectize-dropdown .active { background: var(--frost); color: var(--royal); }
.pbody .irs--shiny .irs-bar { background: linear-gradient(90deg, #1d5fbf, #7fd0f2); border: 0; }
.pbody .irs--shiny .irs-single { background: var(--summit); }
.pbody .irs--shiny .irs-handle { border: 3px solid var(--royal); }
.checkbox input[type=checkbox] { accent-color: var(--royal); }

/* ---------- Hero ---------- */
.hero { position: relative; overflow: hidden; border-radius: 20px; padding: 30px 34px 96px 34px;
  margin-bottom: 16px; color: #fff;
  background: radial-gradient(ellipse at 85% 0%, rgba(127,208,242,.45) 0%, transparent 55%),
              linear-gradient(160deg, #0b2545 0%, #13407e 45%, #2f74d0 100%);
  box-shadow: 0 16px 40px rgba(11,37,69,.32); }
.hero > *:not(.hero-mtn) { position: relative; z-index: 2; }
.hero h2 { margin: 0 0 10px 0; font-weight: 800; font-size: 28px; letter-spacing: .3px;
  text-shadow: 0 2px 12px rgba(0,0,0,.25); }
.hero p { font-size: 14.5px; line-height: 1.7; max-width: 820px; margin-bottom: 6px; color: #e4f1fd; }
.hero p b { color: #fff; }
.hero-mtn { position: absolute; left: 0; right: 0; bottom: -2px; height: 150px; z-index: 1; pointer-events: none; }
.hero-mtn svg { width: 100%; height: 100%; display: block; }
.hero .bg-ico { position: absolute; right: 34px; top: 18px; font-size: 64px; color: rgba(255,255,255,.14); z-index: 1; }
.hero-chip { display: inline-block; font-size: 11px; font-weight: 700; letter-spacing: 2px;
  padding: 3px 10px; border-radius: 20px; margin-bottom: 10px;
  background: rgba(255,255,255,.14); border: 1px solid rgba(255,255,255,.28); color: #e4f1fd; }
.hero-biz { background: radial-gradient(ellipse at 15% 0%, rgba(127,208,242,.4) 0%, transparent 55%),
              linear-gradient(160deg, #13407e 0%, #1d5fbf 55%, #4a90e2 100%); }

/* ---------- Kartu navigasi & sorotan ---------- */
.navcard { display: flex; gap: 12px; align-items: flex-start; padding: 9px 4px; border-bottom: 1px dashed var(--ice); }
.navcard:last-child { border-bottom: none; }
.navcard .ni { width: 36px; height: 36px; border-radius: 10px; color: #fff; display: flex; align-items: center;
  justify-content: center; font-size: 15px; flex-shrink: 0; box-shadow: 0 4px 10px rgba(19,64,126,.2); }
.navcard b { color: var(--deep); font-size: 13px; } .navcard div div { font-size: 12px; color: var(--muted); }
ul.sorotan { list-style: none; padding: 0; margin: 0; }
ul.sorotan li { padding: 9px 4px; border-bottom: 1px dashed var(--ice); font-size: 13px; color: var(--ink); line-height: 1.55; }
ul.sorotan li:last-child { border-bottom: none; }
ul.sorotan li i { color: var(--sky); width: 22px; }
ul.sorotan li b { color: var(--royal); }

/* ---------- KPI ---------- */
.kpi { position: relative; overflow: hidden; display: flex; align-items: center; gap: 14px;
  background: rgba(255,255,255,.85); border: 1px solid #fff; border-radius: 16px; padding: 15px 16px;
  margin-bottom: 16px; box-shadow: var(--shadow); transition: transform .2s, box-shadow .2s; }
.kpi:hover { transform: translateY(-3px); box-shadow: 0 16px 34px rgba(19,64,126,.18); }
.kpi::before { content: ''; position: absolute; left: 0; top: 0; bottom: 0; width: 4px;
  background: linear-gradient(180deg, var(--royal), var(--glacier)); }
.kpi-icon { width: 48px; height: 48px; border-radius: 14px; color: #fff; font-size: 20px;
  display: flex; align-items: center; justify-content: center; flex-shrink: 0;
  box-shadow: 0 6px 14px rgba(19,64,126,.25); position: relative; z-index: 1; }
.kpi-text { position: relative; z-index: 1; }
.kpi-label { font-size: 11.5px; color: var(--muted); font-weight: 700; letter-spacing: .3px; }
.kpi-value { font-size: 26px; font-weight: 800; color: var(--summit); line-height: 1.15; }

/* ---------- Indikator ---------- */
.ind { display: flex; align-items: center; gap: 12px; padding: 10px 4px; border-bottom: 1px dashed var(--ice); }
.ind:last-child { border-bottom: none; }
.ind-icon { width: 38px; height: 38px; border-radius: 10px; color: #fff; display: flex;
  align-items: center; justify-content: center; font-size: 16px; flex-shrink: 0;
  box-shadow: 0 4px 10px rgba(19,64,126,.2); }
.ind-main { flex: 1; } .ind-name { font-size: 12px; color: var(--deep); font-weight: 700; }
.ind-sub { font-size: 11px; color: var(--soft); }
.ind-val { font-size: 21px; font-weight: 800; color: var(--summit); text-align: right; }
.delta { font-size: 11px; font-weight: 700; color: var(--soft); }
.delta.good { color: #1b8f6a; } .delta.bad { color: var(--danger); }

/* ---------- Tabel ---------- */
table.rank { width: 100%; border-collapse: separate; border-spacing: 0; font-size: 12.5px; color: var(--ink); }
table.rank th { background: linear-gradient(180deg, #13407e, #0b2545); color: #fff; padding: 8px 9px;
  text-align: center; font-weight: 700; white-space: nowrap; position: sticky; top: 0; z-index: 1; }
table.rank th:first-child { border-top-left-radius: 10px; } table.rank th:last-child { border-top-right-radius: 10px; }
table.rank td { padding: 6px 9px; text-align: center; border-bottom: 1px solid var(--frost); }
table.rank tr:nth-child(even) td { background: rgba(228,241,253,.6); }
table.rank tbody tr:hover td { background: rgba(185,220,247,.45); }
table.rank td:first-child.left, table.rank td.left { text-align: left; font-weight: 700; white-space: nowrap; color: var(--deep); }
.medal { display: inline-block; width: 24px; height: 24px; line-height: 24px; border-radius: 50%;
  color: #fff; font-weight: 800; font-size: 11.5px; box-shadow: 0 2px 6px rgba(19,64,126,.25); }
.badge-s { padding: 3px 10px; border-radius: 20px; font-size: 11px; font-weight: 700; color: #fff; }
.b-great { background: linear-gradient(90deg, #0b2545, #1d5fbf); }
.b-good  { background: linear-gradient(90deg, #2f74d0, #7fd0f2); }
.b-warn  { background: linear-gradient(90deg, #c4405e, #e8788f); }
.b-covid { background: #9fb3cf; }
.note { font-size: 11px; color: var(--soft); padding: 0 4px 4px 4px; }

/* ---------- Regresi ---------- */
.mgrid { display: grid; grid-template-columns: repeat(3, 1fr); gap: 8px; margin-bottom: 4px; }
.mgrid2 { display: grid; grid-template-columns: repeat(2, 1fr); gap: 10px; }
.mbox { background: linear-gradient(180deg, #ffffff, #f1f8ff); border: 1px solid var(--ice); border-radius: 12px;
  text-align: center; padding: 9px 4px; }
.mbox b { display: block; font-size: 18px; color: var(--summit); } .mbox span { font-size: 10.5px; color: var(--muted); }
.interp { background: linear-gradient(90deg, #f1f8ff, #ffffff); border: 1px solid var(--frost);
  border-left: 4px solid var(--royal); border-radius: 10px;
  padding: 12px 16px; font-size: 13px; color: var(--ink); line-height: 1.7; margin-top: 8px; }
.interp b { color: var(--deep); }

/* ---------- Peluang bisnis ---------- */
.biz-scope { background: rgba(255,255,255,.85); border: 1px solid var(--frost); border-left: 4px solid var(--glacier);
  border-radius: 10px; padding: 9px 14px; font-size: 12px; color: var(--muted); margin-bottom: 16px; line-height: 1.55; }
.biz-scope .fa { color: var(--sky); }
.opp-grid { display: grid; grid-template-columns: repeat(3, 1fr); gap: 14px; }
@media (max-width: 1250px) { .opp-grid { grid-template-columns: repeat(2, 1fr); } }
@media (max-width: 760px)  { .opp-grid { grid-template-columns: 1fr; } .banner { min-width: 0; padding: 8px 40px; font-size: 16px; } }
.opp { background: rgba(255,255,255,.92); border: 1px solid var(--frost); border-top: 4px solid var(--royal);
  border-radius: 14px; padding: 14px 16px; box-shadow: 0 6px 18px rgba(19,64,126,.08); transition: transform .2s, box-shadow .2s; }
.opp:hover { transform: translateY(-3px); box-shadow: 0 14px 30px rgba(19,64,126,.15); }
.opp-h { display: flex; align-items: center; gap: 10px; margin-bottom: 9px; }
.opp-ic { width: 38px; height: 38px; border-radius: 11px; color: #fff; display: flex; align-items: center;
  justify-content: center; font-size: 16px; flex-shrink: 0; }
.opp h4 { margin: 0; font-size: 14px; font-weight: 800; color: var(--summit); line-height: 1.25; }
.sig { background: var(--frost); border-radius: 8px; padding: 8px 10px; font-size: 12px;
  color: var(--ink); line-height: 1.55; margin-bottom: 9px; }
.sig .fa { color: var(--royal); }
.opp-p { font-size: 12.5px; color: var(--ink); line-height: 1.55; margin: 0 0 6px 0; }
.opp-tags { margin-top: 9px; display: flex; gap: 6px; flex-wrap: wrap; }
.tag { padding: 3px 10px; border-radius: 20px; font-size: 11px; font-weight: 700; color: #fff; }
.t-green { background: #1b8f6a; } .t-blue { background: var(--sky); }
.t-amber { background: #d99a2b; } .t-red { background: var(--danger); }

/* =================== LATAR PEMANDANGAN HIMALAYA =================== */
.scene { position: fixed; left: 0; right: 0; bottom: 0; height: 60vh; min-height: 360px; z-index: 0; pointer-events: none; overflow: hidden; }
.scene .layer { position: absolute; left: -4%; right: -4%; top: 0; bottom: -40px; will-change: transform;
  transition: transform .25s ease-out; }
.scene .layer svg { width: 100%; height: 100%; display: block; }
.scene .l-far { opacity: .95; }
.plume { animation: plume 9s ease-in-out infinite alternate; transform-origin: 884px 72px; }
@keyframes plume { from { transform: scaleX(.85); opacity: .75; } to { transform: scaleX(1.12) translateY(-3px); opacity: 1; } }
.tents polygon { animation: tentGlow 4s ease-in-out infinite alternate; }
@keyframes tentGlow { to { filter: brightness(1.15); } }

/* awan melayang */
.clouds { position: absolute; inset: 0; }
.cloud { position: absolute; display: block; width: 280px; height: 70px; border-radius: 50%; opacity: .85; filter: blur(10px);
  background: radial-gradient(ellipse at 30% 60%, #ffffff 0%, rgba(255,255,255,.85) 35%, transparent 70%),
              radial-gradient(ellipse at 70% 45%, #ffffff 0%, rgba(255,255,255,.7) 40%, transparent 72%);
  animation: drift linear infinite; }
.cloud.c1 { top: 22%; left: -20%; animation-duration: 95s; }
.cloud.c2 { top: 36%; left: -30%; width: 380px; height: 90px; animation-duration: 140s; animation-delay: -60s; opacity: .7; }
.cloud.c3 { top: 12%; left: -25%; width: 220px; animation-duration: 110s; animation-delay: -30s; opacity: .6; }
.cloud.c4 { top: 44%; left: -35%; width: 460px; height: 100px; animation-duration: 170s; animation-delay: -120s; opacity: .55; }
.cloud.c5 { top: 28%; left: -20%; width: 300px; animation-duration: 125s; animation-delay: -90s; opacity: .75; }
@keyframes drift { from { transform: translateX(0); } to { transform: translateX(150vw); } }

/* matahari, sinar, garis kontur topografi, burung */
.sun { position: fixed; top: 70px; right: 9%; width: 420px; height: 420px; z-index: 0; pointer-events: none; border-radius: 50%;
  background: radial-gradient(circle, rgba(255,255,255,.95) 0%, rgba(255,250,235,.7) 12%, rgba(255,236,200,.28) 30%, transparent 65%); }
.rays { position: fixed; top: -230px; right: calc(9% - 300px); width: 1020px; height: 1020px; z-index: 0; pointer-events: none;
  background: repeating-conic-gradient(from 0deg, rgba(255,255,255,.22) 0deg 4deg, transparent 4deg 16deg);
  -webkit-mask-image: radial-gradient(circle, #000 0%, rgba(0,0,0,.5) 25%, transparent 55%);
          mask-image: radial-gradient(circle, #000 0%, rgba(0,0,0,.5) 25%, transparent 55%);
  animation: rays 160s linear infinite; opacity: .7; }
@keyframes rays { to { transform: rotate(360deg); } }
.topo { position: fixed; inset: 0; z-index: 0; pointer-events: none; opacity: .9;
  background:
    repeating-radial-gradient(ellipse 60% 45% at 18% 20%, transparent 0 26px, rgba(29,95,191,.055) 26px 27.5px),
    repeating-radial-gradient(ellipse 50% 40% at 78% 8%, transparent 0 30px, rgba(29,95,191,.045) 30px 31.5px);
  -webkit-mask-image: linear-gradient(180deg, #000 0%, rgba(0,0,0,.6) 40%, transparent 70%);
          mask-image: linear-gradient(180deg, #000 0%, rgba(0,0,0,.6) 40%, transparent 70%); }
.birds { position: fixed; inset: 0; z-index: 0; pointer-events: none; overflow: hidden; }
.birds svg { position: absolute; left: -60px; width: 22px; height: 10px; opacity: .55; animation: fly linear infinite; }
.birds svg:nth-child(1) { top: 24vh; animation-duration: 48s; }
.birds svg:nth-child(2) { top: 27vh; width: 16px; animation-duration: 52s; animation-delay: -3s; }
.birds svg:nth-child(3) { top: 22vh; width: 13px; animation-duration: 58s; animation-delay: -6s; }
.birds svg path { animation: flap .7s ease-in-out infinite alternate; transform-origin: 12px 6px; }
@keyframes fly { 0% { transform: translate(0, 0); } 25% { transform: translate(28vw, -2vh); } 50% { transform: translate(55vw, 1vh); }
  75% { transform: translate(82vw, -1vh); } 100% { transform: translate(110vw, 0); } }
@keyframes flap { from { transform: scaleY(1); } to { transform: scaleY(.45); } }
@media (prefers-reduced-motion: reduce) { .cloud, .rays, .birds svg, .birds svg path, .plume, .tents polygon { animation: none !important; } }

/* elemen Everest di latar: label puncak, pendaki, stupa, yak, helikopter */
.scene text { font-family: 'Outfit', 'Plus Jakarta Sans', sans-serif; font-size: 11px; font-weight: 800; letter-spacing: 2.5px; fill: #13407e; opacity: .7; }
.scene text.pk-alt { font-size: 10px; font-weight: 600; letter-spacing: 1px; fill: #3d5a80; }
.sflag { animation: sflag 1.4s ease-in-out infinite alternate; transform-box: fill-box; transform-origin: left center; }
@keyframes sflag { to { transform: scaleX(.75) skewY(4deg); } }
.heli { position: fixed; top: 30vh; left: 0; width: 54px; z-index: 0; pointer-events: none; opacity: .8; animation: heli 75s linear infinite; }
.heli svg { width: 100%; height: auto; display: block; animation: hover 2.4s ease-in-out infinite alternate; }
.heli .rotor { animation: rotor .12s linear infinite alternate; transform-box: fill-box; transform-origin: center; }
@keyframes heli { 0% { transform: translateX(110vw) scaleX(-1); } 100% { transform: translateX(-10vw) scaleX(-1); } }
@keyframes hover { to { transform: translateY(8px); } }
@keyframes rotor { to { transform: scaleX(.25); } }
@media (prefers-reduced-motion: reduce) { .heli, .heli svg, .heli .rotor, .sflag { animation: none !important; } .heli { display: none; } }

/* =================== HERO MENGIKUTI WAKTU HIMALAYA (NPT) =================== */
.hero { transition: background 1.5s ease; }
.hero .hero-stars, .hero .celestial, .hero .hero-glow { position: absolute !important; z-index: 0 !important; pointer-events: none; }
.hero .hero-mtn { z-index: 1; }
.hero .hero-stars { inset: 0; opacity: 0; transition: opacity 1.5s ease;
  background-image:
    radial-gradient(1.3px 1.3px at 20px 30px, #fff 50%, transparent 51%),
    radial-gradient(1px 1px at 90px 80px, rgba(255,255,255,.85) 50%, transparent 51%),
    radial-gradient(1.6px 1.6px at 160px 20px, #fff 50%, transparent 51%),
    radial-gradient(1px 1px at 230px 110px, rgba(255,255,255,.8) 50%, transparent 51%),
    radial-gradient(1.2px 1.2px at 300px 55px, #fff 50%, transparent 51%);
  background-size: 320px 150px; animation: twinkle 4s ease-in-out infinite alternate; }
@keyframes twinkle { from { filter: brightness(.6); } to { filter: brightness(1.3); } }
.hero .celestial { width: 64px; height: 64px; margin: -32px 0 0 -32px; border-radius: 50%; left: 70%; top: 30%;
  background: radial-gradient(circle at 50% 50%, #ffffff 0%, #fff6d8 55%, #ffe39a 100%);
  box-shadow: 0 0 40px 14px rgba(255,236,170,.55), 0 0 120px 50px rgba(255,220,140,.25);
  transition: left 2s ease, top 2s ease, background 1.5s, box-shadow 1.5s; }
.hero .celestial.moon { width: 54px; height: 54px; margin: -27px 0 0 -27px;
  background: radial-gradient(circle at 36% 36%, #ffffff 0%, #eef2fb 50%, #c9d5ef 85%);
  box-shadow: 0 0 36px 10px rgba(220,230,255,.35), 0 0 110px 40px rgba(165,180,252,.18); }
.hero .celestial.moon::after { content: ''; position: absolute; width: 12px; height: 12px; left: 30px; top: 14px; border-radius: 50%;
  background: rgba(160,175,210,.35); box-shadow: -14px 16px 0 -2px rgba(160,175,210,.3), 2px 24px 0 -4px rgba(160,175,210,.3); }
.hero .hero-glow { width: 520px; height: 520px; margin: -260px 0 0 -260px; border-radius: 50%; left: 70%; top: 30%;
  background: radial-gradient(circle, rgba(255,240,200,.35) 0%, transparent 65%); transition: left 2s ease, top 2s ease, background 1.5s; }
.hero-time { display: inline-flex; align-items: center; gap: 7px; margin: 0 0 10px 8px; padding: 3px 4px 3px 11px; border-radius: 20px;
  font-size: 11px; font-weight: 700; letter-spacing: .5px; color: #fff; vertical-align: top;
  background: rgba(0,0,0,.16); border: 1px solid rgba(255,255,255,.28); backdrop-filter: blur(4px); }
.hero-time .ht-phase { padding: 1px 9px; border-radius: 14px; background: #fff; color: var(--summit); font-weight: 800; }
.hero h2, .hero p { text-shadow: 0 1px 10px rgba(0,0,0,.22); }
.hero .hero-mtn polygon { transition: fill 1.5s ease, opacity 1.5s ease; }

/* --- Fajar 05:00-06:30 --- */
.hero.t-dawn { background: linear-gradient(180deg, #1f2b5c 0%, #5b4b8a 38%, #c27a9e 66%, #f6b183 100%); }
.hero.t-dawn .hero-stars { opacity: .45; }
.hero.t-dawn .celestial { background: radial-gradient(circle, #fff3e0 0%, #ffc78a 60%, #ff9a5a 100%);
  box-shadow: 0 0 50px 20px rgba(255,170,110,.55), 0 0 140px 70px rgba(255,140,90,.25); }
.hero.t-dawn .hero-glow { background: radial-gradient(circle, rgba(255,170,120,.45) 0%, transparent 65%); }
.hero.t-dawn .hero-mtn polygon:nth-of-type(1) { fill: rgba(255,200,190,.22); }
.hero.t-dawn .hero-mtn polygon:nth-of-type(2) { fill: rgba(130,110,170,.6); }
.hero.t-dawn .hero-mtn polygon:nth-of-type(3), .hero.t-dawn .hero-mtn polygon:nth-of-type(4),
.hero.t-dawn .hero-mtn polygon:nth-of-type(5) { fill: #ffc7cf; }
.hero.t-dawn .ht-phase { background: #ffc78a; color: #5b2a1a; }

/* --- Pagi 06:30-10:30 --- */
.hero.t-morning { background: linear-gradient(180deg, #2a6fd0 0%, #4f9be8 45%, #8fcdf5 80%, #c9e8fb 100%); }
.hero.t-morning .hero-mtn polygon:nth-of-type(1) { fill: rgba(255,255,255,.28); }
.hero.t-morning .hero-mtn polygon:nth-of-type(2) { fill: rgba(150,196,240,.7); }
.hero.t-morning .ht-phase { background: #fff3c4; color: #7a5200; }

/* --- Siang 10:30-15:00 --- */
.hero.t-day { background: linear-gradient(180deg, #1b63cf 0%, #3a8ae6 50%, #7cc0f2 85%, #a9daf8 100%); }
.hero.t-day .celestial { background: radial-gradient(circle, #ffffff 0%, #fffbe8 60%, #fff0b8 100%);
  box-shadow: 0 0 50px 20px rgba(255,255,230,.6), 0 0 160px 80px rgba(255,250,210,.25); }
.hero.t-day .hero-mtn polygon:nth-of-type(1) { fill: rgba(255,255,255,.25); }
.hero.t-day .hero-mtn polygon:nth-of-type(2) { fill: rgba(160,205,245,.7); }

/* --- Sore 15:00-17:30 --- */
.hero.t-afternoon { background: linear-gradient(180deg, #2a5db8 0%, #5a86c8 40%, #d9a56f 78%, #f3c98d 100%); }
.hero.t-afternoon .celestial { background: radial-gradient(circle, #fffaf0 0%, #ffd98a 60%, #ffb648 100%);
  box-shadow: 0 0 50px 18px rgba(255,200,110,.6), 0 0 150px 70px rgba(255,180,90,.25); }
.hero.t-afternoon .hero-glow { background: radial-gradient(circle, rgba(255,205,130,.45) 0%, transparent 65%); }
.hero.t-afternoon .hero-mtn polygon:nth-of-type(1) { fill: rgba(255,225,190,.25); }
.hero.t-afternoon .hero-mtn polygon:nth-of-type(2) { fill: rgba(160,170,210,.65); }
.hero.t-afternoon .hero-mtn polygon:nth-of-type(3), .hero.t-afternoon .hero-mtn polygon:nth-of-type(4),
.hero.t-afternoon .hero-mtn polygon:nth-of-type(5) { fill: #fff0d6; }
.hero.t-afternoon .ht-phase { background: #ffd98a; color: #6b3d00; }

/* --- Senja 17:30-19:00 --- */
.hero.t-dusk { background: linear-gradient(180deg, #16234f 0%, #4b3a7a 35%, #b4567a 65%, #ff8a5c 100%); }
.hero.t-dusk .hero-stars { opacity: .35; }
.hero.t-dusk .celestial { background: radial-gradient(circle, #ffe1c2 0%, #ff9d5c 60%, #ff6a3d 100%);
  box-shadow: 0 0 50px 20px rgba(255,120,80,.6), 0 0 160px 80px rgba(255,100,70,.28); }
.hero.t-dusk .hero-glow { background: radial-gradient(circle, rgba(255,130,90,.5) 0%, transparent 65%); }
.hero.t-dusk .hero-mtn polygon:nth-of-type(1) { fill: rgba(255,170,160,.2); }
.hero.t-dusk .hero-mtn polygon:nth-of-type(2) { fill: rgba(100,80,140,.7); }
.hero.t-dusk .hero-mtn polygon:nth-of-type(3), .hero.t-dusk .hero-mtn polygon:nth-of-type(4),
.hero.t-dusk .hero-mtn polygon:nth-of-type(5) { fill: #ffb3a1; }
.hero.t-dusk .ht-phase { background: #ff9d5c; color: #fff; }

/* --- Malam 19:00-05:00 --- */
.hero.t-night { background: radial-gradient(ellipse at 80% 0%, rgba(120,140,255,.18) 0%, transparent 55%),
  linear-gradient(180deg, #040b1f 0%, #0b1e45 50%, #173a72 100%); }
.hero.t-night .hero-stars { opacity: 1; }
.hero.t-night .hero-glow { background: radial-gradient(circle, rgba(190,205,255,.22) 0%, transparent 65%); }
.hero.t-night .hero-mtn polygon:nth-of-type(1) { fill: rgba(150,180,255,.12); }
.hero.t-night .hero-mtn polygon:nth-of-type(2) { fill: rgba(60,90,150,.75); }
.hero.t-night .hero-mtn polygon:nth-of-type(3), .hero.t-night .hero-mtn polygon:nth-of-type(4),
.hero.t-night .hero-mtn polygon:nth-of-type(5) { fill: #dfe8fb; }
.hero.t-night .ht-phase { background: #1d2f5e; color: #dfe8fb; border: 1px solid rgba(255,255,255,.3); }
@media (prefers-reduced-motion: reduce) { .hero .hero-stars { animation: none; } }

/* =================== SIDEBAR PENUH =================== */
.skin-blue .main-sidebar { position: fixed; top: 0; bottom: 0; padding-top: 50px; overflow-y: auto; overflow-x: hidden;
  scrollbar-width: thin; }
.main-sidebar .sidebar { display: flex; flex-direction: column; min-height: calc(100vh - 50px); padding-bottom: 0; }
.sb-head { margin: 16px 18px 4px 18px; font-size: 10px; font-weight: 800; letter-spacing: 2.4px; color: var(--soft); }
.sb-card { margin: 10px 12px 0 12px; padding: 12px 12px 10px 12px; border-radius: 14px;
  background: rgba(255,255,255,.78); border: 1px solid #fff; box-shadow: 0 6px 18px rgba(19,64,126,.08); }
.sb-title { font-size: 10px; font-weight: 800; letter-spacing: 1.8px; color: var(--deep); margin-bottom: 8px; }
.sb-title .fa, .sb-title .fas { color: var(--sky); width: 14px; }
.sb-title.light { color: #fff; } .sb-title.light .fa, .sb-title.light .fas { color: #fff; opacity: .85; }
.sb-filter .form-group { padding: 0 !important; margin-bottom: 4px; }
.sb-filter label { display: none; }
.sb-filter .side-note { margin: 4px 0 0 0; padding: 7px 9px; font-size: 10.5px; background: var(--frost); border: 0; }

/* snapshot periode */
.sb-snap { display: flex; align-items: center; gap: 12px; }
.sb-ring-wrap { position: relative; width: 84px; height: 84px; flex-shrink: 0; }
.sb-ring { width: 84px; height: 84px; display: block; }
.sb-ring-bar { transition: stroke-dasharray 1s ease; }
.sb-ring-txt { position: absolute; inset: 0; display: flex; flex-direction: column; align-items: center; justify-content: center; line-height: 1.1; }
.sb-ring-txt b { font-family: 'Outfit', sans-serif; font-size: 17px; color: var(--summit); }
.sb-ring-txt span { font-size: 9.5px; color: var(--muted); }
.sb-stats { flex: 1; display: flex; flex-direction: column; gap: 6px; min-width: 0; }
.sb-st { display: flex; align-items: center; gap: 8px; }
.sb-st b { display: block; font-family: 'Outfit', sans-serif; font-size: 13.5px; color: var(--summit); line-height: 1.1; }
.sb-st span { font-size: 9.5px; color: var(--muted); }
.sb-st-ic { width: 24px; height: 24px; border-radius: 7px; flex-shrink: 0; display: flex !important; align-items: center; justify-content: center;
  font-size: 11px !important; color: #fff !important; background: linear-gradient(135deg, #13407e, #2f74d0); }
.sb-st-ic.g { background: linear-gradient(135deg, #1d7fc4, #7fd0f2); } .sb-st-ic.r { background: linear-gradient(135deg, #b8405c, #e8788f); }

/* kartu waktu Himalaya (warna mengikuti waktu Nepal) */
.sb-time { position: relative; overflow: hidden; margin: 10px 12px 0 12px; height: 112px; border-radius: 14px; color: #fff;
  background: linear-gradient(180deg, #1b63cf, #7cc0f2); box-shadow: 0 8px 20px rgba(19,64,126,.18); transition: background 1.5s; }
.sbt-body { position: relative; z-index: 2; padding: 11px 13px; }
.sbt-row { display: flex; align-items: baseline; gap: 6px; }
.sb-clock { font-family: 'Outfit', sans-serif; font-weight: 800; font-size: 28px; line-height: 1; text-shadow: 0 2px 8px rgba(0,0,0,.2); font-variant-numeric: tabular-nums; }
.sb-zone { font-size: 10px; font-weight: 700; opacity: .85; }
.sb-phase { display: inline-block; margin-top: 6px; padding: 1px 9px; border-radius: 12px; font-size: 10.5px; font-weight: 800;
  background: rgba(255,255,255,.92); color: var(--summit); }
.sbt-orb { position: absolute; z-index: 1; left: 70%; top: 30%; width: 26px; height: 26px; margin: -13px 0 0 -13px; border-radius: 50%;
  background: radial-gradient(circle, #fff 0%, #fff3c4 60%, #ffd76a 100%); box-shadow: 0 0 22px 8px rgba(255,230,150,.5);
  transition: left 2s, top 2s, background 1.5s, box-shadow 1.5s; }
.sbt-orb.moon { background: radial-gradient(circle at 36% 36%, #fff, #dfe6f7 70%); box-shadow: 0 0 20px 6px rgba(210,220,255,.35); }
.sbt-stars { position: absolute; inset: 0; z-index: 0; opacity: 0; transition: opacity 1.5s;
  background-image: radial-gradient(1px 1px at 20px 20px, #fff 50%, transparent 51%), radial-gradient(1.4px 1.4px at 70px 50px, #fff 50%, transparent 51%),
    radial-gradient(1px 1px at 130px 15px, #fff 50%, transparent 51%), radial-gradient(1px 1px at 180px 60px, #fff 50%, transparent 51%);
  background-size: 200px 80px; }
.sbt-mtn { position: absolute; left: 0; right: 0; bottom: -1px; height: 42px; z-index: 1; }
.sbt-mtn svg { width: 100%; height: 100%; display: block; }
.sb-time.t-dawn { background: linear-gradient(180deg, #2b2f66, #a2668f 60%, #f6b183); } .sb-time.t-dawn .sbt-stars { opacity: .4; }
.sb-time.t-dawn .sbt-orb { background: radial-gradient(circle, #fff3e0, #ff9a5a); box-shadow: 0 0 22px 8px rgba(255,150,100,.55); }
.sb-time.t-morning { background: linear-gradient(180deg, #2a6fd0, #8fcdf5); }
.sb-time.t-day { background: linear-gradient(180deg, #1b63cf, #7cc0f2); }
.sb-time.t-afternoon { background: linear-gradient(180deg, #2a5db8, #d9a56f 75%, #f3c98d); }
.sb-time.t-afternoon .sbt-orb { background: radial-gradient(circle, #fffaf0, #ffb648); box-shadow: 0 0 22px 8px rgba(255,190,100,.55); }
.sb-time.t-dusk { background: linear-gradient(180deg, #16234f, #b4567a 60%, #ff8a5c); } .sb-time.t-dusk .sbt-stars { opacity: .3; }
.sb-time.t-dusk .sbt-orb { background: radial-gradient(circle, #ffe1c2, #ff6a3d); box-shadow: 0 0 22px 8px rgba(255,110,70,.55); }
.sb-time.t-night { background: linear-gradient(180deg, #040b1f, #173a72); } .sb-time.t-night .sbt-stars { opacity: 1; }

/* tangga kamp */
.sb-ladder { position: relative; padding-left: 4px; }
.sb-ladder::before { content: ''; position: absolute; left: 9px; top: 8px; bottom: 8px; width: 2px; border-radius: 2px;
  background: linear-gradient(180deg, #e8576f, #1d5fbf 25%, #7fd0f2); }
.sb-step { position: relative; display: flex; align-items: center; gap: 10px; padding: 4px 0; font-size: 11.5px; }
.sb-dot { width: 12px; height: 12px; border-radius: 50%; flex-shrink: 0; background: #fff; border: 2.5px solid var(--royal); z-index: 1; }
.sb-step.top .sb-dot { border-color: #e8576f; background: #e8576f; box-shadow: 0 0 0 4px rgba(232,87,111,.18); }
.sb-cn { flex: 1; font-weight: 700; color: var(--deep); }
.sb-ca { font-family: 'Outfit', sans-serif; font-weight: 700; color: var(--muted); font-size: 11px; font-variant-numeric: tabular-nums; }
.sb-step.top .sb-cn, .sb-step.top .sb-ca { color: #c4405e; }

/* kartu puncak menempel di dasar */
.sb-spacer { flex: 1 1 auto; min-height: 12px; }
.main-sidebar .side-card { margin: 12px 12px 12px 12px; flex-shrink: 0; }
.sidebar-collapse .sb-card, .sidebar-collapse .sb-time, .sidebar-collapse .sb-head { display: none; }

/* =================== SUHU HIMALAYA (sidebar) =================== */
.sb-temp { position: relative; overflow: hidden; }
.sb-temp > *:not(.stp-snow) { position: relative; z-index: 1; }
.stp-main { display: flex; align-items: center; gap: 12px; margin: 2px 0 8px 0; }
.thermo { position: relative; width: 22px; height: 78px; flex-shrink: 0; }
.thermo-tube { position: absolute; left: 6px; top: 0; width: 10px; height: 64px; border-radius: 6px; overflow: hidden;
  background: var(--frost); border: 1.5px solid var(--ice); }
.thermo-fill { position: absolute; left: 0; right: 0; bottom: 0; height: 8%; border-radius: 6px;
  background: linear-gradient(0deg, #1d5fbf, #7fd0f2); transition: height 1.6s cubic-bezier(.2,.7,.2,1), background .8s; }
.thermo-ticks { position: absolute; inset: 0; display: flex; flex-direction: column; justify-content: space-evenly; }
.thermo-ticks span { display: block; height: 1px; width: 5px; background: rgba(19,64,126,.25); }
.thermo-bulb { position: absolute; left: 1px; bottom: 0; width: 20px; height: 20px; border-radius: 50%;
  background: radial-gradient(circle at 35% 35%, #9fdcf7, #1d5fbf); border: 1.5px solid #fff; box-shadow: 0 0 0 1.5px var(--ice), 0 0 12px rgba(29,95,191,.4);
  animation: bulb 2.4s ease-in-out infinite; }
@keyframes bulb { 50% { box-shadow: 0 0 0 1.5px var(--ice), 0 0 20px rgba(29,95,191,.65); } }
.stp-read { flex: 1; min-width: 0; }
.stp-val { display: flex; align-items: flex-start; line-height: 1; }
.stp-num { font-family: 'Outfit', sans-serif; font-weight: 800; font-size: 32px; color: var(--summit); font-variant-numeric: tabular-nums; }
.stp-unit { font-family: 'Outfit', sans-serif; font-weight: 700; font-size: 14px; color: var(--sky); margin: 3px 0 0 2px; }
.stp-lbl { margin-top: 4px; font-size: 10px; color: var(--muted); line-height: 1.3; }
.stp-wx { width: 40px; height: 40px; flex-shrink: 0; border-radius: 12px; display: flex; align-items: center; justify-content: center;
  font-size: 19px; color: #fff; background: linear-gradient(135deg, #4a7fc9, #a9cff3); box-shadow: 0 6px 14px rgba(19,64,126,.2); }
.stp-wx .fas { animation: wxFloat 3s ease-in-out infinite; }
.stp-wx[data-wx=sun] { background: linear-gradient(135deg, #f59e0b, #fcd34d); }
.stp-wx[data-wx=sun] .fas { animation: wxSpin 12s linear infinite; }
.stp-wx[data-wx=snowflake] .fas { animation: wxSpin 6s linear infinite; }
.stp-wx[data-wx=bolt] { background: linear-gradient(135deg, #4b3a7a, #8b8cf5); } .stp-wx[data-wx=bolt] .fas { animation: wxFlash 1.8s steps(2) infinite; }
@keyframes wxFloat { 50% { transform: translateY(-3px); } }
@keyframes wxSpin { to { transform: rotate(360deg); } }
@keyframes wxFlash { 50% { opacity: .35; } }
.stp-rows { display: flex; flex-direction: column; gap: 5px; padding-top: 8px; border-top: 1px dashed var(--ice); }
.stp-row { display: flex; align-items: center; gap: 6px; font-size: 11px; color: var(--muted); }
.stp-row > span:first-child .fa, .stp-row > span:first-child .fas { color: var(--sky); }
.stp-row b { margin-left: auto; font-family: 'Outfit', sans-serif; font-size: 12.5px; color: var(--summit); font-variant-numeric: tabular-nums; }
.stp-windic { display: inline-block; color: var(--sky); animation: windPulse 2s ease-in-out infinite; }
@keyframes windPulse { 0%,100% { transform: translateX(0); opacity: 1; } 50% { transform: translateX(3px); opacity: .55; } }
.stp-note { margin-top: 7px; font-size: 9.5px; color: var(--soft); line-height: 1.4; }
.sb-temp.err .stp-note { color: #c4405e; }
.sb-temp.err .stp-note::before { content: '\\26A0  '; }
/* salju turun di kartu saat suhu < 0 */
.stp-snow { position: absolute; inset: 0; z-index: 0; pointer-events: none; opacity: 0; transition: opacity 1s; }
.sb-temp.freezing .stp-snow { opacity: 1; }
.stp-snow span { position: absolute; top: -8px; width: 4px; height: 4px; border-radius: 50%; background: #b9dcf7; animation: stpSnow linear infinite; }
.stp-snow span:nth-child(1) { left: 10%; animation-duration: 6s; } .stp-snow span:nth-child(2) { left: 24%; animation-duration: 8s; animation-delay: -2s; }
.stp-snow span:nth-child(3) { left: 38%; animation-duration: 7s; animation-delay: -4s; } .stp-snow span:nth-child(4) { left: 52%; animation-duration: 9s; animation-delay: -1s; }
.stp-snow span:nth-child(5) { left: 66%; animation-duration: 6.5s; animation-delay: -3s; } .stp-snow span:nth-child(6) { left: 78%; animation-duration: 8.5s; animation-delay: -5s; }
.stp-snow span:nth-child(7) { left: 88%; animation-duration: 7.5s; animation-delay: -6s; } .stp-snow span:nth-child(8) { left: 95%; animation-duration: 9.5s; animation-delay: -2.5s; }
@keyframes stpSnow { to { transform: translate(-10px, 260px); } }
.sb-temp.extreme .thermo-fill { background: linear-gradient(0deg, #0b2545, #4a7fc9); }
.sb-temp.extreme .stp-num { color: #13407e; }
@media (prefers-reduced-motion: reduce) { .sb-temp * { animation: none !important; } }

/* =================== MULTI-BAHASA: bendera, font, RTL =================== */
.lang-switch .radio-inline input + span { padding: 2px 3px !important; }
.lang-switch .radio-inline span.lg-opt { display: inline-flex; align-items: center; gap: 5px; padding: 1px 7px 1px 1px; }
.flg, .lang-switch .radio-inline span.flg { display: inline-block; flex-shrink: 0; width: 17px; height: 17px; padding: 0; border-radius: 50%;
  background-color: #fff; background-position: center; background-size: cover; background-repeat: no-repeat;
  box-shadow: 0 0 0 1.5px rgba(255,255,255,.85), 0 1px 3px rgba(0,0,0,.35); transition: transform .2s; }
.lang-switch .radio-inline:hover span.flg { transform: scale(1.15); }
.lang-switch .radio-inline input:checked + span .lg-opt { color: #0b2545; }
.lang-switch .radio-inline input:checked + span .flg { box-shadow: 0 0 0 2px #1d5fbf, 0 1px 3px rgba(0,0,0,.3); }
.flg-id { background-image: url(data:image/svg+xml,%3Csvg%20xmlns%3D%27http%3A%2F%2Fwww.w3.org%2F2000%2Fsvg%27%20viewBox%3D%270%200%2060%2060%27%3E%3Crect%20width%3D%2760%27%20height%3D%2730%27%20fill%3D%27%23e70011%27%2F%3E%3Crect%20y%3D%2730%27%20width%3D%2760%27%20height%3D%2730%27%20fill%3D%27%23fff%27%2F%3E%3C%2Fsvg%3E); }
.flg-en { background-image: url(data:image/svg+xml,%3Csvg%20xmlns%3D%27http%3A%2F%2Fwww.w3.org%2F2000%2Fsvg%27%20viewBox%3D%2715%200%2030%2030%27%3E%3CclipPath%20id%3D%27t%27%3E%3Cpath%20d%3D%27M30%2C15h30v15zv15h-30zh-30v-15zv-15h30z%27%2F%3E%3C%2FclipPath%3E%3Cpath%20d%3D%27M0%2C0v30h60v-30z%27%20fill%3D%27%23012169%27%2F%3E%3Cpath%20d%3D%27M0%2C0L60%2C30M60%2C0L0%2C30%27%20stroke%3D%27%23fff%27%20stroke-width%3D%276%27%2F%3E%3Cpath%20d%3D%27M0%2C0L60%2C30M60%2C0L0%2C30%27%20clip-path%3D%27url%28%23t%29%27%20stroke%3D%27%23C8102E%27%20stroke-width%3D%274%27%2F%3E%3Cpath%20d%3D%27M30%2C0v30M0%2C15h60%27%20stroke%3D%27%23fff%27%20stroke-width%3D%2710%27%2F%3E%3Cpath%20d%3D%27M30%2C0v30M0%2C15h60%27%20stroke%3D%27%23C8102E%27%20stroke-width%3D%276%27%2F%3E%3C%2Fsvg%3E); }
.flg-ne { background-image: url(data:image/svg+xml,%3Csvg%20xmlns%3D%27http%3A%2F%2Fwww.w3.org%2F2000%2Fsvg%27%20viewBox%3D%270%200%2060%2060%27%3E%3Crect%20width%3D%2760%27%20height%3D%2760%27%20fill%3D%27%23eef2f8%27%2F%3E%3Cpolygon%20points%3D%2716%2C6%2048%2C30%2026%2C30%2048%2C54%2016%2C54%27%20fill%3D%27%23003893%27%2F%3E%3Cpolygon%20points%3D%2719%2C11.5%2040%2C28%2021.5%2C28%2041.5%2C51%2019%2C51%27%20fill%3D%27%23DC143C%27%2F%3E%3Cpath%20d%3D%27M21%2C21%20a5%2C5%200%200%200%2010%2C0%20a5%2C3.4%200%200%201%20-10%2C0z%27%20fill%3D%27%23fff%27%2F%3E%3Ccircle%20cx%3D%2726%27%20cy%3D%2742%27%20r%3D%274.2%27%20fill%3D%27%23fff%27%2F%3E%3C%2Fsvg%3E); }
.flg-zh { background-image: url(data:image/svg+xml,%3Csvg%20xmlns%3D%27http%3A%2F%2Fwww.w3.org%2F2000%2Fsvg%27%20viewBox%3D%270%200%2060%2060%27%3E%3Crect%20width%3D%2760%27%20height%3D%2760%27%20fill%3D%27%23EE1C25%27%2F%3E%3Cpolygon%20points%3D%2722.0%2C16.0%2024.2%2C22.9%2031.5%2C22.9%2025.6%2C27.2%2027.9%2C34.1%2022.0%2C29.8%2016.1%2C34.1%2018.4%2C27.2%2012.5%2C22.9%2019.8%2C22.9%27%20fill%3D%27%23FFDE00%27%2F%3E%3Cpolygon%20points%3D%2738.7%2C10.1%2038.2%2C12.5%2040.3%2C13.7%2037.9%2C14.0%2037.4%2C16.4%2036.4%2C14.1%2033.9%2C14.4%2035.7%2C12.7%2034.7%2C10.5%2036.9%2C11.7%27%20fill%3D%27%23FFDE00%27%2F%3E%3Cpolygon%20points%3D%2743.6%2C17.7%2043.9%2C20.1%2046.4%2C20.5%2044.1%2C21.6%2044.5%2C24.1%2042.8%2C22.3%2040.6%2C23.4%2041.7%2C21.2%2040.0%2C19.4%2042.4%2C19.8%27%20fill%3D%27%23FFDE00%27%2F%3E%3Cpolygon%20points%3D%2742.4%2C27.7%2043.6%2C29.8%2046.0%2C29.4%2044.3%2C31.2%2045.4%2C33.4%2043.2%2C32.3%2041.5%2C34.1%2041.9%2C31.6%2039.6%2C30.5%2042.1%2C30.1%27%20fill%3D%27%23FFDE00%27%2F%3E%3Cpolygon%20points%3D%2735.3%2C36.1%2037.1%2C37.7%2039.3%2C36.5%2038.3%2C38.7%2040.1%2C40.4%2037.6%2C40.1%2036.6%2C42.4%2036.1%2C40.0%2033.7%2C39.7%2035.8%2C38.5%27%20fill%3D%27%23FFDE00%27%2F%3E%3C%2Fsvg%3E); }
.flg-ja { background-image: url(data:image/svg+xml,%3Csvg%20xmlns%3D%27http%3A%2F%2Fwww.w3.org%2F2000%2Fsvg%27%20viewBox%3D%270%200%2060%2060%27%3E%3Crect%20width%3D%2760%27%20height%3D%2760%27%20fill%3D%27%23fff%27%2F%3E%3Ccircle%20cx%3D%2730%27%20cy%3D%2730%27%20r%3D%2715%27%20fill%3D%27%23BC002D%27%2F%3E%3C%2Fsvg%3E); }
.flg-ar { background-image: url(data:image/svg+xml,%3Csvg%20xmlns%3D%27http%3A%2F%2Fwww.w3.org%2F2000%2Fsvg%27%20viewBox%3D%270%200%2060%2060%27%3E%3Crect%20x%3D%2718%27%20width%3D%2742%27%20height%3D%2720%27%20fill%3D%27%2300732F%27%2F%3E%3Crect%20x%3D%2718%27%20y%3D%2720%27%20width%3D%2742%27%20height%3D%2720%27%20fill%3D%27%23fff%27%2F%3E%3Crect%20x%3D%2718%27%20y%3D%2740%27%20width%3D%2742%27%20height%3D%2720%27%20fill%3D%27%23000%27%2F%3E%3Crect%20width%3D%2718%27%20height%3D%2760%27%20fill%3D%27%23FF0000%27%2F%3E%3C%2Fsvg%3E); }
/* huruf Devanagari, Han, Kana dan Arab */
html[lang=ne] body, html[lang=ne] body *:not(.fa):not(.fas):not(.far):not(.fab):not(.glyphicon) { font-family: 'Plus Jakarta Sans', 'Noto Sans Devanagari', sans-serif !important; }
html[lang=zh] body, html[lang=zh] body *:not(.fa):not(.fas):not(.far):not(.fab):not(.glyphicon) { font-family: 'Plus Jakarta Sans', 'Noto Sans SC', 'Microsoft YaHei', sans-serif !important; }
html[lang=ja] body, html[lang=ja] body *:not(.fa):not(.fas):not(.far):not(.fab):not(.glyphicon) { font-family: 'Plus Jakarta Sans', 'Noto Sans JP', 'Yu Gothic', sans-serif !important; }
html[lang=ar] body, html[lang=ar] body *:not(.fa):not(.fas):not(.far):not(.fab):not(.glyphicon) { font-family: 'Noto Sans Arabic', 'Plus Jakarta Sans', 'Segoe UI', sans-serif !important; }
html[lang=ne] body *, html[lang=zh] body *, html[lang=ja] body *, html[lang=ar] body * { letter-spacing: 0 !important; }
/* Arab: teks ditulis kanan-ke-kiri, tata letak dashboard tetap */
html[lang=ar] .content, html[lang=ar] .main-sidebar .sidebar, html[lang=ar] .topcard { direction: rtl; }
html[lang=ar] .js-plotly-plot, html[lang=ar] .irs, html[lang=ar] .ticker-win, html[lang=ar] .lang-switch { direction: ltr; }
html[lang=ar] .ptitle { padding: 11px 34px 9px 16px; }
html[lang=ar] .ptitle::before { left: auto; right: 14px; }
html[lang=ar] .ptitle::after { left: auto; right: 17.5px; }
html[lang=ar] .hero-time { margin: 0 8px 10px 0; }

/* =================== PEMILIH BAHASA (dropdown) =================== */
.lang-hidden { display: none !important; }
.lang-dd { position: relative; padding: 9px 12px 0 6px; }
.lang-btn { display: inline-flex; align-items: center; gap: 7px; height: 32px; padding: 0 10px 0 6px; border-radius: 18px; cursor: pointer;
  color: #fff; font-weight: 800; font-size: 12px; letter-spacing: .5px;
  background: rgba(255,255,255,.14); border: 1px solid rgba(255,255,255,.3); transition: background .18s, box-shadow .18s; }
.lang-btn:hover, .lang-dd.open .lang-btn { background: rgba(255,255,255,.24); box-shadow: 0 0 0 3px rgba(255,255,255,.12); }
.lang-btn .flg { width: 20px; height: 20px; }
.lb-caret { font-size: 9px; opacity: .85; transition: transform .2s; }
.lang-dd.open .lb-caret { transform: rotate(180deg); }
.lang-menu { position: absolute; right: 12px; top: calc(100% + 8px); z-index: 2000; min-width: 210px; padding: 6px;
  background: #fff; border-radius: 14px; border: 1px solid var(--frost); box-shadow: 0 18px 40px rgba(11,37,69,.28);
  opacity: 0; visibility: hidden; transform: translateY(-6px) scale(.98); transform-origin: top right;
  transition: opacity .18s, transform .18s, visibility .18s; }
.lang-menu::before { content: ''; position: absolute; top: -6px; right: 22px; width: 12px; height: 12px; background: #fff;
  border-left: 1px solid var(--frost); border-top: 1px solid var(--frost); transform: rotate(45deg); }
.lang-dd.open .lang-menu { opacity: 1; visibility: visible; transform: none; }
.lang-item { position: relative; display: flex !important; align-items: center; gap: 11px; padding: 8px 10px !important; border-radius: 10px;
  color: var(--ink) !important; font-size: 13px; font-weight: 600; line-height: 1.2; text-decoration: none !important; }
.lang-item:hover { background: var(--frost); }
.lang-item .flg { width: 22px; height: 22px; box-shadow: 0 0 0 1px rgba(19,64,126,.15), 0 1px 3px rgba(0,0,0,.2); }
.li-name { flex: 1; }
.li-check { color: var(--royal); font-size: 11px; opacity: 0; }
.lang-item.active { background: linear-gradient(90deg, var(--frost), #fff); color: var(--royal) !important; font-weight: 800; }
.lang-item.active .li-check { opacity: 1; }

/* =================== PERBAIKAN PRESISI =================== */
/* tombol bahasa: sejajar di tengah header (tinggi 50px) */
.main-header .navbar-custom-menu > .navbar-nav > li.lang-switch { padding: 0 !important; height: 50px; }
.lang-dd { display: flex; align-items: center; height: 50px; padding: 0 14px 0 6px; }
.lang-btn { height: 32px; line-height: 1; margin: 0; }
.lang-btn > span { display: inline-flex; align-items: center; }
.lang-btn .flg { display: block; margin: 0; }
.lang-menu { top: calc(100% - 4px); }
.main-header .navbar-custom-menu > .navbar-nav > li > a { display: flex; align-items: center; gap: 6px; height: 50px; padding-top: 0; padding-bottom: 0; }

/* menu sidebar: teks boleh turun baris, ikon rata dan tidak keluar batas */
.sidebar-menu, .sidebar-menu > li > a { white-space: normal !important; }
.skin-blue .sidebar-menu > li > a { display: flex !important; align-items: center; gap: 10px; padding: 10px 12px !important;
  line-height: 1.3; overflow: hidden; }
.sidebar-menu > li > a > .fa, .sidebar-menu > li > a > .fas, .sidebar-menu > li > a > .far,
.sidebar-menu > li > a > i { flex: 0 0 20px; width: 20px !important; margin: 0 !important; text-align: center; }
.sidebar-menu > li > a > span { flex: 1 1 auto; min-width: 0; overflow-wrap: anywhere; }
.sb-head { overflow-wrap: anywhere; }

/* kartu sidebar: semua teks tetap di dalam kartu */
.main-sidebar .sb-card, .main-sidebar .sb-time, .main-sidebar .side-card { box-sizing: border-box; max-width: calc(100% - 24px); overflow-wrap: anywhere; }
.sb-title { line-height: 1.35; }
.sb-snap { min-width: 0; } .sb-stats, .sb-st > div { min-width: 0; }
.sb-st b, .sb-st span { overflow-wrap: anywhere; }
.sb-cn { min-width: 0; } .sb-ca { flex-shrink: 0; white-space: nowrap; }
.stp-row { min-width: 0; } .stp-row > span { min-width: 0; overflow-wrap: anywhere; }
.stp-row b { flex-shrink: 0; white-space: nowrap; padding-left: 6px; }
.stp-main { min-width: 0; } .stp-read { min-width: 0; } .stp-lbl { overflow-wrap: anywhere; }
.sbt-row { flex-wrap: wrap; } .sb-phase { max-width: 100%; }
.sb-filter .side-note { overflow-wrap: anywhere; }
.side-card .sc-sub, .side-card .sc-coord { overflow-wrap: anywhere; }

/* =================== HEADER UTAMA (selebar layar) =================== */
.topcard { position: relative; overflow: hidden; margin: -14px -20px 18px -20px; color: #fff;
  background: radial-gradient(ellipse at 85% -20%, rgba(127,208,242,.45) 0%, transparent 55%),
              linear-gradient(115deg, #0b2545 0%, #13407e 45%, #1d5fbf 80%, #2f74d0 100%);
  box-shadow: 0 10px 28px rgba(11,37,69,.28); }
.tc-glow { position: absolute; left: -10%; top: -60%; width: 45%; height: 200%; pointer-events: none;
  background: radial-gradient(closest-side, rgba(255,255,255,.10), transparent); }
.tc-mtn { position: absolute; left: 0; right: 0; bottom: 34px; height: 78px; z-index: 1; pointer-events: none; opacity: .9; }
.tc-mtn svg { width: 100%; height: 100%; display: block; }
.topcard .flakes span { color: rgba(255,255,255,.45); }
.tc-row { position: relative; z-index: 2; display: grid; grid-template-columns: auto minmax(0, 1fr); align-items: center;
  gap: 16px 28px; padding: 18px 24px 22px 24px; }
.tc-brand { display: flex; align-items: center; gap: 16px; min-width: 0; }
.tc-badge { width: 56px; height: 56px; border-radius: 16px; flex-shrink: 0; display: flex; align-items: center;
  justify-content: center; font-size: 24px; color: var(--glacier);
  background: rgba(255,255,255,.10); border: 1px solid rgba(255,255,255,.25);
  box-shadow: inset 0 0 0 4px rgba(255,255,255,.04), 0 8px 20px rgba(0,0,0,.18); }
.tc-title { font-family: 'Outfit', sans-serif; font-weight: 800; font-size: 21px; letter-spacing: 1.5px; line-height: 1.1;
  text-shadow: 0 2px 10px rgba(0,0,0,.25); }
.tc-sub { font-size: 10.5px; font-weight: 600; letter-spacing: 3.5px; color: var(--ice); margin-top: 4px; }
.tc-crumb { display: inline-block; margin-top: 8px; padding: 3px 11px; border-radius: 20px; font-size: 11px; font-weight: 700;
  background: rgba(255,255,255,.14); border: 1px solid rgba(255,255,255,.22); }
.tc-crumb .fa, .tc-crumb .fas { color: var(--glacier); }
.tc-stats { display: grid; grid-template-columns: repeat(4, minmax(0, 1fr)); gap: 10px; }
.bs { display: flex; align-items: center; gap: 10px; min-width: 0; padding: 10px 14px 10px 10px; border-radius: 14px;
  background: rgba(255,255,255,.10); border: 1px solid rgba(255,255,255,.20); backdrop-filter: blur(6px);
  transition: transform .2s, background .2s; }
.bs:hover { transform: translateY(-2px); background: rgba(255,255,255,.16); }
.bs-ic { width: 34px; height: 34px; border-radius: 10px; flex-shrink: 0; display: flex; align-items: center; justify-content: center;
  font-size: 14px; color: #0b2545; background: linear-gradient(135deg, #ffffff, #b9dcf7); }
.bs-val { font-family: 'Outfit', sans-serif; font-weight: 800; font-size: 18px; line-height: 1.1; }
.bs-lab { font-size: 10.5px; color: var(--ice); white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.topcard .ticker { position: relative; z-index: 2; margin: 0; border-radius: 0; border: 0; box-shadow: none;
  background: rgba(6,20,45,.45); border-top: 1px solid rgba(255,255,255,.12); }
.topcard .ticker-label { background: linear-gradient(90deg, #7fd0f2, #b9dcf7); color: #0b2545; }
.topcard .tk-item { color: #e4f1fd; font-weight: 600; }
.topcard .tk-item .fa, .topcard .tk-item .fas { color: var(--glacier); }
@media (max-width: 1560px) { .tc-row { grid-template-columns: 1fr; } }
@media (max-width: 700px) { .tc-title { font-size: 17px; letter-spacing: 1px; } .tc-stats { grid-template-columns: repeat(2, minmax(0, 1fr)); } }

/* ---------- Scrollbar ---------- */
::-webkit-scrollbar { width: 9px; height: 9px; }
::-webkit-scrollbar-thumb { background: var(--ice); border-radius: 10px; border: 2px solid transparent; background-clip: padding-box; }
::-webkit-scrollbar-thumb:hover { background: var(--sky); background-clip: padding-box; }
::-webkit-scrollbar-track { background: transparent; }

/* =================== ELEMEN TAMBAHAN =================== */
/* ---------- Ticker fakta ---------- */
.ticker { display: flex; align-items: stretch; margin: -4px 0 16px 0; border-radius: 12px; overflow: hidden;
  background: rgba(255,255,255,.85); border: 1px solid #fff; box-shadow: var(--shadow); }
.ticker-label { flex-shrink: 0; padding: 7px 14px; color: #fff; font-weight: 800; font-size: 11.5px; letter-spacing: 2px;
  background: linear-gradient(90deg, #0b2545, #1d5fbf); display: flex; align-items: center; gap: 4px;
  clip-path: polygon(0 0, 100% 0, 92% 100%, 0 100%); padding-right: 22px; }
.ticker-win { flex: 1; overflow: hidden; position: relative;
  -webkit-mask-image: linear-gradient(90deg, transparent, #000 4%, #000 96%, transparent);
          mask-image: linear-gradient(90deg, transparent, #000 4%, #000 96%, transparent); }
.ticker-track { display: inline-flex; white-space: nowrap; animation: ticker 60s linear infinite; padding: 7px 0; }
.ticker:hover .ticker-track { animation-play-state: paused; }
.tk-item { font-size: 12.5px; color: var(--deep); font-weight: 600; padding: 0 28px; }
.tk-item .fa { color: var(--glacier); margin-right: 8px; }
@keyframes ticker { from { transform: translateX(0); } to { transform: translateX(-50%); } }

/* ---------- Header halaman ---------- */
.page-head { position: relative; overflow: hidden; display: flex; align-items: center; gap: 16px;
  padding: 18px 22px 30px 22px; margin-bottom: 16px; border-radius: 18px;
  background: linear-gradient(120deg, #ffffff 0%, #eef7ff 60%, #dcedfd 100%);
  border: 1px solid #fff; box-shadow: var(--shadow); }
.ph-ic { width: 56px; height: 56px; border-radius: 16px; flex-shrink: 0; position: relative; z-index: 2;
  display: flex; align-items: center; justify-content: center; color: #fff; font-size: 24px;
  background: linear-gradient(135deg, #0b2545, #2f74d0); box-shadow: 0 10px 22px rgba(19,64,126,.3); }
.ph-txt { position: relative; z-index: 2; }
.ph-txt h3 { margin: 0 0 4px 0; font-size: 22px; font-weight: 800; color: var(--summit); }
.ph-txt p { margin: 0; font-size: 13px; color: var(--muted); max-width: 640px; }
.ph-mtn { position: absolute; right: 0; bottom: -2px; width: 55%; height: 90px; z-index: 1; opacity: .9; pointer-events: none; }
.ph-mtn svg { width: 100%; height: 100%; display: block; }

/* ---------- Bendera doa & salju di hero ---------- */
.flags { position: absolute !important; top: 0; right: 120px; display: flex; gap: 6px; z-index: 2;
  padding-top: 14px; }
.flags::before { content: ''; position: absolute; left: -16px; right: -16px; top: 14px; height: 1px;
  background: rgba(255,255,255,.55); transform: rotate(-3deg); transform-origin: left; }
.flags span { width: 16px; height: 20px; border-radius: 0 0 3px 3px; opacity: .85;
  transform-origin: top center; animation: flutter 3s ease-in-out infinite; }
.flags span:nth-child(5n+1) { background: #4a90e2; }
.flags span:nth-child(5n+2) { background: #ffffff; }
.flags span:nth-child(5n+3) { background: #e8788f; }
.flags span:nth-child(5n+4) { background: #5fc39b; }
.flags span:nth-child(5n+5) { background: #f2c94c; }
.flags span:nth-child(odd) { animation-delay: -1.2s; } .flags span:nth-child(3n) { animation-delay: -.6s; }
@keyframes flutter { 0%,100% { transform: rotate(-4deg) skewX(-3deg); } 50% { transform: rotate(5deg) skewX(4deg); } }
.flakes { position: absolute !important; inset: 0; z-index: 1 !important; pointer-events: none; }
.flakes span { position: absolute; top: -20px; color: rgba(255,255,255,.7); animation: flake linear infinite; }
.flakes span:nth-child(1) { left: 8%;  font-size: 10px; animation-duration: 11s; }
.flakes span:nth-child(2) { left: 20%; font-size: 14px; animation-duration: 15s; animation-delay: -4s; }
.flakes span:nth-child(3) { left: 33%; font-size: 9px;  animation-duration: 9s;  animation-delay: -2s; }
.flakes span:nth-child(4) { left: 47%; font-size: 12px; animation-duration: 13s; animation-delay: -7s; }
.flakes span:nth-child(5) { left: 58%; font-size: 16px; animation-duration: 17s; animation-delay: -1s; }
.flakes span:nth-child(6) { left: 69%; font-size: 10px; animation-duration: 10s; animation-delay: -5s; }
.flakes span:nth-child(7) { left: 78%; font-size: 13px; animation-duration: 14s; animation-delay: -9s; }
.flakes span:nth-child(8) { left: 88%; font-size: 9px;  animation-duration: 12s; animation-delay: -3s; }
.flakes span:nth-child(9) { left: 95%; font-size: 11px; animation-duration: 16s; animation-delay: -6s; }
@keyframes flake { 0% { transform: translate(0,0) rotate(0); opacity: 0; } 10% { opacity: .9; }
  100% { transform: translate(-40px, 340px) rotate(360deg); opacity: 0; } }
.hero::after { content: ''; position: absolute; top: 0; left: -60%; width: 40%; height: 100%; z-index: 1;
  background: linear-gradient(100deg, transparent, rgba(255,255,255,.12), transparent);
  animation: shine 7s ease-in-out infinite; pointer-events: none; }
@keyframes shine { 0%, 60% { left: -60%; } 100% { left: 130%; } }

/* ---------- Sparkline KPI ---------- */
.kpi-spark { position: absolute; right: 12px; bottom: 8px; z-index: 0; opacity: .75; pointer-events: none; }
.kpi-spark svg { display: block; overflow: visible; }
.spk-line { stroke-dasharray: 300; animation: draw 1.4s ease-out both; }
@keyframes draw { from { stroke-dashoffset: 300; } to { stroke-dashoffset: 0; } }
@media (max-width: 1100px) { .kpi-spark { opacity: .35; } }

/* ---------- Rute pendakian ---------- */
.route-wrap { width: 100%; }
.route-svg { width: 100%; height: auto; display: block; font-family: 'Plus Jakarta Sans', sans-serif; }
.rt-name { font-size: 11px; font-weight: 800; fill: #0b2545; }
.rt-alt  { font-size: 10px; font-weight: 600; fill: #5d7598; }
.rt-seg  { font-size: 9.5px; font-style: italic; fill: #4a90e2; letter-spacing: .5px; }
.rt-dz   { font-size: 9.5px; font-weight: 800; fill: #d9536f; letter-spacing: 1.5px; }
.rt-flagtxt { font-size: 9.5px; font-weight: 800; fill: #fff; }
.rt-path { stroke-dasharray: 900; animation: draw-rt 2.2s ease-out .2s both; }
@keyframes draw-rt { from { stroke-dashoffset: 900; } to { stroke-dashoffset: 0; } }
.camp { animation: pop .5s ease-out both; }
.camp:nth-of-type(1) { animation-delay: .3s; } .camp:nth-of-type(2) { animation-delay: .6s; }
.camp:nth-of-type(3) { animation-delay: .9s; } .camp:nth-of-type(4) { animation-delay: 1.2s; }
.camp:nth-of-type(5) { animation-delay: 1.5s; } .camp:nth-of-type(6) { animation-delay: 1.8s; }
.camp.summit circle { animation: pulse 2s ease-in-out 2.2s infinite; transform-origin: 560px 37.7px; }
.rt-flag { transform-origin: 560px 31px; animation: rise-flag .7s ease-out 2.1s both; }
@keyframes pop { from { opacity: 0; transform: translateY(6px); } to { opacity: 1; transform: none; } }
@keyframes pulse { 0%,100% { transform: scale(1); } 50% { transform: scale(1.35); } }
@keyframes rise-flag { from { opacity: 0; transform: scaleY(0); } to { opacity: 1; transform: scaleY(1); } }

/* ---------- Kartu fakta ---------- */
.facts { display: grid; grid-template-columns: 1fr; gap: 10px; }
.fact { display: flex; align-items: center; gap: 12px; padding: 10px 12px; border-radius: 12px;
  background: linear-gradient(90deg, #f1f8ff, #ffffff); border: 1px solid var(--frost); transition: transform .2s; }
.fact:hover { transform: translateX(4px); border-color: var(--ice); }
.fact-ic { width: 40px; height: 40px; border-radius: 12px; flex-shrink: 0; display: flex; align-items: center;
  justify-content: center; color: #fff; font-size: 16px; background: linear-gradient(135deg, #1d7fc4, #7fd0f2); }
.fact:nth-child(2) .fact-ic { background: linear-gradient(135deg, #13407e, #4a90e2); }
.fact:nth-child(3) .fact-ic { background: linear-gradient(135deg, #4a7fc9, #a9cff3); }
.fact:nth-child(4) .fact-ic { background: linear-gradient(135deg, #0b2545, #2b5a9a); }
.fact b { display: block; font-family: 'Outfit', sans-serif; font-size: 18px; color: var(--summit); line-height: 1.1; }
.fact span { font-size: 11.5px; color: var(--muted); }

/* ---------- Kartu sidebar ---------- */
.side-card { position: relative; overflow: hidden; margin: 14px 15px; padding: 14px 14px 16px 14px;
  border-radius: 14px; color: #fff; text-align: left;
  background: linear-gradient(160deg, #0b2545 0%, #13407e 55%, #2f74d0 100%);
  box-shadow: 0 10px 24px rgba(11,37,69,.3); }
.sc-mtn { position: absolute; left: 0; right: 0; bottom: -2px; height: 46px; opacity: .9; }
.sc-mtn svg { width: 100%; height: 100%; display: block; }
.sc-alt { position: relative; font-family: 'Outfit', sans-serif; font-size: 28px; font-weight: 800; line-height: 1; }
.sc-alt small { font-size: 13px; color: var(--glacier); }
.sc-sub { position: relative; font-size: 11px; color: var(--ice); margin-top: 3px; }
.sc-coord { position: relative; font-size: 10px; color: #dcecfb; margin: 6px 0 28px 0; letter-spacing: .5px; }
.sidebar-collapse .side-card, .sidebar-collapse .side-note { display: none; }

/* ---------- Animasi masuk tiap tab ---------- */
.tab-pane.active .glass, .tab-pane.active .kpi, .tab-pane.active .page-head, .tab-pane.active .hero,
.tab-pane.active .biz-scope { animation: rise .6s cubic-bezier(.2,.7,.2,1) both; }
.tab-pane.active .row > div:nth-child(2) > .glass, .tab-pane.active .row > div:nth-child(2) > .kpi { animation-delay: .08s; }
.tab-pane.active .row > div:nth-child(3) > .kpi { animation-delay: .16s; }
.tab-pane.active .row > div:nth-child(4) > .kpi { animation-delay: .24s; }
@keyframes rise { from { opacity: 0; transform: translateY(14px); } to { opacity: 1; transform: none; } }
@media (prefers-reduced-motion: reduce) {
  *, *::before, *::after { animation: none !important; }
}
"

# JavaScript: kamus + penukar bahasa (teks statis) + jam
lang_js <- paste0("
var TR = ", TR_JSON, ";
function tt(k, l){
  l = l || document.documentElement.lang || 'id';
  if (!TR[k]) return k;
  return TR[k][l] !== undefined ? TR[k][l] : TR[k].en;
}
function applyLang(l){
  document.documentElement.lang = l;
  $('.i18n').each(function(){
    var k = $(this).attr('data-k');
    if (TR[k]) { $(this).html(tt(k, l)); }
  });
  if (TR.doc_title) { document.title = tt('doc_title', l); }
}
$(document).on('change', 'input[name=lang]', function(){ applyLang($(this).val()); syncLangBtn(); });
/* tombol bahasa: buka/tutup daftar, pilih bahasa */
function syncLangBtn(){
  var l = $('input[name=lang]:checked').val() || 'id', it = $('.lang-item[data-l=' + l + ']');
  $('.lang-btn .flg').attr('class', 'flg flg-' + l);
  $('.lang-btn .lb-code').text(it.attr('data-code') || l.toUpperCase());
  $('.lang-item').removeClass('active'); it.addClass('active');
}
function closeLang(){ $('.lang-dd').removeClass('open'); $('.lang-btn').attr('aria-expanded', 'false'); }
$(document).on('click', '.lang-btn', function(e){
  e.stopPropagation();
  var dd = $(this).closest('.lang-dd'), open = !dd.hasClass('open');
  dd.toggleClass('open', open); $(this).attr('aria-expanded', open ? 'true' : 'false');
});
$(document).on('click', '.lang-item', function(e){
  e.preventDefault();
  var l = $(this).attr('data-l');
  $('input[name=lang][value=' + l + ']').prop('checked', true).trigger('change');
  closeLang();
});
$(document).on('click', function(e){ if (!$(e.target).closest('.lang-dd').length) closeLang(); });
$(document).on('keydown', function(e){ if (e.key === 'Escape') closeLang(); });
$(function(){ syncLangBtn(); });
$(document).on('shiny:connected', function(){
  applyLang($('input[name=lang]:checked').val() || 'id');
});
")

count_js <- "
function countUp(el){
  var txt = el.textContent.trim();
  if (!/^-?[0-9][0-9,]*([.][0-9]+)?$/.test(txt)) return;
  var dec = (txt.split('.')[1] || '').length;
  var target = parseFloat(txt.replace(/,/g, ''));
  var t0 = null, dur = 1100;
  function fmt(v){ return v.toLocaleString('en-US', {minimumFractionDigits: dec, maximumFractionDigits: dec}); }
  function step(ts){
    if (!t0) t0 = ts;
    var p = Math.min((ts - t0) / dur, 1), e = 1 - Math.pow(1 - p, 3);
    el.textContent = fmt(target * e);
    if (p < 1) requestAnimationFrame(step); else el.textContent = txt;
  }
  requestAnimationFrame(step);
}
$(document).on('shiny:value', function(ev){
  var el = ev.target;
  if ($(el).closest('.kpi-value').length) { setTimeout(function(){ countUp(el); }, 0); }
});
"

scene_js <- "
(function(){
  if (window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches) return;
  var mx = 0, sy = 0, tick = false;
  function paint(){
    tick = false;
    document.querySelectorAll('.scene .layer').forEach(function(l){
      var sp = parseFloat(l.getAttribute('data-speed')) || 0;
      l.style.transform = 'translate3d(' + (-mx * sp * 160) + 'px,' + (sy * sp * 0.6) + 'px,0)';
    });
  }
  function ask(){ if (!tick) { tick = true; requestAnimationFrame(paint); } }
  var wrap = document.querySelector('.content-wrapper');
  function onScroll(){ sy = Math.max(window.scrollY || 0, wrap ? wrap.scrollTop : 0); ask(); }
  window.addEventListener('scroll', onScroll, {passive: true});
  window.addEventListener('mousemove', function(e){ mx = e.clientX / window.innerWidth - 0.5; ask(); });
})();
"

time_js <- "
(function(){
  function nepalNow(){
    var d = new Date();
    return new Date(d.getTime() + d.getTimezoneOffset() * 60000 + 345 * 60000);
  }
  function phaseOf(h){
    if (h >= 5 && h < 6.5) return 'dawn';
    if (h >= 6.5 && h < 10.5) return 'morning';
    if (h >= 10.5 && h < 15) return 'day';
    if (h >= 15 && h < 17.5) return 'afternoon';
    if (h >= 17.5 && h < 19) return 'dusk';
    return 'night';
  }
  function pad(n){ return (n < 10 ? '0' : '') + n; }
  function apply(){
    var t = nepalNow(), h = t.getHours() + t.getMinutes() / 60, ph = phaseOf(h);
    var N = {dawn: tt('ph_dawn'), morning: tt('ph_morning'), day: tt('ph_day'), afternoon: tt('ph_afternoon'),
             dusk: tt('ph_dusk'), night: tt('ph_night'), lbl: tt('ph_lbl')};
    /* posisi matahari (05:30-19:00) atau bulan (19:00-05:30) di busur langit */
    var day = h >= 5.5 && h < 19, p;
    if (day) p = (h - 5.5) / 13.5; else p = ((h < 5.5 ? h + 24 : h) - 19) / 10.5;
    var left = 54 + p * 40, top = 80 - Math.sin(Math.PI * p) * 60;  /* busur di separuh kanan, tidak menutupi teks */
    document.querySelectorAll('.hero').forEach(function(el){
      el.classList.remove('t-dawn', 't-morning', 't-day', 't-afternoon', 't-dusk', 't-night');
      el.classList.add('t-' + ph);
      var c = el.querySelector('.celestial');
      if (c) { c.style.left = left + '%'; c.style.top = top + '%'; c.classList.toggle('moon', !day); }
      var g = el.querySelector('.hero-glow');
      if (g) { g.style.left = left + '%'; g.style.top = top + '%'; }
      var ck = el.querySelector('.ht-clock'); if (ck) ck.textContent = N.lbl + ' ' + pad(t.getHours()) + ':' + pad(t.getMinutes()) + ' NPT';
      var pe = el.querySelector('.ht-phase'); if (pe) pe.textContent = N[ph];
    });
    var sb = document.querySelector('.sb-time');
    if (sb) {
      sb.classList.remove('t-dawn', 't-morning', 't-day', 't-afternoon', 't-dusk', 't-night');
      sb.classList.add('t-' + ph);
      var o = sb.querySelector('.sbt-orb');
      if (o) { o.style.left = (10 + p * 76) + '%'; o.style.top = (72 - Math.sin(Math.PI * p) * 50) + '%'; o.classList.toggle('moon', !day); }
      sb.querySelector('.sb-clock').textContent = pad(t.getHours()) + ':' + pad(t.getMinutes());
      sb.querySelector('.sb-phase').textContent = N[ph];
    }
  }
  $(document).on('shiny:value', function(e){ if (e.name === 'hero') setTimeout(apply, 0); });
  $(document).on('change', 'input[name=lang]', function(){ setTimeout(apply, 0); });
  $(function(){ apply(); setInterval(apply, 20000); });
})();
"

temp_js <- "
(function(){
  var SUMMIT = 'https://api.open-meteo.com/v1/forecast?latitude=27.9881&longitude=86.9250&elevation=8849&current=temperature_2m,wind_speed_10m,weather_code';
  var BASE   = 'https://api.open-meteo.com/v1/forecast?latitude=28.0026&longitude=86.8528&elevation=5364&current=temperature_2m';
  var W = {s: null, b: null, w: null, c: null, err: false};
  function wxName(c){
    if (c === 0) return 'sun';
    if (c === 1 || c === 2) return 'cloud-sun';
    if (c === 45 || c === 48) return 'smog';
    if ((c >= 71 && c <= 77) || c === 85 || c === 86) return 'snowflake';
    if (c >= 95) return 'bolt';
    if (c >= 51) return 'cloud-showers-heavy';
    return 'cloud';
  }
  function countTo(el, to, dec){
    var from = parseFloat(el.getAttribute('data-v')); if (isNaN(from)) from = 0;
    el.setAttribute('data-v', to);
    var t0 = null;
    function st(ts){ if (!t0) t0 = ts; var p = Math.min((ts - t0) / 1400, 1), e = 1 - Math.pow(1 - p, 3);
      el.textContent = (from + (to - from) * e).toFixed(dec); if (p < 1) requestAnimationFrame(st); }
    requestAnimationFrame(st);
  }
  function paint(){
    var card = document.getElementById('sbTemp'); if (!card) return;
    var en = document.documentElement.lang === 'en';
    var num = card.querySelector('.stp-num');
    if (W.s === null) { num.textContent = '--'; card.classList.toggle('err', W.err); return; }
    card.classList.remove('err');
    countTo(num, W.s, 1);
    var pct = Math.max(4, Math.min(100, (W.s + 45) / 60 * 100));
    card.querySelector('.thermo-fill').style.height = pct + '%';
    card.classList.toggle('freezing', W.s < 0);
    card.classList.toggle('extreme', W.s <= -25);
    card.querySelector('.stp-bc').textContent = (W.b === null ? '--' : W.b.toFixed(1)) + ' \u00b0C';
    card.querySelector('.stp-wind').textContent = (W.w === null ? '--' : Math.round(W.w)) + ' ' + tt('u_kmh');
    var wi = card.querySelector('.stp-windic');
    if (wi && W.w !== null) wi.style.animationDuration = Math.max(0.4, 3 - W.w / 40) + 's';
    var box = card.querySelector('.stp-wx'), i = document.createElement('i');
    i.className = 'fas fa-' + wxName(W.c);
    box.innerHTML = ''; box.appendChild(i); box.setAttribute('data-wx', wxName(W.c));
  }
  function load(){
    if (!window.fetch) return;
    Promise.all([fetch(SUMMIT).then(function(r){ return r.json(); }), fetch(BASE).then(function(r){ return r.json(); })])
      .then(function(res){
        var a = res[0].current, b = res[1].current;
        W.s = a.temperature_2m; W.w = a.wind_speed_10m; W.c = a.weather_code; W.b = b.temperature_2m; W.err = false;
        paint();
      })
      .catch(function(){ W.err = true; paint(); });
  }
  $(document).on('change', 'input[name=lang]', function(){ setTimeout(paint, 0); });
  $(function(){ load(); setInterval(load, 15 * 60 * 1000); });
})();
"

clock_js <- "
function pad(n){ return (n<10?'0':'') + n; }
function tick(){
  var d = new Date();
  var s = d.getFullYear()+'-'+pad(d.getMonth()+1)+'-'+pad(d.getDate())+'  '+
          pad(d.getHours())+':'+pad(d.getMinutes())+':'+pad(d.getSeconds());
  var el = document.getElementById('clock');
  if (el) el.textContent = s;
}
setInterval(tick, 1000); tick();
"

# ---------------------------------------------------------------------
# 6. UI
# ---------------------------------------------------------------------
LAST_BIAYA <- local({ x <- df[!is.na(df$biaya), ]; x$biaya[which.max(x$tahun)] })
KEYS_CLIMB_X <- c("tahun", "percobaan", "summit", "izin_pendaki", "klien", "staf", "pekerja", "wisatawan")
KEYS_CLIMB_Y <- c("summit", "kematian", "sukses", "rate_mati", "gagal_wisatawan")
KEYS_ECON_X  <- c("tahun", "izin_pendaki", "klien", "staf", "percobaan", "summit", "wisatawan", "porter", "biaya")
KEYS_ECON_Y  <- c("pendapatan", "porter", "biaya", "wisatawan")
KEYS_ENV_X   <- c("tahun", "percobaan", "summit", "klien", "staf", "pekerja", "izin_pendaki")
KEYS_ENV_Y   <- c("limbah", "sampah", "pekerja", "staf")
KEYS_DATA_X  <- names(VAR_LAB$id)
KEYS_DATA_Y  <- setdiff(names(VAR_LAB$id), "tahun")

# label pemilih bahasa (bendera bulat + kode)
LANG_CODE <- c("ID", "EN", "NE", "\u4e2d\u6587", "\u65e5\u672c", "\u0639\u0631\u0628\u064a")
LANG_NAME <- c("Bahasa Indonesia", "English", "\u0928\u0947\u092a\u093e\u0932\u0940", "\u4e2d\u6587",
               "\u65e5\u672c\u8a9e", "\u0627\u0644\u0639\u0631\u0628\u064a\u0629")

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = tagList(icon("mountain"), "EVEREST"),
    tags$li(class = "dropdown", tags$a(href = "#", icon("mountain"), " ", tx("hdr_nepal"))),
    tags$li(class = "dropdown", tags$a(href = "#", icon("clock"), " ", span(id = "clock", "--"))),
    # pemilih bahasa: satu tombol, daftar bahasa muncul saat diklik
    tags$li(class = "dropdown lang-switch",
            div(class = "lang-dd",
                tags$button(type = "button", class = "lang-btn", title = "Bahasa / Language",
                            `aria-haspopup` = "true", `aria-expanded` = "false",
                            tags$span(class = "flg flg-id"), tags$span(class = "lb-code", "ID"),
                            tags$span(class = "lb-caret", icon("chevron-down"))),
                div(class = "lang-menu", role = "menu",
                    lapply(seq_along(LANGS), function(i)
                      tags$a(href = "#", class = "lang-item", role = "menuitem", `data-l` = LANGS[i], `data-code` = LANG_CODE[i],
                             tags$span(class = paste0("flg flg-", LANGS[i])),
                             tags$span(class = "li-name", LANG_NAME[i]),
                             tags$span(class = "li-check", icon("check"))))),
                # input Shiny yang sebenarnya (disembunyikan)
                div(class = "lang-hidden",
                    radioButtons("lang", NULL, choices = setNames(LANGS, LANG_CODE), selected = "id", inline = TRUE))))
  ),
  
  dashboardSidebar(
    div(class = "sb-head", tx("sb_menu")),
    sidebarMenu(
      id = "tabs",
      menuItem(tx("nav_home"),  tabName = "beranda",    icon = icon("home")),
      menuItem(tx("nav_climb"), tabName = "pendakian",  icon = icon("hiking")),
      menuItem(tx("nav_econ"),  tabName = "ekonomi",    icon = icon("coins")),
      menuItem(tx("nav_env"),   tabName = "lingkungan", icon = icon("leaf")),
      menuItem(tx("nav_data"),  tabName = "data",       icon = icon("table")),
      menuItem(tx("nav_biz"),   tabName = "bisnis",     icon = icon("lightbulb"))
    ),
    # ---- filter tahun ----
    div(class = "sb-card sb-filter",
        div(class = "sb-title", icon("calendar-alt"), " ", tx("lbl_range")),
        sliderInput("rentang", tx("lbl_range"), min = min(YEARS), max = max(YEARS),
                    value = c(min(YEARS), max(YEARS)), step = 1, sep = "", ticks = FALSE),
        div(class = "side-note", icon("info-circle"), " ", tx("side_note"))),
    # ---- snapshot periode (dinamis) ----
    div(class = "sb-card",
        div(class = "sb-title", icon("chart-pie"), " ", tx("sb_snap")),
        uiOutput("side_snap")),
    # ---- waktu Himalaya (diisi time_js) ----
    div(class = "sb-time",
        div(class = "sbt-stars"), div(class = "sbt-orb"),
        div(class = "sbt-body",
            div(class = "sb-title light", icon("clock"), " ", tx("sb_time")),
            div(class = "sbt-row", span(class = "sb-clock", "--:--"), span(class = "sb-zone", "NPT")),
            div(class = "sb-phase", "-")),
        div(class = "sbt-mtn", mtn_svg(front = "rgba(255,255,255,.22)", mid = "rgba(255,255,255,.14)", back = "rgba(255,255,255,.07)"))),
    # ---- suhu Himalaya (data langsung Open-Meteo, diisi temp_js) ----
    div(class = "sb-card sb-temp", id = "sbTemp",
        div(class = "stp-snow", lapply(1:8, function(i) span())),
        div(class = "sb-title", icon("thermometer-half"), " ", tx("sb_temp")),
        div(class = "stp-main",
            div(class = "thermo",
                div(class = "thermo-tube", div(class = "thermo-fill"),
                    div(class = "thermo-ticks", span(), span(), span(), span())),
                div(class = "thermo-bulb")),
            div(class = "stp-read",
                div(class = "stp-val", span(class = "stp-num", "--"), span(class = "stp-unit", "\u00b0C")),
                div(class = "stp-lbl", tx("sb_tsum"))),
            div(class = "stp-wx", tags$i(class = "fas fa-cloud"))),
        div(class = "stp-rows",
            div(class = "stp-row", span(icon("campground"), " ", tx("sb_tbc")), tags$b(class = "stp-bc", "--")),
            div(class = "stp-row", span(class = "stp-windic", icon("wind")), span(tx("sb_wind")), tags$b(class = "stp-wind", "--"))),
        div(class = "stp-note", tx("sb_tnote"))),
    # ---- tangga kamp ----
    div(class = "sb-card",
        div(class = "sb-title", icon("route"), " ", tx("sb_route")),
        div(class = "sb-ladder",
            div(class = "sb-step top", span(class = "sb-dot"), span(class = "sb-cn", "Summit"), span(class = "sb-ca", "8.849 m")),
            div(class = "sb-step", span(class = "sb-dot"), span(class = "sb-cn", "Camp IV"), span(class = "sb-ca", "7.950 m")),
            div(class = "sb-step", span(class = "sb-dot"), span(class = "sb-cn", "Camp III"), span(class = "sb-ca", "7.162 m")),
            div(class = "sb-step", span(class = "sb-dot"), span(class = "sb-cn", "Camp II"), span(class = "sb-ca", "6.400 m")),
            div(class = "sb-step", span(class = "sb-dot"), span(class = "sb-cn", "Camp I"), span(class = "sb-ca", "6.065 m")),
            div(class = "sb-step", span(class = "sb-dot"), span(class = "sb-cn", "Base Camp"), span(class = "sb-ca", "5.364 m")))),
    # ---- kartu puncak menempel di dasar sidebar ----
    div(class = "sb-spacer"),
    div(class = "side-card",
        div(class = "sc-mtn", mtn_svg(front = "rgba(255,255,255,.95)", mid = "rgba(127,208,242,.55)",
                                      back = "rgba(255,255,255,.2)")),
        div(class = "sc-alt", "8.849", tags$small(" m")),
        div(class = "sc-sub", tx("sc_sub")),
        div(class = "sc-coord", icon("map-marker-alt"), " 27\u00b059\u2032N \u00b7 86\u00b055\u2032E"))
  ),
  
  dashboardBody(
    tags$head(tags$title("Dashboard Ekspedisi Gunung Everest"),
              tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
              tags$link(rel = "stylesheet",
                        href = paste0("https://fonts.googleapis.com/css2?family=Outfit:wght@500;700;800&family=Plus+Jakarta+Sans:wght@400;600;700;800",
                                      "&family=Noto+Sans+Devanagari:wght@400;600;700&family=Noto+Sans+SC:wght@400;700",
                                      "&family=Noto+Sans+JP:wght@400;700&family=Noto+Sans+Arabic:wght@400;600;700&display=swap")),
              tags$style(HTML(css))),
    # latar: pemandangan Himalaya berlapis + salju turun
    bg_scene(),
    div(class = "snowfall"),
    
    # ---------- header utama: selebar layar penuh ----------
    div(class = "topcard",
        div(class = "tc-glow"),
        div(class = "tc-mtn", mtn_svg(front = "rgba(6,20,45,.55)", mid = "rgba(127,208,242,.16)",
                                      back = "rgba(255,255,255,.06)")),
        flakes(),
        div(class = "tc-row",
            div(class = "tc-brand",
                div(class = "tc-badge", icon("mountain")),
                div(div(class = "tc-title", tx("banner_title")),
                    div(class = "tc-sub", tx("banner_sub")),
                    div(class = "tc-crumb", uiOutput("crumb", inline = TRUE)))),
            uiOutput("banner_stats", class = "tc-stats")),
        div(class = "ticker",
            div(class = "ticker-label", icon("snowflake"), " ", tx("tk_lbl")),
            div(class = "ticker-win",
                div(class = "ticker-track",
                    lapply(rep(paste0("tk", 1:6), 2), function(k)
                      span(class = "tk-item", icon("mountain"), tx(k))))))),
    
    tabItems(
      
      # ============================ 1. BERANDA ============================
      tabItem(tabName = "beranda",
              uiOutput("hero"),
              fluidRow(
                column(3, kpi("hiking",         "kpi_attempts", "k_percobaan",  GR$royal)),
                column(3, kpi("flag-checkered", "kpi_summit",   "k_summit",     GR$glacier)),
                column(3, kpi("heartbeat",      "kpi_deaths",   "k_kematian",   GR$danger)),
                column(3, kpi("coins",          "kpi_revenue",  "k_pendapatan", GR$summit))
              ),
              fluidRow(
                column(5, panel("pn_donut", plotlyOutput("donut", height = "250px"))),
                column(7, panel("pn_trend", plotlyOutput("line_trend", height = "250px")))
              ),
              fluidRow(
                column(8, panel("pn_route", uiOutput("route"), div(class = "note", tx("route_note")))),
                column(4, panel("pn_facts",
                                div(class = "facts",
                                    div(class = "fact", div(class = "fact-ic", icon("mountain")),
                                        div(tags$b("8.849 m"), span(tx("f1_l")))),
                                    div(class = "fact", div(class = "fact-ic", icon("wind")),
                                        div(tags$b("\u2248 33%"), span(tx("f2_l")))),
                                    div(class = "fact", div(class = "fact-ic", icon("thermometer-empty")),
                                        div(tags$b("\u221219 / \u221236 \u00b0C"), span(tx("f3_l")))),
                                    div(class = "fact", div(class = "fact-ic", icon("flag")),
                                        div(tags$b("1953"), span(tx("f4_l")))))))
              ),
              fluidRow(
                column(6, panel("pn_highlights", uiOutput("sorotan"))),
                column(6, panel("pn_guide",
                                div(class = "navcard", div(class = "ni", style = paste0("background:", GR$royal, ";"), icon("hiking")),
                                    div(tags$b(tx("nav_climb")), div(tx("g_climb")))),
                                div(class = "navcard", div(class = "ni", style = paste0("background:", GR$summit, ";"), icon("coins")),
                                    div(tags$b(tx("nav_econ")), div(tx("g_econ")))),
                                div(class = "navcard", div(class = "ni", style = paste0("background:", GR$glacier, ";"), icon("leaf")),
                                    div(tags$b(tx("nav_env")), div(tx("g_env")))),
                                div(class = "navcard", div(class = "ni", style = paste0("background:", GR$ice, ";"), icon("table")),
                                    div(tags$b(tx("nav_data")), div(tx("g_data")))),
                                div(class = "navcard", div(class = "ni", style = paste0("background:", GR$royal, ";"), icon("lightbulb")),
                                    div(tags$b(tx("nav_biz")), div(tx("g_biz"))))
                ))
              )
      ),
      
      # ============================ 2. PENDAKIAN ============================
      tabItem(tabName = "pendakian",
              page_head("hiking", "ph_climb_t", "ph_climb_s"),
              fluidRow(
                column(6, panel("pn_summit", plotlyOutput("summit_combo", height = "270px"))),
                column(6, panel("pn_death",  plotlyOutput("kematian_combo", height = "270px")))
              ),
              panel("pn_rank", uiOutput("tabel_rank")),
              regUI("reg_pendakian", KEYS_CLIMB_X, KEYS_CLIMB_Y, x_sel = "percobaan", y_sel = "summit")
      ),
      
      # ============================ 3. EKONOMI ============================
      tabItem(tabName = "ekonomi",
              page_head("coins", "ph_econ_t", "ph_econ_s"),
              fluidRow(
                column(8, panel("pn_tourists", plotlyOutput("combo_wisata", height = "270px"))),
                column(4, panel("pn_indic", uiOutput("indikator")))
              ),
              fluidRow(
                column(6, panel("pn_cost",
                                plotlyOutput("combo_biaya", height = "260px"),
                                div(class = "note", tx("pn_cost_n")))),
                column(6, panel("pn_revenue", plotlyOutput("bar_pendapatan", height = "260px")))
              ),
              regUI("reg_ekonomi", KEYS_ECON_X, KEYS_ECON_Y, x_sel = "izin_pendaki", y_sel = "pendapatan")
      ),
      
      # ============================ 4. LINGKUNGAN & SDM ============================
      tabItem(tabName = "lingkungan",
              page_head("leaf", "ph_env_t", "ph_env_s"),
              fluidRow(
                column(6, panel("pn_waste",  plotlyOutput("bar_sampah", height = "260px"))),
                column(6, panel("pn_people", plotlyOutput("bar_tenaga", height = "260px")))
              ),
              fluidRow(
                column(6, panel("pn_radar",
                                plotlyOutput("radar", height = "300px"),
                                div(class = "note", tx("pn_radar_n")))),
                column(6, panel("pn_envsum", uiOutput("env_sum")))
              ),
              regUI("reg_lingkungan", KEYS_ENV_X, KEYS_ENV_Y, x_sel = "percobaan", y_sel = "limbah")
      ),
      
      # ============================ 5. DATA & REGRESI KUSTOM ============================
      tabItem(tabName = "data",
              page_head("table", "ph_data_t", "ph_data_s"),
              panel("pn_table", uiOutput("tabel_data")),
              panel("pn_heat",
                    plotlyOutput("heat", height = "430px"),
                    div(class = "note", tx("heat_note"))),
              regUI("reg_data", KEYS_DATA_X, KEYS_DATA_Y, x_sel = "percobaan", y_sel = "kematian")
      ),
      
      # ============================ 6. PELUANG BISNIS (BARU) ============================
      tabItem(tabName = "bisnis",
              div(class = "hero hero-biz",
                  hero_sky(),
                  icon("lightbulb", class = "bg-ico"),
                  prayer_flags(), flakes(),
                  div(class = "hero-chip", icon("snowflake"), " KHUMBU \u00b7 SAGARMATHA"),
                  hero_time(),
                  h2(tx("biz_title")),
                  p(tx("biz_intro")),
                  div(class = "hero-mtn", mtn_svg())),
              uiOutput("biz_scope"),
              fluidRow(
                column(3, kpi("chart-line",    "biz_k_market", "b_market", GR$royal)),
                column(3, kpi("tags",          "biz_k_price",  "b_price",  GR$summit)),
                column(3, kpi("recycle",       "biz_k_waste",  "b_waste",  GR$glacier)),
                column(3, kpi("user-friends",  "biz_k_ratio",  "b_ratio",  GR$ice))
              ),
              fluidRow(
                column(6, panel("biz_c1", plotlyOutput("biz_c1", height = "270px"),
                                div(class = "note", tx("biz_c1_n")))),
                column(6, panel("biz_c2", plotlyOutput("biz_c2", height = "270px"),
                                div(class = "note", tx("biz_c2_n"))))
              ),
              panel("opp_h", uiOutput("biz_opps"), div(class = "note", style = "margin-top:8px;", tx("opp_note"))),
              fluidRow(
                column(6, panel("biz_c3", plotlyOutput("biz_c3", height = "270px"))),
                column(6, panel("biz_c4", plotlyOutput("biz_c4", height = "270px")))
              ),
              fluidRow(
                column(7, panel("biz_sim",
                                fluidRow(
                                  column(6, numericInput("sim_n", tx("sim_n"), value = 20, min = 0, step = 1)),
                                  column(6, numericInput("sim_price", tx("sim_price"), value = LAST_BIAYA, min = 0, step = 1000))
                                ),
                                fluidRow(
                                  column(6, sliderInput("sim_var", tx("sim_var"), min = 20, max = 95, value = 60,
                                                        step = 5, post = "%", ticks = FALSE)),
                                  column(6, numericInput("sim_fix", tx("sim_fix"), value = 100000, min = 0, step = 5000))
                                ),
                                uiOutput("sim_out"),
                                div(class = "note", style = "margin-top:8px;", tx("sim_note")))),
                column(5, panel("biz_risk_h", uiOutput("biz_risk")))
              )
      )
    ),
    tags$script(HTML(lang_js)),
    tags$script(HTML(clock_js)),
    tags$script(HTML(count_js)),
    tags$script(HTML(scene_js)),
    tags$script(HTML(time_js)),
    tags$script(HTML(temp_js))
  )
)

# ---------------------------------------------------------------------
# 7. DATA TURUNAN UNTUK HALAMAN PELUANG BISNIS
# ---------------------------------------------------------------------
Y1 <- max(YEARS)    # tahun terbaru pada dataset
Y0 <- 2021          # tahun dasar pembanding (tahun pertama pasca-pandemi)

bz <- df %>%
  mutate(
    th       = as.character(tahun),
    # estimasi nilai pasar ekspedisi (juta USD) = klien asing x total biaya per klien
    nilai    = ifelse(!is.na(biaya) & !is.na(klien) & klien > 0, klien * biaya / 1e6, NA_real_),
    izin_plot = ifelse(!is.na(biaya), izin_biaya, NA_real_),
    layanan  = ifelse(!is.na(biaya), biaya - izin_biaya, NA_real_),
    pangsa_layanan = ifelse(!is.na(biaya), (biaya - izin_biaya) / biaya * 100, NA_real_),
    rasio    = ifelse(!is.na(klien) & klien > 0, staf / klien, NA_real_)
  )

# baris terbaru yang nilainya tersedia untuk sebuah kolom
lv <- function(col) {
  x <- bz[!is.na(bz[[col]]), , drop = FALSE]
  x[which.max(x$tahun), , drop = FALSE]
}
val <- function(r, col) if (nrow(r) == 1) r[[col]][1] else NA_real_

level_cls <- function(level, kind) {
  if (kind == "pot") c(high = "t-green", mid = "t-blue", low = "t-amber")[[level]]
  else               c(high = "t-red",   mid = "t-amber", low = "t-green")[[level]]
}

opp_card <- function(ic, color, k, signal, l, pot, risk) {
  div(class = "opp", style = paste0("border-top-color:", color, ";"),
      div(class = "opp-h",
          div(class = "opp-ic", style = paste0("background:", color, ";"), icon(ic)),
          tags$h4(tr(paste0(k, "_t"), l))),
      div(class = "sig", icon("chart-line"), " ", tags$b(tr("opp_sig", l)), " ", signal),
      p(class = "opp-p", tags$b(tr("opp_idea", l)), " ", tr(paste0(k, "_i"), l)),
      p(class = "opp-p", tags$b(tr("opp_target", l)), " ", tr(paste0(k, "_g"), l)),
      div(class = "opp-tags",
          span(class = paste("tag", level_cls(pot, "pot")),
               paste0(tr("opp_pot", l), ": ", tr(paste0("lvl_", pot), l))),
          span(class = paste("tag", level_cls(risk, "risk")),
               paste0(tr("opp_risk", l), ": ", tr(paste0("lvl_", risk), l)))))
}

# ---------------------------------------------------------------------
# 8. SERVER
# ---------------------------------------------------------------------
server <- function(input, output, session) {
  
  # bahasa aktif: salah satu dari LANGS
  L <- reactive(if (!is.null(input$lang) && input$lang %in% LANGS) input$lang else "id")
  
  d <- reactive({
    req(input$rentang)
    df %>% filter(tahun >= input$rentang[1], tahun <= input$rentang[2]) %>%
      arrange(tahun) %>% mutate(th = as.character(tahun))
  })
  fy     <- reactive({ req(input$rentang); input$rentang[2] })
  fokus  <- reactive(df %>% filter(tahun == fy()))
  prev   <- reactive(df %>% filter(tahun == fy() - 1))
  
  # ---------- Modul regresi ----------
  regServer("reg_pendakian",  d, L, KEYS_CLIMB_X, KEYS_CLIMB_Y)
  regServer("reg_ekonomi",    d, L, KEYS_ECON_X,  KEYS_ECON_Y)
  regServer("reg_lingkungan", d, L, KEYS_ENV_X,   KEYS_ENV_Y)
  regServer("reg_data",       d, L, KEYS_DATA_X,  KEYS_DATA_Y)
  
  # ================= BERANDA =================
  output$hero <- renderUI({
    l <- L()
    div(class = "hero",
        hero_sky(),
        icon("snowflake", class = "bg-ico"),
        prayer_flags(), flakes(),
        div(class = "hero-chip", icon("mountain"), " 8.849 M \u00b7 27\u00b059\u2032N 86\u00b055\u2032E"),
        hero_time(),
        h2(tr("hero_h", l)),
        p(sprintf(tr("hero_p1", l), min(YEARS), max(YEARS))),
        p(HTML(tr("hero_p2", l))),
        div(class = "hero-mtn", mtn_svg()))
  })
  
  # ---------- Header: halaman aktif + statistik ringkas ----------
  output$crumb <- renderUI({
    l <- L()
    k <- c(beranda = "nav_home", pendakian = "nav_climb", ekonomi = "nav_econ",
           lingkungan = "nav_env", data = "nav_data", bisnis = "nav_biz")[[if (is.null(input$tabs)) "beranda" else input$tabs]]
    tagList(icon("map-marker-alt"), " ", tr(k, l))
  })
  output$banner_stats <- renderUI({
    l <- L(); x <- d(); f <- fokus()
    coba <- sum(x$percobaan, na.rm = TRUE)
    rate <- if (coba > 0) sum(x$summit, na.rm = TRUE) / coba * 100 else NA_real_
    chip <- function(ic, val, lab) div(class = "bs", div(class = "bs-ic", icon(ic)),
                                       div(div(class = "bs-val", val), div(class = "bs-lab", lab)))
    tagList(
      chip("calendar-alt", paste0(yr(min(x$tahun)), "\u2013", yr(max(x$tahun))), tr("bs_period", l)),
      chip("crosshairs", yr(fy()), tr("bs_focus", l)),
      chip("trophy", if (is.na(rate)) "-" else paste0(fmt(rate, 1), "%"), tr("bs_rate", l)),
      chip("id-card", if (nrow(f) == 1) fmt(f$izin_pendaki) else "-", sprintf(tr("bs_permit", l), yr(fy()))))
  })
  
  # ---------- Sidebar: snapshot periode ----------
  output$side_snap <- renderUI({
    l <- L(); x <- d()
    coba <- sum(x$percobaan, na.rm = TRUE); sm <- sum(x$summit, na.rm = TRUE); mt <- sum(x$kematian, na.rm = TRUE)
    rate <- if (coba > 0) sm / coba * 100 else 0
    C <- 2 * pi * 34
    ring <- HTML(sprintf(paste0(
      "<svg viewBox='0 0 84 84' class='sb-ring' aria-hidden='true'>",
      "<defs><linearGradient id='sbRg' x1='0' y1='0' x2='1' y2='1'><stop offset='0' stop-color='#7fd0f2'/><stop offset='1' stop-color='#1d5fbf'/></linearGradient></defs>",
      "<circle cx='42' cy='42' r='34' fill='none' stroke='#e4f1fd' stroke-width='9'/>",
      "<circle class='sb-ring-bar' cx='42' cy='42' r='34' fill='none' stroke='url(#sbRg)' stroke-width='9' stroke-linecap='round'",
      " stroke-dasharray='%.1f %.1f' transform='rotate(-90 42 42)'/></svg>"), C * rate / 100, C))
    div(class = "sb-snap",
        div(class = "sb-ring-wrap", ring,
            div(class = "sb-ring-txt", tags$b(paste0(fmt(rate, 1), "%")), span(tr("sb_succ", l)))),
        div(class = "sb-stats",
            div(class = "sb-st", span(class = "sb-st-ic", icon("hiking")), div(tags$b(fmt(coba)), span(tr("sb_try", l)))),
            div(class = "sb-st", span(class = "sb-st-ic g", icon("flag-checkered")), div(tags$b(fmt(sm)), span(tr("sb_sum", l)))),
            div(class = "sb-st", span(class = "sb-st-ic r", icon("heartbeat")), div(tags$b(fmt(mt)), span(tr("sb_dead", l))))))
  })
  
  output$k_percobaan  <- renderText(fmt(sum(d()$percobaan,  na.rm = TRUE)))
  output$k_summit     <- renderText(fmt(sum(d()$summit,     na.rm = TRUE)))
  output$k_kematian   <- renderText(fmt(sum(d()$kematian,   na.rm = TRUE)))
  output$k_pendapatan <- renderText(fmt(sum(d()$pendapatan, na.rm = TRUE), 2))
  output$k_percobaan_sp  <- renderUI(spark_svg(d()$percobaan,  "#2f74d0"))
  output$k_summit_sp     <- renderUI(spark_svg(d()$summit,     "#1d9fd8"))
  output$k_kematian_sp   <- renderUI(spark_svg(d()$kematian,   "#d9536f"))
  output$k_pendapatan_sp <- renderUI(spark_svg(d()$pendapatan, "#13407e"))
  
  # ---------- Rute pendakian (SVG profil ketinggian) ----------
  output$route <- renderUI({
    l <- L(); x <- d()
    coba <- sum(x$percobaan, na.rm = TRUE)
    rate <- if (coba > 0) sum(x$summit, na.rm = TRUE) / coba * 100 else NA_real_
    yy  <- function(a) 235 - (a - 5000) / 4000 * 205
    cm  <- data.frame(
      nm  = c("Base Camp", "Camp I", "Camp II", "Camp III", "Camp IV", tr("rt_summit", l)),
      alt = c(5364, 6065, 6400, 7162, 7950, 8849),
      x   = c(55, 150, 250, 360, 460, 560))
    cm$y <- yy(cm$alt)
    altf <- function(a) formatC(a, big.mark = if (l == "id") "." else ",", format = "d")
    pts  <- paste(sprintf("%.0f,%.1f", cm$x, cm$y), collapse = " ")
    dz   <- yy(8000)
    camps <- paste(vapply(seq_len(nrow(cm)), function(i) {
      top <- i == nrow(cm)
      sprintf(paste0(
        "<g class='camp%s'><circle cx='%.0f' cy='%.1f' r='%s' fill='%s' stroke='#fff' stroke-width='2.5'/>",
        "<text x='%.0f' y='%.1f' text-anchor='%s' class='rt-name'>%s</text>",
        "<text x='%.0f' y='%.1f' text-anchor='%s' class='rt-alt'>%s m</text></g>"),
        if (top) " summit" else "", cm$x[i], cm$y[i], if (top) "7" else "5.5",
        if (top) "#0b2545" else "#1d5fbf",
        if (top) cm$x[i] - 14 else cm$x[i] - 6, if (top) cm$y[i] - 3 else cm$y[i] - 12,
        if (top) "end" else "middle", cm$nm[i],
        if (top) cm$x[i] - 14 else cm$x[i] + 18, if (top) cm$y[i] + 10 else cm$y[i] + 20,
        if (top) "end" else "middle", altf(cm$alt[i]))
    }, ""), collapse = "")
    seg <- function(xx, yv, t) sprintf("<text x='%.0f' y='%.1f' class='rt-seg'>%s</text>", xx, yv, t)
    HTML(paste0(
      "<div class='route-wrap'><svg viewBox='0 0 640 260' class='route-svg' role='img'>",
      "<defs>",
      "<linearGradient id='rtMtn' x1='0' y1='0' x2='0' y2='1'><stop offset='0' stop-color='#cfe6fb'/><stop offset='1' stop-color='#f3f9ff'/></linearGradient>",
      "<linearGradient id='rtSky' x1='0' y1='0' x2='0' y2='1'><stop offset='0' stop-color='#e4f1fd'/><stop offset='1' stop-color='#ffffff' stop-opacity='0'/></linearGradient>",
      "<pattern id='rtDz' width='8' height='8' patternUnits='userSpaceOnUse' patternTransform='rotate(45)'><rect width='8' height='8' fill='rgba(217,83,111,.04)'/><line x1='0' y1='0' x2='0' y2='8' stroke='rgba(217,83,111,.16)' stroke-width='3'/></pattern>",
      "</defs>",
      "<rect x='0' y='0' width='640' height='260' fill='url(#rtSky)'/>",
      sprintf("<rect x='0' y='10' width='640' height='%.1f' fill='url(#rtDz)'/>", dz - 10),
      sprintf("<line x1='0' x2='640' y1='%.1f' y2='%.1f' stroke='#d9536f' stroke-dasharray='4 4' stroke-width='1' opacity='.6'/>", dz, dz),
      sprintf("<text x='8' y='%.1f' class='rt-dz'>%s</text>", dz - 6,
              tr("rt_dz", l)),
      "<polygon fill='url(#rtMtn)' stroke='#b9dcf7' stroke-width='1.5' points='0,260 0,226 55,216 100,198 150,180 200,173 250,163 300,146 360,124 410,104 460,84 510,62 560,38 600,72 640,98 640,260'/>",
      "<polygon fill='#ffffff' points='522,57 560,38 594,68 580,73 567,64 553,75 538,66'/>",
      seg(112, 224, "Khumbu Icefall"), seg(192, 205, "Western Cwm"), seg(300, 170, "Lhotse Face"),
      sprintf("<polyline class='rt-path' fill='none' stroke='#1d5fbf' stroke-width='3' stroke-linecap='round' stroke-linejoin='round' points='%s'/>", pts),
      camps,
      "<g class='rt-flag'><line x1='560' y1='31' x2='560' y2='4' stroke='#0b2545' stroke-width='2'/>",
      "<path d='M560,4 L610,10 L560,18 Z' fill='#1d5fbf'/>",
      sprintf("<text x='575' y='14' class='rt-flagtxt'>%s</text></g>", if (is.na(rate)) "-" else paste0(fmt(rate, 0), "%")),
      "</svg></div>"))
  })
  
  output$donut <- renderPlotly({
    l <- L(); x <- d()
    summit <- sum(x$summit, na.rm = TRUE)
    coba   <- sum(x$percobaan, na.rm = TRUE)
    gagal  <- max(coba - summit, 0)
    rate   <- if (coba > 0) summit / coba * 100 else 0
    plot_ly(labels = c(tr("d_success", l), tr("d_fail", l)), values = c(summit, gagal),
            type = "pie", hole = 0.62,
            marker = list(colors = c("#1d5fbf", "#d3e3f5"), line = list(color = "#ffffff", width = 3)),
            textinfo = "percent", textfont = list(color = c("#ffffff", "#13407e"), size = 12),
            sort = FALSE, direction = "clockwise") %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
             margin = list(l = 10, r = 10, t = 10, b = 10),
             legend = list(orientation = "h", x = 0.05, y = -0.05),
             font = list(family = "Plus Jakarta Sans, sans-serif", color = "#3d5a80"),
             annotations = list(list(text = paste0("<b>", fmt(rate, 1), "%</b><br>", tr("d_center", l)),
                                     x = 0.5, y = 0.5, showarrow = FALSE,
                                     font = list(size = 16, color = "#0b2545")))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$line_trend <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_trace(y = ~percobaan, type = "scatter", mode = "lines+markers", name = slab("percobaan", l),
                line = list(color = COL$blue, width = 2.5), marker = list(color = COL$blue, size = 6)) %>%
      add_trace(y = ~summit, type = "scatter", mode = "lines+markers", name = slab("summit", l),
                line = list(color = COL$yellow, width = 2.5), marker = list(color = COL$yellow, size = 6)) %>%
      style_plot()
  })
  
  output$sorotan <- renderUI({
    l <- L(); x <- d(); req(nrow(x) > 0)
    best  <- x[which.max(x$summit), ]
    worst <- x[which.max(x$kematian), ]
    srate <- x[which.max(x$sukses), ]
    inc   <- x[which.max(x$pendapatan), ]
    wavg  <- sum(x$summit, na.rm = TRUE) / sum(x$percobaan, na.rm = TRUE) * 100
    tags$ul(class = "sorotan",
            tags$li(icon("flag-checkered"), tr("so_best", l), tags$b(best$tahun),
                    paste0(" (", fmt(best$summit), " ", tr("u_climbers", l), ")")),
            tags$li(icon("percent"), tr("so_rate", l), tags$b(srate$tahun),
                    paste0(" (", fmt(srate$sukses, 1), "%)")),
            tags$li(icon("heartbeat"), tr("so_death", l), tags$b(worst$tahun),
                    paste0(" (", fmt(worst$kematian), " ", tr("u_deaths", l), ")")),
            tags$li(icon("coins"), tr("so_rev", l), tags$b(inc$tahun),
                    paste0(" (", fmt(inc$pendapatan, 2), " ", tr("u_musd", l), ")")),
            tags$li(icon("chart-line"), tr("so_avg", l),
                    tags$b(paste0(fmt(wavg, 1), "%")), tr("so_avg_n", l))
    )
  })
  
  # ================= PENDAKIAN =================
  output$summit_combo <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~summit, name = vlab("summit", l), marker = list(color = COL$teal)) %>%
      add_trace(y = ~sukses, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("sukses", l),
                line = list(color = COL$yellow, width = 3), marker = list(color = COL$yellow, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, ticksuffix = "%",
                           range = c(0, 100), fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 45, t = 10, b = 35))
  })
  
  output$kematian_combo <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~kematian, name = vlab("kematian", l), marker = list(color = COL$red)) %>%
      add_trace(y = ~rate_mati, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("rate_mati", l),
                line = list(color = COL$navy, width = 3), marker = list(color = COL$navy, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, ticksuffix = "%",
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 50, t = 10, b = 35))
  })
  
  output$tabel_rank <- renderUI({
    l <- L()
    x <- d() %>% arrange(desc(summit)) %>% mutate(rank = row_number())
    medal_col <- c("#0b2545", "#1d5fbf", "#4fb3e6")
    status <- function(coba, sukses, mati) {
      if (coba < 100) return(span(class = "badge-s b-covid", tr("st_covid", l)))
      if (mati >= 1.5 || sukses < 60) return(span(class = "badge-s b-warn", tr("st_warn", l)))
      if (sukses >= 75) return(span(class = "badge-s b-great", tr("st_great", l)))
      span(class = "badge-s b-good", tr("st_good", l))
    }
    rows <- lapply(seq_len(nrow(x)), function(i) {
      r <- x[i, ]
      mc <- if (r$rank <= 3) medal_col[r$rank] else "#b9cbe3"
      tags$tr(
        tags$td(span(class = "medal", style = paste0("background:", mc, ";"), r$rank)),
        tags$td(tags$b(r$tahun)), tags$td(fmt(r$percobaan)), tags$td(fmt(r$summit)),
        tags$td(paste0(fmt(r$sukses, 1), "%")), tags$td(fmt(r$kematian)),
        tags$td(status(r$percobaan, r$sukses, r$rate_mati)))
    })
    heads <- c("th_rank", "th_year", "th_attempts", "th_summit", "th_success", "th_deaths", "th_status")
    div(style = "max-height: 330px; overflow-y: auto;",
        tags$table(class = "rank",
                   tags$thead(tags$tr(lapply(unname(sapply(heads, tr, l = l)), tags$th))),
                   tags$tbody(rows)))
  })
  
  # ================= EKONOMI =================
  output$combo_wisata <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~wisatawan, name = vlab("wisatawan", l), marker = list(color = COL$blue)) %>%
      add_trace(y = ~sukses, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("sukses", l),
                line = list(color = COL$yellow, width = 3), marker = list(color = COL$yellow, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, ticksuffix = "%",
                           range = c(0, 100), fixedrange = TRUE, title = ""),
             margin = list(l = 60, r = 45, t = 10, b = 35))
  })
  
  output$combo_biaya <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~biaya, name = vlab("biaya", l), marker = list(color = COL$teal)) %>%
      add_trace(y = ~porter, type = "scatter", mode = "lines+markers", name = vlab("porter", l),
                line = list(color = COL$yellow, width = 3), marker = list(color = COL$yellow, size = 7)) %>%
      style_plot()
  })
  
  output$bar_pendapatan <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~pendapatan, name = vlab("pendapatan", l), marker = list(color = COL$blue)) %>%
      add_trace(y = ~izin_pendaki, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("izin_pendaki", l),
                line = list(color = COL$navy, width = 2.5), marker = list(color = COL$navy, size = 6)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE,
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 45, t = 10, b = 35))
  })
  
  output$indikator <- renderUI({
    l <- L(); f <- fokus(); p <- prev()
    req(nrow(f) == 1)
    pv <- function(col) if (nrow(p) == 1) p[[col]] else NA_real_
    sub_lbl <- if (nrow(p) == 1) sprintf(tr("ind_vs", l), yr(p$tahun)) else tr("ind_noprev", l)
    row <- function(ic, color, nama, nilai, delta) {
      div(class = "ind",
          div(class = "ind-icon", style = paste0("background:", color, ";"), icon(ic)),
          div(class = "ind-main", div(class = "ind-name", nama), div(class = "ind-sub", sub_lbl, " ", delta)),
          div(class = "ind-val", nilai))
    }
    tagList(
      div(class = "note", style = "font-weight:700;", sprintf(tr("ind_year", l), yr(f$tahun))),
      row("trophy", GR$royal, tr("ind_success", l), paste0(fmt(f$sukses, 1), "%"),
          delta_ui(f$sukses, pv("sukses"), " pp", TRUE)),
      row("heartbeat", COL$red, tr("ind_death", l), paste0(fmt(f$rate_mati, 2), "%"),
          delta_ui(f$rate_mati, pv("rate_mati"), " pp", FALSE, 2)),
      row("coins", GR$summit, tr("ind_rev", l), fmt(f$pendapatan, 2),
          delta_ui(f$pendapatan, pv("pendapatan"), "", TRUE, 2)),
      row("walking", GR$ice, tr("ind_fail", l), fmt(f$gagal_wisatawan),
          delta_ui(f$gagal_wisatawan, pv("gagal_wisatawan"), "", FALSE, 0))
    )
  })
  
  # ================= LINGKUNGAN & SDM =================
  output$bar_sampah <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~sampah, name = vlab("sampah", l), marker = list(color = COL$blue)) %>%
      add_bars(y = ~limbah, name = vlab("limbah", l), marker = list(color = COL$violet)) %>%
      style_plot() %>% layout(barmode = "group")
  })
  
  output$bar_tenaga <- renderPlotly({
    l <- L(); x <- d()
    plot_ly(x, x = ~th) %>%
      add_bars(y = ~klien, name = vlab("klien", l), marker = list(color = COL$violet)) %>%
      add_bars(y = ~staf, name = vlab("staf", l), marker = list(color = COL$teal)) %>%
      add_trace(y = ~izin_pendaki, type = "scatter", mode = "lines+markers", name = vlab("izin_pendaki", l),
                line = list(color = COL$yellow, width = 2), marker = list(color = COL$yellow, size = 5)) %>%
      style_plot() %>% layout(barmode = "group")
  })
  
  output$radar <- renderPlotly({
    l <- L()
    metrik <- c(summit = "rd_summit", pekerja = "rd_pekerja", staf = "rd_staf",
                klien = "rd_klien", sampah = "rd_sampah", pendapatan = "rd_pend")
    mx <- sapply(names(metrik), function(k) max(df[[k]], na.rm = TRUE))
    f  <- fokus(); req(nrow(f) == 1)
    nf <- sapply(names(metrik), function(k) f[[k]][1] / mx[k] * 100)
    na <- sapply(names(metrik), function(k) mean(d()[[k]], na.rm = TRUE) / mx[k] * 100)
    lab <- unname(sapply(metrik, tr, l = l))
    plot_ly(type = "scatterpolar", mode = "lines+markers", fill = "toself") %>%
      add_trace(r = c(na, na[1]), theta = c(lab, lab[1]), name = tr("rd_avg", l),
                fillcolor = "rgba(127,208,242,.35)", line = list(color = "#4fb3e6", width = 2),
                marker = list(color = "#4fb3e6", size = 5)) %>%
      add_trace(r = c(nf, nf[1]), theta = c(lab, lab[1]), name = sprintf(tr("rd_year", l), yr(fy())),
                fillcolor = "rgba(19,64,126,.30)", line = list(color = COL$navy, width = 2.5),
                marker = list(color = COL$navy, size = 6)) %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", font = list(size = 11, color = "#3d5a80"),
             margin = list(l = 50, r = 50, t = 20, b = 30),
             polar = list(bgcolor = "rgba(247,251,255,.7)",
                          radialaxis = list(range = c(0, 100), showticklabels = FALSE,
                                            gridcolor = "rgba(29,95,191,.15)"),
                          angularaxis = list(gridcolor = "rgba(29,95,191,.15)")),
             legend = list(orientation = "h", x = 0.02, y = -0.08)) %>%
      config(displayModeBar = FALSE)
  })
  
  output$env_sum <- renderUI({
    l <- L(); x <- d(); f <- fokus(); req(nrow(x) > 0, nrow(f) == 1)
    rasio <- if (!is.na(f$klien) && f$klien > 0) f$staf / f$klien else NA_real_
    tagList(
      div(class = "mgrid2",
          mbox(fmt(sum(x$sampah, na.rm = TRUE)), tr("env_waste", l)),
          mbox(fmt(mean(x$limbah, na.rm = TRUE), 1), tr("env_limbah", l)),
          mbox(fmt(f$pekerja), sprintf(tr("env_workers", l), yr(f$tahun))),
          mbox(fmt(rasio, 2), sprintf(tr("env_ratio", l), yr(f$tahun)))),
      div(class = "note", style = "margin-top:10px;", tr("env_note", l))
    )
  })
  
  # ================= DATA & REGRESI KUSTOM =================
  output$tabel_data <- renderUI({
    l <- L(); x <- d(); req(nrow(x) > 0)
    keys <- setdiff(names(VAR_LAB$id), "tahun")
    head <- tags$tr(tags$th(tr("tbl_var", l)), lapply(x$tahun, tags$th))
    body <- lapply(keys, function(k) {
      dec <- if (k %in% names(DEC)) DEC[[k]] else 0
      tags$tr(tags$td(class = "left", vlab(k, l)), lapply(x[[k]], function(v) tags$td(fmt(v, dec))))
    })
    div(style = "overflow-x: auto;",
        tags$table(class = "rank", tags$thead(head), tags$tbody(body)),
        div(class = "note", style = "margin-top:6px;", tr("tbl_note", l)))
  })
  
  output$heat <- renderPlotly({
    l <- L()
    keys <- names(SHORT$id)
    x <- d(); req(nrow(x) >= 3)
    sub <- x[, keys]
    sub <- sub[, sapply(sub, function(v) isTRUE(sd(v, na.rm = TRUE) > 0)), drop = FALSE]
    cm <- suppressWarnings(cor(sub, use = "pairwise.complete.obs"))
    lab <- slab(colnames(cm), l)
    plot_ly(x = lab, y = lab, z = round(cm, 2), type = "heatmap",
            zmin = -1, zmax = 1, text = round(cm, 2), texttemplate = "%{text}",
            colorscale = list(c(0, "#d9536f"), c(0.5, "#f7fbff"), c(0.75, "#7fd0f2"), c(1, "#13407e")),
            hovertemplate = "%{y} vs %{x}<br>r = %{z}<extra></extra>") %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
             font = list(size = 11, color = "#3d5a80"),
             margin = list(l = 90, r = 20, t = 10, b = 90),
             xaxis = list(fixedrange = TRUE, tickangle = -40),
             yaxis = list(fixedrange = TRUE, autorange = "reversed")) %>%
      config(displayModeBar = FALSE)
  })
  
  # ================= PELUANG BISNIS =================
  output$biz_scope <- renderUI({
    l <- L()
    div(class = "biz-scope", icon("info-circle"), " ", sprintf(tr("biz_scope", l), min(YEARS), max(YEARS)))
  })
  
  output$b_market <- renderText(fmt(lv("nilai")$nilai, 1))
  output$b_price  <- renderText(fmt(lv("biaya")$biaya))
  output$b_waste  <- renderText(fmt(lv("sampah")$sampah))
  output$b_ratio  <- renderText(fmt(lv("rasio")$rasio, 2))
  output$b_market_sp <- renderUI(spark_svg(bz$nilai,  "#2f74d0"))
  output$b_price_sp  <- renderUI(spark_svg(bz$biaya,  "#13407e"))
  output$b_waste_sp  <- renderUI(spark_svg(bz$sampah, "#1d9fd8"))
  output$b_ratio_sp  <- renderUI(spark_svg(bz$rasio,  "#5b84c4"))
  
  output$biz_c1 <- renderPlotly({
    l <- L()
    plot_ly(bz, x = ~th) %>%
      add_bars(y = ~nilai, name = tr("sr_value", l), marker = list(color = COL$blue)) %>%
      add_trace(y = ~biaya, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("biaya", l),
                line = list(color = COL$orange, width = 3), marker = list(color = COL$orange, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE,
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 60, t = 10, b = 35))
  })
  
  output$biz_c2 <- renderPlotly({
    l <- L()
    plot_ly(bz, x = ~th) %>%
      add_bars(y = ~izin_plot, name = tr("sr_permit", l), marker = list(color = COL$grey)) %>%
      add_bars(y = ~layanan, name = tr("sr_service", l), marker = list(color = COL$violet)) %>%
      add_trace(y = ~pangsa_layanan, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = tr("sr_share", l),
                line = list(color = COL$yellow, width = 3), marker = list(color = COL$yellow, size = 7)) %>%
      style_plot() %>%
      layout(barmode = "stack",
             yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, ticksuffix = "%",
                           range = c(0, 100), fixedrange = TRUE, title = ""),
             margin = list(l = 55, r = 45, t = 10, b = 35))
  })
  
  output$biz_c3 <- renderPlotly({
    l <- L()
    plot_ly(bz, x = ~th) %>%
      add_bars(y = ~klien, name = vlab("klien", l), marker = list(color = COL$violet)) %>%
      add_bars(y = ~staf, name = vlab("staf", l), marker = list(color = COL$teal)) %>%
      add_trace(y = ~rasio, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = tr("sr_ratio", l),
                line = list(color = COL$yellow, width = 3), marker = list(color = COL$yellow, size = 7)) %>%
      style_plot() %>%
      layout(barmode = "group",
             yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE,
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 45, t = 10, b = 35))
  })
  
  output$biz_c4 <- renderPlotly({
    l <- L()
    plot_ly(bz, x = ~th) %>%
      add_bars(y = ~sampah, name = vlab("sampah", l), marker = list(color = COL$blue)) %>%
      add_trace(y = ~porter, type = "scatter", mode = "lines+markers", yaxis = "y2",
                name = vlab("porter", l),
                line = list(color = COL$orange, width = 3), marker = list(color = COL$orange, size = 7)) %>%
      style_plot() %>%
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE,
                           rangemode = "tozero", fixedrange = TRUE, title = ""),
             margin = list(l = 50, r = 60, t = 10, b = 35))
  })
  
  output$biz_opps <- renderUI({
    l <- L()
    A  <- bz[bz$tahun == Y1, , drop = FALSE]          # tahun terbaru
    B  <- bz[bz$tahun == Y0, , drop = FALSE]          # tahun dasar
    F0 <- bz[bz$tahun == min(YEARS), , drop = FALSE]  # tahun pertama dataset
    lb <- lv("biaya"); ln <- lv("nilai")
    pk <- bz[which.max(bz$kematian), , drop = FALSE]
    peak_w   <- max(bz$wisatawan, na.rm = TRUE)
    peak_wy  <- bz$tahun[which.max(bz$wisatawan)]
    ratio_w  <- val(A, "wisatawan") / val(A, "percobaan")
    waste0   <- val(F0, "sampah")
    mult     <- if (!is.na(waste0) && waste0 > 0) val(A, "sampah") / waste0 else NA_real_
    ratio_av <- mean(bz$rasio[bz$tahun >= Y0], na.rm = TRUE)
    
    sigA <- S(l, "sig_a",
              sg(pc(lb$biaya, val(B, "biaya"))), fmt(val(B, "biaya")), yr(Y0), fmt(lb$biaya), yr(lb$tahun),
              sg(pc(ln$nilai, val(B, "nilai"))), fmt(ln$nilai, 1),
              fmt(val(B, "pangsa_layanan"), 1), fmt(lb$pangsa_layanan, 1))
    
    sigB <- S(l, "sig_b",
              fmt(val(A, "wisatawan")), yr(Y1), fmt(ratio_w, 0), sg(pc(val(A, "wisatawan"), peak_w)),
              fmt(peak_w), yr(peak_wy), fmt(val(A, "gagal_wisatawan")))
    
    sigC <- S(l, "sig_c",
              fmt(waste0), yr(min(YEARS)), fmt(val(A, "sampah")), yr(Y1), fmt(mult, 1), fmt(val(A, "limbah"), 1))
    
    sigD <- S(l, "sig_d",
              sg(pc(val(A, "pekerja"), val(B, "pekerja"))), fmt(val(B, "pekerja")), fmt(val(A, "pekerja")),
              yr(Y0), yr(Y1), sg(pc(val(A, "porter"), val(B, "porter"))),
              fmt(val(B, "porter")), fmt(val(A, "porter")), fmt(ratio_av, 2))
    
    sigE <- S(l, "sig_e",
              fmt(val(A, "kematian")), fmt(val(A, "rate_mati"), 2), yr(Y1),
              fmt(pk$kematian), fmt(pk$rate_mati, 2), yr(pk$tahun),
              sg(pc(val(A, "percobaan"), val(B, "percobaan"))), yr(Y0))
    
    sigF <- S(l, "sig_f",
              sg(pc(val(A, "percobaan"), val(B, "percobaan"))), fmt(val(B, "percobaan")), fmt(val(A, "percobaan")),
              yr(Y0), yr(Y1), sg(pc(val(A, "izin_pendaki"), val(B, "izin_pendaki"))))
    
    div(class = "opp-grid",
        opp_card("gem",              "#13407e", "oa", sigA, l, "high", "mid"),
        opp_card("campground",       "#2f74d0",   "ob", sigB, l, "high", "mid"),
        opp_card("recycle",          "#3fa9dc",   "oc", sigC, l, "mid",  "mid"),
        opp_card("user-graduate",    "#5b84c4", "od", sigD, l, "mid",  "low"),
        opp_card("briefcase-medical", COL$red,   "oe", sigE, l, "high", "mid"),
        opp_card("laptop-code",      "#0b2545",   "of", sigF, l, "mid",  "low"))
  })
  
  output$biz_risk <- renderUI({
    l <- L()
    pk <- bz[which.max(bz$kematian), , drop = FALSE]
    c20 <- bz[bz$tahun == 2020, , drop = FALSE]
    tags$ul(class = "sorotan",
            tags$li(icon("balance-scale"), S(l, "rk_1",
                                             fmt(max(df$izin_biaya, na.rm = TRUE)))),
            tags$li(icon("exclamation-triangle"), S(l, "rk_2",
                                                    fmt(val(c20, "percobaan")), fmt(val(c20, "pendapatan"), 2))),
            tags$li(icon("heartbeat"), S(l, "rk_3",
                                         fmt(pk$kematian), fmt(pk$rate_mati, 2), yr(pk$tahun))),
            tags$li(icon("database"), S(l, "rk_4",
                                        length(YEARS)))
    )
  })
  
  # ---- simulator ekonomi operator ekspedisi ----
  permit_now <- lv("izin_biaya")$izin_biaya
  
  output$sim_out <- renderUI({
    l <- L()
    n <- input$sim_n; pr <- input$sim_price; v <- input$sim_var; fx <- input$sim_fix
    validate(need(isTRUE(!is.na(n) && !is.na(pr) && !is.na(fx) && n >= 0 && pr >= 0 && fx >= 0),
                  tr("sim_invalid", l)))
    pendapatan <- n * pr
    izin_tot   <- n * permit_now
    vcost      <- n * max(pr - permit_now, 0) * v / 100
    laba       <- pendapatan - izin_tot - vcost - fx
    marjin     <- if (pendapatan > 0) laba / pendapatan * 100 else NA_real_
    kontribusi <- max(pr - permit_now, 0) * (1 - v / 100)     # laba kotor per klien
    impas      <- if (kontribusi > 0) ceiling(fx / kontribusi) else NA_real_
    warna      <- if (laba >= 0) "#1d5fbf" else "#d9536f"
    div(class = "mgrid",
        mbox(fmt(pendapatan), tr("sim_rev", l)),
        mbox(fmt(izin_tot),   tr("sim_perm", l)),
        mbox(fmt(vcost),      tr("sim_vcost", l)),
        mbox(fmt(laba),       tr("sim_prof", l), color = warna),
        mbox(if (is.na(marjin)) "-" else paste0(fmt(marjin, 1), "%"), tr("sim_marg", l), color = warna),
        mbox(fmt(impas),      tr("sim_be", l)))
  })
}

shinyApp(ui, server)