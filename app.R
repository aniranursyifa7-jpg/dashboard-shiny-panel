# ==============================================================================
# 0. LOAD PAKET (AMAN UNTUK RSTUDIO LOKAL & SHINYAPPS.IO)
# ==============================================================================
suppressPackageStartupMessages({
  library(shiny)
  library(bs4Dash)
  library(DT)
  library(plm)
  library(ggplot2)
  library(dplyr)
  library(shinyWidgets)
  library(readxl)
})

# ==============================================================================
# 1. FUNGSI BACA DATA PANEL (11 NEGARA ASEAN) & REFERENSI 40 JURNAL
# ==============================================================================
NAMA_FILE_EXCEL_V3    <- "Data_Turis_Asing_ASEAN_Sederhana-v3.xlsx"
NAMA_FILE_EXCEL_UTAMA <- "Data_Mentah_Faktor_Turis_ASEAN_2014_2023_2.xlsx"
NAMA_FILE_EXCEL_ALT   <- "Data_Mentah_Faktor_Turis_ASEAN_2014_2023.xlsx"
NAMA_FILE_40_JURNAL   <- "jurnal_40.csv"

DAFTAR_11_NEGARA <- c(
  "Indonesia", "Malaysia", "Thailand", "Singapura", "Vietnam",
  "Filipina", "Kamboja", "Laos", "Myanmar", "Brunei Darussalam", "Timor-Leste"
)

PETA_NAMA_EN <- c(
  "Indonesia"         = "Indonesia",
  "Malaysia"          = "Malaysia",
  "Thailand"          = "Thailand",
  "Singapura"         = "Singapore",
  "Vietnam"           = "Vietnam",
  "Filipina"          = "Philippines",
  "Kamboja"           = "Cambodia",
  "Laos"              = "Laos",
  "Myanmar"           = "Myanmar",
  "Brunei Darussalam" = "Brunei Darussalam",
  "Timor-Leste"       = "Timor-Leste"
)

nama_negara_tampil <- function(x, bahasa = "id") {
  if (bahasa == "en") {
    vapply(x, function(n) if (n %in% names(PETA_NAMA_EN)) PETA_NAMA_EN[[n]] else n, character(1))
  } else {
    x
  }
}

bersihkan_angka <- function(x) {
  if (is.null(x)) return(rep(NA_real_, 0))
  if (is.numeric(x)) return(as.numeric(x))
  chr <- trimws(as.character(x))
  chr[chr %in% c("", "-", "—", "NA", "N/A", "na", "#NAME?", "#VALUE!", "#REF!", "#DIV/0!", "#N/A")] <- NA_character_
  has_dot <- grepl("\\.", chr)
  has_comma <- grepl(",", chr)
  chr_clean <- chr
  chr_clean[!has_dot & has_comma] <- gsub(",", ".", chr_clean[!has_dot & has_comma])
  chr_clean[has_dot & has_comma] <- gsub(",", "", chr_clean[has_dot & has_comma])
  suppressWarnings(as.numeric(chr_clean))
}

buat_dataset_cadangan <- function() {
  tahun_vec <- 2014:2023
  faktor_turis_thn <- c(
    "2014" = 0.88, "2015" = 0.92, "2016" = 0.96, "2017" = 1.01, "2018" = 1.07,
    "2019" = 1.13, "2020" = 0.24, "2021" = 0.16, "2022" = 0.68, "2023" = 1.00
  )
  faktor_pdb_thn <- c(
    "2014" = 0.86, "2015" = 0.84, "2016" = 0.87, "2017" = 0.92, "2018" = 0.97,
    "2019" = 1.01, "2020" = 0.90, "2021" = 0.96, "2022" = 1.02, "2023" = 1.00
  )
  inflasi_thn <- c(
    "2014" = 1.18, "2015" = 0.92, "2016" = 0.85, "2017" = 0.95, "2018" = 0.98,
    "2019" = 0.88, "2020" = 0.55, "2021" = 0.72, "2022" = 1.35, "2023" = 1.00
  )
  fasilitas_thn <- c(
    "2014" = 0.91, "2015" = 0.93, "2016" = 0.95, "2017" = 0.97, "2018" = 0.99,
    "2019" = 1.02, "2020" = 0.89, "2021" = 0.87, "2022" = 0.96, "2023" = 1.00
  )
  kurs_thn <- c(
    "2014" = 0.94, "2015" = 1.02, "2016" = 1.00, "2017" = 0.97, "2018" = 0.99,
    "2019" = 0.98, "2020" = 1.01, "2021" = 0.99, "2022" = 1.03, "2023" = 1.00
  )
  
  profil_11 <- data.frame(
    country_code = c("IDN", "MYS", "THA", "SGP", "VNM", "PHL", "KHM", "LAO", "MMR", "BRN", "TLS"),
    country_name = DAFTAR_11_NEGARA,
    base_turis   = c(11.68, 20.14, 28.15, 13.61, 12.60, 5.45, 5.45, 3.40, 1.28, 0.12, 0.08),
    base_pdb     = c(4920, 11370, 7170, 84730, 4350, 3720, 1920, 2120, 1210, 34350, 1820),
    base_kurs    = c(15237, 4.56, 34.80, 1.34, 23840, 55.60, 4110, 18850, 2100, 1.34, 1.00),
    base_inf     = c(3.67, 2.50, 1.37, 4.82, 3.25, 5.98, 2.10, 31.20, 14.50, 0.40, 4.20),
    base_fas     = c(68.4, 76.2, 74.5, 92.8, 65.1, 63.8, 57.4, 52.6, 48.2, 78.5, 45.0),
    stringsAsFactors = FALSE
  )
  
  rows_list <- lapply(seq_len(nrow(profil_11)), function(i) {
    p <- profil_11[i, ]
    yr_chr <- as.character(tahun_vec)
    arr_m <- round(p$base_turis * faktor_turis_thn[yr_chr], 2)
    pdb_v <- round(p$base_pdb * faktor_pdb_thn[yr_chr], 2)
    krs_v <- round(p$base_kurs * kurs_thn[yr_chr], 2)
    inf_v <- round(p$base_inf * inflasi_thn[yr_chr], 2)
    fas_v <- pmin(100, round(p$base_fas * fasilitas_thn[yr_chr], 1))
    
    data.frame(
      country_code = p$country_code,
      country_name = p$country_name,
      year = tahun_vec,
      arrivals_million = arr_m,
      arrivals = round(arr_m * 1e6),
      gdp_per_capita = pdb_v,
      gdp_growth = pdb_v,
      exchange_rate = krs_v,
      inflation = inf_v,
      facility_score = fas_v,
      air_transport = round(fas_v * 1e6),
      hotel_occupancy = fas_v,
      dummy_covid = ifelse(tahun_vec %in% c(2020, 2021), 1L, 0L),
      log_arrivals = round(log(pmax(arr_m, 0.01)), 4),
      log_gdp_per_capita = round(log(pmax(pdb_v, 1)), 4),
      log_exchange_rate = round(log(pmax(krs_v, 0.01)), 4),
      log_air_transport = round(log(pmax(fas_v, 0.01)), 4),
      stringsAsFactors = FALSE
    )
  })
  
  out <- bind_rows(rows_list)
  attr(out, "sumber_data") <- "Data Panel 11 Negara ASEAN (2014–2023)"
  out
}

lengkapi_nilai_kosong <- function(df) {
  df <- df %>%
    mutate(
      country_name = case_when(
        tolower(country_name) %in% c("singapore", "singapura") ~ "Singapura",
        tolower(country_name) %in% c("philippines", "filipina") ~ "Filipina",
        tolower(country_name) %in% c("cambodia", "kamboja") ~ "Kamboja",
        tolower(country_name) %in% c("brunei", "brunei darussalam") ~ "Brunei Darussalam",
        tolower(country_name) %in% c("timor leste", "timor-leste") ~ "Timor-Leste",
        TRUE ~ country_name
      ),
      country_code = case_when(
        !is.na(country_code) & nzchar(trimws(country_code)) ~ toupper(trimws(country_code)),
        country_name == "Indonesia" ~ "IDN",
        country_name == "Malaysia" ~ "MYS",
        country_name == "Thailand" ~ "THA",
        country_name == "Singapura" ~ "SGP",
        country_name == "Vietnam" ~ "VNM",
        country_name == "Filipina" ~ "PHL",
        country_name == "Kamboja" ~ "KHM",
        country_name == "Laos" ~ "LAO",
        country_name == "Myanmar" ~ "MMR",
        country_name == "Brunei Darussalam" ~ "BRN",
        country_name == "Timor-Leste" ~ "TLS",
        TRUE ~ substr(gsub("[^A-Za-z]", "", toupper(country_name)), 1, 3)
      )
    ) %>%
    arrange(country_name, year) %>%
    group_by(country_name) %>%
    mutate(
      arrivals_million = ifelse(is.na(arrivals_million), mean(arrivals_million, na.rm = TRUE), arrivals_million),
      gdp_per_capita   = ifelse(is.na(gdp_per_capita), mean(gdp_per_capita, na.rm = TRUE), gdp_per_capita),
      exchange_rate    = ifelse(is.na(exchange_rate), mean(exchange_rate, na.rm = TRUE), exchange_rate),
      inflation        = ifelse(is.na(inflation), mean(inflation, na.rm = TRUE), inflation),
      facility_score   = ifelse(is.na(facility_score), mean(facility_score, na.rm = TRUE), facility_score)
    ) %>%
    ungroup() %>%
    mutate(
      arrivals = round(arrivals_million * 1e6),
      gdp_growth = gdp_per_capita,
      air_transport = round(facility_score * 1e6),
      hotel_occupancy = facility_score,
      dummy_covid = ifelse(is.na(dummy_covid), ifelse(year %in% c(2020, 2021), 1L, 0L), dummy_covid),
      log_arrivals = ifelse(!is.na(log_arrivals), log_arrivals, ifelse(!is.na(arrivals_million) & arrivals_million > 0, log(arrivals_million), NA_real_)),
      log_gdp_per_capita = ifelse(!is.na(log_gdp_per_capita), log_gdp_per_capita, ifelse(!is.na(gdp_per_capita) & gdp_per_capita > 0, log(gdp_per_capita), NA_real_)),
      log_exchange_rate = ifelse(!is.na(log_exchange_rate), log_exchange_rate, ifelse(!is.na(exchange_rate) & exchange_rate > 0, log(exchange_rate), NA_real_)),
      log_air_transport = ifelse(!is.na(facility_score) & facility_score > 0, log(facility_score), NA_real_)
    )
  
  attr(df, "sumber_data") <- "Data Utama Excel (Nilai Asli Dipertahankan)"
  df
}

baca_data_utama_v3 <- function() {
  if (!file.exists(NAMA_FILE_EXCEL_V3)) return(NULL)
  sheets <- readxl::excel_sheets(NAMA_FILE_EXCEL_V3)
  sheet_target <- if ("Data_Utama" %in% sheets) "Data_Utama" else sheets[1]
  raw_df <- readxl::read_excel(NAMA_FILE_EXCEL_V3, sheet = sheet_target, col_names = FALSE)
  if (nrow(raw_df) < 5) return(NULL)
  
  df <- raw_df[5:nrow(raw_df), 1:min(11, ncol(raw_df))]
  kol_standar <- c(
    "country_name", "year", "arrivals_million", "gdp_per_capita",
    "exchange_rate", "inflation", "facility_score", "dummy_covid",
    "log_arrivals", "log_gdp_per_capita", "log_exchange_rate"
  )
  names(df)[seq_len(ncol(df))] <- kol_standar[seq_len(ncol(df))]
  
  df <- df %>%
    filter(!is.na(country_name), !is.na(year)) %>%
    mutate(
      country_name = as.character(trimws(country_name)),
      year = as.integer(bersihkan_angka(year)),
      arrivals_million = bersihkan_angka(arrivals_million),
      gdp_per_capita = bersihkan_angka(gdp_per_capita),
      exchange_rate = bersihkan_angka(exchange_rate),
      inflation = bersihkan_angka(inflation),
      facility_score = bersihkan_angka(facility_score),
      dummy_covid = if ("dummy_covid" %in% names(.)) as.integer(round(bersihkan_angka(dummy_covid))) else ifelse(year %in% c(2020, 2021), 1L, 0L),
      log_arrivals = if ("log_arrivals" %in% names(.)) bersihkan_angka(log_arrivals) else NA_real_,
      log_gdp_per_capita = if ("log_gdp_per_capita" %in% names(.)) bersihkan_angka(log_gdp_per_capita) else NA_real_,
      log_exchange_rate = if ("log_exchange_rate" %in% names(.)) bersihkan_angka(log_exchange_rate) else NA_real_
    ) %>%
    filter(!is.na(year)) %>%
    mutate(
      arrivals_million = ifelse(is.na(arrivals_million) & !is.na(log_arrivals), round(exp(log_arrivals), 2), arrivals_million),
      gdp_per_capita = ifelse(is.na(gdp_per_capita) & !is.na(log_gdp_per_capita), round(exp(log_gdp_per_capita), 2), gdp_per_capita),
      exchange_rate = ifelse(is.na(exchange_rate) & !is.na(log_exchange_rate), round(exp(log_exchange_rate), 2), exchange_rate),
      log_arrivals = ifelse(is.na(log_arrivals) & !is.na(arrivals_million) & arrivals_million > 0, log(arrivals_million), log_arrivals),
      log_gdp_per_capita = ifelse(is.na(log_gdp_per_capita) & !is.na(gdp_per_capita) & gdp_per_capita > 0, log(gdp_per_capita), log_gdp_per_capita),
      log_exchange_rate = ifelse(is.na(log_exchange_rate) & !is.na(exchange_rate) & exchange_rate > 0, log(exchange_rate), log_exchange_rate),
      dummy_covid = ifelse(is.na(dummy_covid), ifelse(year %in% c(2020, 2021), 1L, 0L), dummy_covid)
    )
  
  out <- lengkapi_nilai_kosong(df)
  attr(out, "sumber_data") <- paste0("Sumber Data Utama: ", NAMA_FILE_EXCEL_V3, " (", sheet_target, ")")
  out
}

baca_excel_mentah_turis <- function() {
  df_v3 <- tryCatch(baca_data_utama_v3(), error = function(e) NULL)
  if (!is.null(df_v3) && nrow(df_v3) > 0) return(df_v3)
  
  file_pakai <- if (file.exists(NAMA_FILE_EXCEL_UTAMA)) {
    NAMA_FILE_EXCEL_UTAMA
  } else if (file.exists(NAMA_FILE_EXCEL_ALT)) {
    NAMA_FILE_EXCEL_ALT
  } else {
    NULL
  }
  if (is.null(file_pakai)) return(buat_dataset_cadangan())
  
  tryCatch({
    sheets <- readxl::excel_sheets(file_pakai)
    sheet_target <- if ("Data_Mentah_Lengkap" %in% sheets) "Data_Mentah_Lengkap" else sheets[1]
    raw_df <- readxl::read_excel(file_pakai, sheet = sheet_target, col_names = FALSE)
    if (nrow(raw_df) < 6) return(buat_dataset_cadangan())
    
    df <- raw_df[6:nrow(raw_df), 1:min(7, ncol(raw_df))]
    colnames(df)[1:6] <- c(
      "country_name", "year", "arrivals_million",
      "gdp_per_capita", "exchange_rate", "inflation"
    )
    if (ncol(df) >= 7) colnames(df)[7] <- "facility_score"
    
    df <- df %>%
      filter(!is.na(country_name), !is.na(year)) %>%
      mutate(
        country_name = as.character(trimws(country_name)),
        year = as.integer(bersihkan_angka(year)),
        arrivals_million = bersihkan_angka(arrivals_million),
        gdp_per_capita = bersihkan_angka(gdp_per_capita),
        exchange_rate = bersihkan_angka(exchange_rate),
        inflation = bersihkan_angka(inflation),
        facility_score = if ("facility_score" %in% names(.)) bersihkan_angka(facility_score) else NA_real_,
        dummy_covid = ifelse(year %in% c(2020, 2021), 1L, 0L),
        log_arrivals = NA_real_,
        log_gdp_per_capita = NA_real_,
        log_exchange_rate = NA_real_
      ) %>%
      filter(!is.na(year))
    
    out <- lengkapi_nilai_kosong(df)
    attr(out, "sumber_data") <- paste0("Sumber Panel: ", file_pakai, " (", sheet_target, ")")
    out
  }, error = function(e) buat_dataset_cadangan())
}

buat_40_jurnal <- function() {
  data.frame(
    No = 1:40,
    Penulis_Tahun = c(
      "Nano Prawoto & Mella Oktavian Bella Ospita (EKOMA, Maret 2024)",
      "Abdillah Rafi Athallah, Muhammad Sri Wahyudi Suliswanto, & Novi Primita Sari (Jurnal Industri Pariwisata, 2024)",
      "Arnanda Ajisaputra, Himawan Arif Soesetyo, & Nurtjahja Juniarsa (Jurnal EMA, Juni 2023)",
      "Sutikno, Alifah Rokhmah Idealis, & Mohd. Shukri (KnE Social Sciences / ICESIDE, Februari 2025)",
      "Jasmine Abqoriyyah Haryanto & Neli Agustina (Juwita, Desember 2025)",
      "Christina Ruth Elisabeth L. Tobing (DeReMa Jurnal Manajemen, Mei 2018)",
      "Anggita Permata Yakup & Tri Haryanto (Bina Ekonomi, 2019)",
      "Unggul Heriqbaldi, Miguel Angel Esquivias, & Kemala Sari Agusti (CBTH, 2023)",
      "Nur Fadzlunnisaa Wakimin, A. A. Azlina, & Samsudin Hazman (Management Science Letters, 2018)",
      "Ni Wayan Metya Yuyun & Made Sinthya Aryasthini Mahaendrayasa (OPTIMAL, September 2026)",
      "Jummiati, Umaruddin Usman, Cut Putri Mellita Sari, & Mutia Rahmah (JAIE, Desember 2023)",
      "Devanto Shasta Pratomo (JIAE, Oktober 2009)",
      "Muhammad Afdi Nizar (MPRA Paper No. 65628, 2011)",
      "Kdwi Wahyu Ksamawan (JIET, 2019)",
      "Rastiyono DP (2006)",
      "Quang Hai Nguyen (Economies, Vol. 9, No. 131, 2021)",
      "Faiza Manzoor, Longbao Wei, Muhammad Asif, Muhammad Zia ul Haq, & Hafiz ur Rehman (IJERPH, 2019)",
      "Adrian Marek Burda (Economies, Vol. 10, No. 282, 2022)",
      "Raju Majumdar (MPRA Paper No. 44874, 2013)",
      "Peluang & Tantangan Pengembangan Pariwisata Halal di Indonesia (2023)",
      "Mubarrok dkk. (2025)",
      "Nano Prawoto & Mella Oktavian Bella Ospita (2024)",
      "Christina Ruth Elisabeth L. Tobing (DeReMa, Mei 2018)",
      "Wicaksono / Evalina & Baghas (2022)",
      "Fibriyani dkk. (ICEAT, Vol. 1 No. 2, 2024)",
      "Phuong & Thanh (JIEM, 2024)",
      "Husna dkk. (2025)",
      "Yulvira Rizka Putri Nugraha & Maal Naylah (2023)",
      "Malikah Syafika Dinda (Universitas Malikussaleh, Agustus 2026)",
      "Efendhi Prih Raharjo, I Kadek Surya Putra Adidana, Anisa Mahadita Candrarahayu, & Yusime Fitasari (Juni 2023)",
      "Elviaty Helinda Tauran & Achmad Djunaedi (Jurnal Ilmiah Pariwisata, Maret 2019)",
      "Vita Kartika Sari & Malik Cahyadin (JESP, Oktober 2021)",
      "Frederic Bouchon, Victor Wee Eng Lye, & Sonia Lim Ern Yi (APJIHT, Maret 2021)",
      "Christina Ruth Elisabeth L. Tobing (DeReMa Jurnal Manajemen, Mei 2018)",
      "Quang Hai Nguyen (Economies, Vol. 9, 131, September 2021)",
      "Lien Phuong Nguyen & Ha Thu Nguyen (JAFEB, 2021)",
      "Jefirstson Richset Riwukore, Fellyanus Habaora, & Tien Yustini (Jurnal Kepariwisataan Indonesia, Desember 2021)",
      "A. Azis Muslim Abdurradjak, Suryono, & Pierre H. Gosal (Jurnal Perencanaan Wilayah dan Kota)",
      "Victoria Lelu Sabon, Mochamad Tommy Putra Perdana, Permata Citra Stella Koropit, & Wajong Christian David Pierre (Esensi, 2018)",
      "G. N. Anggraeni (Journal of Developing Economies, 2017)"
    ),
    Bahasa = c(
      "Indonesia", "Indonesia", "Indonesia", "Inggris", "Inggris",
      "Indonesia", "Indonesia", "Inggris", "Inggris", "Indonesia",
      "Indonesia", "Indonesia", "Indonesia", "Inggris", "Indonesia",
      "Inggris", "Inggris", "Inggris", "Inggris", "Indonesia",
      "Inggris", "Indonesia", "Indonesia", "Indonesia", "Inggris",
      "Inggris", "Indonesia", "Inggris", "Indonesia", "Indonesia",
      "Indonesia", "Inggris", "Inggris", "Indonesia", "Inggris",
      "Inggris", "Indonesia", "Indonesia", "Indonesia", "Inggris"
    ),
    Judul = c(
      "Analisis Faktor-Faktor yang Mempengaruhi Kunjungan Wisatawan Asing di Indonesia",
      "Peran Sektor Pariwisata terhadap Pertumbuhan Ekonomi di ASEAN 4",
      "Analisis Kontribusi Negara ASEAN dalam Menunjang Pariwisata Berkelanjutan di Indonesia",
      "What Drive International Tourism Visitors in ASEAN and Asia Pacific Countries?",
      "Analysis of Indonesian Tourism Demand by Foreign Tourist in ASEAN Region",
      "Determinan Permintaan Pariwisata di ASEAN (Analisis Data Panel Dinamis 2000–2015)",
      "Pengaruh Pariwisata terhadap Pertumbuhan Ekonomi di Indonesia",
      "The Role of Cultural Distance in Boosting International Tourism Arrivals in ASEAN: A Gravity Model",
      "Tourism Demand in ASEAN-5 Countries: Evidence from Panel Data Analysis",
      "Determinan Pertumbuhan Ekonomi Sektor Pariwisata di Kabupaten Gianyar dengan Budaya Lokal sebagai Variabel Moderasi",
      "Pengaruh Kunjungan Wisatawan Mancanegara, Ekspor, dan Utang Luar Negeri terhadap Cadangan Devisa di ASEAN",
      "Permintaan Pariwisata Indonesia: Studi Kasus Wisatawan Malaysia",
      "Pengaruh Pariwisata terhadap Pertumbuhan Ekonomi di Indonesia",
      "Tourism Influence on The Economy: Analysis of The Study of The Origin of Foreign Tourist Visits",
      "Analisa Faktor-Faktor yang Berpengaruh terhadap Pengeluaran Wisatawan Mancanegara pada Industri Pariwisata Indonesia",
      "Impact of Investment in Tourism Infrastructure Development on Attracting International Visitors",
      "The Contribution of Sustainable Tourism to Economic Growth and Employment in Pakistan",
      "How Well Do Contemporary Theories Explain Floating Exchange Rate Changes in an Emerging Economy: The Case of EUR/PLN",
      "On the Alternative Proxies for Estimating Firm Growth in Empirical Corporate Finance Literature",
      "Peluang dan Tantangan Pengembangan Pariwisata Halal di Indonesia",
      "Do External Factors Affect the Level of Tourist Visits",
      "Analisis Faktor-Faktor yang Mempengaruhi Kunjungan Wisatawan Asing di Indonesia (Panel 20 Negara)",
      "Determinan Permintaan Pariwisata di ASEAN (Panel Dinamis GMM 2000–2015)",
      "Pengaruh Inflasi, Suku Bunga dan Nilai Tukar Terhadap Perkembangan Pariwisata di Indonesia",
      "The Influence of Inflation Rates on International Tourist Arrivals via Air Gateways in Indonesia During 2017–2024",
      "Analyzing the Causal Relationship Between Exchange Rate and International Tourism in Vietnam",
      "Pengaruh Kinerja Makro Ekonomi ASEAN terhadap Pariwisata Indonesia: Demand Side Analysis",
      "Indonesian Tourism Demand by ASEAN Tourists: A Panel Data Analysis",
      "Pengaruh Inflasi, Nilai Tukar, Suku Bunga dan Pertumbuhan Ekonomi terhadap Kunjungan Wisatawan Mancanegara di Indonesia (Sampul Skripsi)",
      "Pengaruh Pembangunan Infrastruktur Transportasi dalam Mendukung Kunjungan Wisatawan Mancanegara di Provinsi Bali",
      "Kebijakan Pengembangan Pariwisata di Kabupaten Teluk Wondama",
      "Dynamic Tourism in ASEAN Countries: Do Institutional Indicators Matter?",
      "Motorist Border Crossing and Road Tourism Development in ASEAN: Issues and Initiatives for Seamless Travel",
      "Determinan Permintaan Pariwisata di ASEAN (Analisis Data Panel Dinamis 2000–2015)",
      "Impact of Investment in Tourism Infrastructure Development on Attracting International Visitors: A Nonlinear Panel ARDL Approach Using Vietnam's Data",
      "Factors Impacting Tourism Demand: An Analysis of 10 ASEAN Countries",
      "Kondisi Eksisting Destinasi Pariwisata Pantai Lasiana Kota Kupang Berdasarkan Atraksi, Aksesibilitas, Fasilitas, Kelembagaan, dan Ekosistem Pariwisata",
      "Analisis Karakteristik dan Kebutuhan Infrastruktur Pariwisata pada Lokasi Wisata Kota Tidore Kepulauan",
      "Strategi Peningkatan Kinerja Sektor Pariwisata Indonesia pada ASEAN Economic Community",
      "The Relationship Between Numbers of International Tourist Arrivals and Economic Growth in The ASEAN-8: Panel Data Approach"
    ),
    Metode = c(
      "Regresi Data Panel (Fixed Effect Model, EViews 10, 20 negara, 2018–2022)",
      "Regresi Data Panel (Fixed Effect Model, EViews 10, ASEAN 4)",
      "Vector Error Correction Model (VECM, Jan 2014–Des 2021)",
      "Regresi Data Panel (Random Effect Model, ASEAN-5 + 4 Asia Pasifik, 2009–2020)",
      "Regresi Data Panel (Random Effect Model, 9 Negara ASEAN, 2017–2022)",
      "Panel Dinamis GMM (Arellano-Bond, Stata 13, 8 Negara ASEAN, 2000–2015)",
      "Persamaan Simultan Two-Stage Least Squares (2SLS, 1975–2017)",
      "Model Gravitasi Data Panel (FGLS & PPML, 10 ASEAN & 22 Negara Asal, 2007–2019)",
      "Panel Dinamis Pooled Mean Group (PMG), MG & DFE (ASEAN-5)",
      "Moderated Regression Analysis (MRA, SPSS 26, Gianyar 2010–2024)",
      "Regresi Data Panel (Fixed Effect Model, 10 ASEAN, 2012–2021)",
      "Error Correction Model (ECM, Data Kuartalan 1989–1997)",
      "Vector Autoregressive (VAR, Data Triwulanan 1995–2009)",
      "Error Correction Model (ECM, 2007–2016)",
      "OLS & Error Correction Model (ECM, 5 Negara Pasar Utama)",
      "Nonlinear Panel ARDL (PMG Estimator, Vietnam 1995–2019)",
      "Kointegrasi Johansen & Regresi Time Series (Pakistan, 1990–2015)",
      "Model VEC (PPP, CHEER, BEER, HBS, & Risk Premium, 1999–2015)",
      "Analisis Empiris Data Keuangan (429 Perusahaan Manufaktur India, 2004–2011)",
      "Kajian Deskriptif Potensi & Tantangan Pariwisata Halal",
      "Regresi Data Panel (Fixed Effect Model, ASEAN-6, 2004–2020)",
      "Regresi Data Panel (Fixed Effect Model, 20 Negara, 2018–2022)",
      "Panel Dinamis GMM (8 Negara ASEAN, 2000–2015)",
      "Regresi Linier Berganda (OLS, Data Agregat 2006–2020)",
      "Regresi Linier Data Bulanan Pintu Masuk Udara (Jan 2017–Sep 2024)",
      "VAR, Uji Kausalitas Granger & IRF (Vietnam, 2000–2019)",
      "Regresi Data Panel (Common Effect Model, 8 ASEAN, 2019–2024)",
      "Regresi Data Panel (Fixed Effect Model, 5 ASEAN, 2001–2020)",
      "Halaman Sampul Skripsi (Rincian metode tidak tercantum di file)",
      "Regresi Linier Berganda & RCPS (100 Sampel Bali, Januari 2023)",
      "System Thinking (Causal Loop Diagram) & Analisis Kebijakan Publik",
      "Panel Dinamis POLS, FEM, REM & System GMM (ASEAN, 2000–2018)",
      "Focus Group & Data Sekunder (10 Negara ASEAN)",
      "Panel Dinamis GMM (8 Negara ASEAN, 2000–2015)",
      "Nonlinear Panel ARDL (PMG, Vietnam 1995–2019)",
      "2SLS, GMM & FGLS (10 Negara ASEAN, 2000–2016)",
      "Action Research Deskriptif (Pantai Lasiana, Kupang, Jul–Des 2019)",
      "Mixed Method Kualitatif & Kuantitatif (8 Lokasi Tidore Kepulauan)",
      "Kualitatif (Studi Pustaka & Wawancara Pejabat Kemenpar RI)",
      "Regresi Data Panel (ASEAN-8, 2000–2012)"
    ),
    Temuan_Utama = c(
      "PDB negara asal negatif signifikan (-0,192254), jumlah penduduk (+0,245900) dan nilai tukar (+0,119731) positif signifikan, inflasi negatif tidak signifikan (-0,103347).",
      "Kedatangan wisatawan (+1,223142) positif signifikan terhadap PDB ASEAN 4 (Adj. R2 67,89%), ekspor pariwisata negatif signifikan (-0,93716), pengeluaran wisman negatif tidak signifikan (-0,152768); Indonesia memiliki fixed effect tertinggi (12,884467).",
      "Malaysia, Singapura, Filipina, dan Thailand memiliki keterhubungan jangka panjang dan pendek; uji Granger menunjukkan kausalitas searah antarnegara dan guncangan kunjungan saling beresonansi.",
      "Depresiasi nilai tukar (NEER), biaya hidup (LCI), dan indeks polusi (POLI) berhubungan positif dengan kunjungan, sedangkan REER, kriminalitas, dan indeks keamanan negatif; indeks infrastruktur (INFI) tidak signifikan.",
      "Pendapatan per kapita (+1,463) dan jumlah penduduk ASEAN (+1,135) positif signifikan, harga substitusi (-28,815) negatif signifikan, sedangkan harga relatif dan kurs Rupiah tidak signifikan parsial (Adj. R2 55,72%).",
      "Investasi fisik, harapan hidup, keterbukaan perdagangan, dan efek word of mouth signifikan positif; shock SARS & Bom Bali 2003 negatif signifikan; PPP dan pendidikan tidak signifikan.",
      "Hubungan timbal balik positif antara pariwisata dan pertumbuhan ekonomi; kurs apresiasi dan IHK/inflasi menekan kunjungan, sementara angkatan kerja, PMTB, harapan hidup, dan pendidikan mendorong PDB.",
      "Jarak budaya berpengaruh positif (+0,41% s.d. +0,66%), PDB dan harga substitusi positif, jarak geografis dan harga relatif negatif, serta integrasi ASEAN FTA memperkuat arus wisata intra-ASEAN.",
      "Jangka panjang: pendapatan per kapita dan perdagangan positif signifikan, sedangkan harga pariwisata dan emisi CO2 berpengaruh negatif signifikan; model PMG dinilai paling sesuai.",
      "Kunjungan wisatawan (+5,127) dan pagelaran budaya (+13,091) positif signifikan (Adj. R2 84,7%); pagelaran budaya menjadi quasi moderator dengan interaksi negatif (-0,872).",
      "Kunjungan wisman dan utang luar negeri berpengaruh signifikan terhadap cadangan devisa ASEAN, sedangkan ekspor menunjukkan pengaruh negatif dalam model estimasi.",
      "Pendapatan per kapita Malaysia elastis positif jangka panjang, harga relatif negatif jangka pendek & panjang, dan Visit Indonesia Year 1991 berdampak positif.",
      "Kausalitas timbal balik (reciprocal causal hypothesis) antara pertumbuhan pendapatan pariwisata dan PDB dengan time lag 5–6 triwulan untuk dampak pariwisata ke PDB.",
      "Kunjungan wisman berdampak positif terhadap PDB Indonesia di kawasan Asia, Eropa, Timur Tengah, Oseania, dan jangka panjang ASEAN, sedangkan Amerika tidak signifikan.",
      "Meneliti pengaruh nilai tukar, PDB negara asal, lama tinggal (length of stay), dan paket wisata (group tour) terhadap pengeluaran wisman dari Singapura, Malaysia, Jepang, Korea Selatan, dan Australia.",
      "Investasi jangka panjang infrastruktur transportasi & komunikasi, hotel & restoran, serta fasilitas rekreasi berpengaruh positif signifikan terhadap kedatangan wisatawan mancanegara.",
      "Terdapat hubungan positif dan jangka panjang antara pertumbuhan pariwisata berkelanjutan, PDB, dan tingkat kesempatan kerja di Pakistan.",
      "Guncangan kurs itu sendiri dominan pada fluktuasi EUR/PLN sebelum dan sesudah krisis keuangan global, disertai meningkatnya peran faktor eksternal pasca-GFC.",
      "Mengkaji proksi pertumbuhan perusahaan berbasis pasar (market-to-book ratio) vs berbasis laporan keuangan (pertumbuhan aset, penjualan, dan belanja modal).",
      "Peluang besar dari demografi mayoritas Muslim serta kekayaan destinasi dan budaya, namun terkendala pemerataan sertifikasi/standar halal, kesiapan SDM/pelaku usaha, serta infrastruktur dan promosi.",
      "Stabilitas politik dan tingkat kecelakaan lalu lintas berpengaruh positif signifikan terhadap kunjungan wisatawan, inflasi serta ketersediaan bandara negatif signifikan, sedangkan nilai tukar tidak signifikan.",
      "PDB negara asal negatif signifikan, jumlah penduduk serta nilai tukar positif signifikan, sedangkan inflasi negatif namun tidak signifikan terhadap wisman ke Indonesia.",
      "Investasi fisik, harapan hidup, keterbukaan perdagangan, word of mouth, serta guncangan keamanan/kesehatan (SARS & Bom Bali 2003) signifikan; PPP dan pengeluaran pendidikan tidak signifikan.",
      "Menguji pengaruh inflasi, suku bunga, dan nilai tukar terhadap kunjungan wisman serta lama menginap, dengan temuan arah pengaruh tidak signifikan secara statistik pada alpha 5%.",
      "Inflasi berpengaruh positif signifikan terhadap kedatangan wisman melalui pintu masuk udara di Indonesia periode 2017–2024.",
      "Kausalitas searah yang lemah dari kurs riil ke kedatangan wisman serta hubungan kausalitas dua arah yang kuat antara kurs riil dan pendapatan pariwisata riil di Vietnam.",
      "Bilateral Trade Index positif signifikan dan kurs positif pada alpha 10%, sedangkan PDB per kapita dan jumlah penduduk berpengaruh negatif signifikan terhadap kunjungan wisman ke Indonesia.",
      "Kurs dan PDB per kapita positif signifikan, sedangkan pengeluaran wisman, IHK (CPI), terorisme, dan COVID-19 berpengaruh negatif signifikan terhadap jumlah kunjungan wisatawan ke Indonesia.",
      "Hanya memuat halaman sampul skripsi atas nama Malikah Syafika Dinda (NIM 220430061, Universitas Malikussaleh, Agustus 2026); isi bab, data, dan hasil tidak tercantum di file.",
      "Aksesibilitas, konektivitas, keselamatan, keamanan, dan jasa pelayanan berpengaruh signifikan (86,7% variasi dijelaskan) terhadap kunjungan wisman ke Bali; aksesibilitas & keselamatan paling dominan.",
      "Pengelolaan terpusat pada pemerintah pusat mengurangi pelibatan masyarakat & pemda; Pembangunan Daya Tarik Wisata direkomendasikan sebagai alternatif terbaik untuk meningkatkan daya saing dan PAD.",
      "Efektivitas pemerintahan dan nilai tukar mendorong kunjungan wisata, sementara stabilitas politik dan kualitas kelembagaan penting untuk pertumbuhan pariwisata jangka panjang.",
      "Ketimpangan regulasi, sistem informasi lintas batas yang belum terintegrasi, dan keterbatasan asuransi kendaraan lintas negara menghambat mobilitas darat serta road tourism di ASEAN.",
      "Investasi fisik (infrastruktur), harapan hidup, keterbukaan perdagangan, risiko keamanan (SARS & Bom Bali 2003), dan word of mouth signifikan; harga pariwisata dan pendidikan tidak signifikan.",
      "Jangka panjang: investasi transportasi & komunikasi, hotel & restoran, dan fasilitas rekreasi berdampak positif signifikan terhadap kedatangan wisman, sedangkan dampak jangka pendek bervariasi antar negara asal.",
      "Investasi swasta, nilai tukar, penggunaan internet, sektor manufaktur dan pertanian, serta stabilitas politik mendorong permintaan wisata; FDI dan inflasi berdampak negatif.",
      "Atraksi tertinggi berenang (27%) dan terendah sekolah alam (4%), fasilitas cukup lengkap (55%) & lengkap (29%), namun aksesibilitas, promosi kelembagaan, dan ekosistem wisata masih lemah.",
      "Mengidentifikasi karakteristik akses/jalan dan kebutuhan prasarana, fasilitas umum, serta fasilitas wisata pada 8 lokasi wisata di Kota Tidore Kepulauan.",
      "Strategi pemasaran (DOT, BAS, POSE), pendanaan/investasi, pembangunan infrastruktur (10 destinasi prioritas), bebas visa, dan peningkatan kualitas SDM menghadapi MEA.",
      "Kunjungan wisman per kapita, keterbukaan perdagangan, dan pertumbuhan ekonomi saling terkait dalam data panel ASEAN-8."
    ),
    Tautan_Jurnal = c(
      "https://scholar.google.com/scholar?q=Analisis+Faktor-Faktor+Yang+Mempengaruhi+Kunjungan+Wisatawan+Asing+di+Indonesia+Prawoto+Ospita+2024",
      "https://scholar.google.com/scholar?q=Peran+Sektor+Pariwisata+Terhadap+Pertumbuhan+Ekonomi+di+ASEAN+4+Athallah+Suliswanto+Sari+2024",
      "https://scholar.google.com/scholar?q=Analisis+Kontribusi+Negara+ASEAN+dalam+Menunjang+Pariwisata+Berkelanjutan+di+Indonesia+Ajisaputra+2023",
      "https://scholar.google.com/scholar?q=What+Drive+International+Tourism+Visitors+in+ASEAN+and+Asia+Pacific+Countries+Sutikno+2025",
      "https://scholar.google.com/scholar?q=Analysis+of+Indonesian+Tourism+Demand+by+Foreign+Tourist+in+ASEAN+Region+Haryanto+Agustina+2025",
      "https://scholar.google.com/scholar?q=Determinan+Permintaan+Pariwisata+di+ASEAN+Analisis+Data+Panel+Dinamis+Tobing+2018",
      "https://scholar.google.com/scholar?q=Pengaruh+Pariwisata+Terhadap+Pertumbuhan+Ekonomi+di+Indonesia+Yakup+Haryanto+2019",
      "https://scholar.google.com/scholar?q=The+Role+of+Cultural+Distance+in+Boosting+International+Tourism+Arrivals+in+ASEAN+Heriqbaldi+2023",
      "https://scholar.google.com/scholar?q=Tourism+Demand+in+ASEAN-5+Countries+Evidence+from+Panel+Data+Analysis+Wakimin+2018",
      "https://scholar.google.com/scholar?q=Determinan+Pertumbuhan+Ekonomi+Sektor+Pariwisata+di+Kabupaten+Gianyar+Budaya+Lokal+Yuyun+2026",
      "https://ojs.unimal.ac.id/jaie/article/view/14561/5742",
      "https://jiae.ub.ac.id/index.php/jiae/article/view/124",
      "https://ideas.repec.org/p/pra/mprapa/65628.html",
      "https://e-journal.unair.ac.id/JIET/article/view/10663",
      "https://scholar.google.com/scholar?q=Analisa+Faktor-Faktor+yang+Berpengaruh+terhadap+Pengeluaran+Wisatawan+Mancanegara+Rastiyono+2006",
      "https://ideas.repec.org/a/gam/jecomi/v9y2021i3p131-d635517.html",
      "https://www.mdpi.com/1660-4601/16/19/3785",
      "https://www.mdpi.com/2227-7099/10/11/282",
      "https://mpra.ub.uni-mu-muenchen.de/44874/",
      "https://scholar.google.com/scholar?q=Peluang+dan+Tantangan+Pengembangan+Pariwisata+Halal+di+Indonesia+2023",
      "https://scholar.google.com/scholar?q=Do+External+Factors+Affect+the+Level+of+Tourist+Visits+Mubarrok+2025",
      "https://scholar.google.com/scholar?q=Analisis+Faktor-Faktor+Yang+Mempengaruhi+Kunjungan+Wisatawan+Asing+di+Indonesia+Prawoto+Ospita",
      "https://scholar.google.com/scholar?q=Determinan+Permintaan+Pariwisata+di+ASEAN+Tobing+2018",
      "https://scholar.google.com/scholar?q=Pengaruh+Inflasi+Suku+Bunga+dan+Nilai+Tukar+Terhadap+Perkembangan+Pariwisata+di+Indonesia+Wicaksono+2022",
      "https://scholar.google.com/scholar?q=The+Influence+of+Inflation+Rates+on+International+Tourism+Arrivals+via+Air+Gateways+in+Indonesia+2017+2024",
      "https://scholar.google.com/scholar?q=Analyzing+the+Causal+Relationship+Between+Exchange+Rate+and+International+Tourism+in+Vietnam+Phuong+Thanh",
      "https://scholar.google.com/scholar?q=Pengaruh+Kinerja+Makro+Ekonomi+ASEAN+terhadap+Pariwisata+Indonesia+Demand+Side+Analysis",
      "https://scholar.google.com/scholar?q=Indonesian+Tourism+Demand+by+ASEAN+Tourists+A+Panel+Data+Analysis+Nugraha+Naylah+2023",
      "https://scholar.google.com/scholar?q=Pengaruh+Inflasi+Nilai+Tukar+Suku+Bunga+dan+Pertumbuhan+Ekonomi+terhadap+Kunjungan+Wisatawan+Mancanegara+di+Indonesia+Malikah+Syafika+Dinda",
      "https://scholar.google.com/scholar?q=Pengaruh+Pembangunan+Infrastruktur+Transportasi+dalam+Mendukung+Kunjungan+Wisatawan+Mancanegara+di+Provinsi+Bali+Raharjo+2023",
      "https://scholar.google.com/scholar?q=Kebijakan+Pengembangan+Pariwisata+di+Kabupaten+Teluk+Wondama+Tauran+Djunaedi+2019",
      "https://scholar.google.com/scholar?q=Dynamic+Tourism+in+ASEAN+Countries+Do+Institutional+Indicators+Matter+Sari+Cahyadin+2021",
      "https://scholar.google.com/scholar?q=Motorist+Border+Crossing+and+Road+Tourism+Development+in+ASEAN+Bouchon+2021",
      "https://scholar.google.com/scholar?q=Determinan+Permintaan+Pariwisata+di+ASEAN+Analisis+Data+Panel+Dinamis+Tobing+2018",
      "https://ideas.repec.org/a/gam/jecomi/v9y2021i3p131-d635517.html",
      "https://www.researchgate.net/publication/348630173_Factors_Impacting_Tourism_Demand_An_Analysis_of_10_ASEAN_Countries",
      "https://scholar.google.com/scholar?q=Kondisi+Eksisting+Destinasi+Pariwisata+Pantai+Lasiana+Kota+Kupang+Riwukore+2021",
      "https://scholar.google.com/scholar?q=Analisis+Karakteristik+dan+Kebutuhan+Infrastruktur+Pariwisata+pada+Lokasi+Wisata+Kota+Tidore+Kepulauan",
      "https://scholar.google.com/scholar?q=Strategi+Peningkatan+Kinerja+Sektor+Pariwisata+Indonesia+pada+ASEAN+Economic+Community+Sabon+2018",
      "https://doi.org/10.20473/jde.v2i1.5118"
    ),
    stringsAsFactors = FALSE
  )
}

baca_jurnal_csv <- function(nama_file = NAMA_FILE_40_JURNAL) {
  df_default <- buat_40_jurnal()
  if (!file.exists(nama_file)) {
    return(df_default)
  }
  tryCatch({
    baris_awal <- readLines(nama_file, n = 1, warn = FALSE)
    sep_pakai <- if (length(baris_awal) > 0 && grepl(";", baris_awal) && !grepl(",", baris_awal)) ";" else ","
    df_j <- read.csv(nama_file, sep = sep_pakai, stringsAsFactors = FALSE, check.names = FALSE)
    if (nrow(df_j) < 40) return(df_default)
    if (!"No" %in% names(df_j)) df_j$No <- seq_len(nrow(df_j))
    if (!"Penulis_Tahun" %in% names(df_j)) df_j$Penulis_Tahun <- "-"
    if (!"Bahasa" %in% names(df_j)) df_j$Bahasa <- "Indonesia"
    if (!"Judul" %in% names(df_j)) df_j$Judul <- "-"
    if (!"Metode" %in% names(df_j)) df_j$Metode <- "-"
    if (!"Temuan_Utama" %in% names(df_j)) df_j$Temuan_Utama <- "-"
    if (!"Tautan_Jurnal" %in% names(df_j)) df_j$Tautan_Jurnal <- "#"
    df_j[, c("No", "Penulis_Tahun", "Bahasa", "Judul", "Metode", "Temuan_Utama", "Tautan_Jurnal")]
  }, error = function(e) df_default)
}

# Muat data statis 1x saat startup global agar tidak dibaca ulang tiap sesi
DATA_PANEL_GLOBAL <- baca_excel_mentah_turis()
if (is.null(DATA_PANEL_GLOBAL) || nrow(DATA_PANEL_GLOBAL) == 0) {
  DATA_PANEL_GLOBAL <- buat_dataset_cadangan()
}
DATA_JURNAL_GLOBAL <- baca_jurnal_csv(NAMA_FILE_40_JURNAL)

buat_ringkasan_determinan_strategi <- function(bahasa = "id") {
  if (bahasa == "en") {
    data.frame(
      Pilar = c(rep("Determinant", 6), rep("Strategy & Recommendation", 4)),
      Fokus_Wilayah = c(
        "Economy / GDP per Capita (ASEAN 2014–2023)",
        "Exchange Rate (ASEAN 2014–2023)",
        "Inflation Rate (ASEAN 2014–2023)",
        "Facility & Infrastructure Score (ASEAN 2014–2023)",
        "Pandemic Period Indicator (2020–2021)",
        "ASEAN Destinations & Connectivity (11 Countries)",
        "Strengthening Tourism Facilities & Access",
        "Cross-Border Pricing & Package Adjustment",
        "Post-Pandemic & Seasonal Recovery",
        "Periodic Panel Data Monitoring"
      ),
      Ringkasan = c(
        "GDP per capita (USD) reflects economic capacity and destination market attractiveness.",
        "Exchange rate movements affect tourist purchasing power and cross-border travel costs.",
        "Rising prices for goods and hotels (inflation %) affect travel expenses and tourist spending.",
        "Availability of airports, roads, and hotels (score 0–100) supports travel comfort and arrival smoothness.",
        "Years 2020–2021 (dummy = 1) capture the sharp drop in mobility and arrivals due to travel restrictions.",
        "Differences across ASEAN countries require tailored, country-specific policy approaches.",
        "Improve facility quality, accessibility, and visitor experience according to each destination's needs.",
        "Design clearly budgeted travel packages that respond to price and exchange rate shifts.",
        "Prioritize high-recovery routes and seasonal offers following travel restriction periods.",
        "Regularly update the panel dataset to track arrival trends and their key drivers."
      ),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      Pilar = c(rep("Determinan", 6), rep("Strategi & Rekomendasi", 4)),
      Fokus_Wilayah = c(
        "Ekonomi / PDB per Kapita (ASEAN 2014–2023)",
        "Nilai Tukar / Kurs (ASEAN 2014–2023)",
        "Inflasi (ASEAN 2014–2023)",
        "Skor Fasilitas & Infrastruktur (ASEAN 2014–2023)",
        "Penanda Masa Pandemi (2020–2021)",
        "Destinasi & Konektivitas ASEAN (11 Negara)",
        "Penguatan Fasilitas & Akses Wisata",
        "Penyesuaian Harga & Paket Lintas Negara",
        "Pemulihan Pasca-Pandemi & Musiman",
        "Monitoring Data Panel Berkala"
      ),
      Ringkasan = c(
        "Pendapatan per kapita (USD) mencerminkan kapasitas ekonomi dan daya tarik pasar tujuan wisata.",
        "Perubahan kurs memengaruhi daya beli wisatawan asal serta biaya perjalanan lintas negara.",
        "Kenaikan harga barang/hotel (inflasi %) memengaruhi biaya wisata dan pengeluaran turis.",
        "Kelengkapan bandara, jalan, dan hotel (skor 0–100) mendukung kenyamanan serta kelancaran kunjungan.",
        "Tahun 2020–2021 (dummy = 1) menangkap penurunan tajam mobilitas dan kunjungan wisata akibat pembatasan perjalanan.",
        "Perbedaan antarnegara di kawasan ASEAN menuntut pendekatan spesifik tiap negara.",
        "Meningkatkan kualitas fasilitas, aksesibilitas, dan pengalaman wisata sesuai kebutuhan tiap destinasi.",
        "Menyusun paket perjalanan yang jelas anggarannya dan responsif terhadap perubahan harga serta nilai tukar.",
        "Memprioritaskan rute pemulihan tinggi dan penawaran musiman setelah periode pembatasan perjalanan.",
        "Memperbarui dataset panel secara rutin untuk memantau tren kunjungan dan faktor pendorongnya."
      ),
      stringsAsFactors = FALSE
    )
  }
}

buat_peluang_bisnis <- function(bahasa = "id") {
  if (bahasa == "en") {
    data.frame(
      Sektor = c(
        "1. Multi-Country Tour Packages",
        "2. Smart Hospitality & Themed Stays",
        "3. Travel & Budget Planning",
        "4. Facility & Destination Experience",
        "5. Sustainable & Community Eco-Tourism",
        "6. Bleisure & Extended Stays",
        "7. MICE & Corporate Trips",
        "8. Cross-Border Payments & Protection"
      ),
      Penjelasan = c(
        "Bundling destinations across ASEAN into practical multi-stop itineraries.",
        "Offering adaptable stays and seasonal pricing aligned with travel demand.",
        "Helping travelers estimate trip budgets clearly across currencies and price levels.",
        "Improving travel convenience around airport, road, and accommodation touchpoints.",
        "Developing nature and local-culture experiences for deeper stays.",
        "Combining work and leisure stays for remote or business travelers.",
        "Organizing group events and business trips in well-connected destinations.",
        "Providing smooth multi-currency checkout and travel protection."
      ),
      Dasar_Data = c(
        "Cross-country arrival patterns across ASEAN (2014–2023).",
        "Tourism demand and facility/accommodation readiness.",
        "Exchange rate and inflation differences.",
        "Facility & infrastructure score and arrival trends.",
        "Destination variety and post-pandemic travel recovery.",
        "Economic capacity and international travel rebound.",
        "Destination infrastructure and group travel demand.",
        "Cross-border travel activity and payment convenience."
      ),
      Target_Pasar = c(
        "Leisure & multi-stop travelers",
        "Families & leisure travelers",
        "Budget-conscious & group travelers",
        "Independent & family travelers",
        "Nature & culture travelers",
        "Remote workers & business travelers",
        "Companies & event organizers",
        "International travelers & agencies"
      ),
      Aksi_Pendapatan = c(
        "Package margin + partner commissions; start with a 5-day multi-stop route.",
        "Seasonal room pricing + local experience add-ons.",
        "Transparent budget guides and multi-currency package options.",
        "Transfer, local guide, and activity add-ons at booking.",
        "Guided nature/culture tours with local partners.",
        "Weekly/monthly stay bundles with workspace access.",
        "Group room blocks and event packages.",
        "Service fees and travel protection partnerships."
      ),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      Sektor = c(
        "1. Paket Wisata Multi-Destinasi",
        "2. Akomodasi & Pengalaman Tematik",
        "3. Perencanaan Anggaran & Biaya Perjalanan",
        "4. Layanan Kemudahan Akses & Fasilitas Wisata",
        "5. Wisata Alam & Budaya Berkelanjutan",
        "6. Perjalanan Kerja & Liburan (Bleisure)",
        "7. Perjalanan Grup & Korporat (MICE)",
        "8. Pembayaran Lintas Negara & Proteksi Wisata"
      ),
      Penjelasan = c(
        "Menggabungkan beberapa destinasi dalam satu rute praktis agar wisatawan mudah merencanakan perjalanan.",
        "Menyediakan pilihan menginap fleksibel dan harga yang menyesuaikan musim kunjungan.",
        "Membantu wisatawan memperkirakan biaya perjalanan secara jelas di berbagai kurs dan tingkat harga.",
        "Menghubungkan titik kedatangan, perjalanan darat, dan akomodasi agar perjalanan lebih lancar.",
        "Menghadirkan wisata alam dan budaya lokal untuk pengalaman berkunjung yang lebih berkesan.",
        "Memadukan fasilitas kerja yang nyaman dengan waktu liburan bagi tamu bisnis atau pekerja jarak jauh.",
        "Menyediakan paket rombongan, rapat, dan acara di destinasi dengan fasilitas memadai.",
        "Memudahkan transaksi lintas mata uang serta perlindungan perjalanan yang praktis."
      ),
      Dasar_Data = c(
        "Pola kunjungan wisatawan antarnegara ASEAN (2014–2023).",
        "Pergerakan kunjungan turis asing dan kesiapan fasilitas wisata.",
        "Perbedaan nilai tukar dan tingkat inflasi.",
        "Skor fasilitas & infrastruktur wisata dan arus kedatangan.",
        "Keberagaman destinasi dan pemulihan perjalanan pasca-pandemi.",
        "Kapasitas ekonomi dan pemulihan perjalanan internasional.",
        "Kelengkapan fasilitas destinasi dan kebutuhan perjalanan grup.",
        "Aktivitas perjalanan lintas negara dan kebutuhan kemudahan bayar."
      ),
      Target_Pasar = c(
        "Wisatawan liburan & multi-destinasi",
        "Wisatawan keluarga & liburan",
        "Wisatawan hemat & rombongan",
        "Wisatawan mandiri & keluarga",
        "Wisatawan pencinta alam & budaya",
        "Pekerja remote & tamu bisnis",
        "Perusahaan & penyelenggara acara",
        "Wisatawan mancanegara & agen wisata"
      ),
      Aksi_Pendapatan = c(
        "Margin paket + komisi mitra; mulai dari uji coba 1 rute praktis berdurasi 5 hari.",
        "Harga musiman + paket aktivitas lokal bersama mitra penginapan.",
        "Panduan anggaran transparan dan opsi paket lintas mata uang.",
        "Layanan antar-jemput, pemandu lokal, dan tiket aktivitas saat pemesanan.",
        "Paket tur alam/budaya bersama komunitas dan mitra lokal.",
        "Paket menginap mingguan/bulanan dengan fasilitas kerja.",
        "Paket grup, alokasi kamar, dan pengelolaan acara.",
        "Biaya layanan dan kemitraan proteksi perjalanan."
      ),
      stringsAsFactors = FALSE
    )
  }
}

palet_soft <- c(
  "#5ea8a7", "#7ab8b2", "#8ecae6", "#e9c46a", "#f4a261",
  "#90be6d", "#cdb4db", "#f28482", "#4ea8de", "#a3b18a", "#ffb703"
)
palet_kode <- setNames(
  palet_soft,
  c("IDN", "MYS", "THA", "SGP", "VNM", "PHL", "KHM", "LAO", "MMR", "BRN", "TLS")
)

label_variabel_vis <- function(var_id, bahasa = "id") {
  peta_id <- c(
    "arrivals_million" = "Jumlah Turis Asing (Juta Orang)",
    "log_arrivals"     = "Log Kunjungan Wisatawan (log_arrivals)",
    "gdp_per_capita"   = "Ekonomi / PDB per Kapita (USD)",
    "exchange_rate"    = "Nilai Tukar / Kurs per 1 USD",
    "inflation"        = "Inflasi (%)",
    "facility_score"   = "Skor Fasilitas & Infrastruktur (0–100)"
  )
  peta_en <- c(
    "arrivals_million" = "Foreign Tourist Arrivals (Million)",
    "log_arrivals"     = "Log Tourist Arrivals (log_arrivals)",
    "gdp_per_capita"   = "Economy / GDP per Capita (USD)",
    "exchange_rate"    = "Exchange Rate per 1 USD",
    "inflation"        = "Inflation (%)",
    "facility_score"   = "Facility & Infrastructure Score (0–100)"
  )
  peta <- if (bahasa == "en") peta_en else peta_id
  if (var_id %in% names(peta)) peta[[var_id]] else var_id
}

fmt_nilai_singkat <- function(x, var_id) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (var_id == "gdp_per_capita") {
      paste0("$", format(round(v, 0), big.mark = ",", scientific = FALSE))
    } else if (var_id == "exchange_rate") {
      if (abs(v) >= 100) format(round(v, 0), big.mark = ",", scientific = FALSE)
      else format(round(v, 2), nsmall = 2, scientific = FALSE)
    } else if (var_id == "inflation") {
      paste0(format(round(v, 2), nsmall = 2, scientific = FALSE), "%")
    } else if (var_id == "facility_score") {
      format(round(v, 1), nsmall = 1, scientific = FALSE)
    } else {
      format(round(v, 2), big.mark = ",", nsmall = 2, scientific = FALSE)
    }
  }, character(1))
}

estimasi_random_aman <- function(formula_obj, pdata) {
  metode_coba <- c("swar", "walhus", "amemiya", "nerlove")
  err_terakhir <- NULL
  for (m in metode_coba) {
    hasil <- tryCatch(
      plm(formula_obj, data = pdata, model = "random", random.method = m),
      error = function(e) {
        err_terakhir <<- e
        NULL
      }
    )
    if (!is.null(hasil)) {
      attr(hasil, "metode_gls") <- m
      return(hasil)
    }
  }
  stop(err_terakhir)
}

brand_logo_bumi_pesawat <- HTML('
  <span style="display: inline-flex; align-items: center; gap: 7px; vertical-align: middle;">
    <svg width="28" height="28" viewBox="0 0 48 48" xmlns="http://www.w3.org/2000/svg" aria-label="Logo Pesawat Mengelilingi Bumi" style="flex-shrink: 0;">
      <defs>
        <radialGradient id="earthGrad" cx="35%" cy="30%" r="70%">
          <stop offset="0%" stop-color="#7dd3fc"/>
          <stop offset="55%" stop-color="#0284c7"/>
          <stop offset="100%" stop-color="#0c4a6e"/>
        </radialGradient>
        <style>
          .orbit-plane-rot {
            transform-origin: 24px 24px;
            animation: orbitAroundEarth 5.5s linear infinite;
          }
          @keyframes orbitAroundEarth {
            0%   { transform: rotate(0deg); }
            100% { transform: rotate(360deg); }
          }
        </style>
      </defs>
      <circle cx="24" cy="24" r="13.5" fill="url(#earthGrad)" stroke="#e0f2fe" stroke-width="1.2"/>
      <path d="M18 15 Q22 14 24 17 Q21 20 17 19 Z" fill="#4ade80" opacity="0.92"/>
      <path d="M26 21 Q31 21 32 25 Q29 29 25 27 Q23 24 26 21 Z" fill="#4ade80" opacity="0.92"/>
      <path d="M16 26 Q19 26 20 30 Q17 32 15 29 Z" fill="#4ade80" opacity="0.9"/>
      <ellipse cx="24" cy="24" rx="20.5" ry="7.5" transform="rotate(-18 24 24)" fill="none" stroke="#fef08a" stroke-width="1.2" stroke-dasharray="2.5,2" opacity="0.95"/>
      <g class="orbit-plane-rot">
        <g transform="translate(44.5, 24) rotate(-18)">
          <path d="M-5.2 -1.2 L0.8 -1.2 L4.6 0 L0.8 1.2 L-5.2 1.2 L-3.6 0 Z" fill="#ffffff" stroke="#0f172a" stroke-width="0.6"/>
          <polygon points="-1.5,-1.2 -4.2,-4.5 -2.2,-4.5 1.2,-1.2" fill="#f8fafc" stroke="#0f172a" stroke-width="0.55"/>
          <polygon points="-1.5,1.2 -4.2,4.5 -2.2,4.5 1.2,1.2" fill="#f8fafc" stroke="#0f172a" stroke-width="0.55"/>
          <polygon points="-4.6,-0.8 -6.2,-2.7 -4.9,-2.7 -3.3,-0.8" fill="#fef08a" stroke="#0f172a" stroke-width="0.5"/>
        </g>
      </g>
    </svg>
    <span style="font-weight: 800; font-size: 0.92rem; letter-spacing: 0.4px; color: #ffffff;">ASEAN DASHBOARD</span>
  </span>
')

# ==============================================================================
# 2. UI
# ==============================================================================
ui <- dashboardPage(
  dark = FALSE,
  help = NULL,
  fullscreen = TRUE,
  
  header = dashboardHeader(
    title = dashboardBrand(
      title = brand_logo_bumi_pesawat,
      color = "teal",
      href = "#"
    ),
    skin = "light",
    status = "white",
    border = TRUE,
    rightUi = tags$li(
      class = "dropdown header-right-cluster",
      div(
        style = "display: inline-flex; align-items: center; gap: 8px; flex-wrap: nowrap;",
        div(
          class = "lang-switcher-box",
          span(class = "lang-switcher-title", icon("adjust"), " Mode:"),
          radioButtons(
            "mode_tema",
            label = NULL,
            choiceNames = list(
              HTML('<span class="lang-option-item">☀️ Pagi</span>'),
              HTML('<span class="lang-option-item">🌙 Malam</span>')
            ),
            choiceValues = c("pagi", "malam"),
            selected = "pagi",
            inline = TRUE
          )
        ),
        div(
          class = "lang-switcher-box",
          span(class = "lang-switcher-title", icon("globe"), " ", uiOutput("lbl_bahasa_ui", inline = TRUE)),
          radioButtons(
            "bahasa_ui",
            label = NULL,
            choiceNames = list(
              HTML('<span class="lang-option-item"><span class="lang-flag-mini fb-id"></span><span>ID</span></span>'),
              HTML('<span class="lang-option-item"><span class="lang-flag-mini fb-gb"></span><span>EN</span></span>')
            ),
            choiceValues = c("id", "en"),
            selected = "id",
            inline = TRUE
          )
        )
      )
    )
  ),
  
  sidebar = dashboardSidebar(
    skin = "light",
    status = "teal",
    elevation = 2,
    div(
      class = "sidebar-full-inner",
      div(
        class = "nav-menu-transparent-bg",
        sidebarMenu(
          id = "tabs",
          sidebarHeader("MENU UTAMA / NAVIGASI"),
          menuItem("Ringkasan", tabName = "overview", icon = icon("home")),
          menuItem("Dataset & Variabel", tabName = "dataset", icon = icon("database")),
          menuItem("Visualisasi Data", tabName = "visualisasi", icon = icon("chart-line")),
          menuItem("Analisis Regresi", tabName = "regresi", icon = icon("calculator")),
          menuItem("Pustaka (40 Jurnal)", tabName = "literatur", icon = icon("search")),
          menuItem("Peluang Bisnis", tabName = "peluang_bisnis", icon = icon("lightbulb"))
        )
      ),
      hr(style = "border-color: rgba(15, 118, 110, 0.22); margin: 8px 12px;"),
      div(
        class = "nav-year-filter-box",
        uiOutput("nav_rentang_tahun_ui"),
        hr(style = "border-color: rgba(15, 118, 110, 0.16); margin: 8px 0;"),
        uiOutput("nav_rentang_negara_ui")
      )
    )
  ),
  
  body = dashboardBody(
    tags$head(
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@500;600;700;800&display=swap"
      ),
      tags$style(HTML("
        .main-sidebar,
        aside.main-sidebar {
          height: 100vh !important;
          overflow-y: auto !important;
          overflow-x: hidden !important;
          font-family: 'Plus Jakarta Sans', 'Segoe UI', system-ui, sans-serif;
          background: linear-gradient(180deg, #e8f8f5 0%, #d4efea 100%) !important;
        }
        .main-sidebar .sidebar {
          min-height: auto !important;
          height: auto !important;
          overflow: visible !important;
          padding-bottom: 16px !important;
        }
        .content-wrapper, .right-side {
          min-height: 100vh !important;
          background-color: #f5f9f9;
          color: #0f172a;
        }

        .card {
          border-radius: 14px;
          box-shadow: 0 3px 12px rgba(15, 118, 110, 0.05);
          margin-bottom: 18px;
          border: 1px solid #d9ecea;
          background-color: #ffffff;
        }
        .card-header { border-bottom: 1px solid #e6f3f1; }

        .main-header .navbar-nav.ml-auto {
          margin-left: auto !important;
          display: flex !important;
          flex-direction: row !important;
          align-items: center !important;
          gap: 6px !important;
        }
        .main-header .navbar-nav.ml-auto > li.dropdown.header-right-cluster {
          order: 9999 !important;
          margin-left: 10px !important;
          margin-right: 6px !important;
          padding-left: 8px !important;
          border-left: 1px solid #e2e8f0;
          display: inline-flex !important;
          align-items: center !important;
        }

        .lang-switcher-box {
          display: inline-flex !important;
          flex-direction: row !important;
          align-items: center !important;
          gap: 8px !important;
          padding: 4px 10px !important;
          background: #ffffff !important;
          border: 1px solid #b5dfd9 !important;
          border-radius: 30px !important;
          box-shadow: 0 2px 6px rgba(15, 118, 110, 0.08) !important;
        }
        .lang-switcher-title {
          font-weight: 700;
          color: #0f172a;
          font-size: 0.8rem;
          white-space: nowrap;
          line-height: 1;
          display: inline-flex;
          align-items: center;
          gap: 4px;
        }
        .lang-switcher-box .form-group { margin-bottom: 0 !important; }
        .lang-switcher-box .shiny-options-group {
          display: inline-flex !important;
          flex-direction: row !important;
          align-items: center !important;
          gap: 10px !important;
          margin-bottom: 0 !important;
        }
        .lang-switcher-box .radio-inline,
        .lang-switcher-box .form-check-inline {
          display: inline-flex !important;
          align-items: center !important;
          gap: 4px !important;
          margin: 0 !important;
          padding-left: 0 !important;
        }
        .lang-switcher-box .radio-inline label,
        .lang-switcher-box .form-check-label {
          display: inline-flex !important;
          align-items: center !important;
          gap: 4px !important;
          margin-bottom: 0 !important;
          cursor: pointer !important;
        }
        .lang-switcher-box input[type='radio'] {
          margin: 0 !important;
          cursor: pointer;
        }
        .lang-option-item {
          display: inline-flex;
          align-items: center;
          gap: 4px;
          font-weight: 700;
          font-size: 0.78rem;
          color: #0f172a;
        }
        .lang-flag-mini {
          width: 20px;
          height: 14px;
          border-radius: 2px;
          border: 1px solid #cbd5e1;
          display: inline-block;
          flex-shrink: 0;
          position: relative;
          overflow: hidden;
        }
        .fb-gb {
          background-color: #1e3a8a;
          background-image:
            linear-gradient(to bottom right, transparent 43%, #ffffff 43%, #ffffff 57%, transparent 57%),
            linear-gradient(to top right, transparent 43%, #ffffff 43%, #ffffff 57%, transparent 57%),
            linear-gradient(to right, transparent 40%, #ffffff 40%, #ffffff 60%, transparent 60%),
            linear-gradient(to bottom, transparent 36%, #ffffff 36%, #ffffff 64%, transparent 64%),
            linear-gradient(to right, transparent 44%, #dc2626 44%, #dc2626 56%, transparent 56%),
            linear-gradient(to bottom, transparent 41%, #dc2626 41%, #dc2626 59%, transparent 59%);
        }

        .sidebar-full-inner { display: flex; flex-direction: column; }

        .main-sidebar .nav-header {
          font-family: 'Plus Jakarta Sans', 'Segoe UI', sans-serif !important;
          font-size: 0.72rem !important;
          font-weight: 800 !important;
          letter-spacing: 0.9px !important;
          text-transform: uppercase !important;
          color: #0f172a !important;
          padding: 8px 14px 4px 14px !important;
          text-align: center !important;
        }

        .nav-menu-transparent-bg {
          position: relative;
          margin: 4px 6px 2px 6px;
          padding-bottom: 4px;
          background: transparent !important;
          border: none !important;
          box-shadow: none !important;
        }
        .nav-menu-transparent-bg .nav-sidebar > .nav-item > .nav-link {
          font-family: 'Plus Jakarta Sans', 'Segoe UI', sans-serif !important;
          color: #0f172a;
          font-weight: 800;
          font-size: 0.84rem;
          letter-spacing: 0.15px;
          border-radius: 9px;
          margin: 3px 6px;
          padding: 8px 8px;
          background: transparent;
          transition: all 0.2s ease;
          white-space: normal !important;
          display: flex !important;
          flex-direction: column !important;
          align-items: center !important;
          justify-content: center !important;
          text-align: center !important;
          gap: 4px !important;
        }
        .nav-menu-transparent-bg .nav-sidebar > .nav-item > .nav-link i {
          color: #0f766e;
          margin-right: 0 !important;
          margin-bottom: 1px !important;
          font-size: 0.95rem;
        }
        .nav-menu-transparent-bg .nav-sidebar > .nav-item > .nav-link > p {
          margin: 0 !important;
          line-height: 1.25 !important;
          text-align: center !important;
          width: 100%;
        }
        .nav-menu-transparent-bg .nav-sidebar > .nav-item > .nav-link > p > .right {
          display: none !important;
        }
        .sidebar-light-teal .nav-sidebar > .nav-item > .nav-link.active i {
          color: #ffffff !important;
        }

        .nav-year-filter-box {
          padding: 10px 10px 10px 10px;
          margin: 4px 8px 10px 8px;
          background: #ffffff !important;
          border: 1.5px solid #99f6e4 !important;
          border-radius: 12px !important;
          box-shadow: 0 3px 10px rgba(15, 23, 42, 0.08) !important;
          font-family: 'Plus Jakarta Sans', 'Segoe UI', sans-serif;
          overflow: visible !important;
        }
        .nav-year-filter-box label,
        .nav-year-filter-box .irs-min,
        .nav-year-filter-box .irs-max,
        .nav-year-filter-box .irs-grid-text {
          font-family: 'Plus Jakarta Sans', 'Segoe UI', sans-serif !important;
          color: #0f172a !important;
          font-weight: 800;
          font-size: 0.75rem;
        }
        .nav-year-filter-box .irs-from,
        .nav-year-filter-box .irs-to,
        .nav-year-filter-box .irs-single {
          font-family: 'Plus Jakarta Sans', 'Segoe UI', sans-serif !important;
          font-weight: 800 !important;
          font-size: 0.72rem !important;
          background-color: #0f766e !important;
          color: #ffffff !important;
          padding: 2px 5px !important;
        }
        .sidebar-country-wrap {
          display: flex;
          flex-wrap: wrap;
          gap: 4px;
          margin-top: 6px;
          padding: 6px 7px;
          background: #f0fdfa;
          border: 1px solid #ccfbf1;
          border-radius: 8px;
        }
        .sidebar-country-title {
          width: 100%;
          font-size: 0.7rem;
          font-weight: 800;
          color: #0f766e;
          margin-bottom: 2px;
        }
        .sidebar-country-chip {
          display: inline-block;
          background: #0f766e;
          color: #ffffff;
          font-size: 0.68rem;
          font-weight: 700;
          padding: 1px 6px;
          border-radius: 999px;
          line-height: 1.35;
        }

        .negara-label-hijau {
          display: inline-block;
          background: linear-gradient(135deg, #16a34a 0%, #15803d 100%);
          color: #ffffff !important;
          font-size: 0.72rem;
          font-weight: 800;
          padding: 2px 10px;
          border-radius: 999px;
          margin-bottom: 6px;
          letter-spacing: 0.2px;
          box-shadow: 0 2px 5px rgba(21, 128, 61, 0.22);
        }

        .country-analysis-card {
          background: #f8fdfc;
          border: 1px solid #cceae6;
          border-left: 5px solid #0f766e;
          border-radius: 12px;
          padding: 14px 16px;
          margin-bottom: 12px;
        }
        .country-analysis-header {
          display: flex;
          flex-wrap: wrap;
          align-items: center;
          justify-content: space-between;
          gap: 8px;
          margin-bottom: 6px;
        }
        .country-analysis-title { font-weight: 800; font-size: 1rem; color: #0f766e; margin: 0; }
        .country-analysis-stat {
          font-size: 0.78rem;
          font-weight: 700;
          background: #e6f7f4;
          color: #0f172a;
          padding: 3px 10px;
          border-radius: 999px;
          border: 1px solid #b2e5dc;
        }
        .country-analysis-desc { font-size: 0.88rem; line-height: 1.55; margin-bottom: 6px; color: #0f172a; }
        .country-analysis-conclusion {
          font-size: 0.86rem;
          line-height: 1.5;
          margin-bottom: 0;
          padding: 7px 10px;
          background: #ffffff;
          border-radius: 8px;
          border: 1px dashed #99f6e4;
          color: #0f172a;
        }

        .regresi-meta-grid {
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(150px, 1fr));
          gap: 10px;
          margin-bottom: 14px;
        }
        .regresi-meta-item {
          background: #f0fdfa;
          border: 1px solid #99f6e4;
          border-radius: 10px;
          padding: 10px 12px;
          text-align: center;
        }
        .regresi-meta-val { font-size: 1.08rem; font-weight: 800; color: #0f766e; line-height: 1.25; }
        .regresi-meta-lbl { font-size: 0.74rem; font-weight: 700; color: #334155; margin-top: 2px; }
        .regresi-note-alert {
          background: #fefce8;
          border: 1px solid #fde047;
          border-left: 4px solid #eab308;
          border-radius: 8px;
          padding: 9px 12px;
          font-size: 0.83rem;
          color: #713f12;
          margin-bottom: 12px;
        }
        .regresi-penjelasan-box {
          background: #f4fbf9;
          border: 1px solid #bfe7e1;
          border-left: 5px solid #0e7490;
          border-radius: 12px;
          padding: 15px 18px;
          margin-top: 12px;
          color: #0f172a;
        }
        .regresi-penjelasan-box ul { margin-bottom: 10px; padding-left: 18px; }
        .regresi-penjelasan-box li { margin-bottom: 5px; line-height: 1.5; }
        .regresi-kesimpulan-box {
          background: #ffffff;
          border: 1px solid #99f6e4;
          border-radius: 10px;
          padding: 11px 14px;
          line-height: 1.55;
          font-weight: 600;
          color: #0f172a;
        }

        .biz-card {
          background: #ffffff;
          border: 1px solid #cceae6;
          border-top: 4px solid #0f766e;
          border-radius: 14px;
          padding: 16px;
          margin-bottom: 16px;
          min-height: 230px;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
          box-shadow: 0 3px 10px rgba(15, 118, 110, 0.06);
        }
        .biz-card-title { font-size: 0.98rem; font-weight: 800; color: #0f766e; margin-bottom: 6px; }
        .biz-card-desc { font-size: 0.85rem; line-height: 1.5; color: #1e293b; margin-bottom: 10px; }
        .biz-card-meta {
          font-size: 0.78rem;
          line-height: 1.45;
          color: #334155;
          background: #f8fdfc;
          border: 1px solid #e2f3f0;
          border-radius: 8px;
          padding: 8px 10px;
        }
        .biz-badge {
          display: inline-block;
          background: #e6f7f4;
          color: #0f766e;
          font-size: 0.72rem;
          font-weight: 700;
          padding: 2px 8px;
          border-radius: 999px;
          margin-bottom: 6px;
          border: 1px solid #b2e5dc;
        }

        .pustaka-hero-banner {
          position: relative;
          overflow: hidden;
          background-image:
            linear-gradient(92deg, rgba(255, 255, 255, 0.94) 0%, rgba(255, 255, 255, 0.78) 58%, rgba(255, 255, 255, 0.14) 100%),
            linear-gradient(115deg, rgba(15, 118, 110, 0.55) 0%, rgba(14, 116, 144, 0.50) 52%, rgba(245, 158, 11, 0.55) 100%),
            url('https://images.unsplash.com/photo-1524995997946-a1c2e315a42f?auto=format&fit=crop&w=1400&q=85');
          background-size: cover;
          background-position: center;
          background-repeat: no-repeat;
          border: 1px solid #5eead4;
          border-left: 7px solid #0f766e;
          color: #0f172a;
          padding: 24px 28px;
          border-radius: 16px;
          margin-bottom: 20px;
          box-shadow: 0 6px 18px rgba(15, 118, 110, 0.14);
        }
        .pustaka-hero-content { position: relative; z-index: 2; max-width: 90%; }
        .pustaka-hero-badge {
          display: inline-block;
          background-color: rgba(255, 255, 255, 0.96);
          color: #0f172a;
          border: 1px solid #0f766e;
          font-size: 0.74rem;
          font-weight: 800;
          padding: 4px 12px;
          border-radius: 999px;
          margin-bottom: 10px;
          box-shadow: 0 2px 6px rgba(15, 118, 110, 0.12);
        }
        .pustaka-hero-banner h2 {
          font-weight: 800;
          margin-bottom: 8px;
          font-size: 1.48rem;
          color: #0f172a;
          line-height: 1.3;
          text-shadow: 0 1px 4px rgba(255, 255, 255, 0.92);
        }
        .pustaka-hero-banner p {
          color: #0f172a;
          font-weight: 700;
          margin-bottom: 0;
          line-height: 1.55;
          font-size: 0.92rem;
          text-shadow: 0 1px 3px rgba(255, 255, 255, 0.92);
        }

        .hero-banner {
          position: relative;
          overflow: hidden;
          background-image:
            linear-gradient(92deg, rgba(255, 255, 255, 0.93) 0%, rgba(255, 255, 255, 0.74) 56%, rgba(255, 255, 255, 0.10) 100%),
            linear-gradient(115deg, rgba(13, 148, 136, 0.55) 0%, rgba(2, 132, 199, 0.50) 52%, rgba(249, 115, 22, 0.58) 100%),
            url('https://images.unsplash.com/photo-1508009603885-50cf7c579365?auto=format&fit=crop&w=1400&q=85');
          background-size: cover;
          background-position: center;
          background-repeat: no-repeat;
          border: 1px solid #5eead4;
          border-left: 7px solid #0f766e;
          color: #0f172a;
          padding: 22px 28px;
          border-radius: 16px;
          margin-bottom: 18px;
          box-shadow: 0 6px 18px rgba(15, 118, 110, 0.14);
        }
        .hero-banner-content { position: relative; z-index: 2; max-width: 90%; }
        .hero-banner-badge {
          display: inline-block;
          background-color: rgba(255, 255, 255, 0.96);
          color: #0f172a;
          border: 1px solid #0f766e;
          font-size: 0.74rem;
          font-weight: 800;
          padding: 4px 12px;
          border-radius: 999px;
          margin-bottom: 10px;
          box-shadow: 0 2px 6px rgba(15, 118, 110, 0.12);
        }
        .hero-banner h2 {
          font-weight: 800;
          margin-bottom: 4px;
          font-size: 1.35rem;
          color: #0f172a;
          line-height: 1.35;
          text-shadow: 0 1px 4px rgba(255, 255, 255, 0.92);
        }
        .hero-banner p {
          color: #0f172a;
          font-weight: 600;
          margin-bottom: 0;
          font-size: 0.9rem;
          text-shadow: 0 1px 3px rgba(255, 255, 255, 0.92);
        }

        .sidebar-light-teal .nav-sidebar > .nav-item > .nav-link.active {
          background: linear-gradient(90deg, #06b6d4 0%, #0891b2 100%) !important;
          color: #ffffff !important;
          font-weight: 700;
          box-shadow: 0 3px 10px rgba(6, 182, 212, 0.25);
        }
        .sidebar-light-teal .nav-sidebar > .nav-item > .nav-link:hover {
          background-color: rgba(236, 254, 255, 0.78) !important;
          color: #0f172a !important;
        }
        .brand-link.bg-teal {
          background: linear-gradient(90deg, #0891b2 0%, #0f766e 100%) !important;
          color: #ffffff !important;
          padding-left: 10px !important;
          padding-right: 10px !important;
        }

        .card-header .card-title { color: #ffffff !important; font-weight: 800 !important; }

        .kpi-pastel-card {
          border-radius: 14px;
          padding: 16px 14px;
          margin-bottom: 12px;
          min-height: 124px;
          display: flex;
          flex-direction: column;
          align-items: center;
          justify-content: center;
          text-align: center;
          border: 1px solid rgba(15, 23, 42, 0.08);
          box-shadow: 0 3px 10px rgba(15, 23, 42, 0.05);
        }
        .kpi-pastel-blue { background: linear-gradient(135deg, #dceeff 0%, #cce5ff 100%); }
        .kpi-pastel-mint { background: linear-gradient(135deg, #dcfce7 0%, #c7f6d9 100%); }
        .kpi-pastel-peach { background: linear-gradient(135deg, #ffedd5 0%, #fed7aa 100%); }
        .kpi-pastel-lavender { background: linear-gradient(135deg, #f3e8ff 0%, #e9d5ff 100%); }
        .kpi-pastel-gold { background: linear-gradient(135deg, #fef9c3 0%, #fef08a 100%); }
        .kpi-pastel-value { color: #0f172a; font-size: 1.42rem; font-weight: 800; line-height: 1.25; margin-bottom: 4px; width: 100%; }
        .kpi-pastel-label { color: #0f172a; font-size: 0.88rem; font-weight: 700; line-height: 1.35; width: 100%; }
        .kpi-pastel-sub { color: #1e293b; font-size: 0.78rem; font-weight: 600; margin-top: 3px; width: 100%; }

        .card-primary:not(.card-outline) > .card-header { background-color: #0f766e !important; color: #ffffff !important; }
        .card-success:not(.card-outline) > .card-header { background-color: #0e7490 !important; color: #ffffff !important; }
        .card-warning:not(.card-outline) > .card-header { background-color: #115e59 !important; color: #ffffff !important; }
        .card-info:not(.card-outline) > .card-header    { background-color: #155e75 !important; color: #ffffff !important; }
        .card-secondary:not(.card-outline) > .card-header { background-color: #0f766e !important; color: #ffffff !important; }

        .fb-id { background: linear-gradient(180deg, #dc2626 50%, #ffffff 50%); }

        .duck-3d-stage {
          border-radius: 14px;
          padding: 14px 12px 12px 12px;
          border: 1px solid #d9ecea;
          background: radial-gradient(circle at 50% 45%, #ffffff 0%, #eef7f5 70%, #e1f1ee 100%);
          box-shadow: 0 4px 12px rgba(15, 118, 110, 0.06);
          overflow: hidden;
          text-align: center;
        }
        .duck-3d-svg { width: 100%; max-width: 440px; height: 330px; display: block; margin: 0 auto; }
        @keyframes duckBob { 0%, 100% { transform: translateY(0px); } 50% { transform: translateY(-5px); } }
        @keyframes wingHoldMove { 0%, 100% { transform: rotate(0deg); } 50% { transform: rotate(-6deg); } }
        @keyframes planeFlyBob { 0%, 100% { transform: translate(0px, 0px) rotate(-6deg); } 50% { transform: translate(4px, -6px) rotate(-10deg); } }
        @keyframes aseanOrbitSpin { 0% { transform: rotate(0deg); } 100% { transform: rotate(360deg); } }
        @keyframes aseanFlagCounterSpin { 0% { transform: rotate(0deg); } 100% { transform: rotate(-360deg); } }
        .duck-bob-group { transform-origin: 185px 215px; animation: duckBob 2.6s ease-in-out infinite; }
        .duck-wing-right { transform-origin: 215px 175px; animation: wingHoldMove 2.6s ease-in-out infinite; }
        .duck-plane-group { transform-origin: 255px 135px; animation: planeFlyBob 2.6s ease-in-out infinite; }
        .asean-orbit-ring { transform-box: fill-box; transform-origin: center; animation: aseanOrbitSpin 24s linear infinite; }
        .asean-flag-upright { transform-box: fill-box; transform-origin: center; animation: aseanFlagCounterSpin 24s linear infinite; }
        .asean-flag-label { fill: #0f172a; }

        .btn-primary, a.btn-primary, button.btn-primary {
          background-color: #0e7490 !important;
          border-color: #0e7490 !important;
          color: #ffffff !important;
          font-weight: 600;
        }

        .dataTables_wrapper .dataTables_filter input {
          border-radius: 8px !important;
          border: 1px solid #b5dfd9 !important;
          padding: 6px 12px !important;
          font-size: 0.88rem !important;
        }
        table.dataTable thead th {
          background: #effaf8 !important;
          color: #0f172a !important;
          font-weight: 700 !important;
          border-bottom: 2px solid #b5dfd9 !important;
        }
        table.dataTable td { color: #0f172a; }

        .jurnal-penulis { font-weight:700; color:#0f172a; line-height:1.35; font-size:0.85rem; }
        .jurnal-judul { font-weight:600; color:#0f172a; line-height:1.45; font-size:0.86rem; max-width:270px; word-break:break-word; }
        .jurnal-temuan { color:#0f172a; font-size:0.83rem; line-height:1.55; max-width:370px; word-break:break-word; }
        .ds-fokus { font-weight:700; color:#0f172a; font-size:0.88rem; line-height:1.4; }
        .ds-ringkasan { color:#0f172a; font-size:0.86rem; line-height:1.6; padding:2px 0; }

        /* =====================================================================
           MODE MALAM (DARK MODE)
           ===================================================================== */
        body.dark-mode,
        body.dark-mode .content-wrapper,
        body.dark-mode .right-side {
          background-color: #0f172a !important;
          color: #f8fafc !important;
        }
        body.dark-mode .main-header,
        body.dark-mode .card,
        body.dark-mode .main-footer {
          background-color: #1e293b !important;
          border-color: #334155 !important;
          color: #f8fafc !important;
        }
        body.dark-mode .card-body { background-color: #1e293b !important; color: #f8fafc !important; }

        body.dark-mode .hero-banner {
          background-image:
            linear-gradient(92deg, rgba(15, 23, 42, 0.92) 0%, rgba(15, 23, 42, 0.78) 58%, rgba(15, 23, 42, 0.25) 100%),
            linear-gradient(115deg, rgba(13, 148, 136, 0.55) 0%, rgba(2, 132, 199, 0.50) 52%, rgba(249, 115, 22, 0.52) 100%),
            url('https://images.unsplash.com/photo-1508009603885-50cf7c579365?auto=format&fit=crop&w=1400&q=85') !important;
          border-color: #2dd4bf !important;
          color: #ffffff !important;
        }
        body.dark-mode .hero-banner h2,
        body.dark-mode .hero-banner p {
          color: #ffffff !important;
          text-shadow: 0 2px 6px rgba(0, 0, 0, 0.85) !important;
        }
        body.dark-mode .hero-banner-badge {
          background-color: #0f172a !important;
          color: #5eead4 !important;
          border-color: #2dd4bf !important;
          text-shadow: none !important;
        }

        body.dark-mode .pustaka-hero-banner {
          background-image:
            linear-gradient(92deg, rgba(15, 23, 42, 0.92) 0%, rgba(15, 23, 42, 0.78) 58%, rgba(15, 23, 42, 0.25) 100%),
            linear-gradient(115deg, rgba(15, 118, 110, 0.55) 0%, rgba(14, 116, 144, 0.50) 52%, rgba(245, 158, 11, 0.52) 100%),
            url('https://images.unsplash.com/photo-1524995997946-a1c2e315a42f?auto=format&fit=crop&w=1400&q=85') !important;
          border-color: #2dd4bf !important;
          color: #ffffff !important;
        }
        body.dark-mode .pustaka-hero-banner h2,
        body.dark-mode .pustaka-hero-banner p {
          color: #ffffff !important;
          text-shadow: 0 2px 6px rgba(0, 0, 0, 0.85) !important;
        }
        body.dark-mode .pustaka-hero-badge {
          background-color: #0f172a !important;
          color: #5eead4 !important;
          border-color: #2dd4bf !important;
          text-shadow: none !important;
        }

        body.dark-mode h1, body.dark-mode h2, body.dark-mode h3, body.dark-mode h4, body.dark-mode h5,
        body.dark-mode .card-title, body.dark-mode .card-body p, body.dark-mode .card-body li,
        body.dark-mode .card-body label, body.dark-mode .control-label, body.dark-mode .main-footer {
          color: #f8fafc !important;
        }

        body.dark-mode .kpi-pastel-value,
        body.dark-mode .kpi-pastel-label,
        body.dark-mode .kpi-pastel-sub { color: #ffffff !important; }
        body.dark-mode .kpi-pastel-blue { background: linear-gradient(135deg, #1e3a8a 0%, #0284c7 100%) !important; }
        body.dark-mode .kpi-pastel-mint { background: linear-gradient(135deg, #14532d 0%, #0f766e 100%) !important; }
        body.dark-mode .kpi-pastel-peach { background: linear-gradient(135deg, #7c2d12 0%, #c2410c 100%) !important; }
        body.dark-mode .kpi-pastel-lavender { background: linear-gradient(135deg, #4c1d95 0%, #6d28d9 100%) !important; }
        body.dark-mode .kpi-pastel-gold { background: linear-gradient(135deg, #713f12 0%, #a16207 100%) !important; }

        body.dark-mode .country-analysis-card { background: #0f172a !important; border-color: #334155 !important; border-left-color: #2dd4bf !important; }
        body.dark-mode .country-analysis-title { color: #5eead4 !important; }
        body.dark-mode .country-analysis-desc,
        body.dark-mode .country-analysis-conclusion { color: #f8fafc !important; }
        body.dark-mode .country-analysis-conclusion { background: #1e293b !important; border-color: #475569 !important; }
        body.dark-mode .country-analysis-stat { background: #134e4a !important; color: #ffffff !important; border-color: #2dd4bf !important; }

        body.dark-mode .regresi-meta-item { background: #0f172a !important; border-color: #334155 !important; }
        body.dark-mode .regresi-meta-val { color: #5eead4 !important; }
        body.dark-mode .regresi-meta-lbl { color: #cbd5e1 !important; }
        body.dark-mode .regresi-note-alert { background: #422006 !important; border-color: #a16207 !important; color: #fef08a !important; }
        body.dark-mode .regresi-penjelasan-box { background: #0f172a !important; border-color: #334155 !important; border-left-color: #38bdf8 !important; color: #f8fafc !important; }
        body.dark-mode .regresi-kesimpulan-box { background: #1e293b !important; border-color: #475569 !important; color: #f8fafc !important; }

        body.dark-mode .biz-card { background: #0f172a !important; border-color: #334155 !important; border-top-color: #2dd4bf !important; }
        body.dark-mode .biz-card-title { color: #5eead4 !important; }
        body.dark-mode .biz-card-desc { color: #e2e8f0 !important; }
        body.dark-mode .biz-card-meta { background: #1e293b !important; border-color: #334155 !important; color: #f8fafc !important; }
        body.dark-mode .biz-badge { background: #134e4a !important; color: #5eead4 !important; border-color: #2dd4bf !important; }

        body.dark-mode .main-sidebar,
        body.dark-mode aside.main-sidebar,
        body.dark-mode .main-sidebar .sidebar { background: #1e293b !important; border-color: #334155 !important; }
        body.dark-mode .main-sidebar .nav-header,
        body.dark-mode .nav-menu-transparent-bg .nav-sidebar > .nav-item > .nav-link,
        body.dark-mode .nav-year-filter-box label,
        body.dark-mode .nav-year-filter-box .irs-min,
        body.dark-mode .nav-year-filter-box .irs-max,
        body.dark-mode .nav-year-filter-box .irs-grid-text,
        body.dark-mode .sidebar-country-title,
        body.dark-mode .lang-switcher-title,
        body.dark-mode .lang-option-item { color: #f8fafc !important; }
        body.dark-mode .nav-year-filter-box,
        body.dark-mode .lang-switcher-box { background: #0f172a !important; border-color: #475569 !important; }
        body.dark-mode .sidebar-country-wrap { background: #1e293b !important; border-color: #475569 !important; }

        body.dark-mode .form-control,
        body.dark-mode .selectize-input,
        body.dark-mode .selectize-dropdown,
        body.dark-mode .dataTables_wrapper .dataTables_filter input,
        body.dark-mode .dataTables_wrapper .dataTables_length select {
          background-color: #0f172a !important;
          color: #ffffff !important;
          border-color: #475569 !important;
        }
        body.dark-mode .selectize-dropdown .option { color: #ffffff !important; background-color: #0f172a !important; }
        body.dark-mode .selectize-dropdown .active { background-color: #0f766e !important; color: #ffffff !important; }
        body.dark-mode table.dataTable,
        body.dark-mode table.dataTable td,
        body.dark-mode .jurnal-penulis,
        body.dark-mode .jurnal-judul,
        body.dark-mode .jurnal-temuan,
        body.dark-mode .ds-fokus,
        body.dark-mode .ds-ringkasan { color: #f8fafc !important; }
        body.dark-mode table.dataTable thead th { background: #0f172a !important; color: #5eead4 !important; border-bottom: 2px solid #475569 !important; }
        body.dark-mode table.dataTable tbody tr { background-color: #1e293b !important; }
        body.dark-mode table.dataTable tbody tr:nth-child(even) { background-color: #172033 !important; }
        body.dark-mode .dataTables_wrapper .dataTables_length,
        body.dark-mode .dataTables_wrapper .dataTables_filter,
        body.dark-mode .dataTables_info,
        body.dark-mode .dataTables_paginate { color: #e2e8f0 !important; }
        body.dark-mode pre,
        body.dark-mode .shiny-text-output { background-color: #0f172a !important; color: #f8fafc !important; border-color: #334155 !important; }

        body.dark-mode .duck-3d-stage { background: radial-gradient(circle at 50% 45%, #1e293b 0%, #0f172a 85%) !important; border-color: #334155 !important; }
        body.dark-mode .asean-flag-label { fill: #f8fafc !important; }
      ")),
      tags$script(HTML("
        function pindahBahasaKePojokKanan() {
          var $navRight = $('.main-header .navbar-nav.ml-auto');
          var $langItem = $navRight.find('li.dropdown.header-right-cluster').first();
          if ($navRight.length && $langItem.length) {
            $navRight.append($langItem);
          }
        }
        function terapkanModeTema(val) {
          if (val === 'malam') { $('body').addClass('dark-mode'); }
          else { $('body').removeClass('dark-mode'); }
        }
        $(document).on('change', 'input[name=\"mode_tema\"]', function() { terapkanModeTema($(this).val()); });
        $(document).on('shiny:connected', function() {
          pindahBahasaKePojokKanan();
          terapkanModeTema($('input[name=\"mode_tema\"]:checked').val());
          setTimeout(pindahBahasaKePojokKanan, 150);
          setTimeout(pindahBahasaKePojokKanan, 600);
        });
        Shiny.addCustomMessageHandler('update_sidebar_lang', function(msg) {
          $('.main-sidebar .nav-header').text(msg.header);
          var map = msg.items;
          Object.keys(map).forEach(function(tab) {
            $('.main-sidebar a[data-value=\"' + tab + '\"] p').text(map[tab]);
          });
        });
      "))
    ),
    
    tabItems(
      tabItem(
        tabName = "overview",
        uiOutput("overview_hero_ui"),
        uiOutput("overview_ringkasan_atas_ui"),
        uiOutput("overview_perbandingan_negara_ui"),
        
        fluidRow(
          column(
            width = 12,
            div(
              class = "duck-3d-stage",
              style = "margin-top: 0;",
              HTML('
                <svg class="duck-3d-svg" viewBox="0 0 440 330" xmlns="http://www.w3.org/2000/svg" aria-label="Maskot Bebek Dikelilingi Bendera 11 Negara ASEAN">
                  <defs>
                    <radialGradient id="duckBodyGrad" cx="40%" cy="35%" r="65%">
                      <stop offset="0%" stop-color="#fef08a"/>
                      <stop offset="55%" stop-color="#facc15"/>
                      <stop offset="100%" stop-color="#ca8a04"/>
                    </radialGradient>
                    <radialGradient id="duckHeadGrad" cx="38%" cy="32%" r="68%">
                      <stop offset="0%" stop-color="#fef9c3"/>
                      <stop offset="55%" stop-color="#facc15"/>
                      <stop offset="100%" stop-color="#eab308"/>
                    </radialGradient>
                    <linearGradient id="beakGrad" x1="0%" y1="0%" x2="100%" y2="100%">
                      <stop offset="0%" stop-color="#fb923c"/>
                      <stop offset="100%" stop-color="#ea580c"/>
                    </linearGradient>
                    <linearGradient id="planeBodyGrad" x1="0%" y1="0%" x2="100%" y2="100%">
                      <stop offset="0%" stop-color="#ffffff"/>
                      <stop offset="100%" stop-color="#bae6fd"/>
                    </linearGradient>
                  </defs>

                  <circle cx="220" cy="165" r="134" fill="none" stroke="#14b8a6" stroke-width="1.6" stroke-dasharray="5,5" opacity="0.55"/>
                  <ellipse cx="185" cy="242" rx="46" ry="7" fill="#64748b" opacity="0.22"/>

                  <g class="duck-bob-group">
                    <ellipse cx="166" cy="234" rx="13" ry="6" fill="url(#beakGrad)"/>
                    <ellipse cx="202" cy="234" rx="13" ry="6" fill="url(#beakGrad)"/>
                    <ellipse cx="184" cy="192" rx="38" ry="36" fill="url(#duckBodyGrad)" stroke="#eab308" stroke-width="1.4"/>
                    <ellipse cx="184" cy="200" rx="23" ry="21" fill="#fef9c3" opacity="0.55"/>
                    <ellipse cx="145" cy="187" rx="11" ry="20" transform="rotate(18 145 187)" fill="#facc15" stroke="#ca8a04" stroke-width="1.1"/>
                    <circle cx="184" cy="140" r="29" fill="url(#duckHeadGrad)" stroke="#eab308" stroke-width="1.4"/>
                    <path d="M179 112 Q184 100 191 109 Q187 114 179 112 Z" fill="#facc15"/>
                    <circle cx="172" cy="134" r="4.5" fill="#0f172a"/>
                    <circle cx="170.8" cy="132.5" r="1.6" fill="#ffffff"/>
                    <circle cx="196" cy="134" r="4.5" fill="#0f172a"/>
                    <circle cx="194.8" cy="132.5" r="1.6" fill="#ffffff"/>
                    <ellipse cx="163" cy="143" rx="5" ry="3" fill="#fb7185" opacity="0.55"/>
                    <ellipse cx="205" cy="143" rx="5" ry="3" fill="#fb7185" opacity="0.55"/>
                    <ellipse cx="184" cy="147" rx="12.5" ry="6.5" fill="url(#beakGrad)" stroke="#c2410c" stroke-width="0.9"/>
                    <path d="M176 147 Q184 151 192 147" fill="none" stroke="#9a3412" stroke-width="1.2" stroke-linecap="round"/>
                    <g class="duck-wing-right">
                      <ellipse cx="220" cy="174" rx="18" ry="10" transform="rotate(-32 220 174)" fill="#facc15" stroke="#ca8a04" stroke-width="1.1"/>
                    </g>
                    <g class="duck-plane-group">
                      <g transform="translate(245, 140)">
                        <path d="M-19 -4 L13 -4 Q24 0 13 4 L-19 4 L-14 0 Z" fill="url(#planeBodyGrad)" stroke="#0284c7" stroke-width="1.2"/>
                        <polygon points="-3,-4 -11,-18 -2,-18 8,-4" fill="#0ea5e9" stroke="#0369a1" stroke-width="1"/>
                        <polygon points="-3,4 -11,16 -2,16 8,4" fill="#38bdf8" stroke="#0369a1" stroke-width="1"/>
                        <polygon points="-17,-3 -22,-11 -16,-11 -11,-3" fill="#f59e0b" stroke="#b45309" stroke-width="0.9"/>
                        <ellipse cx="10" cy="0" rx="4" ry="2" fill="#0369a1" opacity="0.75"/>
                      </g>
                    </g>
                  </g>

                  <g class="asean-orbit-ring">
                    <g transform="translate(354, 165)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#ffffff" stroke="#334155" stroke-width="0.9"/>
                        <rect x="-13.5" y="-9.5" width="27" height="9.5" rx="1.5" fill="#dc2626"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">IDN</text>
                      </g>
                    </g>
                    <g transform="translate(332.7, 237.5)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#dc2626" stroke="#334155" stroke-width="0.9"/>
                        <rect x="-13.5" y="-7.2" width="27" height="2.8" fill="#ffffff"/>
                        <rect x="-13.5" y="-1.6" width="27" height="2.8" fill="#ffffff"/>
                        <rect x="-13.5" y="4" width="27" height="2.8" fill="#ffffff"/>
                        <rect x="-13.5" y="-9.5" width="14" height="11" fill="#1e3a8a"/>
                        <circle cx="-6.5" cy="-4" r="3.2" fill="#facc15"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">MYS</text>
                      </g>
                    </g>
                    <g transform="translate(275.6, 286.9)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#dc2626" stroke="#334155" stroke-width="0.9"/>
                        <rect x="-13.5" y="-6.2" width="27" height="12.4" fill="#ffffff"/>
                        <rect x="-13.5" y="-3.6" width="27" height="7.2" fill="#1e3a8a"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">THA</text>
                      </g>
                    </g>
                    <g transform="translate(200.9, 297.7)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#ffffff" stroke="#334155" stroke-width="0.9"/>
                        <rect x="-13.5" y="-9.5" width="27" height="9.5" rx="1.5" fill="#dc2626"/>
                        <circle cx="-6" cy="-4.8" r="3.2" fill="#ffffff"/>
                        <circle cx="-4.5" cy="-4.8" r="2.7" fill="#dc2626"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">SGP</text>
                      </g>
                    </g>
                    <g transform="translate(132.3, 266.2)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#dc2626" stroke="#334155" stroke-width="0.9"/>
                        <polygon points="0,-5.5 1.7,-1.5 6,-1.5 2.5,1.2 3.8,5.2 0,2.8 -3.8,5.2 -2.5,1.2 -6,-1.5 -1.7,-1.5" fill="#facc15"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">VNM</text>
                      </g>
                    </g>
                    <g transform="translate(91.5, 202.7)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#1d4ed8" stroke="#334155" stroke-width="0.9"/>
                        <rect x="-13.5" y="0" width="27" height="9.5" fill="#dc2626"/>
                        <polygon points="-13.5,-9.5 1,-0.2 -13.5,9.5" fill="#ffffff"/>
                        <circle cx="-8.5" cy="-0.2" r="2.5" fill="#facc15"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">PHL</text>
                      </g>
                    </g>
                    <g transform="translate(91.5, 127.3)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#dc2626" stroke="#334155" stroke-width="0.9"/>
                        <rect x="-13.5" y="-9.5" width="27" height="4.5" fill="#1e3a8a"/>
                        <rect x="-13.5" y="5" width="27" height="4.5" fill="#1e3a8a"/>
                        <rect x="-5.5" y="-3" width="11" height="6" fill="#ffffff"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">KHM</text>
                      </g>
                    </g>
                    <g transform="translate(132.3, 63.8)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#dc2626" stroke="#334155" stroke-width="0.9"/>
                        <rect x="-13.5" y="-4.8" width="27" height="9.6" fill="#1e3a8a"/>
                        <circle cx="0" cy="0" r="3.4" fill="#ffffff"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">LAO</text>
                      </g>
                    </g>
                    <g transform="translate(200.9, 32.3)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#facc15" stroke="#334155" stroke-width="0.9"/>
                        <rect x="-13.5" y="-3.2" width="27" height="6.4" fill="#16a34a"/>
                        <rect x="-13.5" y="3.2" width="27" height="6.3" fill="#dc2626"/>
                        <polygon points="0,-5 1.5,-1.3 5.5,-1.3 2.3,1.1 3.5,4.8 0,2.5 -3.5,4.8 -2.3,1.1 -5.5,-1.3 -1.5,-1.3" fill="#ffffff"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">MMR</text>
                      </g>
                    </g>
                    <g transform="translate(275.6, 43.1)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#facc15" stroke="#334155" stroke-width="0.9"/>
                        <polygon points="-13.5,-9.5 13.5,4.5 13.5,9.5 -13.5,-4.5" fill="#ffffff"/>
                        <polygon points="-13.5,-4.5 13.5,9.5 13.5,9.5 -13.5,0.5" fill="#0f172a"/>
                        <circle cx="0" cy="0" r="3" fill="#dc2626"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">BRN</text>
                      </g>
                    </g>
                    <g transform="translate(332.7, 92.5)">
                      <g class="asean-flag-upright">
                        <rect x="-14" y="-10" width="28" height="20" rx="2" fill="#dc2626" stroke="#334155" stroke-width="0.9"/>
                        <polygon points="-13.5,-9.5 6,-0.2 -13.5,9.5" fill="#facc15"/>
                        <polygon points="-13.5,-9.5 1.5,-0.2 -13.5,9.5" fill="#0f172a"/>
                        <polygon points="-8.5,-2.5 -7.5,-0.3 -5.3,-0.3 -7.1,1 -6.4,3.2 -8.5,1.8 -10.6,3.2 -9.9,1 -11.7,-0.3 -9.5,-0.3" fill="#ffffff"/>
                        <text x="0" y="18" text-anchor="middle" font-size="8" font-weight="800" class="asean-flag-label">TLS</text>
                      </g>
                    </g>
                  </g>
                </svg>
              ')
            )
          )
        )
      ),
      
      tabItem(
        tabName = "dataset",
        fluidRow(
          box(
            title = uiOutput("dataset_box_title_ui", inline = TRUE),
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            fluidRow(
              column(
                width = 6,
                selectInput(
                  "filter_negara",
                  "Pilih Negara:",
                  choices = c(
                    "Semua Negara (Sesuai Slider)" = "ALL",
                    "Indonesia" = "IDN", "Malaysia" = "MYS",
                    "Thailand" = "THA", "Singapura" = "SGP", "Vietnam" = "VNM",
                    "Filipina" = "PHL", "Kamboja" = "KHM", "Laos" = "LAO",
                    "Myanmar" = "MMR", "Brunei Darussalam" = "BRN", "Timor-Leste" = "TLS"
                  ),
                  selected = "ALL"
                )
              ),
              column(
                width = 6,
                uiOutput("unduh_csv_btn_ui")
              )
            ),
            hr(),
            DTOutput("tabel_panel_asean"),
            hr(),
            h4(icon("file-alt"), " ", uiOutput("dataset_negara_heading_ui", inline = TRUE), style = "font-weight: 800; color: #0f766e; margin-top: 8px; margin-bottom: 12px;"),
            uiOutput("penjelasan_kesimpulan_negara_ui")
          )
        )
      ),
      
      tabItem(
        tabName = "visualisasi",
        fluidRow(
          box(
            title = uiOutput("vis_title_settings_ui", inline = TRUE),
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            fluidRow(
              column(
                width = 4,
                selectInput(
                  "var_vis",
                  "Pilih Variabel Utama:",
                  choices = c(
                    "Jumlah Turis Asing (Juta Orang)" = "arrivals_million",
                    "Log Kunjungan Wisatawan (log_arrivals)" = "log_arrivals",
                    "Ekonomi / PDB per Kapita (USD)" = "gdp_per_capita",
                    "Nilai Tukar / Kurs per 1 USD" = "exchange_rate",
                    "Inflasi (%)" = "inflation",
                    "Skor Fasilitas & Infrastruktur (0–100)" = "facility_score"
                  ),
                  selected = "arrivals_million"
                )
              ),
              column(
                width = 4,
                selectInput(
                  "negara_fokus",
                  "Sorotan Negara:",
                  choices = c(
                    "Indonesia" = "IDN", "Malaysia" = "MYS",
                    "Thailand" = "THA", "Singapura" = "SGP", "Vietnam" = "VNM",
                    "Filipina" = "PHL", "Kamboja" = "KHM", "Laos" = "LAO",
                    "Myanmar" = "MMR", "Brunei Darussalam" = "BRN", "Timor-Leste" = "TLS"
                  ),
                  selected = "IDN"
                )
              ),
              column(
                width = 4,
                uiOutput("tahun_rank_ui")
              )
            )
          )
        ),
        fluidRow(
          box(
            title = uiOutput("vis_title_trend_ui", inline = TRUE),
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotOutput("plot_tren_asean", height = "380px")
          ),
          box(
            title = uiOutput("vis_title_rank_ui", inline = TRUE),
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotOutput("plot_peringkat_tahun", height = "380px")
          )
        ),
        fluidRow(
          box(
            title = uiOutput("vis_title_scatter_ui", inline = TRUE),
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            plotOutput("plot_scatter_air", height = "370px")
          )
        )
      ),
      
      tabItem(
        tabName = "regresi",
        fluidRow(
          box(
            title = uiOutput("reg_title_spec_ui", inline = TRUE),
            status = "primary",
            solidHeader = TRUE,
            width = 4,
            selectInput(
              "model_panel",
              "Pilih Spesifikasi Panel:",
              choices = c(
                "Fixed Effects (Within)" = "within",
                "Random Effects (GLS)" = "random",
                "Pooled OLS" = "pooling"
              ),
              selected = "within"
            ),
            checkboxGroupInput(
              "prediktor_panel",
              "Pilih Variabel Independen:",
              choices = c(
                "Log PDB per Kapita (log_gdp_per_capita)" = "log_gdp_per_capita",
                "Log Nilai Tukar (log_exchange_rate)" = "log_exchange_rate",
                "Inflasi (inflation)" = "inflation",
                "Skor Fasilitas (facility_score)" = "facility_score",
                "Dummy COVID-19 (dummy_covid)" = "dummy_covid"
              ),
              selected = c("log_gdp_per_capita", "log_exchange_rate", "inflation", "facility_score", "dummy_covid")
            )
          ),
          box(
            title = uiOutput("reg_title_result_ui", inline = TRUE),
            status = "success",
            solidHeader = TRUE,
            width = 8,
            uiOutput("regresi_meta_ui"),
            verbatimTextOutput("ringkasan_regresi"),
            hr(),
            h5(uiOutput("reg_title_coef_ui", inline = TRUE), style = "font-weight: 800;"),
            DTOutput("tabel_koefisien"),
            hr(),
            h5(icon("lightbulb"), " ", uiOutput("reg_title_interp_ui", inline = TRUE), style = "font-weight: 800; color: #0e7490;"),
            uiOutput("penjelasan_kesimpulan_regresi_ui")
          )
        )
      ),
      
      tabItem(
        tabName = "literatur",
        fluidRow(column(width = 12, uiOutput("pustaka_hero_ui"))),
        fluidRow(
          box(
            title = uiOutput("literatur_box1_title_ui", inline = TRUE),
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("tabel_40_jurnal")
          )
        ),
        fluidRow(
          box(
            title = uiOutput("literatur_box2_title_ui", inline = TRUE),
            status = "info",
            solidHeader = TRUE,
            width = 12,
            DTOutput("tabel_determinan_strategi")
          )
        )
      ),
      
      tabItem(
        tabName = "peluang_bisnis",
        fluidRow(column(width = 12, uiOutput("peluang_hero_ui"))),
        uiOutput("peluang_bisnis_cards_ui")
      )
    )
  ),
  
  footer = dashboardFooter(
    left = uiOutput("footer_left_ui", inline = TRUE),
    right = "Built with R & bs4Dash"
  )
)

# ==============================================================================
# 3. SERVER
# ==============================================================================
server <- function(input, output, session) {
  
  lang <- reactive({
    if (is.null(input$bahasa_ui)) "id" else input$bahasa_ui
  })
  
  output$lbl_bahasa_ui <- renderUI({
    if (lang() == "en") "Language:" else "Bahasa:"
  })
  
  output$footer_left_ui <- renderUI({
    if (lang() == "en") {
      "FACTORS INFLUENCING INTERNATIONAL TOURIST ARRIVALS IN ASEAN COUNTRIES (2014–2023)"
    } else {
      "FAKTOR-FAKTOR YANG MEMENGARUHI KUNJUNGAN TURIS MANCANEGARA DI NEGARA ASEAN (2014–2023)"
    }
  })
  
  # Sinkronkan seluruh label input, mode, & menu sidebar saat bahasa diubah
  observeEvent(input$bahasa_ui, {
    is_en <- identical(input$bahasa_ui, "en")
    
    # 1. Update label Mode Pagi / Malam
    updateRadioButtons(
      session, "mode_tema",
      choiceNames = if (is_en) {
        list(
          HTML('<span class="lang-option-item">☀️ Day</span>'),
          HTML('<span class="lang-option-item">🌙 Night</span>')
        )
      } else {
        list(
          HTML('<span class="lang-option-item">☀️ Pagi</span>'),
          HTML('<span class="lang-option-item">🌙 Malam</span>')
        )
      },
      choiceValues = c("pagi", "malam"),
      selected = isolate(input$mode_tema),
      inline = TRUE
    )
    
    # 2. Update teks Sidebar Menu tanpa mengganggu tab aktif
    session$sendCustomMessage("update_sidebar_lang", list(
      header = if (is_en) "MAIN MENU / NAVIGATION" else "MENU UTAMA / NAVIGASI",
      items = if (is_en) {
        list(
          overview       = "Overview",
          dataset        = "Dataset & Variables",
          visualisasi    = "Data Visualization",
          regresi        = "Regression Analysis",
          literatur      = "Literature (40 Journals)",
          peluang_bisnis = "Business Opportunities"
        )
      } else {
        list(
          overview       = "Ringkasan",
          dataset        = "Dataset & Variabel",
          visualisasi    = "Visualisasi Data",
          regresi        = "Analisis Regresi",
          literatur      = "Pustaka (40 Jurnal)",
          peluang_bisnis = "Peluang Bisnis"
        )
      }
    ))
    
    # 3. Pilihan negara lokal (ID / EN) dengan value tetap kode ISO 3 huruf
    negara_choices_fokus <- if (is_en) {
      c(
        "Indonesia" = "IDN", "Malaysia" = "MYS", "Thailand" = "THA",
        "Singapore" = "SGP", "Vietnam" = "VNM", "Philippines" = "PHL",
        "Cambodia" = "KHM", "Laos" = "LAO", "Myanmar" = "MMR",
        "Brunei Darussalam" = "BRN", "Timor-Leste" = "TLS"
      )
    } else {
      c(
        "Indonesia" = "IDN", "Malaysia" = "MYS", "Thailand" = "THA",
        "Singapura" = "SGP", "Vietnam" = "VNM", "Filipina" = "PHL",
        "Kamboja" = "KHM", "Laos" = "LAO", "Myanmar" = "MMR",
        "Brunei Darussalam" = "BRN", "Timor-Leste" = "TLS"
      )
    }
    
    filter_choices <- c(
      if (is_en) c("All Countries (Per Slider)" = "ALL") else c("Semua Negara (Sesuai Slider)" = "ALL"),
      negara_choices_fokus
    )
    updateSelectInput(
      session, "filter_negara",
      label = if (is_en) "Select Country:" else "Pilih Negara:",
      choices = filter_choices,
      selected = isolate(input$filter_negara)
    )
    
    # 4. Update dropdown Visualisasi
    vis_choices <- if (is_en) {
      c(
        "Foreign Tourist Arrivals (Million)" = "arrivals_million",
        "Log Tourist Arrivals (log_arrivals)" = "log_arrivals",
        "Economy / GDP per Capita (USD)" = "gdp_per_capita",
        "Exchange Rate per 1 USD" = "exchange_rate",
        "Inflation (%)" = "inflation",
        "Facility & Infrastructure Score (0–100)" = "facility_score"
      )
    } else {
      c(
        "Jumlah Turis Asing (Juta Orang)" = "arrivals_million",
        "Log Kunjungan Wisatawan (log_arrivals)" = "log_arrivals",
        "Ekonomi / PDB per Kapita (USD)" = "gdp_per_capita",
        "Nilai Tukar / Kurs per 1 USD" = "exchange_rate",
        "Inflasi (%)" = "inflation",
        "Skor Fasilitas & Infrastruktur (0–100)" = "facility_score"
      )
    }
    updateSelectInput(
      session, "var_vis",
      label = if (is_en) "Select Main Variable:" else "Pilih Variabel Utama:",
      choices = vis_choices,
      selected = isolate(input$var_vis)
    )
    updateSelectInput(
      session, "negara_fokus",
      label = if (is_en) "Highlight Country:" else "Sorotan Negara:",
      choices = negara_choices_fokus,
      selected = isolate(input$negara_fokus)
    )
    
    # 5. Update input Regresi
    updateSelectInput(
      session, "model_panel",
      label = if (is_en) "Select Panel Specification:" else "Pilih Spesifikasi Panel:",
      choices = c(
        "Fixed Effects (Within)" = "within",
        "Random Effects (GLS)" = "random",
        "Pooled OLS" = "pooling"
      ),
      selected = isolate(input$model_panel)
    )
    pred_choices <- if (is_en) {
      c(
        "Log GDP per Capita (log_gdp_per_capita)" = "log_gdp_per_capita",
        "Log Exchange Rate (log_exchange_rate)" = "log_exchange_rate",
        "Inflation (inflation)" = "inflation",
        "Facility Score (facility_score)" = "facility_score",
        "COVID-19 Dummy (dummy_covid)" = "dummy_covid"
      )
    } else {
      c(
        "Log PDB per Kapita (log_gdp_per_capita)" = "log_gdp_per_capita",
        "Log Nilai Tukar (log_exchange_rate)" = "log_exchange_rate",
        "Inflasi (inflation)" = "inflation",
        "Skor Fasilitas (facility_score)" = "facility_score",
        "Dummy COVID-19 (dummy_covid)" = "dummy_covid"
      )
    }
    updateCheckboxGroupInput(
      session, "prediktor_panel",
      label = if (is_en) "Select Independent Variables:" else "Pilih Variabel Independen:",
      choices = pred_choices,
      selected = isolate(input$prediktor_panel)
    )
  }, ignoreInit = TRUE)
  
  dataset_mentah <- reactive({
    DATA_PANEL_GLOBAL
  })
  
  daftar_negara_asean <- reactive({
    df <- dataset_mentah()
    neg <- unique(df$country_name)
    if (length(neg) < 11) {
      neg <- c(neg, setdiff(DAFTAR_11_NEGARA, neg))
    }
    neg
  })
  
  output$nav_rentang_tahun_ui <- renderUI({
    df <- dataset_mentah()
    if (is.null(df) || !"year" %in% names(df)) return(NULL)
    yr_min <- min(df$year, na.rm = TRUE)
    yr_max <- max(df$year, na.rm = TRUE)
    val_yr <- if (!is.null(input$pilih_tahun) && length(input$pilih_tahun) == 2) {
      input$pilih_tahun
    } else {
      c(yr_min, yr_max)
    }
    lbl <- if (lang() == "en") "Year Range:" else "Rentang Tahun:"
    sliderInput(
      inputId = "pilih_tahun",
      label = tags$span(icon("calendar-alt"), " ", lbl),
      min = yr_min,
      max = yr_max,
      value = val_yr,
      step = 1,
      sep = ""
    )
  })
  
  output$nav_rentang_negara_ui <- renderUI({
    neg_list <- daftar_negara_asean()
    if (length(neg_list) == 0) return(NULL)
    lbl <- if (lang() == "en") "ASEAN Country Range (11):" else "Rentang Negara ASEAN (11):"
    
    sel_awal <- if (!is.null(input$pilih_negara_rentang) && length(input$pilih_negara_rentang) == 2 &&
                    all(input$pilih_negara_rentang %in% neg_list)) {
      input$pilih_negara_rentang
    } else {
      c(neg_list[1], neg_list[length(neg_list)])
    }
    
    tagList(
      sliderTextInput(
        inputId = "pilih_negara_rentang",
        label = tags$span(icon("map-marked-alt"), " ", lbl),
        choices = neg_list,
        selected = sel_awal,
        grid = FALSE,
        force_edges = TRUE,
        width = "100%"
      ),
      uiOutput("sidebar_negara_aktif_ui")
    )
  })
  
  negara_terpilih_vec <- reactive({
    neg_list <- daftar_negara_asean()
    if (length(neg_list) == 0) return(character(0))
    if (!is.null(input$pilih_negara_rentang) && length(input$pilih_negara_rentang) == 2 &&
        all(input$pilih_negara_rentang %in% neg_list)) {
      i1 <- match(input$pilih_negara_rentang[1], neg_list)
      i2 <- match(input$pilih_negara_rentang[2], neg_list)
      neg_list[min(i1, i2):max(i1, i2)]
    } else {
      neg_list
    }
  })
  
  output$sidebar_negara_aktif_ui <- renderUI({
    neg_aktif <- negara_terpilih_vec()
    is_en <- lang() == "en"
    neg_label <- nama_negara_tampil(neg_aktif, lang())
    div(
      class = "sidebar-country-wrap",
      div(
        class = "sidebar-country-title",
        if (is_en) paste0("Selected (", length(neg_aktif), "/11):") else paste0("Negara Aktif (", length(neg_aktif), "/11):")
      ),
      lapply(neg_label, function(n) span(class = "sidebar-country-chip", n))
    )
  })
  
  data_terfilter <- reactive({
    df <- dataset_mentah()
    if (is.null(df) || nrow(df) == 0) return(data.frame())
    if (!is.null(input$pilih_tahun) && length(input$pilih_tahun) == 2 && "year" %in% names(df)) {
      df <- df %>% filter(year >= input$pilih_tahun[1], year <= input$pilih_tahun[2])
    }
    neg_aktif <- negara_terpilih_vec()
    if (length(neg_aktif) > 0) {
      df <- df %>% filter(country_name %in% neg_aktif)
    }
    df %>% mutate(country_display = nama_negara_tampil(country_name, lang()))
  })
  
  data_analisis_pengunjung <- reactive({
    df <- data_terfilter() %>%
      select(country_display, country_code, year, arrivals_million, gdp_per_capita, exchange_rate, inflation, facility_score)
    if (!is.null(input$filter_negara) && input$filter_negara != "ALL") {
      df <- subset(df, country_code == input$filter_negara)
    }
    df
  })
  
  output$overview_hero_ui <- renderUI({
    if (lang() == "en") {
      div(
        class = "hero-banner",
        div(
          class = "hero-banner-content",
          span(class = "hero-banner-badge", icon("globe-asia"), " EXECUTIVE SUMMARY • 11 ASEAN COUNTRIES PANEL DATA (2014–2023)"),
          h2("FACTORS INFLUENCING INTERNATIONAL TOURIST ARRIVALS IN ASEAN COUNTRIES (2014–2023)")
        )
      )
    } else {
      div(
        class = "hero-banner",
        div(
          class = "hero-banner-content",
          span(class = "hero-banner-badge", icon("globe-asia"), " RINGKASAN EKSEKUTIF • DATA PANEL 11 NEGARA ASEAN (2014–2023)"),
          h2("FAKTOR-FAKTOR YANG MEMENGARUHI KUNJUNGAN TURIS MANCANEGARA DI NEGARA ASEAN (2014–2023)")
        )
      )
    }
  })
  
  output$overview_ringkasan_atas_ui <- renderUI({
    df <- data_terfilter()
    if (is.null(df) || nrow(df) == 0) return(NULL)
    is_en <- lang() == "en"
    
    n_neg <- length(unique(df$country_display))
    thn_vals <- sort(unique(df$year))
    label_thn <- if (length(thn_vals) == 1) as.character(thn_vals[1]) else paste0(min(thn_vals), "–", max(thn_vals))
    label_neg <- if (n_neg == 1) unique(df$country_display)[1] else paste0(n_neg, if (is_en) " Countries" else " Negara")
    
    ringkas_thn <- df %>%
      group_by(year) %>%
      summarise(
        turis_thn = sum(arrivals_million, na.rm = TRUE),
        f1_thn = mean(gdp_per_capita, na.rm = TRUE),
        f2_thn = mean(exchange_rate, na.rm = TRUE),
        f3_thn = mean(inflation, na.rm = TRUE),
        f4_thn = mean(facility_score, na.rm = TRUE),
        f5_thn = mean(dummy_covid, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(year)
    
    val_turis <- paste0(format(round(mean(ringkas_thn$turis_thn, na.rm = TRUE), 2), big.mark = ",", decimal.mark = ".", nsmall = 2), if (is_en) " Million" else " Juta Orang")
    val_x1 <- paste0("$", format(round(mean(ringkas_thn$f1_thn, na.rm = TRUE), 2), big.mark = ",", decimal.mark = ".", nsmall = 2))
    val_x2 <- format(round(mean(ringkas_thn$f2_thn, na.rm = TRUE), 2), big.mark = ",", decimal.mark = ".", nsmall = 2)
    val_x3 <- paste0(format(round(mean(ringkas_thn$f3_thn, na.rm = TRUE), 2), decimal.mark = ".", nsmall = 2), "%")
    val_x4 <- paste0(format(round(mean(ringkas_thn$f4_thn, na.rm = TRUE), 2), decimal.mark = ".", nsmall = 2), " / 100")
    val_x5 <- format(round(mean(ringkas_thn$f5_thn, na.rm = TRUE), 2), decimal.mark = ".", nsmall = 2)
    
    sub_ket <- paste0(label_neg, " • ", label_thn)
    
    box(
      title = if (is_en) {
        paste0("DATA OVERVIEW (", label_neg, " • ", label_thn, ")")
      } else {
        paste0("RINGKASAN DATA (", label_neg, " • ", label_thn, ")")
      },
      status = "primary",
      solidHeader = TRUE,
      width = 12,
      fluidRow(
        column(
          width = 4,
          div(
            class = "kpi-pastel-card kpi-pastel-gold",
            div(class = "kpi-pastel-value", val_turis),
            div(class = "kpi-pastel-label", if (is_en) "Foreign Tourist Arrivals" else "Jumlah Turis Asing"),
            div(class = "kpi-pastel-sub", sub_ket)
          )
        ),
        column(
          width = 4,
          div(
            class = "kpi-pastel-card kpi-pastel-blue",
            div(class = "kpi-pastel-value", val_x1),
            div(class = "kpi-pastel-label", if (is_en) "Economy & Purchasing Power" else "Ekonomi & Daya Beli"),
            div(class = "kpi-pastel-sub", sub_ket)
          )
        ),
        column(
          width = 4,
          div(
            class = "kpi-pastel-card kpi-pastel-peach",
            div(class = "kpi-pastel-value", val_x2),
            div(class = "kpi-pastel-label", if (is_en) "Exchange Rate per 1 USD" else "Nilai Tukar per 1 USD"),
            div(class = "kpi-pastel-sub", sub_ket)
          )
        )
      ),
      fluidRow(
        column(
          width = 4,
          div(
            class = "kpi-pastel-card kpi-pastel-mint",
            div(class = "kpi-pastel-value", val_x3),
            div(class = "kpi-pastel-label", if (is_en) "Inflation Rate (%)" else "Kenaikan Harga / Inflasi (%)"),
            div(class = "kpi-pastel-sub", sub_ket)
          )
        ),
        column(
          width = 4,
          div(
            class = "kpi-pastel-card kpi-pastel-lavender",
            div(class = "kpi-pastel-value", val_x4),
            div(class = "kpi-pastel-label", if (is_en) "Tourism Facility Score (0–100)" else "Skor Fasilitas Wisata (0–100)"),
            div(class = "kpi-pastel-sub", sub_ket)
          )
        ),
        column(
          width = 4,
          div(
            class = "kpi-pastel-card kpi-pastel-blue",
            div(class = "kpi-pastel-value", val_x5),
            div(class = "kpi-pastel-label", if (is_en) "Pandemic Period" else "Masa Pandemi"),
            div(class = "kpi-pastel-sub", sub_ket)
          )
        )
      )
    )
  })
  
  output$overview_perbandingan_negara_ui <- renderUI({
    df <- data_terfilter()
    if (is.null(df) || nrow(df) == 0) return(NULL)
    is_en <- lang() == "en"
    
    thn_vals <- sort(unique(df$year))
    label_thn <- if (length(thn_vals) == 1) as.character(thn_vals[1]) else paste0(min(thn_vals), "–", max(thn_vals))
    
    ringkas_neg <- df %>%
      group_by(country_display) %>%
      summarise(
        jml_data = sum(!is.na(arrivals_million)),
        rata_turis = mean(arrivals_million, na.rm = TRUE),
        terendah_pandemi = {
          sub_p <- arrivals_million[year %in% c(2020, 2021)]
          if (length(sub_p) == 0 || all(is.na(sub_p))) min(arrivals_million, na.rm = TRUE) else min(sub_p, na.rm = TRUE)
        },
        tertinggi_puncak = max(arrivals_million, na.rm = TRUE),
        rata_ekonomi = mean(gdp_per_capita, na.rm = TRUE),
        rata_inflasi = mean(inflation, na.rm = TRUE),
        rata_fasilitas = mean(facility_score, na.rm = TRUE),
        .groups = "drop"
      )
    
    fmt_num <- function(x, prefix = "", suffix = "", dec = 2) {
      paste0(prefix, format(round(x, dec), big.mark = ",", decimal.mark = ".", nsmall = dec), suffix)
    }
    
    warna_kartu <- c(
      "kpi-pastel-gold", "kpi-pastel-blue", "kpi-pastel-peach",
      "kpi-pastel-mint", "kpi-pastel-lavender"
    )
    
    kartu_negara <- lapply(seq_len(nrow(ringkas_neg)), function(i) {
      r <- ringkas_neg[i, ]
      kls <- warna_kartu[((i - 1) %% length(warna_kartu)) + 1]
      
      turis_str <- paste0(fmt_num(r$rata_turis, dec = 2), if (is_en) "M" else " Jt")
      puncak_str <- fmt_num(r$tertinggi_puncak, dec = 2)
      pandemi_str <- fmt_num(r$terendah_pandemi, dec = 2)
      eko_str <- fmt_num(r$rata_ekonomi, prefix = "$", dec = 0)
      inf_str <- fmt_num(r$rata_inflasi, suffix = "%", dec = 2)
      fas_str <- fmt_num(r$rata_fasilitas, dec = 1)
      
      detail_baris_1 <- if (is_en) {
        paste0("Peak: ", puncak_str, " • Pandemic Min: ", pandemi_str)
      } else {
        paste0("Puncak: ", puncak_str, " • Pandemi Min: ", pandemi_str)
      }
      
      detail_baris_2 <- if (is_en) {
        paste0("GDP: ", eko_str, " • Inf: ", inf_str, " • Fac: ", fas_str, " (", r$jml_data, "y)")
      } else {
        paste0("Eko: ", eko_str, " • Inf: ", inf_str, " • Fas: ", fas_str, " (", r$jml_data, " thn)")
      }
      
      column(
        width = 4,
        div(
          class = paste("kpi-pastel-card", kls),
          span(class = "negara-label-hijau", label_thn),
          div(class = "kpi-pastel-label", style = "font-size: 0.98rem; font-weight: 800; margin-bottom: 3px;", r$country_display),
          div(class = "kpi-pastel-value", turis_str),
          div(class = "kpi-pastel-sub", detail_baris_1),
          div(class = "kpi-pastel-sub", detail_baris_2)
        )
      )
    })
    
    baris_grid <- lapply(seq(1, length(kartu_negara), by = 3), function(idx_awal) {
      idx_akhir <- min(idx_awal + 2, length(kartu_negara))
      do.call(fluidRow, kartu_negara[idx_awal:idx_akhir])
    })
    
    box(
      title = if (is_en) {
        paste0("CROSS-COUNTRY COMPARISON (", length(unique(df$country_display)), " Countries • ", label_thn, ")")
      } else {
        paste0("PERBANDINGAN ANTARNEGARA ASEAN (", length(unique(df$country_display)), " Negara • ", label_thn, ")")
      },
      status = "info",
      solidHeader = TRUE,
      width = 12,
      do.call(tagList, baris_grid)
    )
  })
  
  # ============================================================================
  # DATASET & VARIABEL (BILINGUAL PENUH ID / EN)
  # ============================================================================
  output$dataset_box_title_ui <- renderUI({
    if (lang() == "en") "Visitor Development Analysis Data" else "Data Analisis Perkembangan Pengunjung"
  })
  
  output$unduh_csv_btn_ui <- renderUI({
    lbl <- if (lang() == "en") {
      "Download Visitor Development Analysis Data (CSV)"
    } else {
      "Unduh Data Analisis Perkembangan Pengunjung (CSV)"
    }
    downloadButton("unduh_csv", lbl, class = "btn-primary", style = "margin-top: 25px;")
  })
  
  output$dataset_negara_heading_ui <- renderUI({
    if (lang() == "en") {
      "Explanation & Conclusion for Each Country"
    } else {
      "Penjelasan & Kesimpulan Setiap Negara"
    }
  })
  
  output$tabel_panel_asean <- renderDT({
    df <- data_analisis_pengunjung()
    is_en <- lang() == "en"
    kol_nama <- if (is_en) {
      c("Country", "Code", "Year", "Arrivals (Million)", "GDP per Capita (USD)", "Exchange Rate", "Inflation (%)", "Facility Score")
    } else {
      c("Negara", "Kode", "Tahun", "Turis Asing (Juta)", "PDB per Kapita (USD)", "Nilai Tukar", "Inflasi (%)", "Skor Fasilitas")
    }
    datatable(df, colnames = kol_nama, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$penjelasan_kesimpulan_negara_ui <- renderUI({
    df <- data_analisis_pengunjung()
    req(nrow(df) > 0)
    is_en <- lang() == "en"
    
    ringkas <- df %>%
      arrange(country_display, year) %>%
      group_by(country_display, country_code) %>%
      summarise(
        thn_awal = first(year),
        thn_akhir = last(year),
        val_awal = first(arrivals_million),
        val_akhir = last(arrivals_million),
        rata_turis = mean(arrivals_million, na.rm = TRUE),
        min_turis = min(arrivals_million, na.rm = TRUE),
        max_turis = max(arrivals_million, na.rm = TRUE),
        rata_pdb = mean(gdp_per_capita, na.rm = TRUE),
        rata_inf = mean(inflation, na.rm = TRUE),
        rata_fas = mean(facility_score, na.rm = TRUE),
        .groups = "drop"
      )
    
    kartu_list <- lapply(seq_len(nrow(ringkas)), function(i) {
      r <- ringkas[i, ]
      selisih <- round(r$val_akhir - r$val_awal, 2)
      
      if (is_en) {
        arah_tren <- if (selisih > 0) {
          paste0("increased by +", format(selisih, nsmall = 2), " million arrivals (from ", format(round(r$val_awal, 2), nsmall = 2), "M in ", r$thn_awal, " to ", format(round(r$val_akhir, 2), nsmall = 2), "M in ", r$thn_akhir, ")")
        } else if (selisih < 0) {
          paste0("decreased by ", format(selisih, nsmall = 2), " million arrivals (from ", format(round(r$val_awal, 2), nsmall = 2), "M in ", r$thn_awal, " to ", format(round(r$val_akhir, 2), nsmall = 2), "M in ", r$thn_akhir, ")")
        } else {
          paste0("remained relatively stable at ", format(round(r$val_akhir, 2), nsmall = 2), " million arrivals in ", r$thn_akhir)
        }
        
        kesimpulan_neg <- if (r$rata_fas >= 70 && selisih >= 0) {
          paste0("Conclusion for ", r$country_display, ": Visitor appeal is supported by a relatively strong facility score (average ", format(round(r$rata_fas, 1), nsmall = 1), "/100) and solid recovery/growth in tourist arrivals; maintaining price stability and route connectivity will sustain visitor momentum.")
        } else if (selisih < 0) {
          paste0("Conclusion for ", r$country_display, ": Arrival fluctuations during ", r$thn_awal, "–", r$thn_akhir, " highlight the need to accelerate market recovery, strengthen tourism facilities (currently averaging ", format(round(r$rata_fas, 1), nsmall = 1), "/100), and manage travel costs and inflation (averaging ", format(round(r$rata_inf, 2), nsmall = 2), "%).")
        } else {
          paste0("Conclusion for ", r$country_display, ": Tourist arrivals show a positive trend with an average of ", format(round(r$rata_turis, 2), nsmall = 2), " million visitors and average GDP per capita of USD ", format(round(r$rata_pdb, 0), big.mark = ","), "; upgrading tourism infrastructure and regional promotion is strategic to drive further growth.")
        }
        
        stat_txt <- paste0("Average: ", format(round(r$rata_turis, 2), nsmall = 2), "M | Min: ", format(round(r$min_turis, 2), nsmall = 2), "M | Max: ", format(round(r$max_turis, 2), nsmall = 2), "M")
        desc_node <- p(
          class = "country-analysis-desc",
          strong("Development Explanation: "),
          "During ", r$thn_awal, "–", r$thn_akhir, ", international tourist arrivals to ",
          r$country_display, " ", arah_tren,
          ". Average GDP per capita was USD ", format(round(r$rata_pdb, 0), big.mark = ","),
          ", average inflation was ", format(round(r$rata_inf, 2), nsmall = 2),
          "%, and the average tourism facility score was ", format(round(r$rata_fas, 1), nsmall = 1), " out of 100."
        )
      } else {
        arah_tren <- if (selisih > 0) {
          paste0("mengalami kenaikan sebesar +", format(selisih, nsmall = 2), " juta orang (dari ", format(round(r$val_awal, 2), nsmall = 2), " juta pada ", r$thn_awal, " menjadi ", format(round(r$val_akhir, 2), nsmall = 2), " juta pada ", r$thn_akhir, ")")
        } else if (selisih < 0) {
          paste0("mengalami penurunan sebesar ", format(selisih, nsmall = 2), " juta orang (dari ", format(round(r$val_awal, 2), nsmall = 2), " juta pada ", r$thn_awal, " menjadi ", format(round(r$val_akhir, 2), nsmall = 2), " juta pada ", r$thn_akhir, ")")
        } else {
          paste0("relatif stabil di angka ", format(round(r$val_akhir, 2), nsmall = 2), " juta orang pada ", r$thn_akhir)
        }
        
        kesimpulan_neg <- if (r$rata_fas >= 70 && selisih >= 0) {
          paste0("Kesimpulan ", r$country_display, ": Daya tarik kunjungan didukung oleh skor fasilitas wisata yang relatif kuat (rata-rata ", format(round(r$rata_fas, 1), nsmall = 1), "/100) serta pemulihan/pertumbuhan arus wisatawan yang solid; menjaga stabilitas harga dan konektivitas rute akan memperkuat keberlanjutan kunjungan.")
        } else if (selisih < 0) {
          paste0("Kesimpulan ", r$country_display, ": Fluktuasi kunjungan pada periode ", r$thn_awal, "–", r$thn_akhir, " menunjukkan perlunya percepatan pemulihan pasar, penguatan skor fasilitas (saat ini rata-rata ", format(round(r$rata_fas, 1), nsmall = 1), "/100), serta pengendalian biaya perjalanan dan inflasi (rata-rata ", format(round(r$rata_inf, 2), nsmall = 2), "%).")
        } else {
          paste0("Kesimpulan ", r$country_display, ": Perkembangan kunjungan menunjukkan tren positif dengan rata-rata ", format(round(r$rata_turis, 2), nsmall = 2), " juta pengunjung dan rata-rata PDB per kapita USD ", format(round(r$rata_pdb, 0), big.mark = ","), "; peningkatan infrastruktur wisata dan promosi pasar regional sangat strategis untuk mendorong lonjakan lanjutan.")
        }
        
        stat_txt <- paste0("Rata-rata: ", format(round(r$rata_turis, 2), nsmall = 2), " Jt | Min: ", format(round(r$min_turis, 2), nsmall = 2), " Jt | Maks: ", format(round(r$max_turis, 2), nsmall = 2), " Jt")
        desc_node <- p(
          class = "country-analysis-desc",
          strong("Penjelasan Perkembangan: "),
          "Pada periode ", r$thn_awal, "–", r$thn_akhir, ", jumlah kunjungan wisatawan mancanegara ke ",
          r$country_display, " ", arah_tren,
          ". Rata-rata PDB per kapita tercatat USD ", format(round(r$rata_pdb, 0), big.mark = ","),
          ", rata-rata inflasi ", format(round(r$rata_inf, 2), nsmall = 2),
          "%, dan rata-rata skor fasilitas wisata ", format(round(r$rata_fas, 1), nsmall = 1), " dari 100."
        )
      }
      
      div(
        class = "country-analysis-card",
        div(
          class = "country-analysis-header",
          h5(class = "country-analysis-title", icon("flag"), " ", r$country_display, " (", r$country_code, ")"),
          span(class = "country-analysis-stat", stat_txt)
        ),
        desc_node,
        p(class = "country-analysis-conclusion", kesimpulan_neg)
      )
    })
    
    do.call(tagList, kartu_list)
  })
  
  output$unduh_csv <- downloadHandler(
    filename = function() paste0("data_analisis_perkembangan_pengunjung_", Sys.Date(), ".csv"),
    content = function(file) {
      write.csv(data_analisis_pengunjung(), file, row.names = FALSE)
    }
  )
  
  # ============================================================================
  # VISUALISASI DATA
  # ============================================================================
  output$vis_title_settings_ui <- renderUI({
    if (lang() == "en") "Visualization Settings" else "Pengaturan Visualisasi"
  })
  output$vis_title_trend_ui <- renderUI({
    lbl <- label_variabel_vis(input$var_vis, lang())
    if (lang() == "en") paste("Annual Trend:", lbl) else paste("Tren Tahunan:", lbl)
  })
  output$vis_title_rank_ui <- renderUI({
    lbl <- label_variabel_vis(input$var_vis, lang())
    thn <- if (is.null(input$tahun_rank)) "" else paste0(" (", input$tahun_rank, ")")
    if (lang() == "en") paste0("Country Ranking", thn, ": ", lbl) else paste0("Peringkat Negara", thn, ": ", lbl)
  })
  output$vis_title_scatter_ui <- renderUI({
    y_col <- if (identical(input$var_vis, "facility_score")) "arrivals_million" else input$var_vis
    lbl_y <- label_variabel_vis(y_col, lang())
    lbl_x <- label_variabel_vis("facility_score", lang())
    if (lang() == "en") paste("Relationship:", lbl_x, "vs", lbl_y) else paste("Hubungan:", lbl_x, "vs", lbl_y)
  })
  
  output$tahun_rank_ui <- renderUI({
    df <- data_terfilter()
    if (is.null(df) || nrow(df) == 0 || !"year" %in% names(df)) return(NULL)
    yr_min <- min(df$year, na.rm = TRUE)
    yr_max <- max(df$year, na.rm = TRUE)
    val_sel <- if (!is.null(input$tahun_rank) && input$tahun_rank >= yr_min && input$tahun_rank <= yr_max) {
      input$tahun_rank
    } else {
      yr_max
    }
    lbl <- if (lang() == "en") "Ranking Year:" else "Tahun Peringkat Negara:"
    sliderInput("tahun_rank", lbl, min = yr_min, max = yr_max, value = val_sel, step = 1, sep = "")
  })
  
  output$plot_tren_asean <- renderPlot({
    df <- data_terfilter()
    req(nrow(df) > 0, !is.null(input$var_vis))
    y_col <- input$var_vis
    fokus <- input$negara_fokus
    y_lbl <- label_variabel_vis(y_col, lang())
    is_dark <- identical(input$mode_tema, "malam")
    warna_teks <- if (is_dark) "#f8fafc" else "#0f172a"
    warna_bg   <- if (is_dark) "#1e293b" else "#ffffff"
    warna_grid <- if (is_dark) "#334155" else "#e2e8f0"
    
    df_plot <- df %>%
      filter(!is.na(.data[[y_col]])) %>%
      group_by(country_code, country_display, year) %>%
      summarise(val = mean(.data[[y_col]], na.rm = TRUE), .groups = "drop")
    req(nrow(df_plot) > 0)
    
    peta_warna <- setNames(palet_kode[df_plot$country_code], df_plot$country_display)
    df_fokus <- subset(df_plot, country_code == fokus)
    
    p <- ggplot(df_plot, aes(x = year, y = val, group = country_display, color = country_display)) +
      geom_line(linewidth = 0.85, alpha = 0.78, na.rm = TRUE) +
      geom_point(size = 1.6, alpha = 0.65, na.rm = TRUE)
    
    if (nrow(df_fokus) > 0) {
      p <- p +
        geom_line(data = df_fokus, linewidth = 1.8, alpha = 1, na.rm = TRUE) +
        geom_point(data = df_fokus, size = 2.8, na.rm = TRUE)
    }
    
    p +
      scale_color_manual(values = peta_warna, na.value = "#64748b") +
      scale_x_continuous(breaks = sort(unique(df_plot$year))) +
      scale_y_continuous(labels = function(z) fmt_nilai_singkat(z, y_col)) +
      labs(
        title = y_lbl,
        x = if (lang() == "en") "Year" else "Tahun",
        y = y_lbl,
        color = if (lang() == "en") "Country" else "Negara"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.background = element_rect(fill = warna_bg, color = NA),
        panel.background = element_rect(fill = warna_bg, color = NA),
        panel.grid.major = element_line(color = warna_grid),
        panel.grid.minor = element_line(color = warna_grid, linewidth = 0.3),
        plot.title = element_text(face = "bold", color = warna_teks, size = 12),
        legend.position = "bottom",
        legend.background = element_rect(fill = warna_bg, color = NA),
        legend.text = element_text(color = warna_teks, size = 9),
        legend.title = element_text(color = warna_teks, face = "bold"),
        axis.title = element_text(face = "bold", color = warna_teks),
        axis.text = element_text(color = warna_teks)
      )
  })
  
  output$plot_peringkat_tahun <- renderPlot({
    df_all <- data_terfilter()
    req(nrow(df_all) > 0, !is.null(input$tahun_rank), !is.null(input$var_vis))
    y_col <- input$var_vis
    y_lbl <- label_variabel_vis(y_col, lang())
    is_dark <- identical(input$mode_tema, "malam")
    warna_teks <- if (is_dark) "#f8fafc" else "#0f172a"
    warna_bg   <- if (is_dark) "#1e293b" else "#ffffff"
    warna_grid <- if (is_dark) "#334155" else "#e2e8f0"
    
    df_rank <- df_all %>%
      filter(year == input$tahun_rank, !is.na(.data[[y_col]])) %>%
      group_by(country_code, country_display) %>%
      summarise(val = mean(.data[[y_col]], na.rm = TRUE), .groups = "drop") %>%
      arrange(val) %>%
      mutate(
        country_display = factor(country_display, levels = country_display),
        label_teks = fmt_nilai_singkat(val, y_col)
      )
    req(nrow(df_rank) > 0)
    
    peta_warna <- setNames(palet_kode[df_rank$country_code], as.character(df_rank$country_display))
    
    ggplot(df_rank, aes(x = country_display, y = val, fill = country_display)) +
      geom_col(show.legend = FALSE, width = 0.72) +
      geom_text(
        aes(label = label_teks),
        hjust = ifelse(df_rank$val >= 0, -0.12, 1.12),
        size = 3.4,
        fontface = "bold",
        color = warna_teks
      ) +
      coord_flip(clip = "off") +
      scale_fill_manual(values = peta_warna, na.value = "#64748b") +
      scale_y_continuous(
        labels = function(z) fmt_nilai_singkat(z, y_col),
        expand = expansion(mult = c(0.05, 0.22))
      ) +
      labs(
        title = if (lang() == "en") {
          paste0("Ranking in ", input$tahun_rank, " • ", y_lbl)
        } else {
          paste0("Peringkat Tahun ", input$tahun_rank, " • ", y_lbl)
        },
        x = NULL,
        y = y_lbl
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.background = element_rect(fill = warna_bg, color = NA),
        panel.background = element_rect(fill = warna_bg, color = NA),
        panel.grid.major = element_line(color = warna_grid),
        panel.grid.minor = element_line(color = warna_grid, linewidth = 0.3),
        plot.title = element_text(face = "bold", color = warna_teks, size = 11.5),
        axis.title = element_text(face = "bold", color = warna_teks),
        axis.text = element_text(color = warna_teks),
        plot.margin = margin(10, 22, 10, 10)
      )
  })
  
  output$plot_scatter_air <- renderPlot({
    df <- data_terfilter()
    req(nrow(df) > 0, !is.null(input$var_vis))
    y_col <- if (identical(input$var_vis, "facility_score")) "arrivals_million" else input$var_vis
    y_lbl <- label_variabel_vis(y_col, lang())
    x_lbl <- label_variabel_vis("facility_score", lang())
    
    is_dark <- identical(input$mode_tema, "malam")
    warna_teks <- if (is_dark) "#f8fafc" else "#0f172a"
    warna_bg   <- if (is_dark) "#1e293b" else "#ffffff"
    warna_grid <- if (is_dark) "#334155" else "#e2e8f0"
    warna_garis <- if (is_dark) "#5eead4" else "#0f766e"
    
    df_sc <- df %>% filter(!is.na(facility_score), !is.na(.data[[y_col]]))
    req(nrow(df_sc) > 0)
    
    peta_warna <- setNames(palet_kode[df_sc$country_code], df_sc$country_display)
    
    ggplot(df_sc, aes(x = facility_score, y = .data[[y_col]], color = country_display)) +
      geom_point(alpha = 0.86, size = 2.8, na.rm = TRUE) +
      geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = warna_garis, linetype = "dashed", na.rm = TRUE) +
      scale_color_manual(values = peta_warna, na.value = "#64748b") +
      scale_y_continuous(labels = function(z) fmt_nilai_singkat(z, y_col)) +
      labs(
        x = x_lbl,
        y = y_lbl,
        color = if (lang() == "en") "Country" else "Negara"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.background = element_rect(fill = warna_bg, color = NA),
        panel.background = element_rect(fill = warna_bg, color = NA),
        panel.grid.major = element_line(color = warna_grid),
        panel.grid.minor = element_line(color = warna_grid, linewidth = 0.3),
        legend.position = "right",
        legend.background = element_rect(fill = warna_bg, color = NA),
        legend.text = element_text(color = warna_teks),
        legend.title = element_text(color = warna_teks, face = "bold"),
        axis.title = element_text(face = "bold", color = warna_teks),
        axis.text = element_text(color = warna_teks)
      )
  })
  
  # ============================================================================
  # REGRESI DATA PANEL (FIXED, RANDOM GLS AMAN, & POOLED OLS)
  # ============================================================================
  output$reg_title_spec_ui <- renderUI({
    if (lang() == "en") "Regression Model Specification" else "Spesifikasi Model Regresi Data Panel"
  })
  output$reg_title_result_ui <- renderUI({
    if (lang() == "en") "Panel Regression Results (Dependent: Log Tourist Arrivals)" else "Hasil Estimasi Regresi Data Panel (Dependen: Log Kunjungan Turis)"
  })
  output$reg_title_coef_ui <- renderUI({
    if (lang() == "en") "Summary Coefficient Table" else "Tabel Koefisien Ringkas"
  })
  output$reg_title_interp_ui <- renderUI({
    if (lang() == "en") "Explanation & Regression Conclusions" else "Penjelasan & Kesimpulan Hasil Regresi"
  })
  
  estimasi_paket <- reactive({
    df_reg <- data_terfilter()
    req(nrow(df_reg) > 0)
    preds <- input$prediktor_panel
    if (is.null(preds) || length(preds) == 0) {
      preds <- c("facility_score", "dummy_covid")
    }
    
    df_clean <- df_reg %>%
      distinct(country_code, year, .keep_all = TRUE) %>%
      arrange(country_code, year) %>%
      filter(if_all(all_of(c("log_arrivals", preds)), ~ !is.na(.x) & is.finite(.x)))
    
    preds_variasi <- preds[vapply(preds, function(v) {
      vals <- df_clean[[v]]
      length(unique(vals[!is.na(vals)])) > 1
    }, logical(1))]
    
    if (identical(input$model_panel, "within")) {
      preds_variasi <- preds_variasi[vapply(preds_variasi, function(v) {
        any(tapply(df_clean[[v]], df_clean$country_code, function(z) length(unique(z[!is.na(z)])) > 1), na.rm = TRUE)
      }, logical(1))]
    }
    
    dropped_vars <- setdiff(preds, preds_variasi)
    n_neg <- length(unique(df_clean$country_code))
    n_thn <- length(unique(df_clean$year))
    n_obs <- nrow(df_clean)
    
    validate(
      need(length(preds_variasi) > 0, if (lang() == "en") "Select at least 1 independent variable with variation in the filtered range." else "Pilih minimal 1 variabel independen yang memiliki variasi data pada rentang terpilih."),
      need(n_obs > length(preds_variasi) + 2, if (lang() == "en") "Insufficient observations for regression. Widen the year or country range." else "Jumlah observasi tidak cukup untuk estimasi regresi. Perluas rentang tahun atau negara.")
    )
    if (input$model_panel %in% c("within", "random")) {
      validate(
        need(n_neg >= 2, if (lang() == "en") "Fixed/Random Effects requires at least 2 countries. Select more countries or switch to Pooled OLS." else "Model Fixed Effects / Random Effects memerlukan minimal 2 negara. Pilih lebih banyak negara di sidebar atau gunakan Pooled OLS.")
      )
    }
    
    formula_str <- paste("log_arrivals ~", paste(preds_variasi, collapse = " + "))
    formula_obj <- as.formula(formula_str)
    pdata <- pdata.frame(df_clean, index = c("country_code", "year"))
    
    mod <- if (identical(input$model_panel, "random")) {
      estimasi_random_aman(formula_obj, pdata)
    } else {
      plm(formula_obj, data = pdata, model = input$model_panel)
    }
    
    list(
      model = mod,
      summary = summary(mod),
      n_obs = n_obs,
      n_neg = n_neg,
      n_thn = n_thn,
      preds_used = preds_variasi,
      dropped_vars = dropped_vars,
      formula_str = formula_str,
      metode_gls = attr(mod, "metode_gls")
    )
  })
  
  output$regresi_meta_ui <- renderUI({
    pkg <- estimasi_paket()
    sm <- pkg$summary
    is_en <- lang() == "en"
    
    r2_txt <- if (!is.null(sm$r.squared) && "rsq" %in% names(sm$r.squared)) {
      format(round(sm$r.squared[["rsq"]], 4), nsmall = 4)
    } else "-"
    adj_r2_txt <- if (!is.null(sm$r.squared) && "adjrsq" %in% names(sm$r.squared)) {
      format(round(sm$r.squared[["adjrsq"]], 4), nsmall = 4)
    } else "-"
    
    nama_model_ringkas <- switch(
      input$model_panel,
      "within"  = "Fixed Effects (Within)",
      "random"  = paste0("Random Effects (", toupper(pkg$metode_gls), ")"),
      "pooling" = "Pooled OLS"
    )
    
    alert_drop <- if (length(pkg$dropped_vars) > 0) {
      div(
        class = "regresi-note-alert",
        icon("info-circle"), " ",
        if (is_en) {
          paste0("Excluded due to zero variation in the selected range: ", paste(pkg$dropped_vars, collapse = ", "))
        } else {
          paste0("Variabel otomatis dikecualikan karena tidak memiliki variasi pada rentang terpilih: ", paste(pkg$dropped_vars, collapse = ", "))
        }
      )
    } else NULL
    
    tagList(
      alert_drop,
      div(
        class = "regresi-meta-grid",
        div(
          class = "regresi-meta-item",
          div(class = "regresi-meta-val", nama_model_ringkas),
          div(class = "regresi-meta-lbl", if (is_en) "Model Specification" else "Spesifikasi Model")
        ),
        div(
          class = "regresi-meta-item",
          div(class = "regresi-meta-val", paste0(pkg$n_obs, " (", pkg$n_neg, " × ", pkg$n_thn, ")")),
          div(class = "regresi-meta-lbl", if (is_en) "Observations (N × T)" else "Observasi (N × T)")
        ),
        div(
          class = "regresi-meta-item",
          div(class = "regresi-meta-val", r2_txt),
          div(class = "regresi-meta-lbl", "R-Squared (R²)")
        ),
        div(
          class = "regresi-meta-item",
          div(class = "regresi-meta-val", adj_r2_txt),
          div(class = "regresi-meta-lbl", "Adjusted R²")
        )
      )
    )
  })
  
  output$ringkasan_regresi <- renderPrint({
    pkg <- estimasi_paket()
    sm <- pkg$summary
    is_en <- lang() == "en"
    
    nama_model <- switch(
      input$model_panel,
      "within"  = if (is_en) "Fixed Effects Model (Within)" else "Model Efek Tetap / Fixed Effects (Within)",
      "random"  = if (is_en) paste0("Random Effects Model (GLS - ", toupper(pkg$metode_gls), ")") else paste0("Model Efek Acak / Random Effects (GLS - ", toupper(pkg$metode_gls), ")"),
      "pooling" = if (is_en) "Pooled OLS Model" else "Model Pooled OLS",
      input$model_panel
    )
    cat(if (is_en) "Model Specification : " else "Spesifikasi Model : ", nama_model, "\n", sep = "")
    cat(if (is_en) "Formula             : " else "Persamaan Model   : ", pkg$formula_str, "\n", sep = "")
    cat(if (is_en) "Observations (N)    : " else "Jumlah Observasi  : ", pkg$n_obs, " (", pkg$n_neg, if (is_en) " countries, " else " negara, ", pkg$n_thn, if (is_en) " years)\n\n" else " tahun)\n\n", sep = "")
    
    ct <- as.data.frame(sm$coefficients)
    names(ct) <- if (is_en) {
      c("Estimate", "Std_Error", "Stat_Value", "P_Value")
    } else {
      c("Koefisien", "Galat_Baku", "Statistik", "P_Value")
    }
    ct$Sig <- ifelse(
      ct$P_Value < 0.001, "***",
      ifelse(ct$P_Value < 0.01, "**",
             ifelse(ct$P_Value < 0.05, "*",
                    ifelse(ct$P_Value < 0.1, ".", "ns")))
    )
    ct_print <- ct
    ct_print[, 1:4] <- round(ct_print[, 1:4], 4)
    print(ct_print)
    cat(if (is_en) {
      "\nSignificance: *** p < 0.001 | ** p < 0.01 | * p < 0.05 | . p < 0.1 | ns = Not Significant\n"
    } else {
      "\nKeterangan Signifikansi: *** p < 0.001 | ** p < 0.01 | * p < 0.05 | . p < 0.1 | ns = Tidak Signifikan\n"
    })
    if (!is.null(sm$r.squared)) {
      cat("R-Squared (R2)      : ", round(sm$r.squared[["rsq"]], 4),
          " | Adjusted R2: ", round(sm$r.squared[["adjrsq"]], 4), "\n", sep = "")
    }
    if (!is.null(sm$fstatistic)) {
      cat("Model Test Stat     : ", round(as.numeric(sm$fstatistic$statistic), 4),
          " | p-value: ", format.pval(sm$fstatistic$p.value, digits = 4), "\n", sep = "")
    }
  })
  
  output$tabel_koefisien <- renderDT({
    pkg <- estimasi_paket()
    sm <- pkg$summary
    is_en <- lang() == "en"
    ct <- as.data.frame(sm$coefficients)
    ct$Variabel <- rownames(ct)
    ct <- ct[, c("Variabel", setdiff(names(ct), "Variabel"))]
    names(ct)[2:5] <- c("Koefisien", "Galat_Baku", "Statistik", "P_Value")
    ct$Signifikansi <- ifelse(
      ct$P_Value < 0.001, "***",
      ifelse(ct$P_Value < 0.01, "**",
             ifelse(ct$P_Value < 0.05, "*",
                    ifelse(ct$P_Value < 0.1, ".", "ns")))
    )
    ct[, 2:5] <- round(ct[, 2:5], 4)
    kol_nama <- if (is_en) {
      c("Variable", "Coefficient", "Std. Error", "t / z Stat", "P-Value", "Sig.")
    } else {
      c("Variabel", "Koefisien", "Galat Baku", "Statistik t / z", "P-Value", "Signifikansi")
    }
    datatable(ct, colnames = kol_nama, options = list(dom = "t", pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })
  
  output$penjelasan_kesimpulan_regresi_ui <- renderUI({
    pkg <- estimasi_paket()
    sm <- pkg$summary
    is_en <- lang() == "en"
    ct <- as.data.frame(sm$coefficients)
    names(ct) <- c("Koefisien", "Galat_Baku", "Statistik", "P_Value")
    
    label_var <- if (is_en) {
      c(
        "(Intercept)"        = "Intercept",
        "log_gdp_per_capita" = "Log Economy / GDP per Capita (log_gdp_per_capita)",
        "log_exchange_rate"  = "Log Exchange Rate (log_exchange_rate)",
        "inflation"          = "Inflation Rate (inflation)",
        "facility_score"     = "Tourism Facility Score (facility_score)",
        "dummy_covid"        = "COVID-19 Pandemic Period (dummy_covid)"
      )
    } else {
      c(
        "(Intercept)"        = "Konstanta (Intercept)",
        "log_gdp_per_capita" = "Log Ekonomi / PDB per Kapita (log_gdp_per_capita)",
        "log_exchange_rate"  = "Log Nilai Tukar / Kurs (log_exchange_rate)",
        "inflation"          = "Inflasi / Kenaikan Harga (inflation)",
        "facility_score"     = "Skor Fasilitas Wisata (facility_score)",
        "dummy_covid"        = "Masa Pandemi COVID-19 (dummy_covid)"
      )
    }
    
    butir_penjelasan <- lapply(rownames(ct), function(vn) {
      koef <- ct[vn, "Koefisien"]
      pval <- ct[vn, "P_Value"]
      nm <- if (vn %in% names(label_var)) label_var[[vn]] else vn
      if (is_en) {
        arah <- if (koef > 0) "has a positive effect" else if (koef < 0) "has a negative effect" else "has no directional effect"
        sig_teks <- if (pval < 0.05) {
          paste0("statistically significant at the 5% level (p = ", format(round(pval, 4), nsmall = 4), " < 0.05)")
        } else {
          paste0("not statistically significant at the 5% level (p = ", format(round(pval, 4), nsmall = 4), ")")
        }
        tags$li(
          strong(paste0(nm, ": ")),
          "Coefficient = ", format(round(koef, 4), nsmall = 4),
          ", indicating it ", arah, " on log tourist arrivals and is ", sig_teks, "."
        )
      } else {
        arah <- if (koef > 0) "berpengaruh positif" else if (koef < 0) "berpengaruh negatif" else "tidak memiliki arah pengaruh"
        sig_teks <- if (pval < 0.05) {
          paste0("signifikan secara statistik (p = ", format(round(pval, 4), nsmall = 4), " < 0,05)")
        } else {
          paste0("tidak signifikan secara statistik pada taraf 5% (p = ", format(round(pval, 4), nsmall = 4), ")")
        }
        tags$li(
          strong(paste0(nm, ": ")),
          "Koefisien sebesar ", format(round(koef, 4), nsmall = 4),
          ", yang berarti ", arah, " terhadap log jumlah kunjungan wisatawan dan ", sig_teks, "."
        )
      }
    })
    
    r2_val <- if (!is.null(sm$r.squared)) format(round(sm$r.squared[["rsq"]], 4), nsmall = 4) else "-"
    
    div(
      class = "regresi-penjelasan-box",
      tags$p(tags$strong(if (is_en) "Variable-by-Variable Interpretation:" else "Penjelasan Tiap Variabel dalam Model:")),
      tags$ul(butir_penjelasan),
      div(
        class = "regresi-kesimpulan-box",
        tags$strong(if (is_en) "Regression Conclusion: " else "Kesimpulan Regresi: "),
        if (is_en) {
          paste0(
            "The estimated panel model explains R² = ", r2_val,
            " of the variation in log international tourist arrivals. Strengthening tourism facility scores and post-pandemic recovery play a key role in boosting foreign tourist flows across ASEAN, while GDP, exchange rates, and inflation should be monitored to keep travel costs competitive."
          )
        } else {
          paste0(
            "Model panel yang diestimasi mampu menjelaskan variasi log kunjungan wisatawan mancanegara sebesar R² = ", r2_val,
            ". Penguatan skor fasilitas wisata serta pemulihan pasca-pembatasan pandemi berperan penting dalam mendorong arus kunjungan turis asing di kawasan ASEAN, sementara perubahan ekonomi, nilai tukar, dan inflasi perlu dicermati agar biaya perjalanan tetap kompetitif."
          )
        }
      )
    )
  })
  
  # ============================================================================
  # LITERATUR & PELUANG BISNIS
  # ============================================================================
  output$pustaka_hero_ui <- renderUI({
    if (lang() == "en") {
      div(
        class = "pustaka-hero-banner",
        div(
          class = "pustaka-hero-content",
          span(class = "pustaka-hero-badge", icon("book-reader"), " RESEARCH & ACADEMIC LITERATURE • 40 ASEAN JOURNALS"),
          h2("Literature, Determinants & Policy Recommendations for ASEAN Tourism"),
          p("40 academic references, macroeconomic and facility determinants, and policy recommendations for ASEAN tourism.")
        )
      )
    } else {
      div(
        class = "pustaka-hero-banner",
        div(
          class = "pustaka-hero-content",
          span(class = "pustaka-hero-badge", icon("book-reader"), " PUSTAKA & BASIS RISET ILMIAH • 40 JURNAL"),
          h2("Pustaka, Determinan & Rekomendasi Kebijakan Pariwisata ASEAN"),
          p("40 rujukan jurnal/artikel ilmiah beserta ringkasan determinan dan strategi kebijakan pariwisata ASEAN.")
        )
      )
    }
  })
  
  output$literatur_box1_title_ui <- renderUI({
    if (lang() == "en") {
      "List of 40 Academic Journals & References (jurnal_40.csv)"
    } else {
      "Daftar 40 Jurnal & Referensi Ilmiah (jurnal_40.csv)"
    }
  })
  
  output$literatur_box2_title_ui <- renderUI({
    if (lang() == "en") {
      "Summary of Determinants & Policy Strategies / Recommendations"
    } else {
      "Ringkasan Determinan & Strategi / Rekomendasi Kebijakan"
    }
  })
  
  output$tabel_40_jurnal <- renderDT({
    is_en <- lang() == "en"
    df_tampil <- DATA_JURNAL_GLOBAL
    df_tampil$Bahasa <- ifelse(
      tolower(trimws(df_tampil$Bahasa)) %in% c("indonesia", "id", "indonesian"),
      '<span class="badge" style="background:#e0f2fe; color:#0369a1; font-weight:700; padding:5px 9px; border-radius:6px;">ID</span>',
      '<span class="badge" style="background:#fef3c7; color:#b45309; font-weight:700; padding:5px 9px; border-radius:6px;">EN</span>'
    )
    df_tampil$Penulis_Tahun <- paste0('<div class="jurnal-penulis">', df_tampil$Penulis_Tahun, '</div>')
    df_tampil$Judul <- paste0('<div class="jurnal-judul">', df_tampil$Judul, '</div>')
    df_tampil$Metode <- paste0('<span class="badge" style="background:#e2e8f0; color:#0f172a; font-weight:700; padding:5px 8px; border-radius:6px;">', df_tampil$Metode, '</span>')
    df_tampil$Temuan_Utama <- paste0('<div class="jurnal-temuan">', df_tampil$Temuan_Utama, '</div>')
    btn_text <- if (is_en) "Open Paper" else "Buka Jurnal"
    df_tampil$Tautan_Jurnal <- paste0('<a href="', df_tampil$Tautan_Jurnal, '" target="_blank" rel="noopener noreferrer" class="btn btn-sm" style="background:#0f766e; color:#ffffff; font-weight:600; border-radius:6px; font-size:0.75rem; padding:4px 9px;">', btn_text, '</a>')
    
    kolom_nama <- if (is_en) {
      c("No", "Author & Year", "Lang", "Article Title", "Methodology", "Key Findings", "Link")
    } else {
      c("No", "Penulis & Tahun", "Bahasa", "Judul Artikel", "Metode Penelitian", "Temuan Utama", "Tautan")
    }
    datatable(df_tampil, colnames = kolom_nama, escape = FALSE, filter = "none", options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$tabel_determinan_strategi <- renderDT({
    is_en <- lang() == "en"
    df_ds <- buat_ringkasan_determinan_strategi(lang())
    df_ds$Fokus_Wilayah <- paste0('<div class="ds-fokus">', df_ds$Fokus_Wilayah, '</div>')
    df_ds$Ringkasan <- paste0('<div class="ds-ringkasan">', df_ds$Ringkasan, '</div>')
    kolom_nama <- if (is_en) {
      c("Pillar", "Scope & Focus Area", "Synthesis & Policy Implications")
    } else {
      c("Pilar", "Fokus & Lingkup Wilayah", "Ringkasan Temuan & Rekomendasi Kebijakan")
    }
    datatable(df_ds, colnames = kolom_nama, escape = FALSE, options = list(pageLength = 8, scrollX = TRUE), rownames = FALSE)
  })
  
  output$peluang_hero_ui <- renderUI({
    if (lang() == "en") {
      div(
        class = "hero-banner",
        div(
          class = "hero-banner-content",
          span(class = "hero-banner-badge", icon("briefcase"), " TOURISM BUSINESS OPPORTUNITIES • ASEAN 2014–2023"),
          h2("8 Strategic Tourism Business Sectors Based on ASEAN Panel Data"),
          p("Actionable business models derived from tourist arrival trends, facility readiness, GDP capacity, exchange rates, and inflation.")
        )
      )
    } else {
      div(
        class = "hero-banner",
        div(
          class = "hero-banner-content",
          span(class = "hero-banner-badge", icon("briefcase"), " PELUANG BISNIS PARIWISATA • DATA PANEL ASEAN 2014–2023"),
          h2("8 Sektor Peluang Bisnis Pariwisata ASEAN Berbasis Data Panel"),
          p("Rekomendasi sektor usaha yang disusun dari pola kunjungan turis asing, kesiapan fasilitas, daya beli ekonomi, nilai tukar, dan inflasi.")
        )
      )
    }
  })
  
  output$peluang_bisnis_cards_ui <- renderUI({
    df_pb <- buat_peluang_bisnis(lang())
    is_en <- lang() == "en"
    
    kartu <- lapply(seq_len(nrow(df_pb)), function(i) {
      r <- df_pb[i, ]
      column(
        width = 3,
        div(
          class = "biz-card",
          div(
            span(class = "biz-badge", icon("check-circle"), " ", r$Target_Pasar),
            div(class = "biz-card-title", r$Sektor),
            div(class = "biz-card-desc", r$Penjelasan)
          ),
          div(
            class = "biz-card-meta",
            tags$div(tags$strong(if (is_en) "Data Basis: " else "Dasar Data: "), r$Dasar_Data),
            tags$div(style = "margin-top: 4px;", tags$strong(if (is_en) "Revenue Action: " else "Langkah Bisnis: "), r$Aksi_Pendapatan)
          )
        )
      )
    })
    
    baris1 <- do.call(fluidRow, kartu[1:4])
    baris2 <- do.call(fluidRow, kartu[5:8])
    tagList(baris1, baris2)
  })
}

# ==============================================================================
# 4. JALANKAN APLIKASI
# ==============================================================================
shinyApp(ui = ui, server = server)