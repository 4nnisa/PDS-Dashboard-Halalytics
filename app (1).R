# ============================================================
# JEJAK KULINER HALAL UNTUK WISATAWAN MUSLIM
# Dashboard Analisis Interaktif Berbasis 10 Artikel Penelitian
# Framework: R Shiny + bs4Dash
#
# DESAIN & TEMA:
# - Gaya aplikasi mobile modern, bersih, ramah, dan mudah dipahami
# - Palet 4 Warna: Hijau Zamrud (Utama), Putih/Krem (Latar),
#                  Hijau Muda (Aksen), Oranye (Tombol/Penekanan)
# - Bahasa sehari-hari (istilah teknis diterjemahkan)
# - Panel "Untuk dosen/penguji" khusus detail teknis
#
# SUMBER DATA RESMI:
# - Paket_Analisis_Halal_Food_Tourism.xlsx
# - Laporan_Final_Halal_Food_Tourism.md
# ============================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bs4Dash)
  library(DT)
  library(plotly)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(scales)
  library(readxl)
  library(broom)
  library(car)
  library(lmtest)
  library(shinyWidgets)
})

# ------------------------------------------------------------
# 1. RESOLUSI DIREKTORI & PEMBACAAN DATA RESMI EXCEL
# ------------------------------------------------------------
DATA_DIR <- if (dir.exists("data")) {
  "data"
} else if (dir.exists(file.path("halal_food_tourism_dashboard", "data"))) {
  file.path("halal_food_tourism_dashboard", "data")
} else {
  "data"
}

EXCEL_PATH <- file.path(DATA_DIR, "Paket_Analisis_Halal_Food_Tourism.xlsx")
if (!file.exists(EXCEL_PATH)) {
  if (file.exists("Paket_Analisis_Halal_Food_Tourism.xlsx")) {
    EXCEL_PATH <- "Paket_Analisis_Halal_Food_Tourism.xlsx"
  } else if (file.exists(file.path("halal_food_tourism_dashboard", "Paket_Analisis_Halal_Food_Tourism.xlsx"))) {
    EXCEL_PATH <- file.path("halal_food_tourism_dashboard", "Paket_Analisis_Halal_Food_Tourism.xlsx")
  }
}

# Muat file data pendukung R
if (file.exists("articles_data.R")) {
  source("articles_data.R", local = TRUE)
} else if (file.exists(file.path("halal_food_tourism_dashboard", "articles_data.R"))) {
  source(file.path("halal_food_tourism_dashboard", "articles_data.R"), local = TRUE)
}

if (file.exists("business_data.R")) {
  source("business_data.R", local = TRUE)
} else if (file.exists(file.path("halal_food_tourism_dashboard", "business_data.R"))) {
  source(file.path("halal_food_tourism_dashboard", "business_data.R"), local = TRUE)
}

# Pembacaan sheet Excel resmi
sheet_eff <- read_excel(EXCEL_PATH, sheet = "10_Data_Efek_Studi")
sheet_dem <- read_excel(EXCEL_PATH, sheet = "12_Data_Demografi")
sheet_rel <- read_excel(EXCEL_PATH, sheet = "13_Data_Reliabilitas")
sheet_dsc <- read_excel(EXCEL_PATH, sheet = "14_Data_Deskriptif")
sheet_lego <- read_excel(EXCEL_PATH, sheet = "15_Dist_LegoLego", skip = 1)
sheet_qual <- read_excel(EXCEL_PATH, sheet = "9_Catatan_Kualitas")
sheet_a10 <- read_excel(EXCEL_PATH, sheet = "1_Analisis_10_Artikel")
sheet_vars <- read_excel(EXCEL_PATH, sheet = "2_Identifikasi_Variabel")

# Data regresi empiris terlapor Artikel 4 (Lego-Lego Makassar)
a4_reg_reported <- data.frame(
  `Hal yang Memengaruhi` = c(
    "Nilai Dasar (Konstanta)",
    "Kualitas makanan halal (X1)",
    "Seberapa peduli orang pada kehalalan (X2)",
    "Ulasan dan cerita orang lain di internet (X3)"
  ),
  `Koefisien B` = c(2.929, 0.162, 0.359, 0.538),
  `Std. Error` = c(1.050, 0.050, 0.080, 0.058),
  `Kekuatan Pengaruh (Beta)` = c(NA, 0.163, 0.241, 0.533),
  `t-Hitung` = c(2.789, 3.273, 4.479, 9.202),
  `Signifikansi (p-value)` = c("0,006", "0,001", "0,000", "0,000"),
  `Kesimpulan Nyata` = c(
    "Garis awal keinginan berkunjung",
    "Pengaruh nyata (positif)",
    "Pengaruh nyata (positif)",
    "Paling kuat & dominan!"
  ),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# ------------------------------------------------------------
# 2. NAVBAR & SIDEBAR (GAYA MODERN MOBILE APP)
# ------------------------------------------------------------
navbar <- bs4DashNavbar(
  title = dashboardBrand(
    title = "Jejak Kuliner Halal",
    color = "primary",
    href = "#",
    image = NULL
  ),
  skin = "light",
  status = "white",
  border = TRUE,
  sidebarIcon = icon("bars"),
  controlbarIcon = NULL,
  rightUi = tagList(
    tags$li(
      class = "nav-item dropdown mr-2",
      tags$a(
        href = "#",
        class = "nav-link",
        tags$span(
          class = "badge-pill-halal",
          icon("utensils"), "Untuk Wisatawan Muslim"
        )
      )
    ),
    tags$li(
      class = "nav-item dropdown",
      tags$a(
        href = "#",
        class = "nav-link",
        tags$span(
          class = "badge badge-success py-2 px-3",
          style = "border-radius: 20px; font-weight: 700; background-color: #059669;",
          icon("book-open"), " 10 Penelitian Resmi"
        )
      )
    )
  )
)

sidebar <- bs4DashSidebar(
  skin = "light",
  status = "primary",
  elevation = 2,
  collapsed = FALSE,
  minified = TRUE,
  bs4SidebarMenu(
    id = "main_nav",
    bs4SidebarMenuItem("🏠 Beranda", tabName = "tab_beranda", icon = icon("home")),
    bs4SidebarMenuItem("🗂️ Data Penelitian", tabName = "tab_data", icon = icon("folder-open")),
    bs4SidebarMenuItem("📊 Grafik Visual", tabName = "tab_grafik", icon = icon("chart-pie")),
    bs4SidebarMenuItem("🔍 Apa Paling Berpengaruh?", tabName = "tab_pengaruh", icon = icon("search")),
    bs4SidebarMenuItem("💡 Peluang Bisnis", tabName = "tab_bisnis", icon = icon("lightbulb"))
  )
)

# ------------------------------------------------------------
# 3. BODY & 5 MENU UTAMA
# ------------------------------------------------------------
body <- bs4DashBody(
  tags$head(
    tags$title("Jejak Kuliner Halal untuk Wisatawan Muslim"),
    tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
  ),
  
  bs4TabItems(
    
    # ========================================================
    # MENU A: 🏠 BERANDA
    # ========================================================
    bs4TabItem(
      tabName = "tab_beranda",
      
      # Hero Banner Sambutan
      tags$div(
        class = "hero-banner",
        tags$span(class = "badge-pill-halal mb-2", icon("heart"), " Selamat Datang"),
        tags$h1(class = "hero-title", "Jejak Kuliner Halal untuk Wisatawan Muslim"),
        tags$p(
          class = "hero-subtitle",
          "Temukan apa yang membuat wisatawan Muslim tertarik dan setia pada kuliner halal, dari hasil 10 penelitian ilmiah bereputasi."
        )
      ),
      
      # 4 Kartu Ringkasan Atas
      fluidRow(
        bs4ValueBox(
          value = "10",
          subtitle = "Penelitian Ilmiah Resmi",
          icon = icon("book"),
          color = "success",
          width = 3
        ),
        bs4ValueBox(
          value = "5 Negara",
          subtitle = "7 Lokasi (ID, ES, KR, JP, MY)",
          icon = icon("globe-asia"),
          color = "info",
          width = 3
        ),
        bs4ValueBox(
          value = "2.044",
          subtitle = "Orang yang Mengisi Survei*",
          icon = icon("users"),
          color = "warning",
          width = 3
        ),
        bs4ValueBox(
          value = "40",
          subtitle = "Hal yang Dibandingkan",
          icon = icon("balance-scale"),
          color = "primary",
          width = 3
        )
      ),
      tags$p(
        class = "text-muted small font-italic mt-1 mb-4",
        "*Catatan penting: Jumlah 2.044 orang adalah akumulasi dari penelitian berbeda dengan metode dan lokasi terpisah. Angka ini tidak digabungkan sebagai satu survei."
      ),
      
      # Dua Kolom: Penjelasan Kuliner Halal & Masalah di Lapangan
      fluidRow(
        column(
          6,
          bs4Card(
            title = "Apa Itu Wisata Kuliner Halal?",
            status = "primary",
            solidHeader = FALSE,
            width = 12,
            p(
              "Wisata kuliner halal bukan sekadar soal makanan yang tidak mengandung babi atau alkohol. Ini tentang ",
              tags$b("rasa tenang (peace of mind)"), " bagi wisatawan Muslim saat bepergian ke tempat baru."
            ),
            p(
              "Wisatawan ingin menikmati hidangan lezat dan khas daerah setempat, namun tetap yakin bahwa bahan yang digunakan aman, dapurnya bersih, alat masaknya terpisah, dan tempat makannya ramah terhadap kebutuhan ibadah (seperti tersedianya tempat wudhu dan mushola)."
            ),
            tags$div(
              class = "box-artinya-apa",
              tags$h6(icon("lightbulb"), "💡 Artinya apa?"),
              "Menyediakan makanan halal adalah kunci utama untuk menarik jutaan wisatawan Muslim agar betah berkunjung dan mau datang kembali."
            )
          )
        ),
        column(
          6,
          bs4Card(
            title = "Masalah yang Sering Dialami Wisatawan",
            status = "warning",
            solidHeader = FALSE,
            width = 12,
            tags$ul(
              class = "pl-3 text-muted",
              tags$li(
                tags$b("Keraguan terhadap keaslian halal: "),
                "Banyak wisatawan Muslim was-was saat jajan di jalanan karena takut ada pedagang yang memasang logo halal palsu (terbukti di penelitian Korea Selatan, Artikel 6)."
              ),
              tags$li(
                tags$b("Kurangnya informasi kuliner halal: "),
                "Pengunjung luar kota kesulitan mencari direktori makanan halal yang lengkap dan pasti terpercaya (ditemukan di penelitian Yogyakarta, Artikel 10)."
              ),
              tags$li(
                tags$b("Fasilitas ibadah belum merata: "),
                "Banyak tempat makan belum memiliki mushola bersih atau akses tempat sholat terdekat, padahal fasilitas ini sangat menentukan minat berkunjung."
              )
            ),
            tags$div(
              class = "box-artinya-apa",
              tags$h6(icon("compass"), "💡 Di mana letak solusinya?"),
              "Wisatawan sangat membutuhkan panduan terpercaya yang memadukan kejelasan sertifikat halal dengan ulasan jujur pengunjung lain."
            )
          )
        )
      ),
      
      # Kartu Data Pasar Halal Dunia & Grafik Tren Garis
      fluidRow(
        column(
          5,
          bs4Card(
            title = "Potensi Wisatawan Muslim Dunia",
            status = "success",
            width = 12,
            p(
              class = "text-muted",
              "Berdasarkan data Global Muslim Travel Index (GMTI) yang dikutip dalam ",
              tags$b("penelitian Yogyakarta (Artikel 10)"),
              ", jumlah pelancong Muslim dunia mengalami lonjakan pesat:"
            ),
            tags$div(
              class = "d-flex justify-content-between align-items-center p-3 mb-2 bg-light rounded",
              tags$span(tags$b("Tahun 2016:"), " 121 Juta Orang"),
              tags$span(class = "badge badge-success", "Awal Riset")
            ),
            tags$div(
              class = "d-flex justify-content-between align-items-center p-3 mb-2 bg-light rounded",
              tags$span(tags$b("Tahun 2017:"), " 131 Juta Orang"),
              tags$span(class = "badge badge-info", "Naik +8,26%")
            ),
            tags$div(
              class = "d-flex justify-content-between align-items-center p-3 mb-3 bg-light rounded",
              tags$span(tags$b("Tahun 2018:"), " 140 Juta Orang"),
              tags$span(class = "badge badge-primary", "Naik +6,87%")
            ),
            tags$div(
              class = "box-artinya-apa",
              tags$h6(icon("chart-line"), "💡 Artinya apa?"),
              "Pasar wisatawan Muslim adalah ceruk ekonomi raksasa yang terus membesar setiap tahun dan haus akan destinasi kuliner halal."
            )
          )
        ),
        column(
          7,
          bs4Card(
            title = "Bagaimana Pertumbuhan Wisatawan Muslim Dunia?",
            status = "primary",
            width = 12,
            plotlyOutput("plot_tren_wisatawan_beranda", height = "320px"),
            tags$p(class = "small text-muted text-right mt-2 font-italic", "Sumber data: DinarStandard & GMTI, dikutip pada Artikel 10 (Yogyakarta).")
          )
        )
      )
    ),
    
    # ========================================================
    # MENU B: 🗂️ DATA — "Apa yang Sudah Kami Kumpulkan?"
    # ========================================================
    bs4TabItem(
      tabName = "tab_data",
      fluidRow(
        bs4Card(
          title = "Data yang Sudah Kami Kumpulkan dari 10 Penelitian",
          status = "primary",
          solidHeader = TRUE,
          width = 12,
          collapsible = FALSE,
          
          tabsetPanel(
            id = "tabset_data_utama",
            type = "pills",
            
            # --- Tab 1: Hasil Tiap Penelitian ---
            tabPanel(
              title = tagList(icon("file-alt"), "Hasil Tiap Penelitian"),
              value = "subtab_hasil_penelitian",
              br(),
              tags$div(
                class = "box-artinya-apa mt-0",
                tags$h6(icon("info-circle"), "💡 Petunjuk Membaca Lencana Kualitas:"),
                tags$span(class = "badge-trust-green mr-2", "🟢 Bisa dipercaya"), "Metode penelitian rapi, angka konsisten, dan data lengkap.", tags$br(),
                tags$span(class = "badge-trust-yellow mr-2 mt-1", "🟡 Hati-hati"), "Ada catatan metodologis kecil atau riset kualitatif/korelasi awal.", tags$br(),
                tags$span(class = "badge-trust-red mr-2 mt-1", "🔴 Kurang meyakinkan ⚠️"), "Terdapat ketidakkonsistenan angka di artikel asli (khususnya Artikel 3 Bali), jadikan sebagai pelengkap saja."
              ),
              fluidRow(
                column(
                  4,
                  selectInput(
                    "filter_data_lokasi",
                    "Pilih Lokasi Penelitian:",
                    choices = c("Semua Lokasi" = "all", sort(unique(articles_data$negara_lokasi))),
                    selected = "all"
                  )
                ),
                column(
                  4,
                  selectInput(
                    "filter_data_kualitas",
                    "Pilih Lencana Kepercayaan:",
                    choices = c("Semua Kualitas" = "all", "🟢 Bisa dipercaya", "🟡 Hati-hati", "🔴 Kurang meyakinkan ⚠️"),
                    selected = "all"
                  )
                ),
                column(
                  4,
                  tags$label("Unduh Data:"),
                  downloadButton("download_dt_a10", "Unduh CSV Tabel Ini", class = "btn-orange btn-block")
                )
              ),
              br(),
              DTOutput("table_10_penelitian")
            ),
            
            # --- Tab 2: Siapa yang Mengisi Survei ---
            tabPanel(
              title = tagList(icon("users"), "Siapa yang Mengisi Survei"),
              value = "subtab_demografi",
              br(),
              p(class = "text-muted", "Tabel profil orang-orang yang menjadi responden survei (usia, jenis kelamin, pendidikan, pekerjaan, dll.) yang dilaporkan di artikel:"),
              fluidRow(
                column(
                  6,
                  selectInput(
                    "filter_demo_studi",
                    "Pilih Penelitian:",
                    choices = c("Semua Penelitian" = "all", sort(unique(sheet_dem$studi))),
                    selected = "all"
                  )
                ),
                column(
                  6,
                  tags$label("Aksi:"),
                  downloadButton("download_dt_demografi", "Unduh CSV Demografi", class = "btn-orange btn-block")
                )
              ),
              br(),
              DTOutput("table_demografi_dt")
            ),
            
            # --- Tab 3: Seberapa Konsisten Pertanyaannya ---
            tabPanel(
              title = tagList(icon("check-double"), "Seberapa Konsisten Pertanyaannya"),
              value = "subtab_reliabilitas",
              br(),
              tags$div(
                class = "box-artinya-apa mt-0",
                tags$h6(icon("lightbulb"), "💡 Apa itu Konsistensi Pertanyaan (Reliabilitas)?"),
                "Uji ini melihat apakah orang yang disurvei menjawab dengan sungguh-sungguh dan pertanyaannya tidak membingungkan. Jika skor Cronbach's Alpha di atas ", tags$b("0,70"), ", artinya pertanyaan kuesioner terbukti konsisten dan dapat dipercaya."
              ),
              downloadButton("download_dt_reliabilitas", "Unduh CSV Konsistensi Pertanyaan", class = "btn-orange mb-3"),
              DTOutput("table_reliabilitas_dt")
            ),
            
            # --- Tab 4: Rata-rata Jawaban ---
            tabPanel(
              title = tagList(icon("calculator"), "Rata-rata Jawaban"),
              value = "subtab_deskriptif",
              br(),
              tags$div(
                class = "box-artinya-apa mt-0",
                tags$h6(icon("chart-bar"), "💡 Membaca Nilai Rata-rata & Keragaman:"),
                "Tabel ini memuat nilai rata-rata (*mean*) dan seberapa beragam jawaban orang (*standar deviasi/SD*) dari hal-hal yang diteliti di Lego-Lego, Bali, dan studi Han dkk."
              ),
              downloadButton("download_dt_deskriptif", "Unduh CSV Rata-rata Jawaban", class = "btn-orange mb-3"),
              DTOutput("table_deskriptif_dt")
            ),
            
            # --- Tab 5: Jawaban Anak Muda di Lego-Lego ---
            tabPanel(
              title = tagList(icon("poll"), "Jawaban Anak Muda di Lego-Lego"),
              value = "subtab_legolego",
              br(),
              tags$div(
                class = "box-artinya-apa mt-0",
                tags$h6(icon("star"), "💡 Data Asli 200 Orang Generasi Z di Makassar:"),
                "Menampilkan sebaran pilihan dari 200 responden untuk 25 butir pertanyaan di tempat wisata kuliner Lego-Lego (skala 1=Sangat Tidak Setuju s.d. 5=Sangat Setuju)."
              ),
              downloadButton("download_dt_legolego", "Unduh CSV Jawaban Lego-Lego", class = "btn-orange mb-3"),
              DTOutput("table_legolego_dt")
            ),
            
            # --- Tab 6: Kamus Kata ---
            tabPanel(
              title = tagList(icon("book"), "Kamus Kata"),
              value = "subtab_kamus",
              br(),
              tags$div(
                class = "box-artinya-apa mt-0",
                tags$h6(icon("language"), "💡 Panduan Bahasa Sederhana:"),
                "Agar laporan akademik ini mudah dipahami oleh semua orang (termasuk anak SMA), berikut adalah terjemahan istilah statistik ke bahasa sehari-hari:"
              ),
              DTOutput("table_kamus_kata")
            )
          )
        )
      )
    ),
    
    # ========================================================
    # MENU C: 📊 GRAFIK — "Lihat Datanya dengan Mudah"
    # ========================================================
    bs4TabItem(
      tabName = "tab_grafik",
      fluidRow(
        bs4Card(
          title = "Visualisasi Data: Memahami Hasil Riset Lewat Gambar",
          status = "success",
          solidHeader = TRUE,
          width = 12,
          collapsible = FALSE,
          
          # 1. KARTU TOP 5 PENGARUH PALING KUAT
          tags$div(
            class = "hero-banner mb-4",
            style = "background: linear-gradient(135deg, #047857 0%, #059669 100%); padding: 22px 28px;",
            tags$h3(class = "hero-title mb-2", icon("trophy"), " 5 Hal Paling Berpengaruh dari Seluruh Penelitian"),
            tags$p(class = "hero-subtitle", "Berikut adalah 5 pengaruh terkuat yang ditemukan dalam artikel ilmiah tentang kuliner halal:")
          ),
          fluidRow(
            column(
              4,
              tags$div(
                class = "star-card star-card-top",
                tags$div(class = "star-rating", "⭐⭐⭐⭐⭐ JUARA 1"),
                tags$div(class = "star-val", "0,996"),
                tags$h6(class = "font-weight-bold text-dark mt-1", "Sikap Positif → Niat Membeli"),
                tags$p(class = "small text-muted mb-0", "Spanyol (Artikel 1): Begitu wisatawan memiliki sikap positif pada halal, niat belinya melonjak hampir 100%.")
              )
            ),
            column(
              4,
              tags$div(
                class = "star-card star-card-top",
                tags$div(class = "star-rating", "⭐⭐⭐⭐⭐ JUARA 2"),
                tags$div(class = "star-val", "0,770"),
                tags$h6(class = "font-weight-bold text-dark mt-1", "Citra Kota Solo → Keaslian Rasa"),
                tags$p(class = "small text-muted mb-0", "Solo (Artikel 2): Reputasi kuliner Solo yang kuat membuat wisatawan yakin akan keaslian rasanya.")
              )
            ),
            column(
              4,
              tags$div(
                class = "star-card star-card-mid",
                tags$div(class = "star-rating", "⭐⭐⭐⭐ JUARA 3"),
                tags$div(class = "star-val", "0,610"),
                tags$h6(class = "font-weight-bold text-dark mt-1", "Kinerja Makanan → Rasa Keterikatan"),
                tags$p(class = "small text-muted mb-0", "Korea Selatan (Artikel 8): Makanan yang bersih dan berlogo halal resmi membuat wisatawan jatuh cinta pada tempat wisata.")
              )
            )
          ),
          fluidRow(
            column(
              6,
              tags$div(
                class = "star-card star-card-mid",
                tags$div(class = "star-rating", "⭐⭐⭐⭐ JUARA 4"),
                tags$div(class = "star-val", "0,538 (Beta 0,533)"),
                tags$h6(class = "font-weight-bold text-dark mt-1", "Ulasan di Internet (E-WOM) → Keinginan Datang"),
                tags$p(class = "small text-muted mb-0", "Lego-Lego Makassar (Artikel 4): Ulasan di media sosial adalah pemicu paling dahsyat bagi anak muda untuk datang makan.")
              )
            ),
            column(
              6,
              tags$div(
                class = "star-card star-card-base",
                tags$div(class = "star-rating", "⭐⭐⭐ JUARA 5"),
                tags$div(class = "star-val", "0,359 (Beta 0,241)"),
                tags$h6(class = "font-weight-bold text-dark mt-1", "Kepedulian pada Halal → Keinginan Datang"),
                tags$p(class = "small text-muted mb-0", "Lego-Lego Makassar (Artikel 4): Makin peduli seseorang pada kehalalan, makin ingin ia datang ke zona kuliner halal.")
              )
            )
          ),
          br(),
          
          # TABSET 8 GRAFIK VISUALISASI
          tabsetPanel(
            id = "tabset_grafik_pilihan",
            type = "pills",
            
            # --- Grafik 1: Pengaruh Tiap Hal (Batang Horizontal) ---
            tabPanel(
              title = tagList(icon("chart-bar"), "1. Seberapa Kuat Pengaruh Tiap Hal?"),
              value = "grafik_batang_pengaruh",
              br(),
              fluidRow(
                column(
                  6,
                  selectInput(
                    "filter_grafik_tipe_efek",
                    "Pilih Jenis Pengukuran:",
                    choices = c("Semua Jenis" = "all", sort(unique(sheet_eff$tipe_efek))),
                    selected = "all"
                  )
                ),
                column(
                  6,
                  selectInput(
                    "filter_grafik_sig",
                    "Pilih Status Hasil:",
                    choices = c("Semua Hasil" = "all", "Signifikan (Terbukti Nyata)" = "Signifikan", "Tidak signifikan" = "Tidak signifikan"),
                    selected = "all"
                  )
                )
              ),
              plotlyOutput("plot_batang_pengaruh", height = "520px"),
              tags$div(
                class = "box-artinya-apa",
                tags$h6(icon("lightbulb"), "💡 Artinya apa?"),
                "Batang yang semakin panjang ke kanan menunjukkan pengaruh yang semakin besar. Warna hijau menandakan pengaruhnya terbukti nyata (*signifikan*), sedangkan warna oranye menandakan pengaruhnya belum cukup kuat secara statistik."
              ),
              p(class = "small text-muted font-italic", "Sumber data: Sheet 10_Data_Efek_Studi dari 10 artikel ilmiah.")
            ),
            
            # --- Grafik 2: Kekuatan Hubungan Antarhal (Lollipop Plot) ---
            tabPanel(
              title = tagList(icon("dot-circle"), "2. Kekuatan Hubungan (Lollipop Plot)"),
              value = "grafik_lollipop",
              br(),
              plotlyOutput("plot_lollipop_pengaruh", height = "520px"),
              tags$div(
                class = "box-artinya-apa",
                tags$h6(icon("lightbulb"), "💡 Artinya apa?"),
                "Titik bulat lollipop di sebelah kanan menunjukkan hal-hal yang memiliki daya dorong paling ampuh dalam mengubah keputusan wisatawan Muslim."
              ),
              p(class = "small text-muted font-italic", "Sumber data: Sheet 10_Data_Efek_Studi.")
            ),
            
            # --- Grafik 3: Batang Bertumpuk Lego-Lego (100% Stacked) ---
            tabPanel(
              title = tagList(icon("layer-group"), "3. Jawaban di Lego-Lego (100% Bertumpuk)"),
              value = "grafik_stacked_lego",
              br(),
              fluidRow(
                column(
                  6,
                  selectInput(
                    "filter_lego_kelompok",
                    "Pilih Kelompok Pertanyaan:",
                    choices = c(
                      "Semua Pertanyaan (25 Item)" = "all",
                      "Kualitas Makanan Halal (X1 - 8 Item)" = "Kuliner Halal (X1)",
                      "Ulasan di Internet / E-WOM (X3 - 8 Item)" = "E-WOM (X3)",
                      "Keinginan Datang / Keputusan Berkunjung (Y - 9 Item)" = "Keputusan Berkunjung (Y)"
                    ),
                    selected = "all"
                  )
                )
              ),
              plotlyOutput("plot_stacked_likert_lego", height = "520px"),
              tags$div(
                class = "box-artinya-apa",
                tags$h6(icon("lightbulb"), "💡 Artinya apa?"),
                "Hampir seluruh batang didominasi warna biru muda (Setuju) dan biru tua (Sangat Setuju). Ini membuktikan anak muda Muslim di Lego-Lego sangat puas dan setuju dengan kualitas kuliner halal serta kepraktisan ulasan online."
              ),
              p(class = "small text-muted font-italic", "Sumber data: Sheet 15_Dist_LegoLego (Survei 200 responden di Lego-Lego Makassar).")
            ),
            
            # --- Grafik 4: Profil Orang yang Mengisi Survei ---
            tabPanel(
              title = tagList(icon("user-friends"), "4. Profil Orang yang Mengisi Survei"),
              value = "grafik_demografi",
              br(),
              fluidRow(
                column(
                  6,
                  selectInput(
                    "filter_demo_grafik_art",
                    "Pilih Penelitian:",
                    choices = c(
                      "Artikel 4: Lego-Lego Makassar (n=200)" = "4",
                      "Artikel 1: Spanyol (n=500)" = "1",
                      "Artikel 6: Korea Street Food (n=142)" = "6",
                      "Artikel 7: Malaysia Pilot (n=100)" = "7",
                      "Artikel 8: Korea Han dkk. (n=326)" = "8",
                      "Artikel 9: Sumatera Barat (n=500)" = "9"
                    ),
                    selected = "4"
                  )
                ),
                column(
                  6,
                  uiOutput("ui_select_demo_var_grafik")
                )
              ),
              plotlyOutput("plot_profil_demografi_bar", height = "360px"),
              tags$div(
                class = "box-artinya-apa",
                tags$h6(icon("lightbulb"), "💡 Artinya apa?"),
                "Grafik ini memperlihatkan latar belakang orang yang disurvei. Di Lego-Lego, responden didominasi oleh perempuan muda Generasi Z yang gemar berburu kuliner lewat rekomendasi media sosial."
              ),
              p(class = "small text-muted font-italic", "Sumber data: Sheet 12_Data_Demografi.")
            ),
            
            # --- Grafik 5: Konsistensi Pertanyaan Antarpenelitian ---
            tabPanel(
              title = tagList(icon("tasks"), "5. Konsistensi Pertanyaan (Alpha)"),
              value = "grafik_alpha_bar",
              br(),
              plotlyOutput("plot_alpha_semua", height = "460px"),
              tags$div(
                class = "box-artinya-apa",
                tags$h6(icon("lightbulb"), "💡 Artinya apa?"),
                "Semua batang berada jauh di atas garis oranye putus-putus (ambang batas 0,70). Ini menunjukkan pertanyaan dalam kuesioner penelitian sangat konsisten dan tidak ambigu."
              ),
              p(class = "small text-muted font-italic", "Sumber data: Sheet 13_Data_Reliabilitas.")
            ),
            
            # --- Grafik 6: Di Mana Saja Penelitian Dilakukan? ---
            tabPanel(
              title = tagList(icon("map-marked-alt"), "6. Lokasi Penelitian & Sampel"),
              value = "grafik_lokasi",
              br(),
              fluidRow(
                column(
                  7,
                  plotlyOutput("plot_lokasi_penelitian_bar", height = "360px")
                ),
                column(
                  5,
                  plotlyOutput("plot_lokasi_responden_pie", height = "360px")
                )
              ),
              tags$div(
                class = "box-artinya-apa",
                tags$h6(icon("globe"), "💡 Artinya apa?"),
                "Indonesia menyumbang penelitian terbanyak (Makassar, Solo, Bali, Sumbar, Yogyakarta). Namun penelitian di negara minoritas Muslim (Jepang, Spanyol, Korea Selatan) memberikan pelajaran berharga tentang betapa pentingnya kejelasan sertifikat halal bagi turis Muslim."
              ),
              p(class = "small text-muted font-italic", "Sumber data: Sheet 1_Analisis_10_Artikel & Sheet 10_Data_Efek_Studi.")
            ),
            
            # --- Grafik 7: Peta Hubungan Antarhal (Heatmap) ---
            tabPanel(
              title = tagList(icon("th-large"), "7. Peta Hubungan (Heatmap)"),
              value = "grafik_heatmap",
              br(),
              tags$h6(class = "font-weight-bold text-success mb-2", "Hubungan Erat Antarhal pada Street Food di Korea Selatan (Artikel 6)"),
              plotlyOutput("plot_heatmap_a6", height = "360px"),
              tags$div(
                class = "box-artinya-apa",
                tags$h6(icon("lightbulb"), "💡 Artinya apa?"),
                "Warna yang semakin hijau pekat menunjukkan hubungan yang semakin erat. Di Korea, sikap positif dan norma sosial berjalan beriringan dengan niat membeli makanan halal di jalanan."
              ),
              p(class = "small text-muted font-italic", "Sumber data: Estem Journal of Social Sciences (Artikel 6).")
            ),
            
            # --- Grafik 8: Tren Wisatawan Muslim Dunia ---
            tabPanel(
              title = tagList(icon("chart-line"), "8. Tren Wisatawan Muslim Dunia"),
              value = "grafik_tren_dunia",
              br(),
              plotlyOutput("plot_tren_wisatawan_menu_grafik", height = "360px"),
              tags$div(
                class = "box-artinya-apa",
                tags$h6(icon("lightbulb"), "💡 Artinya apa?"),
                "Jumlah pelancong Muslim dunia melonjak dari 121 juta (2016) menjadi 140 juta (2018). Kenaikan ini membuktikan pasar kuliner ramah Muslim memiliki prospek masa depan yang cerah."
              ),
              p(class = "small text-muted font-italic", "Sumber data: DinarStandard / GMTI dikutip di Artikel 10 (Yogyakarta).")
            )
          )
        )
      )
    ),
    
    # ========================================================
    # MENU D: 🔍 APA YANG PALING BERPENGARUH?
    # ========================================================
    bs4TabItem(
      tabName = "tab_pengaruh",
      fluidRow(
        bs4Card(
          title = "Mencari Tahu Apa yang Paling Membuat Orang Ingin Berkunjung",
          status = "primary",
          solidHeader = TRUE,
          width = 12,
          collapsible = FALSE,
          
          # Kalimat Pembuka Wajib
          tags$div(
            class = "hero-banner mb-4",
            style = "background: linear-gradient(135deg, #047857 0%, #065F46 100%); padding: 22px 28px;",
            tags$h3(class = "hero-title mb-2", icon("search"), " Apa Rahasia Penentu Keinginan Datang?"),
            tags$p(
              class = "hero-subtitle",
              "Kami mencari tahu: dari makanan halal, kepedulian pada halal, dan ulasan orang lain, mana yang paling membuat anak muda Muslim ingin datang?"
            )
          ),
          
          # Pilihan Mode (Mode 1: Hasil Penelitian vs Mode 2: Upload Survei)
          tags$div(
            class = "p-3 bg-light rounded border mb-4",
            radioButtons(
              "pilih_mode_analisis",
              label = tags$span(style = "font-weight: 800; font-size: 1.05rem; color: #047857;", icon("toggle-on"), " Pilih Sumber Analisis:"),
              choices = c(
                "Mode 1: Hasil Penelitian yang Sudah Ada (Artikel 4 Lego-Lego Makassar)" = "mode_artikel",
                "Mode 2: Analisis Survei Sendiri (Upload File CSV Kuesioner)" = "mode_upload"
              ),
              selected = "mode_artikel",
              inline = TRUE
            )
          ),
          
          # --- KONTEN MODE 1: HASIL PENELITIAN ARTIKEL 4 ---
          conditionalPanel(
            condition = "input.pilih_mode_analisis == 'mode_artikel'",
            
            # Label Wajib Dikutip
            tags$div(
              class = "alert alert-success",
              style = "border-radius: 14px; font-size: 0.92rem;",
              icon("check-circle"),
              tags$b(" Bukti Terlapor Resmi: "),
              "Hasil dikutip dari penelitian Lego-Lego (Artikel 4 oleh Deviyanti dkk., 2024), bukan dihitung ulang dari gabungan data. Survei dilakukan pada 200 anak muda Generasi Z Muslim di kawasan kuliner Lego-Lego (Zona KHAS), Sulawesi Selatan."
            ),
            
            # 3 KARTU BINTANG WAJIB
            fluidRow(
              column(
                4,
                tags$div(
                  class = "star-card star-card-top",
                  tags$div(class = "star-rating", "⭐⭐⭐⭐⭐ PALING KUAT"),
                  tags$div(class = "star-val", "0,538"),
                  tags$h5(class = "font-weight-bold text-dark mt-1", "Ulasan dan Cerita Orang Lain di Internet"),
                  tags$p(class = "text-muted small", "Nilai pengaruh: 0,538 (Beta 0,533). Pengaruh nyata (p < 0,001)."),
                  tags$p(class = "small text-dark mb-0", "Cerita jujur dan review foto/video di media sosial adalah pemicu nomor satu yang membuat anak muda tergiur datang.")
                )
              ),
              column(
                4,
                tags$div(
                  class = "star-card star-card-mid",
                  tags$div(class = "star-rating", "⭐⭐⭐ CUKUP KUAT"),
                  tags$div(class = "star-val", "0,359"),
                  tags$h5(class = "font-weight-bold text-dark mt-1", "Seberapa Peduli Orang pada Kehalalan"),
                  tags$p(class = "text-muted small", "Nilai pengaruh: 0,359 (Beta 0,241). Pengaruh nyata (p < 0,001)."),
                  tags$p(class = "small text-dark mb-0", "Prinsip keagamaan dan kehati-hatian mengonsumsi makanan halal mendorong orang memilih kawasan kuliner resmi.")
                )
              ),
              column(
                4,
                tags$div(
                  class = "star-card star-card-base",
                  tags$div(class = "star-rating", "⭐⭐ PENGARUH POSITIF"),
                  tags$div(class = "star-val", "0,162"),
                  tags$h5(class = "font-weight-bold text-dark mt-1", "Kualitas Makanan Halal"),
                  tags$p(class = "text-muted small", "Nilai pengaruh: 0,162 (Beta 0,163). Pengaruh nyata (p = 0,001)."),
                  tags$p(class = "small text-dark mb-0", "Keberadaan menu halal yang bersih dan sehat melengkapi alasan wisatawan untuk datang.")
                )
              )
            ),
            
            # Grafik Batang Pengaruh Ketiga Hal
            fluidRow(
              column(
                7,
                bs4Card(
                  title = "Mana yang Pengaruhnya Paling Kuat? (Diurutkan)",
                  status = "success",
                  width = 12,
                  plotlyOutput("plot_a4_pengaruh_bar", height = "300px"),
                  p(class = "small text-muted font-italic mt-1", "Diurutkan dari koefisien terbesar berdasarkan hasil regresi Artikel 4.")
                )
              ),
              column(
                5,
                bs4Card(
                  title = "Seberapa Lengkap Penjelasannya?",
                  status = "primary",
                  width = 12,
                  plotlyOutput("plot_a4_pie_penjelasan", height = "300px")
                )
              )
            ),
            
            # Kotak Kesimpulan Bahasa Sehari-hari
            tags$div(
              class = "box-artinya-apa",
              style = "font-size: 1rem; border-left-width: 6px;",
              tags$h5(class = "font-weight-bold mb-2", icon("comment-dots"), " Kesimpulan Sederhana:"),
              "Orang paling terdorong datang karena ulasan dan cerita orang lain di internet. Jadi promosi lewat cerita dan ulasan pengunjung jauh lebih memikat anak muda daripada sekadar pasang logo halal."
            ),
            
            # Perbandingan Singkat dengan Penelitian Lain
            tags$h5(class = "font-weight-bold text-dark mt-4 mb-3", icon("balance-scale"), " Perbandingan Singkat dengan Penelitian Lain"),
            fluidRow(
              column(
                4,
                tags$div(
                  class = "p-3 bg-white rounded border h-100",
                  tags$h6(class = "font-weight-bold text-success", "Lego-Lego Makassar (Artikel 4)"),
                  tags$p(class = "small text-muted", "Ketiga hal di atas bersama-sama mampu menjelaskan ", tags$b("65%"), " alasan mengapa anak muda ingin berkunjung.")
                )
              ),
              column(
                4,
                tags$div(
                  class = "p-3 bg-white rounded border h-100",
                  tags$h6(class = "font-weight-bold text-primary", "Tokyo, Jepang (Artikel 5)"),
                  tags$p(class = "small text-muted", "Informasi wisata kuliner halal mampu menjelaskan ", tags$b("55%"), " minat wisatawan Muslim Indonesia untuk berlibur ke Tokyo.")
                )
              ),
              column(
                4,
                tags$div(
                  class = "p-3 bg-white rounded border h-100",
                  tags$h6(class = "font-weight-bold text-danger", "Denpasar, Bali (Artikel 3) ⚠️"),
                  tags$p(class = "small text-muted", "Menjelaskan ", tags$b("33%"), " minat berkunjung, namun diberi tanda ⚠️ ", tags$b("Angkanya kurang meyakinkan, jadikan pelengkap saja"), " karena ada pertentangan angka di artikel aslinya.")
                )
              )
            ),
            
            # Status Hipotesis dengan Ikon Checklist
            tags$h5(class = "font-weight-bold text-dark mt-4 mb-2", icon("check-square"), " Bukti Hipotesis Penelitian"),
            tags$ul(
              class = "list-group mb-3",
              tags$li(class = "list-group-item d-flex justify-content-between align-items-center", "Kualitas makanan halal membuat orang ingin datang", tags$span(class = "badge badge-success", "✅ Terbukti Berpengaruh")),
              tags$li(class = "list-group-item d-flex justify-content-between align-items-center", "Kepedulian pada halal membuat orang ingin datang", tags$span(class = "badge badge-success", "✅ Terbukti Berpengaruh")),
              tags$li(class = "list-group-item d-flex justify-content-between align-items-center", "Ulasan dan cerita di internet membuat orang ingin datang", tags$span(class = "badge badge-success", "✅ Terbukti Paling Kuat")),
              tags$li(class = "list-group-item d-flex justify-content-between align-items-center", "Ketiga hal tersebut secara bersama-sama menentukan keinginan datang", tags$span(class = "badge badge-success", "✅ Terbukti Kompak Bersama"))
            )
          ),
          
          # --- KONTEN MODE 2: ANALISIS SURVEI SENDIRI (UPLOAD CSV) ---
          conditionalPanel(
            condition = "input.pilih_mode_analisis == 'mode_upload'",
            
            tags$div(
              class = "alert alert-info",
              style = "border-radius: 14px;",
              icon("upload"),
              tags$b(" Fitur Uji Survei Sendiri: "),
              "Unggah file CSV survei Anda untuk mencari tahu faktor mana yang paling mendorong orang datang pada data Anda sendiri. Gunakan tombol di bawah jika Anda belum memiliki contoh data survei."
            ),
            
            fluidRow(
              column(
                6,
                fileInput(
                  "file_survei_upload",
                  "Pilih File CSV Survei:",
                  accept = c(".csv"),
                  buttonLabel = "Pilih Berkas...",
                  placeholder = "Belum ada file dipilih"
                )
              ),
              column(
                6,
                tags$label("Belum punya data untuk uji coba?"),
                tags$div(
                  downloadButton("download_contoh_survei", "Unduh Contoh Data Survei (.csv)", class = "btn-orange btn-block")
                )
              )
            ),
            
            uiOutput("ui_hasil_upload_regresi")
          ),
          
          # --- PANEL KHUSUS: 🎓 UNTUK DOSEN / PENGUJI ---
          tags$div(
            class = "card-dosen",
            tags$div(
              class = "d-flex justify-content-between align-items-center cursor-pointer",
              tags$span(class = "card-dosen-title", icon("graduation-cap"), "🎓 Untuk Dosen / Penguji (Detail Teknis & Rumus Lengkap)")
            ),
            tags$p(class = "small text-muted mt-2", "Bagian ini khusus menyajikan parameter statistik formal bagi penguji atau dosen pembimbing:"),
            
            # Rumus Regresi
            tags$div(
              class = "formula-box",
              tags$div(class = "formula-text", "Y = 2,929 + 0,162(X1) + 0,359(X2) + 0,538(X3)"),
              tags$small("Y: Keputusan Berkunjung | X1: Kuliner Halal | X2: Kesadaran Halal | X3: E-WOM | n = 200")
            ),
            
            # Parameter Uji
            fluidRow(
              column(3, tags$div(class = "p-2 bg-white rounded border text-center", tags$small("R-Squared"), tags$h5(class = "font-weight-bold mb-0", "0,651"))),
              column(3, tags$div(class = "p-2 bg-white rounded border text-center", tags$small("Adjusted R²"), tags$h5(class = "font-weight-bold mb-0", "0,645"))),
              column(3, tags$div(class = "p-2 bg-white rounded border text-center", tags$small("F-Hitung (sig 0,000)"), tags$h5(class = "font-weight-bold mb-0", "122,937"))),
              column(3, tags$div(class = "p-2 bg-white rounded border text-center", tags$small("Std. Error Estimasi"), tags$h5(class = "font-weight-bold mb-0", "2,81764")))
            ),
            br(),
            tags$h6(class = "font-weight-bold text-dark", "Tabel Koefisien Regresi Terlapor (SPSS 29):"),
            DTOutput("table_dosen_koefisien"),
            br(),
            uiOutput("ui_dosen_uji_asumsi_upload")
          )
        )
      )
    ),
    
    # ========================================================
    # MENU E: 💡 PELUANG BISNIS — "Bisnis dan Peluangnya"
    # ========================================================
    bs4TabItem(
      tabName = "tab_bisnis",
      fluidRow(
        bs4Card(
          title = "Peluang Bisnis: Halal Culinary Trail",
          status = "success",
          solidHeader = TRUE,
          width = 12,
          collapsible = FALSE,
          
          # Banner Ide Utama
          tags$div(
            class = "hero-banner mb-4",
            style = "background: linear-gradient(135deg, #065F46 0%, #047857 100%); padding: 24px 30px;",
            tags$span(class = "badge-pill-halal mb-2", icon("compass"), " Usulan Bentuk Bisnis"),
            tags$h2(class = "hero-title mb-2", "Halal Culinary Trail"),
            tags$p(
              class = "hero-subtitle",
              "Aplikasi dan website peta direktori kuliner halal terpercaya yang membantu wisatawan Muslim makan dengan tenang dan memajukan pelaku UMKM kuliner lokal."
            )
          ),
          
          # Fitur yang Direncanakan (Tanpa rating & harga palsu)
          tags$h5(class = "font-weight-bold text-dark mb-3", icon("mobile-alt"), " Fitur yang Direncanakan"),
          fluidRow(
            column(
              4,
              tags$div(
                class = "card p-3 h-100",
                tags$div(class = "d-flex align-items-center mb-2", tags$i(class = "fas fa-certificate fa-2x text-success mr-2"), tags$h6(class = "font-weight-bold mb-0", "Label Halal Terverifikasi")),
                tags$p(class = "small text-muted mb-0", "Menampilkan status sertifikat halal resmi dari BPJPH/LPPOM MUI agar wisatawan tidak ragu.")
              )
            ),
            column(
              4,
              tags$div(
                class = "card p-3 h-100",
                tags$div(class = "d-flex align-items-center mb-2", tags$i(class = "fas fa-comments fa-2x text-primary mr-2"), tags$h6(class = "font-weight-bold mb-0", "Ulasan Asli Pengunjung")),
                tags$p(class = "small text-muted mb-0", "Kumpulan cerita jujur, foto makanan, dan pengalaman wisatawan lain di media sosial (E-WOM).")
              )
            ),
            column(
              4,
              tags$div(
                class = "card p-3 h-100",
                tags$div(class = "d-flex align-items-center mb-2", tags$i(class = "fas fa-map-marker-alt fa-2x text-danger mr-2"), tags$h6(class = "font-weight-bold mb-0", "Petunjuk Lokasi & Rute")),
                tags$p(class = "small text-muted mb-0", "Peta jalan yang jelas dan mudah dijangkau bagi wisatawan yang baru pertama kali datang ke kota tersebut.")
              )
            )
          ),
          fluidRow(
            class = "mt-3",
            column(
              6,
              tags$div(
                class = "card p-3 h-100",
                tags$div(class = "d-flex align-items-center mb-2", tags$i(class = "fas fa-utensils fa-2x text-warning mr-2"), tags$h6(class = "font-weight-bold mb-0", "Informasi Bahan & Dapur")),
                tags$p(class = "small text-muted mb-0", "Keterangan asal bahan makanan dan kebersihan tempat masak (terinspirasi dari temuan riset Han dkk.).")
              )
            ),
            column(
              6,
              tags$div(
                class = "card p-3 h-100",
                tags$div(class = "d-flex align-items-center mb-2", tags$i(class = "fas fa-mosque fa-2x text-success mr-2"), tags$h6(class = "font-weight-bold mb-0", "Fasilitas Ramah Muslim")),
                tags$p(class = "small text-muted mb-0", "Petunjuk mushola terdekat, kran wudhu bersih, dan arah kiblat di sekitar lokasi makan.")
              )
            )
          ),
          br(),
          
          # TABEL PELUANG BISNIS (3 Kolom Wajib)
          tags$h5(class = "font-weight-bold text-dark mb-2", icon("table"), " Tabel Peluang Bisnis Kuliner Halal"),
          tags$div(
            class = "alert alert-warning py-2 mb-3",
            style = "border-radius: 12px; font-size: 0.88rem;",
            icon("exclamation-triangle"),
            tags$b(" Catatan Penting: "),
            "Semua bentuk bisnis dan sumber pendapatan di bawah berstatus ",
            tags$b("'Usulan penyusun, belum diuji di penelitian'"),
            ", disusun berdasarkan pola kebutuhan nyata dari hasil 10 artikel."
          ),
          DTOutput("table_peluang_3_kolom"),
          br(),
          
          # BUSINESS MODEL CANVAS (9 KOTAK VISUAL)
          tags$h5(class = "font-weight-bold text-dark mt-4 mb-3", icon("th"), " Business Model Canvas (9 Kotak)"),
          fluidRow(
            column(
              3,
              tags$div(
                class = "bmc-grid-card",
                tags$div(class = "bmc-grid-title", tags$i(class = "fas fa-handshake"), bmc_9_blok$mitra_utama$nama),
                tags$ul(class = "bmc-grid-items", lapply(bmc_9_blok$mitra_utama$poin, tags$li))
              )
            ),
            column(
              3,
              tags$div(
                class = "bmc-grid-card mb-3",
                tags$div(class = "bmc-grid-title", tags$i(class = "fas fa-tasks"), bmc_9_blok$aktivitas_utama$nama),
                tags$ul(class = "bmc-grid-items", lapply(bmc_9_blok$aktivitas_utama$poin, tags$li))
              ),
              tags$div(
                class = "bmc-grid-card",
                tags$div(class = "bmc-grid-title", tags$i(class = "fas fa-cubes"), bmc_9_blok$sumber_daya$nama),
                tags$ul(class = "bmc-grid-items", lapply(bmc_9_blok$sumber_daya$poin, tags$li))
              )
            ),
            column(
              3,
              tags$div(
                class = "bmc-grid-card",
                tags$div(class = "bmc-grid-title", tags$i(class = "fas fa-gem"), bmc_9_blok$proposisi_nilai$nama),
                tags$ul(class = "bmc-grid-items", lapply(bmc_9_blok$proposisi_nilai$poin, tags$li))
              )
            ),
            column(
              3,
              tags$div(
                class = "bmc-grid-card mb-3",
                tags$div(class = "bmc-grid-title", tags$i(class = "fas fa-heart"), bmc_9_blok$hubungan_pelanggan$nama),
                tags$ul(class = "bmc-grid-items", lapply(bmc_9_blok$hubungan_pelanggan$poin, tags$li))
              ),
              tags$div(
                class = "bmc-grid-card",
                tags$div(class = "bmc-grid-title", tags$i(class = "fas fa-route"), bmc_9_blok$saluran$nama),
                tags$ul(class = "bmc-grid-items", lapply(bmc_9_blok$saluran$poin, tags$li))
              )
            )
          ),
          fluidRow(
            class = "mt-3",
            column(
              4,
              tags$div(
                class = "bmc-grid-card",
                tags$div(class = "bmc-grid-title", tags$i(class = "fas fa-users"), bmc_9_blok$segmen_pelanggan$nama),
                tags$ul(class = "bmc-grid-items", lapply(bmc_9_blok$segmen_pelanggan$poin, tags$li))
              )
            ),
            column(
              4,
              tags$div(
                class = "bmc-grid-card",
                tags$div(class = "bmc-grid-title", tags$i(class = "fas fa-file-invoice-dollar"), bmc_9_blok$struktur_biaya$nama),
                tags$ul(class = "bmc-grid-items", lapply(bmc_9_blok$struktur_biaya$poin, tags$li))
              )
            ),
            column(
              4,
              tags$div(
                class = "bmc-grid-card",
                tags$div(class = "bmc-grid-title", tags$i(class = "fas fa-money-bill-wave"), bmc_9_blok$sumber_pendapatan$nama),
                tags$ul(class = "bmc-grid-items", lapply(bmc_9_blok$sumber_pendapatan$poin, tags$li))
              )
            )
          ),
          br(),
          
          # ROADMAP PENGEMBANGAN 4 TAHAP
          tags$h5(class = "font-weight-bold text-dark mt-4 mb-3", icon("road"), " Roadmap Pengembangan Bisnis (Bertahap)"),
          fluidRow(
            column(
              3,
              tags$div(
                class = "p-3 bg-white rounded border h-100",
                tags$span(class = "badge badge-success mb-2", "Tahap 1: Bulan 1-6"),
                tags$h6(class = "font-weight-bold text-dark", "Pilot 1 Kota"),
                tags$p(class = "small text-muted mb-0", "Uji coba di 1 kota (misal Makassar Lego-Lego atau Solo) merangkul 20–50 UMKM pilihan.")
              )
            ),
            column(
              3,
              tags$div(
                class = "p-3 bg-white rounded border h-100",
                tags$span(class = "badge badge-info mb-2", "Tahap 2: Bulan 7-12"),
                tags$h6(class = "font-weight-bold text-dark", "Verifikasi & Ulasan"),
                tags$p(class = "small text-muted mb-0", "Meluncurkan sistem ulasan komunitas terverifikasi GPS dan stiker barcode sertifikat halal.")
              )
            ),
            column(
              3,
              tags$div(
                class = "p-3 bg-white rounded border h-100",
                tags$span(class = "badge badge-primary mb-2", "Tahap 3: Tahun ke-2"),
                tags$h6(class = "font-weight-bold text-dark", "Paket Wisata & Hotel"),
                tags$p(class = "small text-muted mb-0", "Bekerja sama dengan hotel ramah Muslim dan dinas pariwisata untuk bundling wisata kuliner.")
              )
            ),
            column(
              3,
              tags$div(
                class = "p-3 bg-white rounded border h-100",
                tags$span(class = "badge badge-warning mb-2", "Tahap 4: Tahun ke-3"),
                tags$h6(class = "font-weight-bold text-dark", "Perluasan Kota"),
                tags$p(class = "small text-muted mb-0", "Perluasan ke 10 kota destinasi halal nasional dan panduan kuliner outbound ke Tokyo, Seoul, Barcelona.")
              )
            )
          ),
          br(),
          
          # TABEL: "Yang Kami Temukan -> Yang Sebaiknya Dilakukan"
          tags$h5(class = "font-weight-bold text-dark mt-4 mb-2", icon("link"), " Yang Kami Temukan → Yang Sebaiknya Dilakukan"),
          DTOutput("table_temuan_ke_aksi"),
          br(),
          
          # DAFTAR RISIKO DAN KETERBATASAN
          tags$h5(class = "font-weight-bold text-dark mt-4 mb-2", icon("exclamation-circle"), " Daftar Risiko dan Keterbatasan Data"),
          DTOutput("table_risiko_bisnis"),
          br(),
          
          # KESIMPULAN PENUTUP WAJIB
          tags$div(
            class = "hero-banner mt-4",
            style = "background: linear-gradient(135deg, #047857 0%, #064E3B 100%); padding: 26px 32px;",
            tags$h4(class = "hero-title mb-2", icon("quote-left"), " Kesimpulan Akhir:"),
            tags$p(
              class = "hero-subtitle",
              "\"Jumlah wisatawan Muslim dunia naik dari 121 juta (2016) menjadi 140 juta (2018), menurut data yang dikutip di penelitian Yogyakarta. Tapi masih banyak orang ragu soal keaslian halal dan kekurangan informasi. Di situlah peluang bisnisnya: membantu orang makan dengan tenang, dan membantu pemilik usaha berkembang.\""
            )
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------
# 4. SHINY UI SPECIFICATION
# ------------------------------------------------------------
ui <- bs4DashPage(
  title = "Jejak Kuliner Halal untuk Wisatawan Muslim",
  header = navbar,
  sidebar = sidebar,
  body = body,
  footer = bs4DashFooter(
    left = tagList(
      icon("utensils", class = "text-success mr-1"),
      tags$b("Jejak Kuliner Halal untuk Wisatawan Muslim"),
      " — Analisis 10 Artikel Penelitian Wisata Kuliner Halal"
    ),
    right = tagList(
      tags$span(class = "badge badge-success mr-1", "bs4Dash & R Shiny"),
      tags$span(class = "badge badge-warning", "Paket Analisis Resmi")
    )
  ),
  dark = NULL,
  scrollToTop = TRUE
)

# ------------------------------------------------------------
# 5. SERVER LOGIC
# ------------------------------------------------------------
server <- function(input, output, session) {
  
  # ==========================================================
  # SERVER MENU A: BERANDA
  # ==========================================================
  
  output$plot_tren_wisatawan_beranda <- renderPlotly({
    p <- ggplot(tren_wisatawan_dunia, aes(
      x = factor(Tahun),
      y = `Jumlah Wisatawan Muslim Dunia (Juta Orang)`,
      group = 1,
      text = paste0("Tahun: ", Tahun, "<br>Wisatawan: ", `Jumlah Wisatawan Muslim Dunia (Juta Orang)`, " Juta Orang<br>Pertumbuhan: ", Pertumbuhan)
    )) +
      geom_line(color = "#059669", linewidth = 2.5) +
      geom_point(color = "#F97316", size = 6) +
      geom_text(aes(label = paste0(`Jumlah Wisatawan Muslim Dunia (Juta Orang)`, " Jt")), vjust = -1.2, fontface = "bold", size = 4, color = "#047857") +
      ylim(100, 160) +
      labs(x = "Tahun", y = "Juta Orang") +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold")
      )
    
    ggplotly(p, tooltip = "text")
  })
  
  # ==========================================================
  # SERVER MENU B: DATA
  # ==========================================================
  
  # Tab 1: Tabel 10 Penelitian
  filtered_a10 <- reactive({
    df <- articles_data
    if (!is.null(input$filter_data_lokasi) && input$filter_data_lokasi != "all") {
      df <- df %>% filter(negara_lokasi == input$filter_data_lokasi)
    }
    if (!is.null(input$filter_data_kualitas) && input$filter_data_kualitas != "all") {
      df <- df %>% filter(kualitas_lencana == input$filter_data_kualitas)
    }
    df
  })
  
  output$table_10_penelitian <- renderDT({
    dat <- filtered_a10() %>%
      transmute(
        `No` = artikel_no,
        `Judul Penelitian` = judul,
        `Lokasi` = negara_lokasi,
        `Metode` = metode,
        `Orang Disurvei` = ifelse(is.na(n), "Kualitatif", paste(n, "orang")),
        `Hal yang Diteliti` = variabel_diteliti,
        `Temuan Sederhana` = temuan_sederhana,
        `Status Kepercayaan` = kualitas_lencana,
        `Bukti` = bukti_halaman
      )
    
    datatable(
      dat,
      rownames = FALSE,
      filter = "top",
      options = list(
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel"),
        pageLength = 10,
        scrollX = TRUE,
        autoWidth = TRUE,
        language = list(search = "Cari kata:")
      )
    )
  })
  
  output$download_dt_a10 <- downloadHandler(
    filename = function() paste0("data_10_penelitian_kuliner_halal_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(articles_data, file)
  )
  
  # Tab 2: Demografi Responden
  filtered_demografi <- reactive({
    df <- sheet_dem
    if (!is.null(input$filter_demo_studi) && input$filter_demo_studi != "all") {
      df <- df %>% filter(studi == input$filter_demo_studi)
    }
    df
  })
  
  output$table_demografi_dt <- renderDT({
    datatable(
      filtered_demografi(),
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"))
    )
  })
  
  output$download_dt_demografi <- downloadHandler(
    filename = function() paste0("data_demografi_responden_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(sheet_dem, file)
  )
  
  # Tab 3: Reliabilitas
  output$table_reliabilitas_dt <- renderDT({
    datatable(
      sheet_rel,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"))
    )
  })
  
  output$download_dt_reliabilitas <- downloadHandler(
    filename = function() paste0("data_konsistensi_kuesioner_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(sheet_rel, file)
  )
  
  # Tab 4: Deskriptif
  output$table_deskriptif_dt <- renderDT({
    datatable(
      sheet_dsc,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"))
    )
  })
  
  output$download_dt_deskriptif <- downloadHandler(
    filename = function() paste0("data_rata_rata_jawaban_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(sheet_dsc, file)
  )
  
  # Tab 5: Lego-Lego
  output$table_legolego_dt <- renderDT({
    datatable(
      sheet_lego,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"))
    )
  })
  
  output$download_dt_legolego <- downloadHandler(
    filename = function() paste0("data_jawaban_legolego_makassar_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(sheet_lego, file)
  )
  
  # Tab 6: Kamus Kata
  output$table_kamus_kata <- renderDT({
    datatable(
      kamus_kata,
      rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE, dom = "tip")
    )
  })
  
  # ==========================================================
  # SERVER MENU C: GRAFIK VISUAL
  # ==========================================================
  
  # 1. Batang Horizontal Pengaruh Tiap Hal
  filtered_eff_grafik <- reactive({
    df <- sheet_eff
    if (!is.null(input$filter_grafik_tipe_efek) && input$filter_grafik_tipe_efek != "all") {
      df <- df %>% filter(tipe_efek == input$filter_grafik_tipe_efek)
    }
    if (!is.null(input$filter_grafik_sig) && input$filter_grafik_sig != "all") {
      df <- df %>% filter(keputusan_penulis == input$filter_grafik_sig)
    }
    df
  })
  
  output$plot_batang_pengaruh <- renderPlotly({
    df <- filtered_eff_grafik()
    validate(need(nrow(df) > 0, "Data belum tersedia untuk kriteria pilihan ini."))
    
    df <- df %>%
      mutate(
        label_plot = paste0("A", artikel_no, " · ", prediktor, " → ", outcome),
        warna_bar = ifelse(keputusan_penulis == "Signifikan", "#059669", "#F97316")
      )
    
    p <- ggplot(df, aes(
      x = reorder(label_plot, nilai),
      y = nilai,
      text = paste0(
        "Penelitian: A", artikel_no, " (", studi, ")",
        "<br>Hal yang Memengaruhi: ", prediktor,
        "<br>Hal yang Dipengaruhi: ", outcome,
        "<br>Kekuatan Pengaruh: ", round(nilai, 3),
        "<br>Status Hasil: ", keputusan_penulis,
        "<br>Halaman Buku: ", halaman_bukti
      )
    )) +
      geom_col(fill = df$warna_bar, width = 0.72) +
      geom_text(aes(label = round(nilai, 2)), hjust = -0.15, size = 3.2, fontface = "bold") +
      coord_flip() +
      labs(x = NULL, y = "Nilai Kekuatan Pengaruh (Beta / Koefisien)") +
      theme_minimal(base_size = 11) +
      theme(panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
  
  # 2. Lollipop Plot
  output$plot_lollipop_pengaruh <- renderPlotly({
    df <- sheet_eff %>%
      slice_max(order_by = abs(nilai), n = 20) %>%
      mutate(
        label_plot = paste0("A", artikel_no, " · ", prediktor, " → ", outcome),
        warna_dot = ifelse(keputusan_penulis == "Signifikan", "#059669", "#F97316")
      )
    
    p <- ggplot(df, aes(
      x = reorder(label_plot, nilai),
      y = nilai,
      text = paste0("Studi: ", studi, "<br>Pengaruh: ", round(nilai, 3), "<br>Hasil: ", keputusan_penulis)
    )) +
      geom_segment(aes(x = reorder(label_plot, nilai), xend = reorder(label_plot, nilai), y = 0, yend = nilai), color = "#CBD5E1", linewidth = 1) +
      geom_point(color = df$warna_dot, size = 5) +
      coord_flip() +
      labs(x = NULL, y = "Kekuatan Hubungan (20 Teratas)") +
      theme_minimal(base_size = 11)
    
    ggplotly(p, tooltip = "text")
  })
  
  # 3. Stacked Likert Lego-Lego
  filtered_lego_sub <- reactive({
    df <- sheet_lego
    # Kolom STS, TS, N, S, SS
    if (!is.null(input$filter_lego_kelompok) && input$filter_lego_kelompok != "all") {
      df <- df %>% filter(konstruk == input$filter_lego_kelompok)
    }
    df
  })
  
  output$plot_stacked_likert_lego <- renderPlotly({
    df <- filtered_lego_sub()
    validate(need(nrow(df) > 0, "Data belum tersedia."))
    
    # Kolom STS(1) atau STS
    cols_check <- names(df)
    c_sts <- cols_check[grepl("^STS", cols_check)][1]
    c_ts  <- cols_check[grepl("^TS", cols_check)][1]
    c_n   <- cols_check[grepl("^N", cols_check)][1]
    c_s   <- cols_check[grepl("^S\\(", cols_check) | cols_check == "S"][1]
    c_ss  <- cols_check[grepl("^SS", cols_check)][1]
    
    long_df <- df %>%
      select(konstruk, no_item, pernyataan, all_of(c(c_sts, c_ts, c_n, c_s, c_ss))) %>%
      rename(STS = !!c_sts, TS = !!c_ts, N = !!c_n, S = !!c_s, SS = !!c_ss) %>%
      pivot_longer(cols = c(STS, TS, N, S, SS), names_to = "pilihan", values_to = "orang") %>%
      mutate(
        pilihan = factor(pilihan, levels = c("STS", "TS", "N", "S", "SS")),
        label_tanya = paste0("Item ", no_item, " (", substr(konstruk, 1, 10), ")")
      )
    
    p <- ggplot(long_df, aes(
      x = label_tanya,
      y = orang,
      fill = pilihan,
      text = paste0("Pertanyaan: ", pernyataan, "<br>Pilihan: ", pilihan, "<br>Jumlah: ", orang, " orang (", round(orang/2, 1), "%)")
    )) +
      geom_col(position = "fill", width = 0.72) +
      coord_flip() +
      scale_y_continuous(labels = scales::percent) +
      scale_fill_manual(
        values = c("STS" = "#EF4444", "TS" = "#F97316", "N" = "#E2E8F0", "S" = "#34D399", "SS" = "#059669"),
        labels = c("Sangat Tidak Setuju", "Tidak Setuju", "Netral", "Setuju", "Sangat Setuju")
      ) +
      labs(x = NULL, y = "Proporsi Pilihan Responden (100% Bertumpuk)", fill = "Pilihan Jawaban:") +
      theme_minimal(base_size = 11) +
      theme(legend.position = "top")
    
    ggplotly(p, tooltip = "text")
  })
  
  # 4. Demografi Grafik
  output$ui_select_demo_var_grafik <- renderUI({
    req(input$filter_demo_grafik_art)
    vars_found <- sheet_dem %>%
      filter(artikel_no == as.numeric(input$filter_demo_grafik_art)) %>%
      pull(variabel) %>%
      unique()
    
    selectInput("filter_demo_grafik_var", "Pilih Karakteristik:", choices = vars_found)
  })
  
  output$plot_profil_demografi_bar <- renderPlotly({
    req(input$filter_demo_grafik_art, input$filter_demo_grafik_var)
    df <- sheet_dem %>%
      filter(
        artikel_no == as.numeric(input$filter_demo_grafik_art),
        variabel == input$filter_demo_grafik_var
      )
    validate(need(nrow(df) > 0, "Data belum tersedia untuk kombinasi ini."))
    
    p <- ggplot(df, aes(
      x = reorder(kategori, frekuensi),
      y = frekuensi,
      text = paste0("Kategori: ", kategori, "<br>Jumlah: ", frekuensi, " orang")
    )) +
      geom_col(fill = "#059669", width = 0.6) +
      geom_text(aes(label = paste(frekuensi, "org")), hjust = -0.15, size = 3.5, fontface = "bold") +
      coord_flip() +
      labs(x = NULL, y = "Jumlah Orang") +
      theme_minimal(base_size = 11)
    
    ggplotly(p, tooltip = "text")
  })
  
  # 5. Konsistensi Pertanyaan (Alpha)
  output$plot_alpha_semua <- renderPlotly({
    df <- sheet_rel %>%
      filter(!is.na(cronbach_alpha)) %>%
      mutate(
        label_kon = paste0("A", artikel_no, " · ", studi, " - ", konstruk),
        warna = ifelse(cronbach_alpha >= 0.80, "#059669", "#F97316")
      )
    
    p <- ggplot(df, aes(
      x = reorder(label_kon, cronbach_alpha),
      y = cronbach_alpha,
      text = paste0("Studi: ", studi, "<br>Pertanyaan tentang: ", konstruk, "<br>Nilai Konsistensi (Alpha): ", round(cronbach_alpha, 3))
    )) +
      geom_col(fill = df$warna, width = 0.68) +
      geom_hline(yintercept = 0.70, linetype = "dashed", color = "#F97316", linewidth = 1) +
      geom_hline(yintercept = 0.80, linetype = "dashed", color = "#059669", linewidth = 1) +
      coord_flip() +
      labs(x = NULL, y = "Skor Konsistensi (Cronbach's Alpha)") +
      theme_minimal(base_size = 10)
    
    ggplotly(p, tooltip = "text")
  })
  
  # 6. Lokasi Penelitian & Sampel
  output$plot_lokasi_penelitian_bar <- renderPlotly({
    df <- articles_data %>%
      count(negara_lokasi, name = "jumlah") %>%
      arrange(desc(jumlah))
    
    p <- ggplot(df, aes(
      x = reorder(negara_lokasi, jumlah),
      y = jumlah,
      text = paste0("Lokasi: ", negara_lokasi, "<br>Jumlah Penelitian: ", jumlah)
    )) +
      geom_col(fill = "#047857", width = 0.6) +
      geom_text(aes(label = paste(jumlah, "studi")), hjust = -0.2, fontface = "bold") +
      coord_flip() +
      labs(x = NULL, y = "Jumlah Penelitian") +
      theme_minimal(base_size = 11)
    
    ggplotly(p, tooltip = "text")
  })
  
  output$plot_lokasi_responden_pie <- renderPlotly({
    df <- articles_data %>%
      filter(!is.na(n)) %>%
      group_by(negara_lokasi) %>%
      summarise(total_n = sum(n), .groups = "drop")
    
    colors_pie <- c("#059669", "#10B981", "#34D399", "#F97316", "#EA580C", "#6EE7B7", "#047857")
    
    plot_ly(
      df,
      labels = ~negara_lokasi,
      values = ~total_n,
      type = "pie",
      hole = 0.45,
      marker = list(colors = colors_pie[1:nrow(df)]),
      textinfo = "label+percent"
    ) %>%
      layout(showlegend = FALSE, margin = list(t = 20, b = 20, l = 10, r = 10))
  })
  
  # 7. Heatmap Hubungan
  output$plot_heatmap_a6 <- renderPlotly({
    cor_matrix_a6 <- matrix(
      c(1.000, 0.420, 0.380, 0.250, 0.142,
        0.420, 1.000, 0.450, 0.290, 0.137,
        0.380, 0.450, 1.000, 0.310, 0.029,
        0.250, 0.290, 0.310, 1.000, 0.179,
        0.142, 0.137, 0.029, 0.179, 1.000),
      nrow = 5,
      dimnames = list(
        c("Sikap Positif", "Dukungan Teman", "Kemudahan Membeli", "Kepedulian Halal", "Niat Membeli"),
        c("Sikap Positif", "Dukungan Teman", "Kemudahan Membeli", "Kepedulian Halal", "Niat Membeli")
      )
    )
    
    plot_ly(
      x = colnames(cor_matrix_a6),
      y = rownames(cor_matrix_a6),
      z = cor_matrix_a6,
      type = "heatmap",
      colorscale = list(c(0, "#ECFDF5"), c(0.5, "#6EE7B7"), c(1, "#047857")),
      text = round(cor_matrix_a6, 3),
      hoverinfo = "x+y+z"
    ) %>%
      layout(margin = list(t = 20, b = 20, l = 40, r = 20))
  })
  
  # 8. Tren Wisatawan Muslim Dunia
  output$plot_tren_wisatawan_menu_grafik <- renderPlotly({
    p <- ggplot(tren_wisatawan_dunia, aes(
      x = factor(Tahun),
      y = `Jumlah Wisatawan Muslim Dunia (Juta Orang)`,
      group = 1,
      text = paste0("Tahun: ", Tahun, "<br>Wisatawan: ", `Jumlah Wisatawan Muslim Dunia (Juta Orang)`, " Juta Orang<br>Kenaikan: ", Pertumbuhan)
    )) +
      geom_line(color = "#059669", linewidth = 2.5) +
      geom_point(color = "#F97316", size = 6) +
      geom_text(aes(label = paste0(`Jumlah Wisatawan Muslim Dunia (Juta Orang)`, " Jt")), vjust = -1.2, fontface = "bold", size = 4) +
      ylim(100, 160) +
      labs(x = "Tahun", y = "Juta Orang") +
      theme_minimal(base_size = 12)
    
    ggplotly(p, tooltip = "text")
  })
  
  # ==========================================================
  # SERVER MENU D: APA YANG PALING BERPENGARUH?
  # ==========================================================
  
  # Grafik Batang Pengaruh Tiga Hal di Lego-Lego
  output$plot_a4_pengaruh_bar <- renderPlotly({
    df_plot <- data.frame(
      Hal = c("Ulasan di Internet (E-WOM)", "Kepedulian pada Halal", "Kualitas Makanan Halal"),
      Pengaruh = c(0.538, 0.359, 0.162),
      Beta = c(0.533, 0.241, 0.163),
      Warna = c("#059669", "#10B981", "#F97316"),
      stringsAsFactors = FALSE
    )
    
    p <- ggplot(df_plot, aes(
      x = reorder(Hal, Pengaruh),
      y = Pengaruh,
      text = paste0("Faktor: ", Hal, "<br>Nilai Pengaruh (B): ", Pengaruh, "<br>Beta Standar: ", Beta)
    )) +
      geom_col(fill = df_plot$Warna, width = 0.55) +
      geom_text(aes(label = paste0("Nilai: ", Pengaruh)), hjust = -0.15, fontface = "bold", size = 4) +
      coord_flip() +
      ylim(0, 0.7) +
      labs(x = NULL, y = "Kekuatan Pengaruh") +
      theme_minimal(base_size = 12) +
      theme(panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text")
  })
  
  output$plot_a4_pie_penjelasan <- renderPlotly({
    df_pie <- data.frame(
      Kategori = c("Dijelaskan oleh 3 Hal Ini (65,1%)", "Faktor Lain di Luar Penelitian (34,9%)"),
      Nilai = c(65.1, 34.9)
    )
    
    plot_ly(
      df_pie,
      labels = ~Kategori,
      values = ~Nilai,
      type = "pie",
      hole = 0.5,
      marker = list(colors = c("#059669", "#E2E8F0")),
      textinfo = "label+percent"
    ) %>%
      layout(showlegend = FALSE, margin = list(t = 20, b = 20, l = 10, r = 10))
  })
  
  # Tabel Dosen Koefisien
  output$table_dosen_koefisien <- renderDT({
    datatable(
      a4_reg_reported,
      rownames = FALSE,
      options = list(dom = "t", scrollX = TRUE)
    )
  })
  
  # Template Contoh Data Survei
  output$download_contoh_survei <- downloadHandler(
    filename = function() "contoh_data_survei_kuliner_halal.csv",
    content = function(file) {
      p_sample <- file.path(DATA_DIR, "contoh_data_survei.csv")
      if (file.exists(p_sample)) {
        file.copy(p_sample, file)
      } else {
        readr::write_csv(data.frame(
          responden_id = 1:5,
          KH_mean = c(4.2, 3.8, 4.5, 3.5, 4.0),
          KSH_mean = c(4.5, 4.0, 4.8, 3.8, 4.2),
          EW_mean = c(4.3, 3.9, 4.7, 3.6, 4.4),
          KB_mean = c(4.6, 4.1, 4.9, 3.7, 4.5)
        ), file)
      }
    }
  )
  
  # Reaktif Upload Survei Sendiri (Mode 2)
  uploaded_data_reactive <- reactive({
    req(input$file_survei_upload)
    inFile <- input$file_survei_upload
    tryCatch({
      df <- read.csv(inFile$datapath, stringsAsFactors = FALSE)
      df
    }, error = function(e) {
      NULL
    })
  })
  
  output$ui_hasil_upload_regresi <- renderUI({
    df <- uploaded_data_reactive()
    if (is.null(df)) {
      return(tags$div(class = "alert alert-secondary mt-3", "Silakan unggah file CSV survei untuk melihat hasil analisis otomatis."))
    }
    
    # Deteksi kolom yang cocok
    cols <- names(df)
    kh_col <- cols[grepl("^KH", cols, ignore.case = TRUE)][1]
    ksh_col <- cols[grepl("^KSH", cols, ignore.case = TRUE)][1]
    ew_col <- cols[grepl("^EW", cols, ignore.case = TRUE)][1]
    kb_col <- cols[grepl("^KB", cols, ignore.case = TRUE)][1]
    
    if (is.na(kh_col) || is.na(ksh_col) || is.na(ew_col) || is.na(kb_col)) {
      return(tags$div(
        class = "alert alert-danger mt-3",
        tags$b("Format Kolom Belum Sesuai: "),
        "File CSV harus memiliki minimal 4 kolom berikut: ",
        tags$code("KH_mean"), " (Kualitas Makanan Halal), ",
        tags$code("KSH_mean"), " (Kepedulian Halal), ",
        tags$code("EW_mean"), " (Ulasan Internet), dan ",
        tags$code("KB_mean"), " (Keinginan Datang)."
      ))
    }
    
    # Jalankan lm sungguhan
    form_str <- paste(kb_col, "~", kh_col, "+", ksh_col, "+", ew_col)
    mod_upload <- tryCatch({
      lm(as.formula(form_str), data = df)
    }, error = function(e) NULL)
    
    if (is.null(mod_upload)) {
      return(tags$div(class = "alert alert-danger mt-3", "Terjadi kesalahan saat menghitung regresi pada data yang diunggah."))
    }
    
    tidy_u <- broom::tidy(mod_upload)
    glance_u <- broom::glance(mod_upload)
    
    # Ambil koefisien
    b_kh <- tidy_u %>% filter(term == kh_col) %>% pull(estimate)
    b_ksh <- tidy_u %>% filter(term == ksh_col) %>% pull(estimate)
    b_ew <- tidy_u %>% filter(term == ew_col) %>% pull(estimate)
    p_ew <- tidy_u %>% filter(term == ew_col) %>% pull(p.value)
    r2_u <- round(glance_u$r.squared * 100, 1)
    
    tagList(
      tags$div(
        class = "alert alert-success mt-3",
        icon("check-circle"),
        tags$b(" Berhasil Dihitung dari Data Survei Anda! "),
        paste0("Model regresi berhasil dijalankan pada ", nrow(df), " responden data survei yang diunggah.")
      ),
      fluidRow(
        column(
          4,
          tags$div(
            class = "star-card star-card-top",
            tags$div(class = "star-rating", "⭐⭐⭐⭐⭐"),
            tags$div(class = "star-val", sprintf("%.3f", b_ew)),
            tags$h6(class = "font-weight-bold text-dark", "Ulasan di Internet (EW)"),
            tags$p(class = "small text-muted mb-0", ifelse(p_ew < 0.05, "Pengaruh nyata pada data Anda!", "Belum signifikan."))
          )
        ),
        column(
          4,
          tags$div(
            class = "star-card star-card-mid",
            tags$div(class = "star-rating", "⭐⭐⭐"),
            tags$div(class = "star-val", sprintf("%.3f", b_ksh)),
            tags$h6(class = "font-weight-bold text-dark", "Kepedulian Halal (KSH)"),
            tags$p(class = "small text-muted mb-0", "Nilai kontribusi pada data survei Anda.")
          )
        ),
        column(
          4,
          tags$div(
            class = "star-card star-card-base",
            tags$div(class = "star-rating", "⭐⭐"),
            tags$div(class = "star-val", sprintf("%.3f", b_kh)),
            tags$h6(class = "font-weight-bold text-dark", "Kualitas Makanan Halal (KH)"),
            tags$p(class = "small text-muted mb-0", "Nilai kontribusi pada data survei Anda.")
          )
        )
      ),
      tags$div(
        class = "box-artinya-apa",
        tags$h6(icon("lightbulb"), "💡 Kesimpulan dari Data Survei Anda:"),
        paste0("Ketiga hal tersebut bersama-sama mampu menjelaskan ", r2_u, "% alasan mengapa responden Anda ingin berkunjung. Angka ini dihitung murni dari file yang baru saja Anda unggah.")
      )
    )
  })
  
  output$ui_dosen_uji_asumsi_upload <- renderUI({
    df <- uploaded_data_reactive()
    if (is.null(df) || nrow(df) < 10) return(NULL)
    
    cols <- names(df)
    kh_col <- cols[grepl("^KH", cols, ignore.case = TRUE)][1]
    ksh_col <- cols[grepl("^KSH", cols, ignore.case = TRUE)][1]
    ew_col <- cols[grepl("^EW", cols, ignore.case = TRUE)][1]
    kb_col <- cols[grepl("^KB", cols, ignore.case = TRUE)][1]
    if (any(is.na(c(kh_col, ksh_col, ew_col, kb_col)))) return(NULL)
    
    form_str <- paste(kb_col, "~", kh_col, "+", ksh_col, "+", ew_col)
    mod <- tryCatch(lm(as.formula(form_str), data = df), error = function(e) NULL)
    if (is.null(mod)) return(NULL)
    
    bp_test <- tryCatch(lmtest::bptest(mod), error = function(e) NULL)
    sh_test <- tryCatch(shapiro.test(residuals(mod)), error = function(e) NULL)
    vif_test <- tryCatch(car::vif(mod), error = function(e) NULL)
    
    tagList(
      tags$h6(class = "font-weight-bold text-dark mt-3", "Uji Asumsi Klasik pada Data Upload:"),
      tags$ul(
        class = "small text-muted",
        tags$li("Uji Normalitas Residual (Shapiro-Wilk): p-value = ", ifelse(!is.null(sh_test), sprintf("%.4f", sh_test$p.value), "N/A")),
        tags$li("Uji Heteroskedastisitas (Breusch-Pagan): p-value = ", ifelse(!is.null(bp_test), sprintf("%.4f", bp_test$p.value), "N/A")),
        tags$li("Uji Multikolinearitas (VIF): Nilai rata-rata VIF = ", ifelse(!is.null(vif_test), sprintf("%.2f", mean(vif_test)), "N/A"))
      )
    )
  })
  
  # ==========================================================
  # SERVER MENU E: PELUANG BISNIS
  # ==========================================================
  
  # Tabel Peluang 3 Kolom
  output$table_peluang_3_kolom <- renderDT({
    datatable(
      tabel_peluang_bisnis,
      rownames = FALSE,
      options = list(pageLength = 6, scrollX = TRUE, dom = "tip")
    )
  })
  
  # Tabel Temuan -> Aksi
  output$table_temuan_ke_aksi <- renderDT({
    datatable(
      temuan_ke_aksi,
      rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"))
    )
  })
  
  # Tabel Risiko Bisnis
  output$table_risiko_bisnis <- renderDT({
    datatable(
      risiko_bisnis,
      rownames = FALSE,
      options = list(pageLength = 5, scrollX = TRUE, dom = "tip")
    )
  })
}

# ------------------------------------------------------------
# 6. JALANKAN APLIKASI SHINY
# ------------------------------------------------------------
shinyApp(ui = ui, server = server)
