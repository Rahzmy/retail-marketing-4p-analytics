# Dashboard BI Marketing Campaign - PT Santapan Nusantara Retail
# Disusun sesuai FR.IA.04A (Modul 1 - Modul 7)
# Alur Analisis: Ringkasan 4P -> PB1 (People) -> PB2 & PB3 (Product & Promotion) -> PB4 & PB5 (Place & Digital) -> Segmentasi Bisnis -> Insight & Rekomendasi -> PB6 (Kualitas Data)

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(tibble)
library(readr)
library(scales)
library(lubridate)
library(DT)

# 1. Pemuatan Data (Prioritaskan dataset bersih dari Rmd)
candidate_files <- c(
  "output/marketing_campaign_prepared.csv",
  "marketing_campaign_prepared.csv",
  "output/marketing_campaign_clean.csv",
  "marketing_campaign_clean.csv",
  "marketing_campaign_peserta.csv",
  "marketing_campaign.csv"
)
file_data <- candidate_files[file.exists(candidate_files)][1]

if (is.na(file_data)) {
  stop("Dataset tidak ditemukan. Letakkan 'marketing_campaign_prepared.csv' atau 'marketing_campaign_peserta.csv' di folder kerja atau folder output/.")
}

first_line <- readLines(file_data, n = 1, warn = FALSE)
delim_used <- if (grepl("\t", first_line)) "\t" else if (grepl(";", first_line)) ";" else ","
df0 <- read_delim(file_data, delim = delim_used, show_col_types = FALSE, na = c("", "NA", "N/A", "null", "NULL"))

# 2. Standarisasi Tipe & Variabel Turunan (Modul 4 & 5)
spend_vars <- intersect(c("MntWines", "MntFruits", "MntMeatProducts", "MntFishProducts", "MntSweetProducts", "MntGoldProds"), names(df0))
channel_vars <- intersect(c("NumWebPurchases", "NumCatalogPurchases", "NumStorePurchases"), names(df0))
campaign_all_vars <- intersect(c("AcceptedCmp1", "AcceptedCmp2", "AcceptedCmp3", "AcceptedCmp4", "AcceptedCmp5", "Response"), names(df0))

if ("Income" %in% names(df0)) {
  df0$Income <- readr::parse_number(as.character(df0$Income))
}
if ("Dt_Customer" %in% names(df0)) {
  df0$Dt_Customer <- as.Date(suppressWarnings(parse_date_time(as.character(df0$Dt_Customer), orders = c("ymd", "dmy", "mdy"))))
}
if ("Education" %in% names(df0)) {
  df0$Education <- dplyr::recode(stringr::str_to_title(trimws(df0$Education)), "Phd" = "PhD", "2n Cycle" = "2n Cycle")
}
if ("Marital_Status" %in% names(df0)) {
  df0$Marital_Status <- trimws(df0$Marital_Status)
  df0$Marital_Status <- dplyr::case_when(
    df0$Marital_Status == "Alone" ~ "Single",
    df0$Marital_Status %in% c("Absurd", "YOLO") ~ "Other",
    TRUE ~ df0$Marital_Status
  )
}

ref_year <- if ("Dt_Customer" %in% names(df0) && any(!is.na(df0$Dt_Customer))) {
  max(year(df0$Dt_Customer), na.rm = TRUE)
} else {
  year(Sys.Date())
}

if (!"Age" %in% names(df0) && "Year_Birth" %in% names(df0)) {
  df0$Age <- ref_year - df0$Year_Birth
}
df0 <- df0 |>
  mutate(
    Kelompok_Usia = case_when(
      is.na(Age) | Age < 18 | Age > 100 ~ "Tidak Valid",
      Age <= 30 ~ "<= 30 Thn",
      Age <= 45 ~ "31 - 45 Thn",
      Age <= 60 ~ "46 - 60 Thn",
      TRUE ~ "> 60 Thn"
    ),
    Kelompok_Usia = factor(Kelompok_Usia, levels = c("<= 30 Thn", "31 - 45 Thn", "46 - 60 Thn", "> 60 Thn", "Tidak Valid"))
  )

if (!"Total_Children" %in% names(df0)) {
  df0$Total_Children <- if (all(c("Kidhome", "Teenhome") %in% names(df0))) df0$Kidhome + df0$Teenhome else 0
}
if (!"Total_Spending" %in% names(df0) && length(spend_vars) > 0) {
  df0$Total_Spending <- rowSums(df0[, spend_vars], na.rm = TRUE)
}
if (!"Total_Purchases" %in% names(df0) && length(channel_vars) > 0) {
  df0$Total_Purchases <- rowSums(df0[, channel_vars], na.rm = TRUE)
}
if (!"Avg_Basket_Value" %in% names(df0)) {
  df0$Avg_Basket_Value <- ifelse(df0$Total_Purchases > 0, df0$Total_Spending / df0$Total_Purchases, 0)
}
if (!"Total_Campaign_Accepted" %in% names(df0) && length(campaign_all_vars) > 0) {
  df0$Total_Campaign_Accepted <- rowSums(df0[, campaign_all_vars], na.rm = TRUE)
}
if (!"Deals_Share" %in% names(df0) && "NumDealsPurchases" %in% names(df0)) {
  df0$Deals_Share <- ifelse((df0$Total_Purchases + df0$NumDealsPurchases) > 0,
                            df0$NumDealsPurchases / (df0$Total_Purchases + df0$NumDealsPurchases), 0)
}

# Batas kelompok Income global agar konsisten saat difilter
inc_valid <- df0$Income[is.finite(df0$Income) & df0$Income < 200000]
inc_tertiles <- quantile(inc_valid, probs = c(1/3, 2/3), na.rm = TRUE)
df0 <- df0 |>
  mutate(
    Kelompok_Income = case_when(
      is.na(Income) | Income >= 200000 ~ NA_character_,
      Income <= inc_tertiles[1] ~ "Income Rendah",
      Income <= inc_tertiles[2] ~ "Income Menengah",
      TRUE ~ "Income Tinggi"
    ),
    Kelompok_Income = factor(Kelompok_Income, levels = c("Income Rendah", "Income Menengah", "Income Tinggi"))
  )

# 3. Segmentasi Berbasis Aturan Bisnis (Modul 5)
if ("Segment_Pelanggan" %in% names(df0)) {
  df0$Segmen <- df0$Segment_Pelanggan
} else if (!"Segmen" %in% names(df0)) {
  med_inc <- median(df0$Income, na.rm = TRUE)
  med_spd <- median(df0$Total_Spending, na.rm = TRUE)
  df0 <- df0 |>
    mutate(
      Segmen = case_when(
        Total_Spending >= med_spd & Total_Children == 0 ~ "1. VIP High-Spenders (Belanja Tinggi, Tanpa Anak)",
        Total_Spending >= med_spd & Total_Children > 0  ~ "2. Affluent Family (Belanja Tinggi, Dengan Anak)",
        Total_Spending < med_spd  & Income >= med_inc   ~ "3. Potential / Under-Monetized (Income Tinggi, Belanja Rendah)",
        TRUE ~ "4. Budget / Deal-Oriented (Income & Belanja Rendah)"
      )
    )
}

df0 <- df0 |>
  mutate(
    Segmen_Short = case_when(
      str_detect(Segmen, "^1\\.") ~ "1. VIP High-Spenders",
      str_detect(Segmen, "^2\\.") ~ "2. Affluent Family",
      str_detect(Segmen, "^3\\.") ~ "3. Potential / Under-Mon.",
      str_detect(Segmen, "^4\\.") ~ "4. Budget / Deal-Oriented",
      TRUE ~ as.character(Segmen)
    )
  )

# Muat artefak pendukung dari output/ jika tersedia
load_optional_csv <- function(paths) {
  p <- paths[file.exists(paths)][1]
  if (!is.na(p)) read_csv(p, show_col_types = FALSE) else NULL
}
audit_log_df <- load_optional_csv(c("output/audit_log_preparasi.csv", "audit_log_preparasi.csv"))
kamus_df     <- load_optional_csv(c("output/kamus_data.csv", "kamus_data.csv"))
rekom_df     <- load_optional_csv(c("output/rekomendasi_strategis.csv", "rekomendasi_strategis.csv"))

# Fungsi format aman dari NA/NaN
fmt <- function(x) {
  ifelse(is.na(x) | !is.finite(x), "-", scales::comma(round(x), big.mark = ",", decimal.mark = "."))
}
percent_fmt <- function(x) {
  ifelse(is.na(x) | !is.finite(x), "-", scales::percent(x, accuracy = 0.1))
}
choice_all <- function(x) c("Semua" = "ALL", sort(unique(na.omit(as.character(x)))))

inc_range <- range(df0$Income[df0$Income < 200000], na.rm = TRUE)
if (!all(is.finite(inc_range))) inc_range <- c(0, 100000)

rec_range <- range(df0$Recency, na.rm = TRUE)
if (!all(is.finite(rec_range))) rec_range <- c(0, 100)

# 4. Antarmuka Pengguna (UI)
ui <- page_navbar(
  title = span(
    "SANTAPAN NUSANTARA RETAIL",
    span(" | Customer Personality BI (FR.IA.04A)", style = "font-weight:300;font-size:14px;margin-left:10px")
  ),
  fillable = FALSE,
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    bg = "#f5f7fb",
    fg = "#172033",
    primary = "#1e3a8a",
    secondary = "#64748b",
    success = "#0d9488",
    info = "#0284c7",
    warning = "#d97706"
  ),
  header = tags$head(tags$style(HTML("
    body { background: #f5f7fb; }
    .card { border: 0; border-radius: 14px; box-shadow: 0 4px 16px rgba(20,35,70,.06); margin-bottom: 16px; }
    .card-header { font-weight: 700; color: #1e293b; background: #ffffff; border-bottom: 1px solid #e2e8f0; border-radius: 14px 14px 0 0 !important; }
    .value-box { border-radius: 14px !important; }
    .navbar { box-shadow: 0 3px 12px rgba(0,0,0,.08); }
    .sidebar { background: #eef2ff; }
    .insight-box { background: #ffffff; border-left: 4px solid #1e3a8a; padding: 14px 16px; border-radius: 10px; margin-bottom: 12px; box-shadow: 0 2px 8px rgba(0,0,0,.04); }
    .answer-banner { background: #f0f9ff; border-left: 4px solid #0284c7; padding: 10px 14px; border-radius: 8px; margin-bottom: 14px; font-size: 13.5px; color: #0f172a; }
  "))),
  sidebar = sidebar(
    width = 290,
    bg = "#eef2ff",
    h5("Filter Eksplorasi Data", style = "color:#1e3a8a;font-weight:700"),
    selectInput("edu", "Pendidikan (Education)", choice_all(df0$Education)),
    selectInput("mar", "Status Pernikahan", choice_all(df0$Marital_Status)),
    selectInput("children", "Tanggungan Anak", c("Semua" = "ALL", "Tanpa Anak (0)" = "0", "1 Anak / Remaja" = "1", ">= 2 Anak / Remaja" = "2+")),
    sliderInput("income", "Rentang Income ($)", min = floor(inc_range[1]), max = ceiling(inc_range[2]), value = c(floor(inc_range[1]), ceiling(inc_range[2])), step = 500),
    sliderInput("recency", "Recency (Hari Terakhir)", min = rec_range[1], max = rec_range[2], value = rec_range, step = 1),
    selectInput("campaign", "Respons Kampanye Terakhir", choices = c("Semua" = "ALL", "Merespons (1)" = "1", "Tidak Merespons (0)" = "0")),
    selectInput("segmen", "Filter Segmen (Opsional)", choice_all(df0$Segmen)),
    div(
      style = "display:flex; gap:8px; margin-top:8px;",
      actionButton("reset", "Reset Filter", class = "btn btn-outline-primary btn-sm"),
      downloadButton("download_data", "Unduh CSV", class = "btn btn-primary btn-sm")
    )
  ),
  
  # TAB 1: Ringkasan 4P
  nav_panel(
    "Ringkasan 4P",
    layout_columns(
      value_box(title = "Total Pelanggan", value = textOutput("k_customers"), showcase = icon("users"), theme = "primary"),
      value_box(title = "Median / Rata-rata Income", value = textOutput("k_income"), showcase = icon("wallet"), theme = "success"),
      value_box(title = "Total Belanja (2 Tahun)", value = textOutput("k_spending"), showcase = icon("bag-shopping"), theme = "info"),
      value_box(title = "Response Rate Terakhir", value = textOutput("k_response"), showcase = icon("bullhorn"), theme = "warning"),
      col_widths = c(3, 3, 3, 3)
    ),
    layout_columns(
      card(
        card_header("People (PB1) | Rata-rata Belanja Menurut Tanggungan Anak"),
        plotOutput("ov_people_children", height = 320)
      ),
      card(
        card_header("Product (PB2) | Kontribusi & Pangsa Pendapatan per Kategori Produk"),
        plotOutput("ov_product_share", height = 320)
      ),
      col_widths = c(6, 6)
    ),
    layout_columns(
      card(
        card_header("Promotion (PB3) | Acceptance Rate Setiap Kampanye (Cmp1-5 & Response)"),
        plotOutput("ov_promo_rate", height = 320)
      ),
      card(
        card_header("Place (PB4) | Volume & Pangsa Transaksi per Kanal Penjualan"),
        plotOutput("ov_place_share", height = 320)
      ),
      col_widths = c(6, 6)
    )
  ),
  
  # TAB 2: PB1 — Dimensi People
  nav_panel(
    "PB1: People (Demografi)",
    div(class = "answer-banner",
        strong("Pertanyaan Analitik PB1: "),
        "Profil pelanggan seperti apa (usia, pendidikan, status pernikahan, pendapatan, jumlah anak) yang memberikan rata-rata dan total belanja terbesar?",
        br(),
        textOutput("ans_pb1")
    ),
    layout_columns(
      card(
        card_header("1. Pendapatan (Income) vs Total Belanja Pelanggan"),
        plotOutput("pb1_income_spending", height = 340)
      ),
      card(
        card_header("2. Jumlah Tanggungan Anak vs Rata-rata & Median Belanja"),
        plotOutput("pb1_children", height = 340)
      ),
      col_widths = c(6, 6)
    ),
    layout_columns(
      card(
        card_header("3. Tingkat Pendidikan vs Rata-rata Income & Total Belanja"),
        plotOutput("pb1_education", height = 330)
      ),
      card(
        card_header("4. Status Pernikahan vs Rata-rata & Total Belanja"),
        plotOutput("pb1_marital", height = 330)
      ),
      card(
        card_header("5. Kelompok Usia vs Rata-rata & Total Belanja"),
        plotOutput("pb1_age", height = 330)
      ),
      col_widths = c(4, 4, 4)
    )
  ),
  
  # TAB 3: PB2 & PB3 — Product & Promotion
  nav_panel(
    "PB2 & PB3: Product & Promotion",
    div(class = "answer-banner",
        strong("Pertanyaan Analitik PB2 & PB3: "),
        "Kategori produk apa yang mendominasi kontribusi pendapatan (PB2), kampanye mana yang acceptance rate-nya tertinggi, dan bagaimana perbedaan belanja responden vs non-responden (PB3)?",
        br(),
        textOutput("ans_pb23")
    ),
    layout_columns(
      card(
        card_header("PB2 | Total & Rata-rata Belanja per Kategori Produk"),
        plotOutput("pb2_product_bar", height = 350)
      ),
      card(
        card_header("PB3 | Acceptance Rate Seluruh Gelombang Kampanye (Cmp1-5 & Response)"),
        plotOutput("pb3_campaign_rate", height = 350)
      ),
      col_widths = c(6, 6)
    ),
    layout_columns(
      card(
        card_header("PB3 | Perbandingan Belanja & Income: Responden vs Non-Responden"),
        plotOutput("pb3_response_compare", height = 340)
      ),
      card(
        card_header("PB3 | Sensitivitas Diskon (NumDealsPurchases) vs Total Belanja"),
        plotOutput("pb3_deals_spending", height = 340)
      ),
      col_widths = c(6, 6)
    )
  ),
  
  # TAB 4: PB4 & PB5 — Place & Digital
  nav_panel(
    "PB4 & PB5: Place & Digital",
    div(class = "answer-banner",
        strong("Pertanyaan Analitik PB4 & PB5: "),
        "Kanal pembelian mana yang menyumbang transaksi terbanyak dan berkaitan dengan nilai belanja tinggi (PB4), serta bagaimana hubungan kunjungan web bulanan dengan pembelian web dan diskon (PB5)?",
        br(),
        textOutput("ans_pb45")
    ),
    layout_columns(
      card(
        card_header("PB4 | Distribusi Volume & Pangsa Transaksi per Kanal (Store, Web, Catalog)"),
        plotOutput("pb4_channel_vol", height = 350)
      ),
      card(
        card_header("PB4 | Hubungan Frekuensi Pembelian per Kanal vs Nilai Total Belanja"),
        plotOutput("pb4_channel_curve", height = 350)
      ),
      col_widths = c(6, 6)
    ),
    layout_columns(
      card(
        card_header("PB5 | Kunjungan Website Bulanan vs Pembelian Web (berdasarkan Kelompok Income)"),
        plotOutput("pb5_web_visits_purch", height = 350)
      ),
      card(
        card_header("PB5 | Kunjungan Website Bulanan vs Pembelian Diskon (NumDealsPurchases)"),
        plotOutput("pb5_web_deals", height = 350)
      ),
      col_widths = c(6, 6)
    )
  ),
  
  # TAB 5: Segmentasi Pelanggan (Modul 5)
  nav_panel(
    "Segmentasi Pelanggan (Modul 5)",
    div(class = "answer-banner",
        strong("Sintesis Segmentasi Berbasis Aturan Bisnis (Modul 5): "),
        "Setelah pola dasar PB1–PB5 teridentifikasi, pelanggan dikelompokkan berdasarkan kombinasi daya beli (Income), nilai belanja (Total_Spending), dan tanggungan anak (Total_Children)."
    ),
    layout_columns(
      card(
        card_header("Pangsa Populasi vs Kontribusi Revenue per Segmen"),
        plotOutput("seg_rev_share", height = 340)
      ),
      card(
        card_header("PB2 Lanjutan | Proporsi Kategori Produk pada Tiap Segmen"),
        plotOutput("seg_product_mix", height = 340)
      ),
      col_widths = c(6, 6)
    ),
    layout_columns(
      card(
        card_header("Rata-rata Transaksi Kanal & Response Rate per Segmen"),
        plotOutput("seg_channel_resp", height = 320)
      ),
      card(
        card_header("Tabel Karakteristik 4 Segmen Pelanggan"),
        tableOutput("seg_summary_table")
      ),
      col_widths = c(5, 7)
    )
  ),
  
  # TAB 6: Insight, Kausalitas & Rekomendasi (Modul 6 & Modul 7)
  nav_panel(
    "Insight & Rekomendasi",
    card(
      card_header("Sintesis Insight BI, Korelasi vs Kausalitas, & Faktor Pengganggu (Confounder) — Modul 6"),
      div(class = "insight-box",
          h5("1. People × Product × Place: Dominasi Segmen VIP High-Spenders", style = "color:#1e3a8a;font-weight:700"),
          p("Pelanggan dengan pendapatan di atas median dan tanpa tanggungan anak (VIP High-Spenders) menyumbang porsi revenue terbesar dengan preferensi kuat pada produk Wines dan MeatProducts melalui kanal Toko Fisik dan Katalog."),
          p(strong("Evaluasi Kausalitas & Confounder: "), "Ini merupakan korelasi struktural daya beli, bukan efek kausal tunggal dari kanal katalog. Tingkat pendapatan (Income) dan komposisi keluarga (Total_Children) bertindak sebagai confounder yang memengaruhi jenis produk maupun kanal belanja secara bersamaan.")
      ),
      div(class = "insight-box",
          h5("2. Promotion × Product: Asosiasi Positif Respons Kampanye terhadap Belanja", style = "color:#1e3a8a;font-weight:700"),
          p("Pelanggan yang menerima penawaran kampanye (terutama kampanye terakhir / Response) memiliki nilai belanja rata-rata dan median hampir 3× lebih tinggi dibanding non-responden."),
          p(strong("Evaluasi Kausalitas & Confounder: "), "Belum dapat diklaim 100% kausal karena kampanye historis tidak menggunakan kelompok kontrol acak (A/B testing). Baseline pendapatan dan loyalitas pelanggan merupakan confounder utama.")
      ),
      div(class = "insight-box",
          h5("3. Place × Digital: Paradoks Kunjungan Website Tinggi vs Nilai Belanja", style = "color:#1e3a8a;font-weight:700"),
          p("Frekuensi kunjungan website bulanan (NumWebVisitsMonth) berkorelasi negatif dengan total belanja dan pembelian katalog, namun berkorelasi positif dengan transaksi diskon (NumDealsPurchases)."),
          p(strong("Evaluasi Kausalitas & Confounder: "), "Kunjungan situs web tinggi tidak menyebabkan penurunan belanja; sebaliknya, segmen Budget / Deal-Oriented (pendapatan lebih rendah) mengunjungi web berkali-kali untuk mencari promo diskon dengan nilai keranjang kecil.")
      )
    ),
    card(
      card_header("Rekomendasi Strategi Pemasaran Konkret & Terukur — Modul 7"),
      tableOutput("rekom_table")
    )
  ),
  
  # TAB 7: PB6 — Kualitas Data, Cleaning Log & Kamus Data
  nav_panel(
    "PB6: Kualitas & Cleaning Log",
    div(class = "answer-banner",
        strong("Pertanyaan Analitik PB6: "),
        "Masalah kualitas data apa saja yang terdapat pada dataset mentah dan bagaimana strategi penanganannya agar siap digunakan?"
    ),
    layout_columns(
      card(card_header("Audit Kualitas Dataset Aktif"), tableOutput("quality")),
      card(card_header("Data Cleaning Log (Audit & Tindakan Pembersihan)"), DTOutput("cleaning_log_dt")),
      col_widths = c(4, 8)
    ),
    card(card_header("Preview Dataset Bersih (Clean / Prepared Dataset)"), DTOutput("preview"))
  )
)

# 5. Logika Server
server <- function(input, output, session) {
  observeEvent(input$reset, {
    updateSelectInput(session, "edu", selected = "ALL")
    updateSelectInput(session, "mar", selected = "ALL")
    updateSelectInput(session, "children", selected = "ALL")
    updateSliderInput(session, "income", value = c(floor(inc_range[1]), ceiling(inc_range[2])))
    updateSliderInput(session, "recency", value = rec_range)
    updateSelectInput(session, "campaign", selected = "ALL")
    updateSelectInput(session, "segmen", selected = "ALL")
  })
  
  d <- reactive({
    x <- df0
    if (input$edu != "ALL") x <- x |> filter(Education == input$edu)
    if (input$mar != "ALL") x <- x |> filter(Marital_Status == input$mar)
    if (input$children == "0") {
      x <- x |> filter(Total_Children == 0)
    } else if (input$children == "1") {
      x <- x |> filter(Total_Children == 1)
    } else if (input$children == "2+") {
      x <- x |> filter(Total_Children >= 2)
    }
    x <- x |> filter(
      (is.na(Income) | between(Income, input$income[1], input$income[2])) &
        (is.na(Recency) | between(Recency, input$recency[1], input$recency[2]))
    )
    if (input$campaign != "ALL" && "Response" %in% names(x)) {
      x <- x |> filter(Response == as.numeric(input$campaign))
    }
    if (input$segmen != "ALL") x <- x |> filter(Segmen == input$segmen)
    x
  })
  
  output$download_data <- downloadHandler(
    filename = function() paste0("marketing_campaign_filtered_", Sys.Date(), ".csv"),
    content = function(file) write_csv(d(), file)
  )
  
  # KPI Cards
  output$k_customers <- renderText(fmt(nrow(d())))
  output$k_income <- renderText({
    if (nrow(d()) > 0 && any(is.finite(d()$Income))) {
      paste0("$", fmt(median(d()$Income, na.rm = TRUE)), " (Avg $", fmt(mean(d()$Income, na.rm = TRUE)), ")")
    } else "-"
  })
  output$k_spending <- renderText({
    if (nrow(d()) > 0) {
      paste0("$", fmt(sum(d()$Total_Spending, na.rm = TRUE)), " (AOV $", round(mean(d()$Avg_Basket_Value, na.rm = TRUE), 1), ")")
    } else "-"
  })
  output$k_response <- renderText(if ("Response" %in% names(d()) && nrow(d()) > 0) percent_fmt(mean(d()$Response, na.rm = TRUE)) else "-")
  
  # Dynamic Narrative Answers for PB1 - PB5
  output$ans_pb1 <- renderText({
    x <- d()
    if (nrow(x) == 0) return("Data kosong untuk filter saat ini.")
    top_edu <- x |> group_by(Education) |> summarise(m = mean(Total_Spending, na.rm = TRUE), .groups = "drop") |> arrange(desc(m)) |> slice(1)
    top_kid <- x |> mutate(k = ifelse(Total_Children == 0, "Tanpa Anak (0)", paste0(Total_Children, " Anak"))) |>
      group_by(k) |> summarise(m = mean(Total_Spending, na.rm = TRUE), .groups = "drop") |> arrange(desc(m)) |> slice(1)
    paste0("Ringkasan Terfilter: Belanja rata-rata tertinggi dicatat oleh pendidikan ", top_edu$Education,
           " ($", fmt(top_edu$m), ") dan kelompok rumah tangga ", top_kid$k, " ($", fmt(top_kid$m), ").")
  })
  
  output$ans_pb23 <- renderText({
    x <- d()
    if (nrow(x) == 0 || sum(x[, spend_vars], na.rm = TRUE) == 0) return("Data tidak cukup untuk filter saat ini.")
    prod_tot <- colSums(x[, spend_vars], na.rm = TRUE)
    top_p <- str_remove(names(which.max(prod_tot)), "^Mnt")
    pct_p <- round(100 * max(prod_tot) / sum(prod_tot), 1)
    resp_med <- if (any(x$Response == 1, na.rm = TRUE)) median(x$Total_Spending[x$Response == 1], na.rm = TRUE) else NA_real_
    nonresp_med <- if (any(x$Response == 0, na.rm = TRUE)) median(x$Total_Spending[x$Response == 0], na.rm = TRUE) else NA_real_
    paste0("Ringkasan Terfilter: Kategori ", top_p, " menyumbang ", pct_p, "% total belanja. ",
           "Median belanja responden kampanye terakhir ($", fmt(resp_med), ") vs non-responden ($", fmt(nonresp_med), ").")
  })
  
  output$ans_pb45 <- renderText({
    x <- d()
    if (nrow(x) == 0 || sum(x[, channel_vars], na.rm = TRUE) == 0) return("Data tidak cukup untuk filter saat ini.")
    ch_tot <- colSums(x[, channel_vars], na.rm = TRUE)
    ch_names <- c(NumStorePurchases = "Toko Fisik", NumWebPurchases = "Website", NumCatalogPurchases = "Katalog")
    top_c <- ch_names[names(which.max(ch_tot))]
    pct_c <- round(100 * max(ch_tot) / sum(ch_tot), 1)
    paste0("Ringkasan Terfilter: Kanal ", top_c, " mendominasi volume transaksi (", pct_c, "% dari ", fmt(sum(ch_tot)), " transaksi).")
  })
  
  # ============================================================================
  # TAB 1: RINGKASAN 4P
  # ============================================================================
  output$ov_people_children <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0, "Data tidak cukup untuk filter saat ini."))
    x |>
      mutate(Kelompok_Anak = ifelse(Total_Children >= 3, ">= 3 Anak", paste0(Total_Children, " Anak"))) |>
      group_by(Kelompok_Anak) |>
      summarise(Mean = mean(Total_Spending, na.rm = TRUE), Median = median(Total_Spending, na.rm = TRUE), .groups = "drop") |>
      pivot_longer(c(Mean, Median), names_to = "Stat", values_to = "Nilai") |>
      ggplot(aes(Kelompok_Anak, Nilai, fill = Stat)) +
      geom_col(position = "dodge", width = 0.65) +
      geom_text(aes(label = fmt(Nilai)), position = position_dodge(width = 0.65), vjust = -0.35, size = 3.2) +
      scale_fill_manual(values = c("Mean" = "#1e3a8a", "Median" = "#e16248")) +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.16))) +
      labs(x = "Jumlah Anak/Remaja", y = "Nilai Belanja ($)", fill = NULL) +
      theme_minimal(base_size = 11.5) +
      theme(legend.position = "bottom")
  })
  
  output$ov_product_share <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0 && length(spend_vars) > 0 && sum(x[, spend_vars], na.rm = TRUE) > 0, "Data produk tidak tersedia."))
    x |>
      summarise(across(all_of(spend_vars), ~ sum(.x, na.rm = TRUE))) |>
      pivot_longer(everything(), names_to = "Kategori", values_to = "Total") |>
      mutate(Kategori = str_remove(Kategori, "^Mnt"), Pangsa = Total / sum(Total)) |>
      ggplot(aes(reorder(Kategori, Total), Total, fill = Kategori)) +
      geom_col(show.legend = FALSE, width = 0.65) +
      geom_text(aes(label = paste0(fmt(Total), " (", percent_fmt(Pangsa), ")")), hjust = -0.05, size = 3.2) +
      coord_flip() +
      scale_fill_brewer(palette = "Dark2") +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.28))) +
      labs(x = NULL, y = "Total Belanja 2 Tahun ($)") +
      theme_minimal(base_size = 11.5)
  })
  
  output$ov_promo_rate <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0 && length(campaign_all_vars) > 0, "Data kampanye tidak tersedia."))
    x |>
      summarise(across(all_of(campaign_all_vars), ~ mean(.x == 1, na.rm = TRUE))) |>
      pivot_longer(everything(), names_to = "Kampanye", values_to = "Rate") |>
      ggplot(aes(reorder(Kampanye, Rate), Rate, fill = Kampanye == "Response")) +
      geom_col(show.legend = FALSE, width = 0.65) +
      geom_text(aes(label = percent_fmt(Rate)), hjust = -0.1, size = 3.2) +
      coord_flip() +
      scale_fill_manual(values = c("FALSE" = "#457b9d", "TRUE" = "#e16248")) +
      scale_y_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.18))) +
      labs(x = NULL, y = "Acceptance Rate (%)") +
      theme_minimal(base_size = 11.5)
  })
  
  output$ov_place_share <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0 && length(channel_vars) > 0 && sum(x[, channel_vars], na.rm = TRUE) > 0, "Data kanal tidak tersedia."))
    x |>
      summarise(across(all_of(channel_vars), ~ sum(.x, na.rm = TRUE))) |>
      pivot_longer(everything(), names_to = "Kanal", values_to = "Transaksi") |>
      mutate(
        Kanal = recode(Kanal, NumStorePurchases = "Toko Fisik", NumWebPurchases = "Website", NumCatalogPurchases = "Katalog"),
        Pangsa = Transaksi / sum(Transaksi)
      ) |>
      ggplot(aes(reorder(Kanal, Transaksi), Transaksi, fill = Kanal)) +
      geom_col(show.legend = FALSE, width = 0.55) +
      geom_text(aes(label = paste0(fmt(Transaksi), " (", percent_fmt(Pangsa), ")")), hjust = -0.05, size = 3.3) +
      coord_flip() +
      scale_fill_manual(values = c("Toko Fisik" = "#1e3a8a", "Website" = "#0d9488", "Katalog" = "#e16248")) +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.28))) +
      labs(x = NULL, y = "Total Frekuensi Pembelian") +
      theme_minimal(base_size = 11.5)
  })
  
  # ============================================================================
  # TAB 2: PB1 — PEOPLE
  # ============================================================================
  output$pb1_income_spending <- renderPlot({
    x <- d() |> filter(is.finite(Income), is.finite(Total_Spending), Income < 200000)
    validate(need(nrow(x) > 0, "Data tidak cukup."))
    p <- ggplot(x, aes(Income, Total_Spending)) +
      geom_point(alpha = 0.35, color = "#1e3a8a", size = 1.8) +
      scale_x_continuous(labels = label_comma()) +
      scale_y_continuous(labels = label_comma()) +
      labs(x = "Pendapatan Tahunan / Income ($)", y = "Total Belanja 2 Tahun ($)") +
      theme_minimal(base_size = 11.5)
    if (n_distinct(x$Income) >= 10) {
      p <- p + geom_smooth(method = "loess", se = TRUE, color = "#e16248", fill = "#fecaca", linewidth = 1.1)
    }
    p
  })
  
  output$pb1_children <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0, "Data tidak cukup."))
    x |>
      mutate(Kelompok_Anak = ifelse(Total_Children >= 3, ">= 3 Anak", paste0(Total_Children, " Anak"))) |>
      group_by(Kelompok_Anak) |>
      summarise(
        Mean_Spending = mean(Total_Spending, na.rm = TRUE),
        Median_Spending = median(Total_Spending, na.rm = TRUE),
        .groups = "drop"
      ) |>
      pivot_longer(c(Mean_Spending, Median_Spending), names_to = "Statistik", values_to = "Nilai") |>
      mutate(Statistik = recode(Statistik, Mean_Spending = "Mean Spending", Median_Spending = "Median Spending")) |>
      ggplot(aes(Kelompok_Anak, Nilai, fill = Statistik)) +
      geom_col(position = "dodge", width = 0.65) +
      geom_text(aes(label = fmt(Nilai)), position = position_dodge(width = 0.65), vjust = -0.35, size = 3.2) +
      scale_fill_manual(values = c("Mean Spending" = "#1e3a8a", "Median Spending" = "#e16248")) +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.16))) +
      labs(x = "Jumlah Tanggungan Anak/Remaja", y = "Nilai Belanja ($)", fill = NULL) +
      theme_minimal(base_size = 11.5) +
      theme(legend.position = "bottom")
  })
  
  output$pb1_education <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0, "Data tidak cukup."))
    x |>
      group_by(Education) |>
      summarise(Mean_Spending = mean(Total_Spending, na.rm = TRUE), N = n(), .groups = "drop") |>
      ggplot(aes(reorder(Education, Mean_Spending), Mean_Spending, fill = Education)) +
      geom_col(show.legend = FALSE, width = 0.6) +
      geom_text(aes(label = paste0("$", fmt(Mean_Spending), " (n=", N, ")")), hjust = -0.05, size = 3.1) +
      coord_flip() +
      scale_fill_brewer(palette = "Blues") +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.35))) +
      labs(x = NULL, y = "Rata-rata Total Belanja ($)") +
      theme_minimal(base_size = 11)
  })
  
  output$pb1_marital <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0, "Data tidak cukup."))
    x |>
      group_by(Marital_Status) |>
      summarise(Mean_Spending = mean(Total_Spending, na.rm = TRUE), N = n(), .groups = "drop") |>
      ggplot(aes(reorder(Marital_Status, Mean_Spending), Mean_Spending, fill = Marital_Status)) +
      geom_col(show.legend = FALSE, width = 0.6) +
      geom_text(aes(label = paste0("$", fmt(Mean_Spending), " (n=", N, ")")), hjust = -0.05, size = 3.1) +
      coord_flip() +
      scale_fill_brewer(palette = "Set2") +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.35))) +
      labs(x = NULL, y = "Rata-rata Total Belanja ($)") +
      theme_minimal(base_size = 11)
  })
  
  output$pb1_age <- renderPlot({
    x <- d() |> filter(Kelompok_Usia != "Tidak Valid")
    validate(need(nrow(x) > 0, "Data usia tidak cukup."))
    x |>
      group_by(Kelompok_Usia) |>
      summarise(Mean_Spending = mean(Total_Spending, na.rm = TRUE), N = n(), .groups = "drop") |>
      ggplot(aes(Kelompok_Usia, Mean_Spending, fill = Kelompok_Usia)) +
      geom_col(show.legend = FALSE, width = 0.58) +
      geom_text(aes(label = paste0("$", fmt(Mean_Spending), "\n(n=", N, ")")), vjust = -0.25, size = 3.0) +
      scale_fill_brewer(palette = "Dark2") +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.22))) +
      labs(x = NULL, y = "Rata-rata Total Belanja ($)") +
      theme_minimal(base_size = 11)
  })
  
  # ============================================================================
  # TAB 3: PB2 & PB3 — PRODUCT & PROMOTION
  # ============================================================================
  output$pb2_product_bar <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0 && length(spend_vars) > 0 && sum(x[, spend_vars], na.rm = TRUE) > 0, "Data produk tidak tersedia."))
    x |>
      summarise(across(all_of(spend_vars), ~ sum(.x, na.rm = TRUE))) |>
      pivot_longer(everything(), names_to = "Kategori", values_to = "Total") |>
      mutate(
        Kategori = str_remove(Kategori, "^Mnt"),
        Pangsa = Total / sum(Total),
        Rata2 = Total / nrow(x)
      ) |>
      ggplot(aes(reorder(Kategori, Total), Total, fill = Kategori)) +
      geom_col(show.legend = FALSE, width = 0.62) +
      geom_text(aes(label = paste0(fmt(Total), " (", percent_fmt(Pangsa), " | Avg $", round(Rata2, 1), ")")), hjust = -0.04, size = 3.1) +
      coord_flip() +
      scale_fill_brewer(palette = "Dark2") +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.42))) +
      labs(x = NULL, y = "Total Belanja 2 Tahun ($)") +
      theme_minimal(base_size = 11.5)
  })
  
  output$pb3_campaign_rate <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0 && length(campaign_all_vars) > 0, "Data kampanye tidak tersedia."))
    x |>
      summarise(across(all_of(campaign_all_vars), ~ sum(.x == 1, na.rm = TRUE))) |>
      pivot_longer(everything(), names_to = "Kampanye", values_to = "Terima") |>
      mutate(Rate = Terima / nrow(x)) |>
      ggplot(aes(reorder(Kampanye, Rate), Rate, fill = Kampanye == "Response")) +
      geom_col(show.legend = FALSE, width = 0.62) +
      geom_text(aes(label = paste0(Terima, " plg (", percent_fmt(Rate), ")")), hjust = -0.06, size = 3.2) +
      coord_flip() +
      scale_fill_manual(values = c("FALSE" = "#457b9d", "TRUE" = "#e16248")) +
      scale_y_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.25))) +
      labs(x = NULL, y = "Tingkat Penerimaan (Acceptance Rate)") +
      theme_minimal(base_size = 11.5)
  })
  
  output$pb3_response_compare <- renderPlot({
    x <- d() |> filter(Response %in% c(0, 1))
    validate(need(nrow(x) > 0, "Data respons tidak tersedia."))
    x |>
      mutate(Status = ifelse(Response == 1, "Merespons (1)", "Tidak Merespons (0)")) |>
      group_by(Status) |>
      summarise(
        Mean_Spending = mean(Total_Spending, na.rm = TRUE),
        Median_Spending = median(Total_Spending, na.rm = TRUE),
        .groups = "drop"
      ) |>
      pivot_longer(c(Mean_Spending, Median_Spending), names_to = "Metrik", values_to = "Nilai") |>
      mutate(Metrik = recode(Metrik, Mean_Spending = "Mean Spending ($)", Median_Spending = "Median Spending ($)")) |>
      ggplot(aes(Status, Nilai, fill = Metrik)) +
      geom_col(position = "dodge", width = 0.58) +
      geom_text(aes(label = paste0("$", fmt(Nilai))), position = position_dodge(width = 0.58), vjust = -0.35, size = 3.3) +
      scale_fill_manual(values = c("Mean Spending ($)" = "#0d9488", "Median Spending ($)" = "#d97706")) +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.16))) +
      labs(x = "Status Kampanye Terakhir (Response)", y = "Nilai Belanja 2 Tahun ($)", fill = NULL) +
      theme_minimal(base_size = 11.5) +
      theme(legend.position = "bottom")
  })
  
  output$pb3_deals_spending <- renderPlot({
    x <- d() |> filter(is.finite(NumDealsPurchases), is.finite(Total_Spending))
    validate(need(nrow(x) > 0, "Data diskon tidak cukup."))
    p <- ggplot(x, aes(NumDealsPurchases, Total_Spending)) +
      geom_jitter(alpha = 0.35, width = 0.2, color = "#457b9d", size = 1.8) +
      scale_y_continuous(labels = label_comma()) +
      labs(x = "Jumlah Pembelian Menggunakan Diskon (NumDealsPurchases)", y = "Total Belanja 2 Tahun ($)") +
      theme_minimal(base_size = 11.5)
    if (n_distinct(x$NumDealsPurchases) >= 6) {
      p <- p + geom_smooth(method = "loess", se = TRUE, color = "#e16248", fill = "#fecaca")
    }
    p
  })
  
  # ============================================================================
  # TAB 4: PB4 & PB5 — PLACE & DIGITAL
  # ============================================================================
  output$pb4_channel_vol <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0 && length(channel_vars) > 0 && sum(x[, channel_vars], na.rm = TRUE) > 0, "Data kanal tidak tersedia."))
    x |>
      summarise(across(all_of(channel_vars), ~ sum(.x, na.rm = TRUE))) |>
      pivot_longer(everything(), names_to = "Kanal", values_to = "Total") |>
      mutate(
        Kanal = recode(Kanal, NumStorePurchases = "Toko Fisik", NumWebPurchases = "Website", NumCatalogPurchases = "Katalog"),
        Pangsa = Total / sum(Total),
        Rata2 = Total / nrow(x)
      ) |>
      ggplot(aes(reorder(Kanal, Total), Total, fill = Kanal)) +
      geom_col(show.legend = FALSE, width = 0.55) +
      geom_text(aes(label = paste0(fmt(Total), " (", percent_fmt(Pangsa), " | Avg ", round(Rata2, 1), "x)")), hjust = -0.04, size = 3.2) +
      coord_flip() +
      scale_fill_manual(values = c("Toko Fisik" = "#1e3a8a", "Website" = "#0d9488", "Katalog" = "#e16248")) +
      scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.38))) +
      labs(x = NULL, y = "Total Frekuensi Transaksi") +
      theme_minimal(base_size = 11.5)
  })
  
  output$pb4_channel_curve <- renderPlot({
    x <- d()
    validate(need(nrow(x) >= 10 && length(channel_vars) > 0, "Data terlalu sedikit untuk membentuk kurva tren."))
    long_ch <- x |>
      select(Total_Spending, all_of(channel_vars)) |>
      pivot_longer(-Total_Spending, names_to = "Kanal", values_to = "Frekuensi") |>
      mutate(Kanal = recode(Kanal, NumWebPurchases = "Website", NumCatalogPurchases = "Katalog", NumStorePurchases = "Toko Fisik"))
    ggplot(long_ch, aes(Frekuensi, Total_Spending, color = Kanal)) +
      geom_smooth(method = "loess", se = FALSE, linewidth = 1.25) +
      scale_color_manual(values = c("Toko Fisik" = "#1e3a8a", "Website" = "#0d9488", "Katalog" = "#e16248")) +
      scale_y_continuous(labels = label_comma()) +
      labs(x = "Frekuensi Transaksi pada Kanal", y = "Total Belanja 2 Tahun ($)", color = "Kanal") +
      theme_minimal(base_size = 11.5) +
      theme(legend.position = "bottom")
  })
  
  output$pb5_web_visits_purch <- renderPlot({
    x <- d() |> filter(is.finite(NumWebVisitsMonth), is.finite(NumWebPurchases), !is.na(Kelompok_Income))
    validate(need(nrow(x) > 0, "Data kunjungan web tidak cukup."))
    p <- ggplot(x, aes(NumWebVisitsMonth, NumWebPurchases, color = Kelompok_Income)) +
      geom_jitter(alpha = 0.35, width = 0.2, height = 0.2, size = 1.7) +
      scale_color_brewer(palette = "Set1", drop = FALSE) +
      labs(x = "Kunjungan Website Bulan Terakhir (NumWebVisitsMonth)", y = "Pembelian via Web (NumWebPurchases)", color = "Kelompok Income") +
      theme_minimal(base_size = 11.5) +
      theme(legend.position = "bottom")
    if (nrow(x) >= 15) {
      p <- p + geom_smooth(method = "loess", se = FALSE, linewidth = 1.1)
    }
    p
  })
  
  output$pb5_web_deals <- renderPlot({
    x <- d() |> filter(is.finite(NumWebVisitsMonth), is.finite(NumDealsPurchases))
    validate(need(nrow(x) > 0, "Data kunjungan web & diskon tidak cukup."))
    p <- ggplot(x, aes(NumWebVisitsMonth, NumDealsPurchases)) +
      geom_jitter(alpha = 0.35, width = 0.2, height = 0.2, color = "#0d9488", size = 1.7) +
      labs(x = "Kunjungan Website Bulan Terakhir (NumWebVisitsMonth)", y = "Jumlah Pembelian Diskon (NumDealsPurchases)") +
      theme_minimal(base_size = 11.5)
    if (n_distinct(x$NumWebVisitsMonth) >= 6) {
      p <- p + geom_smooth(method = "loess", se = TRUE, color = "#1e3a8a", fill = "#dbeafe")
    }
    p
  })
  
  # ============================================================================
  # TAB 5: SEGMENTASI PELANGGAN (MODUL 5)
  # ============================================================================
  output$seg_rev_share <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0 && sum(x$Total_Spending, na.rm = TRUE) > 0, "Data tidak cukup."))
    x |>
      group_by(Segmen_Short) |>
      summarise(
        Pelanggan = n() / nrow(x),
        Revenue = sum(Total_Spending, na.rm = TRUE) / sum(x$Total_Spending, na.rm = TRUE),
        .groups = "drop"
      ) |>
      pivot_longer(c(Pelanggan, Revenue), names_to = "Metrik", values_to = "Pangsa") |>
      mutate(Metrik = recode(Metrik, Pelanggan = "Pangsa Pelanggan (%)", Revenue = "Kontribusi Revenue (%)")) |>
      ggplot(aes(Segmen_Short, Pangsa, fill = Metrik)) +
      geom_col(position = "dodge", width = 0.65) +
      geom_text(aes(label = percent_fmt(Pangsa)), position = position_dodge(width = 0.65), vjust = -0.35, size = 3.2) +
      scale_y_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.16))) +
      scale_fill_manual(values = c("#0d9488", "#1e3a8a")) +
      labs(x = NULL, y = "Persentase (%)", fill = NULL) +
      theme_minimal(base_size = 11.5) +
      theme(legend.position = "bottom", axis.text.x = element_text(angle = 12, hjust = 1))
  })
  
  output$seg_product_mix <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0 && length(spend_vars) > 0 && sum(x[, spend_vars], na.rm = TRUE) > 0, "Data tidak cukup."))
    x |>
      group_by(Segmen_Short) |>
      summarise(across(all_of(spend_vars), ~ sum(.x, na.rm = TRUE)), .groups = "drop") |>
      pivot_longer(-Segmen_Short, names_to = "Kategori", values_to = "Belanja") |>
      mutate(Kategori = str_remove(Kategori, "^Mnt")) |>
      ggplot(aes(Segmen_Short, Belanja, fill = Kategori)) +
      geom_col(position = "fill", width = 0.62) +
      scale_y_continuous(labels = percent_format()) +
      scale_fill_brewer(palette = "Dark2") +
      labs(x = NULL, y = "Proporsi Kategori Produk (%)", fill = "Produk") +
      theme_minimal(base_size = 11.5) +
      theme(axis.text.x = element_text(angle = 12, hjust = 1))
  })
  
  output$seg_channel_resp <- renderPlot({
    x <- d()
    validate(need(nrow(x) > 0 && length(channel_vars) > 0, "Data tidak cukup."))
    x |>
      group_by(Segmen_Short) |>
      summarise(across(all_of(channel_vars), ~ mean(.x, na.rm = TRUE)), .groups = "drop") |>
      pivot_longer(-Segmen_Short, names_to = "Kanal", values_to = "Rata2") |>
      mutate(Kanal = recode(Kanal, NumWebPurchases = "Website", NumCatalogPurchases = "Katalog", NumStorePurchases = "Toko Fisik")) |>
      ggplot(aes(Segmen_Short, Rata2, fill = Kanal)) +
      geom_col(position = "dodge", width = 0.65) +
      scale_fill_manual(values = c("Toko Fisik" = "#1e3a8a", "Website" = "#0d9488", "Katalog" = "#e16248")) +
      labs(x = NULL, y = "Rata-rata Transaksi", fill = "Kanal") +
      theme_minimal(base_size = 11.5) +
      theme(legend.position = "bottom", axis.text.x = element_text(angle = 12, hjust = 1))
  })
  
  output$seg_summary_table <- renderTable({
    x <- d()
    validate(need(nrow(x) > 0, "Data kosong."))
    tot_rev <- sum(x$Total_Spending, na.rm = TRUE)
    x |>
      group_by(Segmen = Segmen_Short) |>
      summarise(
        N = n(),
        `Pangsa (%)` = round(100 * n() / nrow(x), 1),
        `Revenue (%)` = ifelse(tot_rev > 0, round(100 * sum(Total_Spending, na.rm = TRUE) / tot_rev, 1), 0),
        `Med Income` = fmt(median(Income, na.rm = TRUE)),
        `Med Spend` = fmt(median(Total_Spending, na.rm = TRUE)),
        `Resp (%)` = round(100 * mean(Response == 1, na.rm = TRUE), 1),
        .groups = "drop"
      )
  }, digits = 1)
  
  # ============================================================================
  # TAB 6: REKOMENDASI (MODUL 7)
  # ============================================================================
  output$rekom_table <- renderTable({
    if (!is.null(rekom_df)) {
      rekom_df
    } else {
      tribble(
        ~Prioritas, ~Segmen_Target, ~Tindakan_Strategis, ~Kanal_Fokus, ~Target_KPI_Terukur,
        "P1 (Utama)", "VIP High-Spenders & Affluent Family", "Program loyalitas VIP Wine & Gourmet Club dengan paket bundling Wines + MeatProducts tanpa diskon massal.", "Katalog & Toko Fisik", "Retensi VIP >= 90% dan kenaikan Average Order Value (AOV) 10-15% dalam 2 kuartal.",
        "P2 (Tinggi)", "Budget / Deal-Oriented (Pengunjung Web Tinggi)", "Promo diskon bertingkat (minimum-spend bundle) dan retargeting otomatis bagi pengunjung web > 5x/bulan.", "Website & CRM", "Kenaikan konversi kunjungan web menjadi pembeli sebesar 15-20% dalam 3 bulan.",
        "P3 (Menengah)", "Potential / Under-Monetized (Evaluasi Kampanye)", "Hentikan kampanye massal seragam; terapkan A/B Testing berbasis segmen disertai pencatatan biaya per kontak.", "Omnichannel (CRM)", "Efisiensi biaya promosi hingga 25% dan kenaikan acceptance rate >= 20%."
      )
    }
  })
  
  # ============================================================================
  # TAB 7: PB6 — KUALITAS DATA & CLEANING LOG
  # ============================================================================
  output$quality <- renderTable({
    x <- d()
    tibble(
      Dimensi_Audit = c("Sumber File Aktif", "Pelanggan Unik Terfilter", "Jumlah Variabel", "Total Sel Missing (NA)", "Baris Duplikat Identik", "Income Missing"),
      Hasil = c(
        basename(file_data),
        fmt(nrow(x)),
        as.character(ncol(x)),
        as.character(sum(is.na(x))),
        as.character(sum(duplicated(x))),
        if ("Income" %in% names(x)) as.character(sum(is.na(x$Income))) else "NA"
      )
    )
  })
  
  output$cleaning_log_dt <- renderDT({
    log_show <- if (!is.null(audit_log_df)) {
      audit_log_df
    } else {
      tribble(
        ~No, ~Tahap, ~Objek, ~Temuan, ~Tindakan, ~Status,
        1, "Standardisasi Tipe", "Income, Dt_Customer", "Format teks pada Income dan tanggal dd-mm-yyyy pada Dt_Customer", "Konversi ke numeric dan Date", "Diterapkan",
        2, "Keunikan Data", "Seluruh kolom & ID", "Ditemukan 2 baris duplikat identik dari 2.242 baris mentah", "Hapus baris duplikat -> 2.240 pelanggan unik", "Diterapkan",
        3, "Konsistensi Kategori", "Education, Marital_Status", "Inkonsistensi huruf (graduation, MASTER) & label minor (Alone, Absurd, YOLO)", "Seragamkan Title Case; Alone->Single, Absurd/YOLO->Other", "Diterapkan",
        4, "Kewajaran Nilai", "Year_Birth, Biner", "Tahun lahir < 1925 (3 baris) & nilai indikator biner tidak valid (Response = 9)", "Ganti Year_Birth dengan median (1970) & rekode biner->0", "Diterapkan",
        5, "Kelengkapan & Ekstrem", "Income", "24 missing value (NA) dan 1 nilai ekstrem (666.666 > 200.000)", "Tandai flag lalu imputasi median Income per Education", "Diterapkan",
        6, "Audit Outlier & POS", "Mnt*, Purchases", "Outlier IQR pada belanja premium & 1 kasus Spending > 0 dengan Purchases = 0", "Outlier belanja dipertahankan; anomali POS dicatat", "Review"
      )
    }
    datatable(log_show, options = list(scrollX = TRUE, pageLength = 6), rownames = FALSE)
  })
  
  output$preview <- renderDT({
    datatable(d(), options = list(scrollX = TRUE, pageLength = 10), rownames = FALSE)
  })
}

shinyApp(ui, server)
