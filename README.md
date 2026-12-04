# Customer Personality Analysis & BI Dashboard — PT Santapan Nusantara Retail

Proyek analisis data *end-to-end* menggunakan data dummy mencakup audit kualitas data, pembersihan & rekayasa fitur, eksplorasi lintas dimensi pemasaran **4P (People, Product, Promotion, Place)**, segmentasi pelanggan berbasis aturan bisnis, hingga dashboard interaktif menggunakan **R Shiny**.

## Struktur Repository

```text
customer-personality-bi/
├── app.R                                # Aplikasi Dashboard Interaktif R Shiny
├── eda_data_cleaning.Rmd                # Script lengkap EDA, Data Cleaning & Segmentasi (Modul 1–7)
├── eda_data_cleaning.html               # Laporan HTML hasil render R Markdown
├── marketing_campaign_peserta.csv       # Dataset mentah Customer Personality Analysis
├── output/                              # Direktori otomatis artefak CSV & grafik hasil render Rmd
└── docs/
    ├── Laporan_Hasil_Analisis_Data_Customer_Personality.pdf
    └── Presentasi_Hasil_Analisis_Data_Customer_Personality.pptx
```

## Ringkasan Alur Analisis (4P Framework)

1. **People (PB1):** Analisis demografi pelanggan (`Year_Birth`, `Education`, `Marital_Status`, `Income`, `Kidhome`, `Teenhome`) terhadap total dan rata-rata belanja.
2. **Product (PB2):** Kontribusi pendapatan dan komposisi kategori produk (`Wines`, `Fruits`, `Meat`, `Fish`, `Sweet`, `Gold`) pada tiap segmen pelanggan.
3. **Promotion (PB3):** Evaluasi *acceptance rate* kampanye (`AcceptedCmp1`–`AcceptedCmp5` & `Response`) serta sensitivitas pembelian diskon (`NumDealsPurchases`).
4. **Place & Digital (PB4 & PB5):** Perbandingan transaksi antar kanal (`Web`, `Catalog`, `Store`) dan korelasi kunjungan situs bulanan (`NumWebVisitsMonth`) terhadap konversi pembelian web.
5. **Kualitas Data & Segmentasi (PB6):** Audit *missing values*, duplikasi, anomali usia/pendapatan, serta pembentukan segmen pelanggan (*Champions*, *Loyal Spenders*, *Potential Loyalists*, *At Risk / Low Engagement*).

## Cara Menjalankan Proyek

### 1. Menjalankan Analisis & Menghasilkan Dataset Bersih (`output/`)
Buka `eda_data_cleaning.Rmd` di **RStudio** dan klik **Knit** (atau jalankan di console R):
```r
rmarkdown::render("eda_data_cleaning.Rmd")
```
Proses ini akan otomatis mengekspor dataset bersih (`output/marketing_campaign_prepared.csv`), log audit pembersihan data, serta grafik resolusi tinggi ke folder `output/`.

### 2. Menjalankan Dashboard Interaktif R Shiny
Jalankan aplikasi dashboard dari folder utama proyek:
```r
shiny::runApp("app.R")
```
atau dengan klik link berikut:
https://rahmadazmy.shinyapps.io/retail-marketing-4p-analytics-bnsp-project/
> **Catatan:** Paket R yang digunakan antara lain `shiny`, `bslib`, `tidyverse`, `readr`, `scales`, `lubridate`, dan `DT`. Jika belum terpasang, `app.R` akan menginstalnya secara otomatis saat pertama kali dijalankan.
