# SANTAPAN NUSANTARA RETAIL — Customer Personality Analysis & BI Dashboard

**Customer Personality Analysis & BI Dashboard** merupakan aplikasi intelijen bisnis (*Business Intelligence*) berbasis web yang dikembangkan menggunakan **R Shiny** untuk membantu mengeksplorasi perilaku pelanggan, mengevaluasi performa bauran pemasaran **4P (People, Product, Promotion, Place)**, memetakan segmentasi pelanggan, serta memantau kualitas data secara interaktif.

Proyek ini disusun sebagai portofolio analisis data *end-to-end* untuk studi kasus **PT Santapan Nusantara Retail** (skema Uji Kompetensi Data Analyst).

[**Buka Dashboard Interaktif**](https://rahmadazmy.shinyapps.io/retail-marketing-4p-analytics-bnsp-project/)

## Daftar Isi

 1. [Gambaran Umum](#gambaran-umum)

 2. [Fitur Aplikasi](#fitur-aplikasi)

 3. [Kerangka Analisis 4P & Segmentasi](#kerangka-analisis-4p--segmentasi)

 4. [Temuan Utama & Rekomendasi Strategis](#temuan-utama--rekomendasi-strategis)

 5. [Teknologi dan Paket R](#teknologi-dan-paket-r)

 6. [Struktur Repositori](#struktur-repositori)

 7. [Menjalankan Aplikasi Secara Lokal](#menjalankan-aplikasi-secara-lokal)

 8. [Panduan Penggunaan](#panduan-penggunaan)

 9. [Struktur dan Ketentuan Dataset](#struktur-dan-ketentuan-dataset)

10. [Dokumentasi Pendukung](#dokumentasi-pendukung)

11. [Penulis](#penulis)

## Gambaran Umum

Pemahaman terhadap karakteristik demografi, preferensi produk, respons promosi, dan pemilihan kanal belanja merupakan fondasi utama dalam merancang strategi pemasaran ritel yang tepat sasaran. Tanpa segmentasi yang jelas, alokasi anggaran promosi berisiko tidak efisien karena menyasar kelompok pelanggan yang kurang responsif.

Dashboard **Santapan Nusantara Retail** dikembangkan untuk menjembatani proses audit data mentah hingga penyajian *insight* strategis melalui antarmuka interaktif. Pengguna dapat menyaring profil pelanggan berdasarkan tingkat pendidikan, status pernikahan, jumlah tanggungan anak, rentang pendapatan (*income*), *recency*, respons kampanye, maupun segmen bisnis secara *real-time*.

Seluruh visualisasi dan metrik ringkasan diperbarui secara dinamis mengikuti filter yang dipilih, dilengkapi fitur unduh data terfilter dalam format CSV.

## Fitur Aplikasi

| Menu | Fungsi | 
| ----- | ----- | 
| **Ringkasan 4P** | Menampilkan kartu KPI utama (Total Pelanggan, Median Income, Total Belanja 2 Tahun, dan Response Rate) beserta ikhtisar empat dimensi 4P. | 
| **PB1: People** | Menganalisis hubungan pendapatan, jumlah tanggungan anak, pendidikan, status pernikahan, dan kelompok usia terhadap nilai belanja pelanggan. | 
| **PB2 & PB3: Product & Promo** | Mengevaluasi kontribusi pendapatan per kategori produk, *acceptance rate* setiap gelombang kampanye (`Cmp1`–`Cmp5` & `Response`), perbandingan belanja responden vs non-responden, serta sensitivitas diskon. | 
| **PB4 & PB5: Place & Digital** | Membandingkan volume dan kurva belanja antar kanal (`Toko Fisik`, `Website`, `Katalog`) serta menganalisis hubungan kunjungan website bulanan terhadap pembelian web dan transaksi diskon. | 
| **Segmentasi Bisnis** | Menyajikan perbandingan pangsa populasi vs kontribusi *revenue*, proporsi kategori produk, dan rata-rata transaksi kanal pada empat segmen pelanggan. | 
| **Insight & Rekomendasi** | Merangkum sintesis temuan lintas dimensi, evaluasi korelasi vs kausalitas beserta faktor pengganggu (*confounder*), serta tabel rekomendasi strategis terukur. | 
| **PB6: Kualitas Data** | Menampilkan audit kualitas dataset aktif secara dinamis, *Data Cleaning Log*, serta pratinjau interaktif dataset bersih. | 

Pada panel sisi (*sidebar*), aplikasi menyediakan kontrol filter global:

* Filter **Pendidikan**, **Status Pernikahan**, dan **Tanggungan Anak**.

* Penggeser (*slider*) **Rentang Income ($)** dan **Recency (Hari Terakhir)**.

* Filter **Respons Kampanye Terakhir** dan **Filter Segmen**.

* Tombol **Reset Filter** dan **Unduh CSV** untuk mengekspor subset data hasil penyaringan.

## Kerangka Analisis 4P & Segmentasi

Analisis pada proyek ini disusun mengikuti enam pertanyaan bisnis utama (`PB1`–`PB6`) dan aturan segmentasi berbasis data:

### 1. Dimensi People (`PB1`)

Mengidentifikasi profil demografi pelanggan (`Age`, `Education`, `Marital_Status`, `Income`, `Kidhome`, `Teenhome`) yang menghasilkan rata-rata dan total nilai belanja tertinggi selama periode pengamatan 2 tahun.

### 2. Dimensi Product (`PB2`)

Memetakan distribusi dan pangsa belanja pada enam kategori produk (`MntWines`, `MntFruits`, `MntMeatProducts`, `MntFishProducts`, `MntSweetProducts`, `MntGoldProds`) untuk mengetahui produk penggerak utama pendapatan.

### 3. Dimensi Promotion (`PB3`)

Mengukur tingkat penerimaan (*acceptance rate*) pada lima kampanye historis (`AcceptedCmp1`–`AcceptedCmp5`) dan kampanye terakhir (`Response`), membandingkan nilai belanja responden dengan non-responden, serta menguji kaitan transaksi diskon (`NumDealsPurchases`) terhadap total belanja.

### 4. Dimensi Place & Digital (`PB4` & `PB5`)

Mengevaluasi volume transaksi dan nilai belanja di tiga kanal penjualan (`NumStorePurchases`, `NumWebPurchases`, `NumCatalogPurchases`), serta menguji pola kunjungan website bulanan (`NumWebVisitsMonth`) berdasarkan kelompok pendapatan.

### 5. Aturan Segmentasi Pelanggan

Berdasarkan nilai median pendapatan (`Income`), median total belanja (`Total_Spending`), dan keberadaan tanggungan anak (`Total_Children`), pelanggan dikelompokkan ke dalam empat segmen:

* **1. VIP High-Spenders:** Belanja di atas atau sama dengan median, tanpa tanggungan anak (`Total_Children == 0`).

* **2. Affluent Family:** Belanja di atas atau sama dengan median, memiliki tanggungan anak (`Total_Children > 0`).

* **3. Potential / Under-Monetized:** Belanja di bawah median, namun memiliki pendapatan di atas atau sama dengan median.

* **4. Budget / Deal-Oriented:** Pendapatan dan nilai belanja berada di bawah median.

> **Catatan:** Pembagian kelompok pendapatan (`Income Rendah`, `Income Menengah`, `Income Tinggi`) dihitung menggunakan batas kuantil global dari dataset utama agar konsisten saat pengguna mempersempit filter di sidebar.

## Temuan Utama & Rekomendasi Strategis

| Prioritas | Segmen Target | Temuan & Tindakan Strategis | Kanal Fokus | Target KPI Terukur | 
| ----- | ----- | ----- | ----- | ----- | 
| **P1 (Utama)** | **VIP High-Spenders & Affluent Family** | Mendominasi porsi *revenue* dengan preferensi pada `Wines` dan `MeatProducts`. Bangun program loyalitas *VIP Wine & Gourmet Club* dengan paket *bundling* tanpa diskon massal. | Katalog & Toko Fisik | Retensi VIP $\ge 90\%$ dan kenaikan *Average Order Value* (AOV) $10\%\text{--}15\%$ dalam 2 kuartal. | 
| **P2 (Tinggi)** | **Budget / Deal-Oriented** | Kunjungan web bulanan tinggi berkorelasi dengan pembelian diskon (`NumDealsPurchases`), bukan nilai belanja besar. Terapkan promo diskon bertingkat (*minimum-spend bundle*) dan *retargeting* pengunjung web $> 5\times$/bulan. | Website & CRM | Kenaikan konversi kunjungan web menjadi pembeli sebesar $15\%\text{--}20\%$ dalam 3 bulan. | 
| **P3 (Menengah)** | **Potential / Under-Monetized** | Responden kampanye mencatat belanja median hampir $3\times$ lipat non-responden, namun kampanye seragam kurang efisien. Terapkan *A/B Testing* berbasis segmen disertai pencatatan biaya per kontak. | Omnichannel (CRM) | Efisiensi biaya promosi hingga $25\%$ dan kenaikan *acceptance rate* $\ge 20\%$. | 

## Teknologi dan Paket R

Aplikasi dikembangkan menggunakan bahasa pemrograman **R** dengan kerangka kerja **Shiny** dan antarmuka modern **bslib**.

Paket utama yang digunakan:

| Paket | Kegunaan dalam aplikasi | 
| ----- | ----- | 
| `shiny` | Membangun kerangka aplikasi web interaktif dan logika reaktif. | 
| `bslib` | Menyusun tata letak *navbar*, kartu (*card*), *value box*, dan tema Bootstrap 5. | 
| `dplyr` | Melakukan penyaringan, pengelompokan, dan agregasi data. | 
| `tidyr` | Mengubah struktur tabel (*pivoting*) untuk kebutuhan visualisasi. | 
| `ggplot2` | Membuat grafik batang, sebaran (*scatter/jitter*), dan kurva pemulusan (*loess*). | 
| `stringr` | Membersihkan dan memformat label teks kategori. | 
| `tibble` | Menyusun tabel ringkasan audit dan rekomendasi strategis. | 
| `readr` | Membaca dataset CSV secara otomatis dengan deteksi pemisah kolom. | 
| `scales` | Memformat angka ribuan, mata uang, dan persentase pada grafik maupun KPI. | 
| `lubridate` | Mengonversi kolom tanggal pendaftaran pelanggan (`Dt_Customer`) dan menghitung usia. | 
| `DT` | Menampilkan tabel interaktif *Data Cleaning Log* dan pratinjau dataset bersih. | 

## Struktur Repositori

```text
retail-marketing-4p-analytics-bnsp-project/
├── app.R                                # Kode utama aplikasi Dashboard Interaktif R Shiny
├── eda_data_cleaning.Rmd                # Script lengkap audit kualitas data, cleaning, EDA & segmentasi
├── eda_data_cleaning.html               # Laporan HTML hasil render R Markdown
├── marketing_campaign_peserta.csv       # Dataset utama Customer Personality Analysis
├── output/                              # Direktori artefak CSV (dataset bersih, log audit) & grafik
├── docs/
│   ├── Laporan Hasil Analisis Data - Customer Personality Analysis.pdf
│   └── Presentasi Hasil Analisis Data - Customer Personality Analysis.pptx
├── LICENSE
└── README.md
```

## Menjalankan Aplikasi Secara Lokal

### Prasyarat

* **R** (versi 4.3 atau lebih baru disarankan) telah terpasang.

* **RStudio** (disarankan untuk mempermudah proses *render* R Markdown dan menjalankan Shiny).

### 1. Unduh atau klon repositori

Klon repositori ini ke komputer lokal Anda:

```bash
git clone https://github.com/rahmadazmy/retail-marketing-4p-analytics-bnsp-project.git
```

Masuk ke direktori proyek:

```bash
cd retail-marketing-4p-analytics-bnsp-project
```

### 2. Pasang paket yang dibutuhkan

Jalankan perintah berikut pada konsol R:

```r
packages <- c(
  "shiny",
  "bslib",
  "dplyr",
  "tidyr",
  "ggplot2",
  "stringr",
  "tibble",
  "readr",
  "scales",
  "lubridate",
  "DT"
)

installed <- rownames(installed.packages())
to_install <- setdiff(packages, installed)

if (length(to_install) > 0) {
  install.packages(to_install)
}
```

### 3. Hasilkan dataset bersih (Opsional)

Jika ingin mereproduksi proses pembersihan data dari awal dan memperbarui isi folder `output/`, jalankan:

```r
rmarkdown::render("eda_data_cleaning.Rmd")
```
- **Laporan Hasil Analisis Data & Cleaning (HTML):** [Buka Laporan Interaktif EDA & Cleaning]([https://rahmadazmy.github.io/eda_data_cleaning.html](https://rahzmy.github.io/retail-marketing-4p-analytics/))

### 4. Jalankan aplikasi dashboard

Jalankan aplikasi dari folder utama proyek:

```r
shiny::runApp("app.R")
```

## Panduan Penggunaan

1. Buka [**Dashboard Santapan Nusantara Retail**](https://rahmadazmy.shinyapps.io/retail-marketing-4p-analytics-bnsp-project/) atau jalankan aplikasi secara lokal.

2. Tinjau metrik utama pada tab **Ringkasan 4P** untuk memperoleh gambaran umum populasi, pendapatan, total belanja, dan tingkat respons kampanye.

3. Gunakan panel **Filter Eksplorasi Data** di sisi kiri untuk membatasi analisis berdasarkan pendidikan, status pernikahan, tanggungan anak, rentang pendapatan, *recency*, respons kampanye, atau segmen tertentu.

4. Jelajahi tab **PB1: People**, **PB2 & PB3: Product & Promo**, dan **PB4 & PB5: Place & Digital** untuk membaca ringkasan jawaban dinamis pada banner atas serta melihat detail visualisasinya.

5. Buka tab **Segmentasi Bisnis** untuk membandingkan kontribusi pendapatan dan preferensi produk di tiap segmen pelanggan.

6. Tinjau tab **Insight & Rekomendasi** untuk melihat sintesis kausalitas, variabel pengganggu (*confounder*), serta rencana aksi pemasaran.

7. Gunakan tab **PB6: Kualitas Data** untuk memeriksa ringkasan audit data aktif, riwayat pembersihan data, atau menekan tombol **Unduh CSV** di sidebar untuk menyimpan data terfilter.

## Struktur dan Ketentuan Dataset

Aplikasi secara otomatis mendeteksi file dataset bersih di folder `output/` (`marketing_campaign_prepared.csv` atau `marketing_campaign_clean.csv`), dan akan beralih ke `marketing_campaign_peserta.csv` apabila file olahan belum tersedia.

Ringkasan struktur dataset utama:

| Informasi | Keterangan | 
| ----- | ----- | 
| Jumlah observasi bersih | 2.240 pelanggan unik (setelah penghapusan 2 baris duplikat dari 2.242 baris mentah) | 
| Variabel demografi | `ID`, `Year_Birth`, `Education`, `Marital_Status`, `Income`, `Kidhome`, `Teenhome`, `Dt_Customer`, `Recency` | 
| Variabel belanja produk (2 tahun) | `MntWines`, `MntFruits`, `MntMeatProducts`, `MntFishProducts`, `MntSweetProducts`, `MntGoldProds` | 
| Variabel kanal & diskon | `NumDealsPurchases`, `NumWebPurchases`, `NumCatalogPurchases`, `NumStorePurchases`, `NumWebVisitsMonth` | 
| Variabel respons kampanye | `AcceptedCmp1`, `AcceptedCmp2`, `AcceptedCmp3`, `AcceptedCmp4`, `AcceptedCmp5`, `Response`, `Complain` | 

**Catatan pembersihan data yang diterapkan otomatis:**

* Penyeragaman kategori `Education` (*Title Case*) serta penggabungan label minor `Marital_Status` (`Alone` $\rightarrow$ `Single`; `Absurd` & `YOLO` $\rightarrow$ `Other`).

* Penanganan nilai ekstrem `Income` ($\ge 200.000$) dan usia tidak valid ($< 18$ atau $> 100$ tahun) agar tidak mendistorsi perhitungan statistik dan grafik.

## Dokumentasi Pendukung

Selain kode aplikasi dan skrip analisis, repositori ini dilengkapi dokumen laporan dan presentasi pada direktori `docs/`:

* **Laporan Hasil Analisis Data (PDF):** [`docs/Laporan Hasil Analisis Data - Customer Personality Analysis.pdf`](docs/Laporan%20Hasil%20Analisis%20Data%20-%20Customer%20Personality%20Analysis.pdf)


## Penulis

**Rahmad Azmy Rizkiyansyah D.**

Program Studi Statistika

Fakultas Matematika dan Ilmu Pengetahuan Alam

Universitas Negeri Jakarta

## Tautan Aplikasi

[**Santapan Nusantara Retail — Customer Personality Analysis & BI Dashboard**](https://rahmadazmy.shinyapps.io/retail-marketing-4p-analytics-bnsp-project/)

Terima kasih telah meninjau proyek ini. Semoga dashboard dan dokumentasi analisis ini bermanfaat sebagai referensi eksplorasi data pemasaran ritel dan implementasi *Business Intelligence* berbasis R Shiny.
