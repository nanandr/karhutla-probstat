# Dashboard Kualitas Udara dan Karhutla Kalimantan

Dashboard analitik interaktif berbasis **R Shiny** `bslib` Bootstrap 5, `plotly`, `leaflet`, `DT` untuk memantau kualitas udara **AQI PM2,5** serta deteksi kebakaran hutan dan lahan **Karhutla** / titik panas satelit di wilayah **Palangkaraya**, **Pontianak**, dan **Bandung**.

## 1. Pengenalan: Apa Aplikasi Ini & Fungsinya

**Dashboard Kualitas Udara dan Karhutla Kalimantan** menggabungkan data reanalisis kualitas udara harian, kovariat cuaca historis, dan deteksi anomali panas satelit ke dalam satu alur kerja interaktif. Aplikasi ini dirancang untuk membantu pengguna:

* **Memantau kualitas udara harian** menggunakan skala AQI PM2,5 US EPA (0–500) serta melacak jumlah hari yang melampaui ambang batas tidak sehat (`AQI > 100` dan `AQI > 150`).
* **Memvisualisasikan dinamika jeda waktu (lag)** antara aktivitas kebakaran (jumlah piksel panas atau *Fire Radiative Power* dalam MW) dan lonjakan AQI PM2,5 di hari-hari berikutnya.
* **Memeriksa sebaran spasial titik panas** di sekitar masing-masing kota dalam radius pengamatan (**100 km** untuk Palangkaraya dan Pontianak; **25 km** untuk Bandung).
* **Menjalankan analisis statistik dan ekonometrika secara dinamis**, mencakup korelasi non-parametrik, perbandingan periode (Normal vs. Karhutla), uji antar kota, dan regresi OLS hierarkis dengan galat baku Newey-West HAC.

### Sumber Data

| Domain | Sumber | Variabel Utama |
| :--- | :--- | :--- |
| **Kualitas Udara** | Open-Meteo Air Quality API (reanalisis CAMS/SILAM) | Rata-rata harian PM2,5, PM10 (µg/m³), dan **AQI PM2,5 (US EPA, 0–500)** |
| **Titik Panas** | NASA FIRMS (sensor VIIRS / MODIS) | Koordinat anomali panas, **Fire Radiative Power (FRP, MW)**, dan tingkat kepercayaan (`l`, `n`, `h`) |
| **Cuaca** | Open-Meteo Historical Weather API | Curah hujan harian (`mm`), suhu udara rata-rata (`°C`), kecepatan angin maks (`km/jam`) |

> **Catatan Metodologis Penting:** Seluruh hasil merupakan **asosiasi statistik empiris**, bukan hubungan kausalitas deterministik. Sensor optik satelit dapat mengalami *undercounting* saat tutupan awan tebal, dan satu piksel panas mewakili anomali suhu—bukan satu kejadian kebakaran tunggal maupun luas area terbakar riil.

## 2. Struktur Proyek & Cara Menjalankan

`app.R` membutuhkan struktur direktori berikut:

```text
.
├── app.R          # Antarmuka Shiny, logika server, dan mesin analisis statistik dinamis
├── R/             # Skrip pembantu yang dimuat otomatis saat aplikasi dijalankan
├── data/          # Snapshot .rds lokal yang dipantau otomatis setiap 5 detik
└── www/           # Aset statis (styles.css, news-ticker.js, Frame 798.ico)
```

### Paket R yang Dibutuhkan

Pastikan seluruh paket yang dipanggil di `app.R` sudah terpasang sebelum menjalankan aplikasi secara lokal:

```r
install.packages(c(
  "shiny", "bslib", "dplyr", "tidyr",
  "ggplot2", "plotly", "leaflet", "DT"
))
```

### Menghapus Data AQI & Hotspot (`clear_data`)

Untuk menghapus semua data AQI PM2,5 dan titik panas hotspot yang tersimpan di folder `data/`, gunakan perintah command line berikut:

```bash
Rscript scripts/clear_data.R
```

Atau dari dalam lingkungan R:

```r
source("R/clear_data.R")
clear_data()
```

Perintah ini akan menghapus:
- `data/kualitas_udara.rds` (data AQI)
- `data/hotspots.rds` (data titik panas)
- Semua file `data/hotspots-download-*.rds`

---

### Menjalankan Aplikasi

```r
shiny::runApp("app.R")
```

Saat pertama kali dijalankan, aplikasi akan memuat seluruh skrip di folder `R/`, menjalankan pembaruan titik panas di latar belakang (`jalankan_refresh_hotspots_latar()`), dan menampilkan animasi pembuka (klik **Lewati intro** untuk langsung masuk). Ticker **BERITA TERKINI** di bagian atas menampilkan berita terbaru terkait karhutla Kalimantan.

## 3. Alur Penggunaan Fitur

### 3.1 Sidebar Filter

<img src="https://ik.imagekit.io/nanandr/karhutla-probstat/guidebook/sidebar.png" height="700">

### 3.2 Kartu Indikator Utama

<img src="https://ik.imagekit.io/nanandr/karhutla-probstat/guidebook/grid.png" height="300">
### Langkah 1 — Atur Filter Global (Sidebar Kiri: `Filter & Parameter`)

Seluruh grafik, peta, kartu indikator, dan uji statistik akan diperbarui mengikuti pengaturan di sidebar:

1. **Pilih Kota (`kota`)**: Pilih **Palangkaraya** (bawaan), **Pontianak**, atau **Bandung**.
2. **Rentang Tanggal Pengamatan (`tgl`)**: Tentukan jendela tanggal pengamatan (bawaan `2026-07-15` s/d `2026-08-31`, maksimal hingga tanggal hari ini).
3. **Perbarui AQI & hotspot**: Klik tombol ini untuk menjalankan proses latar belakang yang mengambil data hotspot NASA FIRMS dan AQI Open-Meteo terbaru untuk seluruh kota pada rentang tanggal terpilih. Pantau kotak terminal **Log Aktivitas** di bagian bawah sidebar untuk melihat riwayat status berstempel waktu (`✔` berhasil / `✘` gagal).
4. **Jendela Rata-rata Bergerak (Hari) (`ma_k`)**: Atur jendela *moving average* sisi kiri (`3–30` hari, bawaan `7`) untuk menghaluskan fluktuasi harian AQI.
5. **Lag Titik Panas (Hari) (`lag_api`)**: Geser variabel aktivitas kebakaran mundur `0–7` hari (bawaan `2`) untuk memodelkan waktu tempuh dispersi asap.
6. **Ukuran Kebakaran (`var_api`)**: Pilih metrik intensitas kebakaran antara **Jumlah titik panas** (jumlah piksel panas) atau **Total FRP (MW)** (total daya radiasi api).

### Langkah 2 — Membaca Kartu Indikator Utama (KPI)

Empat kartu ringkasan berada tepat di atas panel tab utama:

| Kartu KPI | Informasi yang Ditampilkan |
| :--- | :--- |
| **Rata-rata AQI PM2,5** | Nilai rata-rata AQI PM2,5 pada kota dan rentang tanggal terpilih, diberi warna sesuai kategori US EPA beserta label kategorinya. |
| **Kategori Dominan** | Kategori AQI yang paling sering muncul beserta jumlah harinya dari total hari pengamatan yang valid. |
| **Total Piksel Panas / Total FRP Kebakaran** | Total piksel panas (dalam radius analisis kota) atau total FRP (MW), lengkap dengan waktu pembaruan snapshot NASA FIRMS terakhir. |
| **Hari Tidak Sehat (AQI > 100)** | Jumlah dan persentase hari yang melampaui ambang batas kelompok sensitif (`AQI > 100`). |

## 4. Memahami Isi Setiap Tab

### Tab 1: `Ringkasan` (Statistik Deskriptif & Uji Normalitas)

![Ringkasan](https://ik.imagekit.io/nanandr/karhutla-probstat/guidebook/ringkasan.png)

* **Statistik Deskriptif Parameter**: Tabel ringkasan (`n`, jumlah data hilang, Rata-rata, Median, SD, Min, Q1, Q3, Maks, dan Skewness) untuk AQI PM2,5, jumlah piksel panas, total FRP, curah hujan, suhu udara, dan kecepatan angin maks.
* **Proporsi Hari per Kategori Kualitas Udara**: Grafik batang interaktif yang menampilkan persentase hari pada enam kategori US EPA (*Baik*, *Sedang*, *Tidak Sehat (Sensitif)*, *Tidak Sehat*, *Sangat Tidak Sehat*, *Berbahaya*).
* **Uji Normalitas Shapiro-Wilk**: Menguji apakah AQI PM2,5, jumlah piksel panas, dan total FRP berdistribusi normal. Jika `p < 0,05` (tidak normal), analisis inferensial selanjutnya menggunakan uji non-parametrik (Spearman, Mann-Whitney U, Kruskal-Wallis).

### Tab 2: `Tren` (Dinamika Deret Waktu)

![Tren](https://ik.imagekit.io/nanandr/karhutla-probstat/guidebook/tren.png)

* **Grafik Dua Sumbu**: Menyandingkan AQI PM2,5 harian (garis hijau tua solid) dan rata-rata bergerak `k`-hari (garis mint putus-putus) pada sumbu kiri dengan batang aktivitas kebakaran harian (`Jumlah titik panas` atau `Total FRP`) pada sumbu kanan.
* **Garis Ambang Batas**: Garis putus-putus oranye menandai **AQI 100** (*Ambang Sensitif*) dan garis merah menandai **AQI 150** (*Ambang Tidak Sehat*), memudahkan pengamatan lonjakan AQI beberapa hari setelah puncak titik panas.

### Tab 3: `Peta Titik Panas` (Sebaran Spasial)

![Peta](https://ik.imagekit.io/nanandr/karhutla-probstat/guidebook/peta.png)

* **Peta Leaflet Interaktif**: Terpusat pada koordinat kota terpilih dengan lingkaran biru penanda radius pengamatan (**100 km** untuk Palangkaraya/Pontianak, **25 km** untuk Bandung).
* **Mode Tampilan Adaptif**:
  * **≤ 2.000 deteksi**: Menampilkan titik deteksi individual berwarna sesuai tingkat *confidence* NASA FIRMS (**Rendah**, **Nominal**, **Tinggi**) dengan *popup* tanggal, FRP (MW), dan *confidence*.
  * **> 2.000 deteksi**: Merangkum deteksi ke dalam petak grid ~4 km (`0,04°`) berwarna sesuai kepadatan (**Rendah** ≤10, **Sedang** 11–50, **Tinggi** 51–200, **Sangat tinggi** >200).

### Tab 4: `Hubungan` (Korelasi Lag & Kontrol Cuaca)

![Hubungan](https://ik.imagekit.io/nanandr/karhutla-probstat/guidebook/hubungan.png)

* **Korelasi Rank Spearman per Lag Waktu (0–7 Hari)**: Menampilkan koefisien Spearman `rho` beserta interval kepercayaan 95% untuk lag 0–7 hari. Batang berpola garis menunjukkan lag yang tidak signifikan, sedangkan lag aktif disorot hijau tua. **Tips:** Klik langsung batang pada grafik untuk mengubah slider `Lag Titik Panas` di sidebar.
* **Diagram Pencar (Scatter Plot)**: Memetakan intensitas kebakaran pada lag terpilih terhadap AQI PM2,5, dibedakan antara **Hari Kering (≤1 mm)** dan **Hari Hujan (>1 mm)** dengan kurva tren LOESS untuk melihat efek pencucian polutan oleh hujan.
* **Ringkasan Korelasi Bivariat vs. Parsial**: Membandingkan `rho` Spearman bivariat dengan `rho` parsial (setelah mengontrol curah hujan dan kecepatan angin) guna menguji kekokohan hubungan terhadap faktor cuaca.

### Tab 5: `Perbandingan` (Perbandingan Periode & Antar Kota)

![Perbandingan](https://ik.imagekit.io/nanandr/karhutla-probstat/guidebook/perbandingan.png)

* **Parameter Pengujian Perbandingan Periode**: Tentukan sub-rentang tanggal (**Rentang Periode Karhutla**) di dalam rentang pengamatan sidebar. Hari di luar sub-rentang tersebut otomatis dikelompokkan sebagai **Periode Normal** dan ditampilkan pada bilah *timeline* visual.
* **Uji Mann-Whitney U**: Membandingkan peringkat AQI PM2,5 antara Periode Normal dan Periode Karhutla (median, IQR, normalitas Shapiro-Wilk per periode, nilai `W`, `p`, dan ukuran efek `r`).
* **Uji Chi-Square**: Menguji pergeseran proporsi kategori kualitas udara antara kedua periode.
* **Uji Kruskal-Wallis & Uji Lanjut Dunn Antar Kota**: Membandingkan AQI PM2,5 antar seluruh kota aktif (`H`, `df`, `p`, ukuran efek `ε²`) disertai tabel interaktif `DT` untuk perbandingan berpasangan Dunn (*adjusted Holm*).

### Tab 6: `Regresi` (Regresi Hierarkis & Diagnostik Ekonometrika)

![Regresi](https://ik.imagekit.io/nanandr/karhutla-probstat/guidebook/regresi.png)

* **Evaluasi Ukuran Sampel**: Memeriksa kecukupan jumlah observasi `n` terhadap syarat minimum Green (1991: `50 + 8k`, dengan `k` jumlah prediktor).
* **Regresi Hierarkis**: Membandingkan **Blok 1** (kovariat cuaca saja: curah hujan, suhu, angin maks) dengan **Blok 2** (cuaca + ukuran kebakaran pada lag terpilih) melalui nilai `ΔR²` dan uji `F`.
* **Koefisien OLS vs. Newey-West HAC**: Menyajikan estimasi OLS standar berdampingan dengan galat baku **Newey-West HAC** yang kebal terhadap heteroskedastisitas dan autokorelasi.
* **Uji Asumsi Klasik & VIF**: Menguji normalitas residual (Shapiro-Wilk), autokorelasi serial (Durbin-Watson; nilai di luar `1,5–2,5` menandakan perlunya galat baku HAC), homoskedastisitas (Breusch-Pagan), dan multikolinearitas (`VIF < 3` dan Tolerance).
* **Plot Diagnostik & ACF**: Menampilkan 4 plot diagnostik residual (*Residual vs fitted*, *Normal Q-Q*, *Scale-location*, *Residual vs leverage*) serta plot **ACF** residual hingga lag 14 hari.

### Tab 7: `Metodologi` & `The People Behind Project`

* **7. Metodologi**: Dokumentasi lengkap mengenai sumber data, radius spasial, penyelarasan lag, metode statistik/ekonometrika, dan batasan interpretasi.
* **The People Behind Project**: Kredit tim pengembang **Kelompok: Banjir wae atuh ieu teh** (*Hilmi Mithwa Ramadhan*, *Nandana Rafi Ardika*, *Ikhsanul Richi Fauzi*).
