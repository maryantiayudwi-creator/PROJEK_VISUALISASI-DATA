# PROJEK_VISUALISASI-DATA
# Kesenjangan Kapasitas Pembangkit dan Akses Listrik Rumah Tangga Antarprovinsi di Indonesia, 2024 (SDG 7)

Proyek mata kuliah **Visualisasi Data dan Informasi** [Universitas Jenderal Soedirman, Fakultas MIPA, Program Studi Statistika].

## Deskripsi Singkat

Proyek ini mengkaji **SDG 7 (Energi Bersih dan Terjangkau)**, khususnya target 7.1 tentang akses universal terhadap energi modern, dengan melihat dua sisi: **pasokan** (kapasitas terpasang pembangkit listrik) dan **akses** (persentase rumah tangga berlistrik) pada **38 provinsi di Indonesia tahun 2024**. Pengolahan data, analisis statistik, dan visualisasi dikerjakan dengan **R**.

**Rumusan masalah:**
1. Bagaimana sebaran kapasitas terpasang pembangkit listrik antarprovinsi di Indonesia pada tahun 2024?
2. Bagaimana pola persebaran spasial kategori akses listrik rumah tangga antarprovinsi di Indonesia pada tahun 2024?
3. Bagaimana hubungan antara kapasitas terpasang pembangkit listrik dan persentase akses listrik rumah tangga di Indonesia pada tahun 2024?
4. Bagaimana perbedaan distribusi persentase akses listrik rumah tangga antar enam kelompok wilayah di Indonesia pada tahun 2024?

**Visualisasi (4):** bar chart kapasitas, peta choropleth kategorik akses listrik, scatter plot disertai korelasi Spearman, dan boxplot akses listrik per wilayah.

**Analisis statistik:** uji normalitas Shapiro-Wilk, korelasi Spearman, uji Kruskal-Wallis, dan uji lanjut Wilcoxon rank-sum dengan koreksi Holm.

## Anggota Kelompok

| No | Nama | NIM | Bagian Pekerjaan | Akun GitHub |
|----|------|-----|------------------|-------------|
| 1 | Winny Anindita Natasya | K1D025045 | Pengolahan dan validasi data menggunakan R, statistik deskriptif, serta penerapan analisis statistik (uji normalitas Shapiro-Wilk, korelasi Spearman, Kruskal-Wallis, dan uji lanjut Wilcoxon-Holm) | winnyanindita |
| 2 | Ghaitsa Kamillia A | K1D025046 | Penyusunan laporan (BAB I-V, daftar pustaka, dan lampiran), interpretasi hasil visualisasi dan analisis statistik, data storytelling, serta dokumentasi penggunaan AI | ghaitsssaaa |
| 3 | Zaneta Widhie Maheswari | K1D025061 | Desain poster infografis A3 (PDF): tata letak, identitas UNSOED/FMIPA/Statistika, penempatan 4 visualisasi dan hasil analisis, serta pengemasan alur data storytelling | Maheswari1510 |
| 4 | Inas Nidaurrahma | K1D025080 | Pengumpulan data BPS, penyusunan slide presentasi (maksimal 15 slide): latar belakang dan tujuan SDG 7, sumber data, metode visualisasi dan analisis, hasil, interpretasi, temuan utama, dan kesimpulan | inasnidaurrahma |
| 5 | Ayu Dwi Maryanti | K1D025085 | Pembuatan 4 visualisasi menggunakan R (bar chart, scatter plot, boxplot, dan peta choropleth kategorik) serta pengolahan data spasial (batas wilayah GADM dan penggabungan dengan data BPS) | maryantiayudwi-creator |

Bukti kontribusi masing-masing anggota dapat ditelusuri melalui riwayat commit repositori ini dan dirinci pada Lampiran 3 laporan.

## Dataset

| | Kapasitas pembangkit | Akses listrik rumah tangga |
|---|---|---|
| **Nama tabel** | Kapasitas Terpasang Pembangkit Listrik Menurut Provinsi, 2024 | Persentase Rumah Tangga menurut Provinsi dan Sumber Penerangan Utama dari Listrik, 2024 |
| **Sumber** | Badan Pusat Statistik (BPS) | Badan Pusat Statistik (BPS) |
| **Tautan** | [ISI: URL tabel BPS] | [ISI: URL tabel BPS] |
| **Satuan** | Megawatt (MW) | Persen (%) |
| **Periode dan cakupan** | 2024, 38 provinsi | 2024, 38 provinsi |

**Data tambahan (hanya untuk peta):** batas wilayah kabupaten/kota dari [GADM](https://gadm.org) versi 4.1, diunduh otomatis lewat paket `geodata`. Karena GADM 4.1 belum memuat pemekaran Papua, empat provinsi baru (Papua Selatan, Papua Tengah, Papua Pegunungan, dan Papua Barat Daya) dibentuk dengan mengelompokkan kabupaten induknya.

**Pengelompokan wilayah (kolom `wilayah`):** mengikuti pengelompokan pulau BPS pada publikasi *Sensus Penduduk 2010* (Tabel 1-6): Sumatera, Jawa, Bali dan Nusa Tenggara, Kalimantan, Sulawesi, serta Maluku dan Papua. Provinsi yang belum ada pada 2010 ditempatkan mengikuti provinsi induknya. Rujukan: [ISI: judul resmi, tahun, dan URL dokumen BPS SP2010].

### Variabel

| Variabel | Tipe | Keterangan |
|----------|------|------------|
| `provinsi` | Kategorik (pengenal) | Nama provinsi, kunci penggabungan |
| `kapasitas_mw` | Numerik kontinu | Kapasitas terpasang pembangkit listrik (MW) |
| `akses_listrik_persen` | Numerik kontinu | Persentase rumah tangga dengan sumber penerangan utama listrik (%) |
| `wilayah` | Kategorik nominal | Kelompok pulau BPS (6 kelompok), dibuat dari `provinsi` |
| `kategori_akses` | Kategorik ordinal | `>= 99%`, `95 - <99%`, `< 95%`, dibuat dari `akses_listrik_persen` |

Unit pengamatan adalah provinsi (data cross-sectional, 38 observasi). Batas kategori 95% dan 99% merupakan keputusan kelompok berdasarkan sebaran data, bukan standar resmi.

## Struktur Repositori

```
.
├── README.md
├── analisis_listrik_revisi.R           # seluruh kode: pengolahan, analisis, visualisasi
├── dataset/
│   ├── kapasitas_pembangkit_2024.xlsx  # data BPS (kapasitas)
│   ├── akses_listrik_2024.xlsx         # data BPS (akses listrik)
│   ├── data_bersih_listrik_2024.csv    # dataset bersih (dibuat oleh kode)
│   └── gadm/                           # batas wilayah GADM (diunduh otomatis)
├── file kode R/                              
│   ├── visdat_lengkap
│   └── visdat_uji
├── poster infografis/
│   └── poster_infografis.pdf           # poster A3 (PDF)
├── laporan akhir/
│   └── laporan_proyek.pdf              # laporan akhir
└── slide presentasi/
    └── slide_presentasi.pdf            # slide presentasi
```

## Cara Menjalankan Kode R

1. Kloning repositori:
   ```bash
   git clone [ISI: URL repositori]
   cd [ISI: nama folder repositori]
   ```
2. Pastikan file `kapasitas_pembangkit_2024.xlsx` dan `akses_listrik_2024.xlsx` ada di folder `data/`.
3. **Buka RStudio dari folder proyek** (File > New Project > Existing Directory, atau `setwd()` ke folder proyek). Kode memakai *path relatif*, sehingga working directory harus berada di folder utama repositori.
4. Pasang paket yang dibutuhkan (sekali saja):
   ```r
   install.packages(c("tidyverse", "readxl", "sf", "geodata", "patchwork"))
   ```
5. Jalankan `analisis_listrik_revisi.R` secara berurutan dari atas (Source, atau jalankan per bagian).

**Catatan:**
- Membutuhkan **R 4.1 atau lebih baru** (memakai operator pipa `|>`).
- Bagian peta mengunduh data GADM saat pertama kali dijalankan, sehingga **membutuhkan koneksi internet** dan beberapa saat. Berkas hasil unduhan disimpan di `data/`.
- Pesan peringatan `st_union assumes that they are planar` pada bagian peta adalah peringatan, bukan galat, dan tidak memengaruhi hasil pada tingkat provinsi.
- Kode dilengkapi pemeriksaan otomatis (`stopifnot`): berhenti dengan pesan galat bila jumlah provinsi bukan 38, ada data hilang atau duplikat, jumlah kapasitas provinsi tidak sama dengan angka nasional BPS, atau ada nama provinsi yang gagal dicocokkan dengan peta.

**Paket utama:** tidyverse (dplyr, ggplot2, forcats, dan lain-lain), readxl, sf, geodata, patchwork.

## Ringkasan Metodologi

1. **Pengumpulan data:** dua tabel BPS 2024 (kapasitas dan akses listrik), serta batas wilayah GADM untuk peta.
2. **Validasi dan pengolahan:** konversi teks ke numerik, pemisahan baris total nasional, penggabungan berdasarkan nama provinsi, pemeriksaan 38 provinsi, data hilang, duplikat, dan kecocokan total kapasitas dengan angka nasional BPS.
3. **Pembentukan variabel:** `wilayah` (kelompok pulau BPS) dan `kategori_akses`.
4. **Statistik deskriptif:** ukuran pemusatan dan sebaran, provinsi tertinggi dan terendah, ringkasan per wilayah.
5. **Uji asumsi:** Shapiro-Wilk pada kedua variabel. Hasil menunjukkan keduanya tidak normal, sehingga dipilih metode non-parametrik.
6. **Analisis:** korelasi Spearman (dengan Pearson sebagai pembanding), uji Kruskal-Wallis, dan uji lanjut Wilcoxon rank-sum dengan koreksi Holm (15 perbandingan berpasangan).
7. **Visualisasi:** bar chart, peta kategorik, scatter plot (sumbu x skala log), dan boxplot dua panel (skala penuh dan diperbesar 94-100%).

## Hasil Utama

| Analisis | Hasil |
|----------|-------|
| Shapiro-Wilk, kapasitas | W = 0,596; p = 5,0 x 10^-9 (tidak normal) |
| Shapiro-Wilk, akses listrik | W = 0,386; p = 1,9 x 10^-11 (tidak normal) |
| Korelasi Spearman | rho = 0,55; p = 0,0004 |
| Korelasi Pearson (pembanding) | r = 0,20; p = 0,24 |
| Kruskal-Wallis | chi-kuadrat = 24,25; db = 5; p = 0,0002 |
| Wilcoxon + Holm | Maluku-Papua berbeda nyata dengan Sumatera (p = 0,0067), Jawa (p = 0,032), dan Sulawesi (p = 0,032) |

**Temuan singkat:**
- Kapasitas pembangkit sangat terkonsentrasi di Pulau Jawa (sekitar 64% dari total kapasitas), dan lima provinsi dengan kapasitas tertinggi seluruhnya berada di Jawa.
- Akses listrik rumah tangga hampir merata (29 dari 38 provinsi >= 99%), kecuali tiga provinsi di Papua (Papua Tengah, Papua Pegunungan, Papua Selatan) yang berada di bawah 95%.
- Terdapat hubungan positif dengan kekuatan sedang antara kapasitas dan akses listrik (Spearman), namun hubungan ini **tidak dapat ditafsirkan sebagai sebab-akibat**. Sebagai contoh, DI Yogyakarta memiliki kapasitas terkecil tetapi akses di atas 99% karena dilayani jaringan lintas provinsi.
- Perbedaan akses antarwilayah nyata secara statistik dan bersumber dari Maluku-Papua.

## Keterbatasan

- Data cross-sectional satu tahun (2024), sehingga tidak menunjukkan tren.
- Kapasitas terpasang menggambarkan daya maksimum dan lokasi pembangkit, bukan produksi listrik atau pasokan ke penduduk provinsi tersebut.
- Akses listrik diukur dari persentase rumah tangga, tanpa informasi kualitas, keandalan, dan sumber energi (SDG 7 mencakup cakupan yang lebih luas).
- Batas kategori akses (95% dan 99%) ditentukan oleh kelompok.
- Bali-Nusa Tenggara hanya terdiri dari 3 provinsi sehingga daya uji pada perbandingan yang melibatkannya rendah.
- Antarprovinsi tidak sepenuhnya independen (jaringan listrik, kedekatan wilayah).
- Batas peta provinsi baru di Papua dibentuk dari kabupaten pada GADM 4.1, bukan dari peta resmi 38 provinsi.

## Penggunaan AI

[ISI: pilih salah satu]
- *Jika AI digunakan:* Penggunaan AI didokumentasikan pada **Lampiran 2** laporan (aplikasi, tujuan, prompt, tautan percakapan, bentuk modifikasi, dan halaman penerapan). Seluruh kode, visualisasi, hasil analisis, dan interpretasi telah diperiksa dan dipahami oleh anggota kelompok.
- *Jika AI tidak digunakan:* Proyek ini dikerjakan tanpa bantuan AI.

## Catatan

- Seluruh data berasal dari sumber publik (BPS dan GADM) untuk keperluan akademik.
- Tautan repositori ini dicantumkan pada Lampiran 1 laporan.
