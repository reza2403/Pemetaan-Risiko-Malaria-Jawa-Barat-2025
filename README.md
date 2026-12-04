# PEMETAAN RISIKO MALARIA MENGGUNAKAN RAW RATE DAN EMPIRICAL BAYES SMOOTHING DI PROVINSI JAWA BARAT TAHUN 2025

**Kelompok 8 — Epidemiologi Spasial**

## 1. Deskripsi Proyek

Proyek ini merupakan penelitian dalam bidang Epidemiologi Spasial yang membahas pemetaan risiko malaria di Provinsi Jawa Barat menggunakan metode Raw Rate dan Empirical Bayes Smoothing.

Penelitian berfokus pada analisis angka kejadian malaria di 27 kabupaten/kota di Provinsi Jawa Barat tahun 2025. Analisis dilakukan dengan membandingkan Raw Rate, Empirical Bayes Global, dan Empirical Bayes Lokal untuk memperoleh estimasi angka kejadian yang lebih stabil.

Selain itu, penelitian ini menggunakan analisis autokorelasi spasial melalui Moran's I Global dan Local Indicators of Spatial Association (LISA) untuk mengidentifikasi pola hubungan spasial antarwilayah.

Sebagai analisis tambahan, pengolahan data periode 2021–2025 juga disediakan untuk melihat perkembangan dan perbandingan angka kejadian malaria antarperiode.

## 2. Identitas Kelompok

**Kelompok 8**

1. Salsabila Najwa Effianti (140610240032)
2. Reza Monika (140610240039)

Program Studi Statistika  
Universitas Padjadjaran

## 3. Tujuan Penelitian

Penelitian ini bertujuan untuk:

1. Menghitung angka kejadian malaria menggunakan Raw Rate per 100.000 penduduk.
2. Mengestimasi angka kejadian malaria menggunakan Empirical Bayes Global dan Empirical Bayes Lokal.
3. Membandingkan hasil estimasi ketiga metode berdasarkan korelasi, selisih nilai, dan perubahan peringkat wilayah.
4. Mengidentifikasi sepuluh kabupaten/kota dengan estimasi EB Lokal tertinggi.
5. Menganalisis autokorelasi spasial menggunakan Moran's I Global dan LISA.
6. Mengevaluasi kestabilan estimasi Empirical Bayes melalui analisis sensitivitas parameter prior.

## 4. Data Penelitian

Penelitian menggunakan data sekunder yang terdiri atas:

- Jumlah kasus malaria berdasarkan kabupaten/kota.
- Jumlah penduduk berdasarkan kabupaten/kota.
- Batas administrasi wilayah kabupaten/kota di Provinsi Jawa Barat dalam format shapefile.

**Sumber data:**

- Dinas Kesehatan Provinsi Jawa Barat melalui Open Data Jabar.
- Badan Pusat Statistik (BPS).
- Data batas administrasi wilayah dalam format shapefile.

Unit analisis penelitian utama adalah 27 kabupaten/kota di Provinsi Jawa Barat pada tahun 2025.

Dataset periode 2021–2025 digunakan untuk analisis tambahan dan perbandingan antarperiode.

## 5. Metode Analisis

Metode yang digunakan dalam penelitian meliputi:

**1. Raw Rate**

Menghitung angka kejadian malaria berdasarkan jumlah kasus dibandingkan dengan jumlah penduduk, kemudian dikalikan 100.000.

**2. Empirical Bayes Global**

Melakukan smoothing dengan memanfaatkan informasi keseluruhan wilayah untuk mengurangi ketidakstabilan estimasi angka kejadian.

**3. Empirical Bayes Lokal**

Melakukan smoothing dengan memanfaatkan informasi wilayah yang dianalisis dan wilayah tetangga berdasarkan hubungan ketetanggaan geografis.

**4. Queen Contiguity**

Membentuk matriks bobot spasial berdasarkan persinggungan sisi maupun titik sudut antarwilayah.

**5. Moran's I Global**

Menganalisis autokorelasi spasial secara keseluruhan untuk mengetahui pola hubungan antarwilayah.

**6. LISA**

Mengidentifikasi pola hubungan spasial lokal pada masing-masing kabupaten/kota.

**7. Analisis Sensitivitas Prior**

Mengevaluasi kestabilan hasil estimasi Empirical Bayes terhadap perubahan parameter mean dan varians prior.

## 6. Ringkasan Hasil Penelitian Tahun 2025

Berdasarkan hasil analisis, diperoleh beberapa temuan utama:

- Jumlah kasus malaria tercatat sebanyak 786 kasus pada 27 kabupaten/kota.
- Jumlah penduduk mencapai 50.759.000 jiwa.
- Raw Rate agregat Provinsi Jawa Barat sebesar 1,5485 kasus per 100.000 penduduk.
- Median shrinkage EB Global sebesar 1,77%.
- Median shrinkage EB Lokal sebesar 4,43%.
- Kota Cimahi memiliki estimasi EB Lokal tertinggi sebesar 13,5284 kasus per 100.000 penduduk.
- Hasil Moran's I Global dan LISA tidak menunjukkan autokorelasi spasial yang signifikan pada taraf signifikansi 5%.

Hasil tersebut menunjukkan bahwa Empirical Bayes Smoothing memberikan penyesuaian terhadap estimasi Raw Rate dengan memanfaatkan informasi keseluruhan wilayah maupun lingkungan geografis sekitarnya.

Meskipun tidak ditemukan klaster spasial yang signifikan, hasil pemetaan dapat digunakan sebagai bahan pertimbangan dalam menentukan wilayah yang perlu mendapat perhatian dalam kegiatan surveilans malaria.

## 7. Struktur Repository

Repository ini disusun berdasarkan beberapa folder utama untuk memudahkan penelusuran dan pemeriksaan hasil penelitian.

```text
Pemetaan-Risiko-Malaria-Jawa-Barat-2025/
│
├── README.md
│
├── 01_Report/
│   └── Paper_Report_Final.pdf
│
├── 02_Dataset/
│   ├── Data_Malaria_Jabar_2021_2025.xlsx
│   ├── Data_Dictionary.xlsx
│   └── JABAR_SHP.zip
│
├── 03_Syntax_R/
│   └── Syntax_Lengkap_Kelompok8.R
│
├── 04_RMarkdown/
│   ├── Rmd_Epidemiologi_Spasial_Kelompok8.Rmd
│   └── Rmd_Epidemiologi_Spasial_Kelompok8.html
│
├── 05_Dashboard/
│   └── Dashboard_Epidemiologi_Spasial.html
│
└── 06_Presentation/
    └── PPT_Kelompok8.pptx
```

## 8. Software dan Tools

Proyek ini menggunakan beberapa perangkat lunak dan tools pendukung, yaitu:

- R dan RStudio untuk pengolahan data dan analisis statistik.
- R Markdown untuk penyusunan laporan analisis yang dapat direproduksi.
- GitHub sebagai repository penyimpanan dan dokumentasi proyek.
- HTML untuk penyajian dashboard interaktif.
- Microsoft PowerPoint untuk penyusunan materi presentasi.

## 9. Cara Menjalankan Analisis

Untuk menjalankan kembali analisis, pengguna dapat mengikuti langkah berikut:

1. Mengunduh atau melakukan clone repository ini ke komputer.
2. Menginstal R dan RStudio.
3. Menyiapkan dataset Excel dan shapefile yang tersedia pada folder `02_Dataset`.
4. Membuka file syntax R pada folder `03_Syntax_R` menggunakan RStudio.
5. Memastikan package R yang dibutuhkan telah terinstal.
6. Menyesuaikan lokasi file input apabila diperlukan.
7. Menjalankan syntax secara berurutan untuk memperoleh hasil pengolahan dan analisis.

File R Markdown pada folder `04_RMarkdown` juga dapat dibuka menggunakan RStudio untuk melihat proses penyusunan laporan serta menghasilkan kembali dokumen HTML.

Dashboard pada folder `05_Dashboard` dapat dibuka menggunakan browser untuk melihat visualisasi hasil analisis secara interaktif.

## 10. Output Penelitian

Hasil akhir proyek ini terdiri atas:

1. Paper atau laporan akhir penelitian dalam format PDF.
2. Dataset analitik dan data dictionary.
3. Syntax R untuk pengolahan dan analisis data.
4. File sumber dan hasil render R Markdown.
5. Dashboard interaktif berbasis HTML.
6. Materi presentasi dalam format PowerPoint.

## 11. Penutup

Repository ini disusun sebagai dokumentasi proyek Epidemiologi Spasial Kelompok 8 mengenai pemetaan risiko malaria di Provinsi Jawa Barat.

Seluruh file yang tersedia diharapkan dapat mendukung proses dokumentasi, pemeriksaan, penelusuran metode, serta reproduksi analisis yang telah dilakukan.

**Kelompok 8 — Epidemiologi Spasial**  
**Program Studi Statistika — Universitas Padjadjaran**
