# StrokeSight: Siapa yang Paling Berisiko Terkena Stroke?

Dashboard interaktif yang menganalisis 5.109 data pasien, membandingkan dua model prediksi stroke, dan menyediakan simulator risiko. Dibuat sebagai final project mata kuliah Data Mining dan Visualisasi 2026.

**[Buka demo](https://alifkahlil.shinyapps.io/Stroke-Prediction-Kelompok_9/)**

![Halaman ringkasan](docs/ringkasan.webp)

## Temuan utama

- **Usia adalah faktor terkuat.** Kelompok 60 tahun ke atas hanya 27% dari pasien, tetapi menyumbang 73% kasus stroke. Stroke rate kelompok ini 13,2%, dibanding 4,9% di seluruh data.
- **Hipertensi tetap berkaitan dengan stroke setelah usia diperhitungkan.** Stroke rate pasien hipertensi 13,3% dibanding 4,0% pada yang tidak, dengan odds ratio disesuaikan usia 1,60 (CI 95% 1,17–2,18).
- **Model sederhana sudah cukup.** Logistic Regression dan XGBoost punya ROC-AUC validasi silang yang sama, yaitu 0,849.

| Model (data uji, 1.022 pasien) | Recall | Precision | ROC-AUC | PR-AUC |
|---|---|---|---|---|
| Logistic Regression | 84,0% | 11,6% | 0,841 | 0,218 |
| XGBoost | 74,0% | 14,0% | 0,824 | 0,241 |

Kasus stroke hanya 4,9% dari data, jadi threshold dipilih agar sebanyak mungkin kasus ditemukan. Akibatnya, banyak alarm palsu dan precision rendah.

> Dashboard ini dibuat untuk pembelajaran, bukan alat diagnosis. Hubungan yang ditampilkan adalah asosiasi, bukan sebab-akibat.

## Fitur

| Faktor klinis | Model | Simulator |
|---|---|---|
| ![Faktor klinis](docs/faktor-klinis.webp) | ![Evaluasi model](docs/model.webp) | ![Simulator risiko](docs/simulator.webp) |

- **Simulator risiko:** isi profil pasien, lalu lihat skor dan faktor yang paling menaikkannya.
- **Threshold yang bisa digeser**, lengkap dengan confusion matrix, ROC, dan precision-recall.
- **Bandingkan dua kelompok** dengan rasio risiko, p-value, dan odds ratio disesuaikan usia.
- **Kesimpulan otomatis** di setiap grafik yang mengikuti filter aktif.
- **Tanya AI (opsional):** menjawab pertanyaan tentang grafik memakai Claude API. Tanpa kunci API, tombol ini menampilkan penjelasan otomatis.

## Menjalankan di komputer sendiri

```r
install.packages(c("shiny", "plotly", "htmltools", "httr2", "jsonlite", "commonmark"))
shiny::runApp()   # jalankan dari folder repo ini
```

Untuk mengaktifkan Tanya AI, buat file `.Renviron` berisi `ANTHROPIC_API_KEY=...`. File ini sudah masuk `.gitignore`, jadi kuncinya tidak ikut ter-upload.

Untuk membangun ulang `data/prepared.rds`, jalankan `prep.R`. Skrip ini juga membutuhkan `xgboost`, `pROC`, dan `missForest`.

## Struktur

```
├── app.R            # UI dan server
├── prep.R           # pembersihan data, imputasi BMI, pelatihan model
├── R/helpers.R      # statistik, palet warna, komponen UI
├── R/ai.R           # fitur Tanya AI
├── www/             # CSS, JavaScript, logo
├── data/            # dataset mentah dan hasil olahan
└── docs/            # screenshot
```

## Tim

Mohammad Fariz Irwansyah, Muhammad Salman Al Hanif, dan Alif Kahlil Pramoedya.

**Data:** Stroke Prediction Dataset (Kaggle)

**Stack:** R Shiny, plotly, XGBoost, missForest, GSAP, Lenis
