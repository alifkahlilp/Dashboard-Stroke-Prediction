# =============================================================================
# Analisis Risiko Stroke — dashboard R Shiny
# Final Project Data Mining dan Visualisasi 2026
#
# Jalankan:  shiny::runApp()   (prep.R otomatis dijalankan bila data/prepared.rds belum ada)
# Fitur Tanya AI butuh ANTHROPIC_API_KEY di file .Renviron (lihat README.md).
# =============================================================================
library(shiny)
library(plotly)
library(htmltools)

# ============ PENGATURAN YANG MUDAH DIUBAH ============
NAMA_APLIKASI <- "StrokeSight"
LOGO_APLIKASI <- "img/logo-strokesight.png"
ANGGOTA <- data.frame(
  nama = c("Mohammad Fariz Irwansyah", "Muhammad Salman Al Hanif", "Alif Kahlil Pramoedya"),
  nrp  = c("", "", ""))
# ======================================================

if (!file.exists("data/prepared.rds")) source("prep.R")
P  <- readRDS("data/prepared.rds")
D  <- P$data
M  <- P$model
te <- M$test
BR <- mean(D$stroke)                     # stroke rate seluruh data

# ---- label Indonesia -----------------------------------------------------------
AG <- c("<18", "18–39", "40–59", "60+")
WK <- c("Swasta", "Wiraswasta", "PNS", "Anak-anak", "Belum bekerja")
SM <- c("Tidak pernah", "Pernah merokok", "Perokok aktif", "Tidak diketahui")
GC <- c("Glukosa normal (<100)", "Pra-diabetes (100–125)", "Glukosa tinggi (≥126)")
BC <- c("Kurus (<18,5)", "BMI normal (18,5–24,9)", "Berat berlebih (25–29,9)", "Obesitas (≥30)")
FC <- c("0 faktor", "1 faktor", "2 faktor", "3–4 faktor")
D$ag   <- factor(cut(D$age, c(-Inf, 18, 40, 60, Inf), right = FALSE, labels = AG), levels = AG)
D$wk   <- factor(WK[as.integer(D$work)], levels = WK)
D$sm   <- factor(SM[as.integer(D$smoking)], levels = SM)
D$gc   <- factor(GC[findInterval(D$glucose, c(100, 126)) + 1], levels = GC)
D$bc   <- factor(BC[findInterval(D$bmi, c(18.5, 25, 30)) + 1], levels = BC)
D$nf   <- (D$age >= 60) + D$ht + D$hd + (D$glucose >= 126)
D$fcat <- factor(FC[pmin(D$nf, 3) + 1], levels = FC)
D$jk   <- ifelse(D$gender == "Male", "Laki-laki", "Perempuan")
D$tt   <- ifelse(D$residence == "Urban", "Kota", "Desa")
D$mar  <- ifelse(D$married == "Yes", "Pernah menikah", "Belum menikah")
D$htl  <- ifelse(D$ht == 1, "Hipertensi", "Tanpa hipertensi")
D$hdl  <- ifelse(D$hd == 1, "Penyakit jantung", "Tanpa penyakit jantung")
IQR_G <- local({ q <- quantile(D$glucose, c(.25, .75)); q + c(-1.5, 1.5) * diff(q) })
IQR_B <- local({ q <- quantile(D$bmi_raw, c(.25, .75), na.rm = TRUE); q + c(-1.5, 1.5) * diff(q) })
AGE_MAX <- ceiling(max(D$age))

FN <- c(age = "Usia", glucose = "Glukosa", bmi = "BMI", bmi_missing = "BMI kosong", ht = "Hipertensi", hd = "Penyakit jantung", genderMale = "Laki-laki",
        marriedYes = "Pernah menikah", `workSelf-employed` = "Wiraswasta", workGovt_job = "PNS", workchildren = "Anak-anak", workNever_worked = "Belum bekerja",
        residenceUrban = "Kota", `smokingformerly smoked` = "Mantan perokok", smokingsmokes = "Perokok aktif", smokingUnknown = "Merokok tidak diketahui",
        gender = "Gender", married = "Menikah", work = "Pekerjaan", residence = "Tempat tinggal", smoking = "Merokok")
fname <- function(n) unname(ifelse(is.na(FN[n]), n, FN[n]))

# ---- grafik: judul, keterangan, dan cara membaca (dipakai kartu + konteks AI) -----
CARDS <- list(
  r_age   = list("Stroke rate per kelompok usia", "Persentase pasien stroke tiap kelompok, dengan selang kepercayaan 95%",
                 "Tinggi batang adalah persentase pasien yang mengalami stroke di kelompok itu. Garis tipis di ujung batang adalah selang kepercayaan 95%: makin pendek garisnya, makin pasti angkanya. Garis titik-titik abu-abu adalah stroke rate seluruh data sebagai pembanding."),
  r_curve = list("Stroke rate menurut usia", "Dihaluskan dengan jendela ±5 tahun; pita = selang kepercayaan 95%",
                 "Untuk setiap usia, stroke rate dihitung dari pasien yang usianya berselisih paling banyak 5 tahun. Garis biru adalah stroke rate, pita tipis di sekitarnya adalah rentang ketidakpastian. Pita yang melebar artinya pasien di usia itu sedikit."),
  r_stack = list("Stroke rate menurut jumlah faktor risiko", "Faktor: usia ≥60, hipertensi, penyakit jantung, glukosa ≥126 mg/dL",
                 "Setiap pasien dihitung punya berapa dari empat faktor risiko. Batang menunjukkan stroke rate untuk tiap jumlah faktor. Warna makin gelap berarti faktornya makin banyak."),
  p_demo  = list("Stroke rate per kelompok demografi", "Titik = stroke rate, garis = selang kepercayaan 95%",
                 "Setiap baris adalah satu kelompok. Titik menunjukkan stroke rate, garis horizontal adalah selang kepercayaan 95%. Bila garis dua kelompok saling tumpang tindih banyak, perbedaannya bisa jadi hanya kebetulan. Titik berlubang berarti kelompok itu berisi kurang dari 30 pasien."),
  p_conf  = list("Usia di balik perbedaan antarkelompok", "Tiap lingkaran satu kelompok; luas lingkaran = jumlah pasien",
                 "Sumbu mendatar adalah rata-rata usia kelompok, sumbu tegak adalah stroke rate-nya. Bila lingkaran membentuk pola naik dari kiri bawah ke kanan atas, perbedaan stroke rate antarkelompok kemungkinan besar dijelaskan oleh usia, bukan oleh kelompok itu sendiri."),
  p_age   = list("Sebaran usia: stroke vs tidak stroke", "Persentase pasien di kelompoknya, per rentang 5 tahun",
                 "Dua histogram ditumpuk. Tiap batang menunjukkan berapa persen pasien di kelompoknya (stroke atau tidak stroke) yang berusia di rentang itu. Karena dihitung sebagai persentase, kedua kelompok bisa dibandingkan walau jumlahnya sangat berbeda."),
  c_cond  = list("Stroke rate per kondisi klinis", "Titik = stroke rate, garis = selang kepercayaan 95%",
                 "Setiap baris adalah satu kondisi. Bandingkan posisi titik dalam satu kelompok (misalnya hipertensi vs tanpa hipertensi). Garis titik-titik abu-abu adalah stroke rate seluruh data."),
  c_hm    = list("Usia × hipertensi dan penyakit jantung", "Stroke rate per sel; sel berisi kurang dari 20 pasien dikosongkan",
                 "Baris adalah kelompok usia, kolom adalah kombinasi kondisi. Warna makin gelap berarti stroke rate makin tinggi. Dengan memisahkan usia, kita bisa melihat apakah hipertensi dan penyakit jantung tetap berpengaruh di usia yang sama."),
  c_glu   = list("Kadar glukosa: stroke vs tidak stroke", "Sebaran glukosa darah rata-rata (mg/dL)",
                 "Bentuk biola menunjukkan di mana nilai glukosa paling banyak berkumpul: makin lebar, makin banyak pasien. Kotak di tengah adalah rentang separuh pasien di tengah, garis di dalamnya adalah median."),
  c_sc    = list("Usia dan glukosa tiap pasien", "Satu titik satu pasien; garis = ambang glukosa tinggi 126 mg/dL",
                 "Titik biru tua adalah pasien stroke, titik biru muda adalah pasien tidak stroke. Perhatikan di bagian mana titik biru tua berkumpul: makin ke kanan (lebih tua) dan makin ke atas (glukosa lebih tinggi)."),
  c_cor   = list("Korelasi antarvariabel", "Korelasi Pearson, dari −1 sampai 1",
                 "Angka mendekati 1 berarti dua variabel naik bersama, mendekati −1 berarti satu naik saat yang lain turun, dan mendekati 0 berarti hampir tidak berhubungan secara linear. Biru = korelasi positif, oranye = negatif."),
  c_cmp   = list("Bandingkan dua kelompok", "Pilih faktor, lalu lihat selisih risikonya sebelum dan sesudah memperhitungkan usia",
                 "Batang menunjukkan stroke rate dua kelompok. Rasio risiko adalah berapa kali lipat stroke rate kelompok pertama dibanding kelompok kedua. Odds ratio yang disesuaikan usia membandingkan kedua kelompok pada usia yang setara: bila angkanya mendekati 1, perbedaan awal kemungkinan besar karena usia."),
  m_cm    = list("Confusion matrix", "Data uji pada threshold aktif",
                 "Kotak kiri atas adalah pasien tidak stroke yang ditebak benar, kanan bawah adalah pasien stroke yang ditemukan. Kotak merah adalah pasien stroke yang terlewat (kesalahan paling berbahaya), kotak kuning adalah alarm palsu."),
  m_roc   = list("Kurva ROC", "Kedua model dibandingkan",
                 "Makin dekat kurva ke pojok kiri atas, makin baik model membedakan pasien stroke dan tidak stroke. Garis diagonal adalah tebakan acak. AUC adalah luas di bawah kurva: 0,5 = acak, 1 = sempurna."),
  m_pr    = list("Kurva precision-recall", "Titik = threshold aktif",
                 "Recall adalah porsi pasien stroke yang ditemukan model, precision adalah porsi tebakan 'stroke' yang benar. Pada kasus langka seperti stroke, kurva ini lebih jujur daripada akurasi."),
  m_fi    = list("Fitur paling berpengaruh", "10 fitur teratas pada model aktif",
                 "Untuk Logistic Regression: panjang batang adalah koefisien terstandar; biru menaikkan skor risiko, oranye menurunkan. Untuk XGBoost: porsi gain, yaitu seberapa besar fitur itu memperbaiki prediksi di seluruh pohon (jumlahnya 100%)."),
  m_lift  = list("Jika pasien berskor tertinggi diperiksa lebih dulu", "Kasus stroke yang ditemukan vs pemeriksaan acak",
                 "Pasien di data uji diurutkan dari skor tertinggi. Garis menunjukkan berapa kasus stroke yang sudah ditemukan setelah memeriksa sekian pasien. Garis putus-putus adalah bila pasien dipilih acak."),
  m_dist  = list("Sebaran skor prediksi", "Pasien stroke vs tidak stroke di data uji",
                 "Histogram skor model untuk dua kelompok. Model yang baik memberi skor tinggi ke pasien stroke (biru tua) dan rendah ke pasien tidak stroke (biru muda). Garis putus-putus adalah threshold aktif."),
  s_wi    = list("Skenario “bagaimana kalau”", "Perkiraan skor bila faktor ini bernilai lain",
                 "Setiap batang adalah perkiraan model bila satu faktor diubah, sementara faktor lain tetap. Ini simulasi pola data, bukan efek pengobatan. Garis putus-putus adalah stroke rate seluruh data."),
  q_imp   = list("Perbandingan metode imputasi BMI", "RMSE lebih kecil berarti tebakan lebih akurat",
                 "20% nilai BMI yang diketahui disembunyikan, lalu ditebak ulang oleh tiap metode (10 kali). RMSE adalah rata-rata besar kesalahan tebakan dalam satuan BMI."),
  q_bmiss = list("Stroke rate menurut ketersediaan BMI", "Apakah data kosong terjadi secara acak?",
                 "Bila pasien yang BMI-nya kosong punya stroke rate jauh berbeda, kekosongan itu tidak acak dan perlu dicatat sebagai variabel tersendiri."),
  q_bimp  = list("BMI sebelum dan sesudah imputasi", "Jumlah pasien per nilai BMI",
                 "Batang abu-abu adalah BMI asli, garis adalah sebaran setelah nilai kosong diisi, batang kuning adalah nilai isian saja. Imputasi yang baik tidak mengubah bentuk sebaran."),
  q_box   = list("Sebaran glukosa dan BMI", "Boxplot dengan outlier (1,5 × IQR)",
                 "Kotak adalah rentang separuh pasien di tengah, garis di dalamnya median. Titik di luar kumis adalah outlier menurut aturan 1,5 × IQR.")
)
CARDS <- lapply(CARDS, function(x) setNames(x, c("title", "sub", "how")))

SUGG <- list(
  umum   = c("Faktor apa yang paling berkaitan dengan stroke?", "Model mana yang lebih baik dan kenapa?", "Apa batasan data ini?"),
  sim    = c("Kenapa skor risikonya segini?", "Faktor mana yang paling bisa diubah?", "Seberapa bisa dipercaya angka ini?"),
  c_cmp  = c("Apa itu odds ratio yang disesuaikan usia?", "Kenapa hasilnya berubah setelah usia diperhitungkan?"),
  c_cor  = c("Kenapa korelasinya kecil padahal faktornya penting?"),
  m_cm   = c("Threshold berapa yang sebaiknya dipakai?", "Kenapa akurasi bukan patokan utama?"),
  m_roc  = c("Apa bedanya ROC-AUC dan PR-AUC?"),
  p_conf = c("Apa itu faktor pengganggu (confounder)?")
)
sugg_for <- function(id) unique(c(SUGG[[id]], if (!id %in% c("umum", "sim")) c("Apa kesimpulan grafik ini?", "Jelaskan dengan bahasa awam", "Apa batasan dari temuan ini?")))[1:3]

# ---- fakta tetap (seluruh data) untuk konteks AI dan kartu temuan -----------------
FIND <- local({
  a60 <- rate(D[D$age >= 60, ]); a40 <- rate(D[D$age < 40, ]); hd1 <- rate(D[D$hd == 1, ]); hd0 <- rate(D[D$hd == 0, ])
  ht1 <- rate(D[D$ht == 1, ]); ht0 <- rate(D[D$ht == 0, ]); g1 <- rate(D[D$glucose >= 126, ]); g0 <- rate(D[D$glucose < 100, ])
  f0 <- rate(D[D$nf == 0, ]); f3 <- rate(D[D$nf >= 3, ])
  list(
    list(pct(a60), "stroke rate usia 60 tahun ke atas", sprintf("Usia adalah pembeda terkuat. Di bawah 40 tahun stroke rate hanya %s.", pct(a40, 2))),
    list(kali(f3, f0, 0), "risiko pasien dengan 3–4 faktor dibanding tanpa faktor", sprintf("Faktor risiko menumpuk: %s tanpa faktor, %s dengan 3–4 faktor.", pct(f0, 2), pct(f3))),
    list(kali(hd1, hd0), "stroke rate pada penyakit jantung", sprintf("%s pada pasien dengan penyakit jantung, dibanding %s tanpa.", pct(hd1), pct(hd0))),
    list(kali(ht1, ht0), "stroke rate pada hipertensi", sprintf("%s pada pasien hipertensi, dibanding %s tanpa.", pct(ht1), pct(ht0))),
    list(kali(g1, g0), "stroke rate pada glukosa ≥126 mg/dL", sprintf("%s pada glukosa tinggi, dibanding %s pada glukosa normal.", pct(g1), pct(g0))))
})
FACTS <- local({
  a <- rates_by(D, "ag", AG); f <- rates_by(D, "fcat", FC); g <- rates_by(D, "gc", GC); mt <- M$metrics
  paste0(
    "FAKTA DATASET (seluruh data, tanpa filter):\n",
    "- Stroke Prediction Dataset (Kaggle, fedesoriano). ", fmt(nrow(D)), " pasien (1 baris gender 'Other' dibuang), ", sum(D$stroke), " kasus stroke, stroke rate ", pct(BR, 2), ". Data potong lintang, negara asal tidak dicantumkan.\n",
    "- Stroke rate per kelompok usia: ", paste(a$l, pct(a$r), collapse = "; "), ".\n",
    "- Hipertensi ", pct(rate(D[D$ht == 1, ])), " vs tanpa ", pct(rate(D[D$ht == 0, ])), "; penyakit jantung ", pct(rate(D[D$hd == 1, ])), " vs tanpa ", pct(rate(D[D$hd == 0, ])), ".\n",
    "- Glukosa: ", paste(g$l, pct(g$r), collapse = "; "), ". Jumlah faktor risiko: ", paste(f$l, pct(f$r), collapse = "; "), ".\n",
    "- BMI kosong pada ", sum(D$bmi_missing), " pasien (", pct(mean(D$bmi_missing)), "), diisi dengan ", P$imp_method, " tanpa memakai kolom stroke. Stroke rate pasien tanpa BMI ", pct(rate(D[D$bmi_missing == 1, ])), " vs ", pct(rate(D[D$bmi_missing == 0, ])), ".\n",
    "- Model dilatih pada 80% data (split bertingkat), diuji pada ", nrow(te), " pasien (", sum(te$y), " stroke). Logistic Regression ROC-AUC ", fmt(mt$lr$auc, 3), ", PR-AUC ", fmt(mt$lr$ap, 3),
    "; XGBoost (gradient boosting, kedalaman ", M$xgb_info$max_depth, ", ", M$xgb_info$nrounds, " pohon) ROC-AUC ", fmt(mt$xgb$auc, 3), ", PR-AUC ", fmt(mt$xgb$ap, 3), ". Selang 95% selisih AUC (LR − XGBoost): ", fmt(mt$diff_ci[1], 3), " sampai ", fmt(mt$diff_ci[2], 3),
    ". ROC-AUC validasi silang data latih: LR ", fmt(mt$cv_lr, 3), ", XGBoost ", fmt(mt$cv_xgb, 3), ". Threshold dari validasi silang 5 lipat (Youden): LR ", fmt(M$th[["lr"]], 3), ", XGBoost ", fmt(M$th[["xgb"]], 3), ". Simulator memakai Logistic Regression.\n",
    "- Perbandingan 5×5 lipat saat memilih model: XGBoost ~0,851, Logistic Regression ~0,849, GBM ~0,849, elastic net ~0,843, Random Forest ~0,821–0,842, SVM ~0,661. Selisih XGBoost dan LR sangat kecil; plafon sekitar 0,85 karena sinyal didominasi usia.\n",
    "- Definisi: usia 60+ = ≥60 tahun; glukosa tinggi ≥126 mg/dL (pra-diabetes 100–125); faktor risiko = usia ≥60, hipertensi, penyakit jantung, glukosa ≥126; outlier = di luar 1,5 × IQR; kategori simulator: Rendah < rata-rata, Sedang 1–3×, Tinggi > 3× rata-rata.\n")
})

# ---- komponen tata letak -------------------------------------------------------
# Menu mengikuti susunan proyek asli: empat grup di rail kiri, sub menu berupa tab pill di atas halaman.
GROUPS <- list(
  list(id = "home", label = "Home", icon = "home",
       pages = list(c("ringkasan", "Ringkasan"), c("simulator", "Simulator Prediksi"))),
  list(id = "analisis", label = "Analisis data", icon = "model",
       pages = list(c("populasi", "Populasi & gaya hidup"), c("klinis", "Faktor klinis"), c("model", "Model & evaluasi"))),
  list(id = "kualitas", label = "Kualitas data", icon = "data", pages = list(c("data", "Kualitas data"))),
  list(id = "tim", label = "Tentang Dashboard", icon = "tim", pages = list(c("tim", "Tentang tim"))))
nav_link <- function(g) tags$a(href = paste0("#", g$pages[[1]][1]), class = "nav-a", `data-g` = g$id,
  `data-pages` = paste(vapply(g$pages, `[`, "", 1), collapse = " "), ico(g$icon), tags$span(g$label))
subnav <- function(g) if (length(g$pages) > 1) tags$nav(class = "subnav", `data-g` = g$id, `aria-label` = paste("Sub menu", g$label), hidden = NA,
  span(class = "sn-ind", `aria-hidden` = "true"),
  lapply(g$pages, function(p) tags$a(href = paste0("#", p[1]), class = "sn-a", `data-page` = p[1], p[2])))

card <- function(id, wide = FALSE, tall = FALSE, extra = NULL) {
  m <- CARDS[[id]]
  tags$article(class = paste("card", if (wide) "wide"), id = paste0("card-", id), `aria-labelledby` = paste0("t-", id),
    tags$header(class = "card-h", div(h3(id = paste0("t-", id), m$title), p(class = "sub", m$sub)), ask_btn(id, title = m$title)),
    extra,
    div(class = paste("plot", if (isTRUE(tall)) "tall" else if (identical(tall, "x")) "xtall"), plotlyOutput(id, height = "100%")),
    uiOutput(paste0(id, "_tk"), class = "take"),
    tags$details(class = "how", tags$summary("Cara membaca grafik ini"), p(m$how)))
}
page <- function(id, title, lede, ..., note = NULL) {
  tags$section(id = paste0("page-", id), class = "page", `data-page` = id, `aria-labelledby` = paste0("h-", id),
    div(class = "phead", h2(id = paste0("h-", id), title), p(class = "lede", lede), note), ...)
}
filter_note <- function() p(class = "pnote", "Angka di halaman ini mengikuti filter yang aktif.")
# versi aset dari waktu ubah file, supaya browser tidak memakai CSS/JS lama dari cache
ASET_V <- as.integer(max(file.mtime(c("www/styles.css", "www/app.js"))))

ui <- tagList(
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width,initial-scale=1"),
    tags$meta(name = "color-scheme", content = "light dark"),
    tags$title(NAMA_APLIKASI),
    tags$link(rel = "icon", type = "image/png", href = LOGO_APLIKASI),
    tags$script(HTML("try{var t=localStorage.getItem('theme');if(t)document.documentElement.dataset.theme=t;}catch(e){}")),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@400;500;600;700;800&display=swap"),
    tags$link(rel = "stylesheet", href = paste0("styles.css?v=", ASET_V)),
    tags$script(src = "https://cdn.jsdelivr.net/npm/gsap@3.13.0/dist/gsap.min.js"),
    tags$script(src = "https://cdn.jsdelivr.net/npm/gsap@3.13.0/dist/ScrollTrigger.min.js"),
    tags$script(src = "https://cdn.jsdelivr.net/npm/lenis@1.1.20/dist/lenis.min.js"),
    tags$script(src = paste0("app.js?v=", ASET_V), defer = NA)),
  tags$a(class = "skip", href = "#main", "Lewati ke konten"),

  # ---------------- rail kiri ----------------
  tags$aside(class = "rail", id = "rail", `aria-label` = "Navigasi",
    div(class = "rail-top",
      tags$a(class = "brand", href = "#ringkasan", `aria-label` = paste(NAMA_APLIKASI, "— ke Ringkasan"), tags$img(src = LOGO_APLIKASI, alt = "", width = 36, height = 36), tags$span(NAMA_APLIKASI)),
      tags$button(type = "button", id = "railClose", class = "icon-btn rail-x", `aria-label` = "Tutup menu", ico("close"))),
    p(class = "nav-l", "Menu"),
    tags$nav(class = "nav", id = "nav", `aria-label` = "Menu utama",
             span(class = "nav-ind", `aria-hidden` = "true"), lapply(GROUPS, nav_link)),
    div(class = "rail-foot",
      tags$button(type = "button", id = "themeBtn", class = "theme-row", `aria-label` = "Ganti tema terang atau gelap", ico("moon"), ico("sun"),
                  tags$span(class = "t-dark", "Mode gelap"), tags$span(class = "t-light", "Mode terang"), tags$i(class = "sw", `aria-hidden` = "true")),
      div(class = "promo",
        span(class = "promo-i", ico("spark")),
        tags$b("Bingung membaca grafik?"),
        tags$span(sprintf("Tanya AI tentang %s pasien dan %s kasus stroke di dataset ini.", fmt(nrow(D)), fmt(sum(D$stroke)))),
        tags$button(type = "button", class = "btn primary wide ask-main", `data-ask` = "umum", `aria-label` = "Tanya AI tentang dashboard ini", tags$span("Tanya AI"))))),
  div(class = "rail-scrim", id = "railScrim"),

  div(class = "shell",
  # ---------------- bilah atas ----------------
  tags$header(class = "top", id = "top",
    div(class = "top-in",
      tags$button(type = "button", id = "menuBtn", class = "icon-btn menu", `aria-label` = "Buka menu halaman", `aria-expanded` = "false", `aria-controls` = "rail", ico("menu")),
      div(class = "crumb", id = "crumb", span(class = "cg", "Home"), span(class = "cp", "Ringkasan")),
      div(class = "acts",
        tags$button(type = "button", class = "askbar", `data-ask` = "umum", `aria-label` = "Tanya AI tentang dashboard ini", ico("spark"), tags$span("Tanya apa saja tentang data ini")),
        tags$button(type = "button", id = "filterBtn", class = "btn chip", `aria-expanded` = "false", `aria-controls` = "filters", title = "Filter pasien", `aria-label` = "Filter pasien",
                    ico("filter"), tags$span("Filter"), tags$b(class = "badge", id = "fcount", hidden = NA, "0")))),
    div(class = "subnavs", lapply(GROUPS, subnav)),
    div(class = "filters", id = "filters", role = "region", `aria-label` = "Filter pasien",
      div(class = "filters-in",
        seg("f_gender", "Gender", c("Semua", "Laki-laki", "Perempuan")),
        rng2("f_age", "Usia", 0, AGE_MAX),
        seg("f_res", "Tempat tinggal", c("Semua", "Kota", "Desa")),
        seg("f_ht", "Hipertensi", c("Semua", "Ya", "Tidak")),
        seg("f_hd", "Penyakit jantung", c("Semua", "Ya", "Tidak")),
        pick("f_smoke", "Status merokok", c("Semua", SM)),
        div(class = "f-end", tags$button(type = "button", class = "btn ghost sm", id = "resetAll", "Hapus semua filter"),
            p(class = "pnote", "Filter berlaku di semua halaman kecuali Model, yang memakai data uji tetap.")))),
    uiOutput("chips", class = "chips")),

  tags$main(id = "main", tabindex = "-1",
    # ---------------- RINGKASAN ----------------
    tags$section(id = "page-ringkasan", class = "page", `data-page` = "ringkasan", `aria-labelledby` = "h-ringkasan",
      div(class = "hero",
        div(class = "hero-card",
          div(class = "hero-art", `aria-hidden` = "true",
            span(class = "blk b1", span(class = "bars", tags$i(), tags$i(), tags$i())), span(class = "blk b2"), span(class = "blk b3"),
            span(class = "pip p1"), span(class = "pip p2"), span(class = "pip p3")),
          div(class = "hero-txt",
            p(class = "hello", "Welcome, Healthy Person"),
            h1(id = "h-ringkasan", uiOutput("hero_h", inline = TRUE)),
            p(class = "hero-sub", ""))),
        div(class = "ai-card",
          div(class = "ai-h", span(class = "ai-i", ico("spark")), tags$b("Asisten AI")),
          p(class = "ai-q", "Apa yang ingin kamu pahami dari data ini?"),
          tags$form(class = "prompt", id = "heroAsk", role = "search",
            tags$input(type = "text", class = "prompt-in", placeholder = "Tulis pertanyaanmu", `aria-label` = "Pertanyaan untuk AI", autocomplete = "off"),
            tags$button(type = "submit", class = "send", `aria-label` = "Kirim pertanyaan", ico("send"))),
          div(class = "hero-sugg", role = "group", `aria-label` = "Contoh pertanyaan",
              lapply(SUGG$umum, function(q) tags$button(type = "button", class = "chip", `data-q` = q, ico("spark"), tags$span(q)))))),
      uiOutput("kpis", class = "kpis"),
      tags$article(class = "card dots-card", `aria-labelledby` = "t-dots",
        tags$header(class = "card-h",
          div(h3(id = "t-dots", "Setiap titik adalah satu pasien"),
              p(class = "sub", "Titik biru tua mengalami stroke. Urutkan titik dan lihat di mana kasus stroke berkumpul.")),
          seg("dot_sort", "Urutkan menurut", c("Usia", "Glukosa", "BMI", "Acak"), "Usia")),
        tags$canvas(id = "dots", role = "img", `aria-label` = "Setiap titik adalah satu pasien; titik biru tua adalah pasien stroke."),
        div(class = "dot-axis", id = "dotAxis", `aria-hidden` = "true"),
        div(class = "dot-leg", tags$span(class = "lg s", "Stroke"), tags$span(class = "lg c", "Tidak stroke"), tags$span(class = "lg d", "Di luar filter"),
            tags$span(class = "lg-note", "Arahkan kursor ke titik untuk melihat pasiennya"))),
      div(class = "grid", card("r_age"), card("r_curve"), card("r_stack", wide = TRUE)),
      div(class = "finds",
        div(class = "finds-h", h3("Yang paling menonjol dari seluruh data"), p(class = "sub", "")),
        div(class = "finds-g", lapply(FIND, function(f) div(class = "find", div(class = "fv", f[[1]]), div(class = "fl", f[[2]]), p(f[[3]])))))),

    # ---------------- POPULASI ----------------
    page("populasi", "Siapa pasiennya", "Perbedaan stroke rate antarkelompok demografi dan gaya hidup, dan seberapa banyak yang sebenarnya dijelaskan oleh usia.",
         note = filter_note(),
      div(class = "grid", card("p_demo", tall = "x"), card("p_conf", tall = "x"), card("p_age", wide = TRUE))),

    # ---------------- KLINIS ----------------
    page("klinis", "Faktor klinis", "Hipertensi, penyakit jantung, glukosa, dan BMI: mana yang tetap berkaitan dengan stroke setelah usia diperhitungkan.",
         note = filter_note(),
      div(class = "grid",
        card("c_cmp", wide = TRUE, extra = div(class = "card-ctl", pick("c_cmp_f", "Faktor yang dibandingkan", c("Hipertensi", "Penyakit jantung", "Glukosa tinggi (≥126)", "Usia 60+", "Perokok aktif", "Obesitas (BMI ≥30)", "Pernah menikah", "Laki-laki", "Tinggal di kota")),
                                               uiOutput("c_cmp_stats", class = "stats"))),
        card("c_cond", tall = "x"), card("c_hm", tall = "x"), card("c_glu"), card("c_cor"), card("c_sc", wide = TRUE, tall = TRUE))),

    # ---------------- MODEL ----------------
    page("model", "Model prediksi", "Logistic Regression dan XGBoost dievaluasi pada data uji. Geser threshold untuk melihat pertukaran antara kasus yang ditemukan dan alarm palsu.",
         note = p(class = "pnote", sprintf("Data uji: %s pasien, %d kasus stroke. Halaman ini tidak ikut filter.", fmt(nrow(te)), sum(te$y))),
      div(class = "ctlbar",
        seg("m_m", "Model", c("Logistic Regression", "XGBoost")),
        div(class = "grow", rng("m_t", "Threshold", round(M$th[["lr"]], 3), 0.005, 0.5, 0.005)),
        tags$button(type = "button", id = "m_best", class = "btn ghost action-button", "Pakai threshold hasil validasi silang")),
      uiOutput("m_kpis", class = "kpis k6"),
      div(class = "grid", card("m_cm"), card("m_roc"), card("m_pr"), card("m_fi"), card("m_lift"), card("m_dist"),
          tags$article(class = "card wide", tags$header(class = "card-h", div(h3("Perbandingan model"), p(class = "sub", "Threshold dipilih lewat validasi silang 5 lipat pada data latih; selang 95% dari bootstrap 1.000 kali"))),
                       uiOutput("m_table")))),

    # ---------------- SIMULATOR ----------------
    page("simulator", "Simulator risiko", "Isi profil pasien dan lihat perkiraan model berubah. Ini perkiraan dari pola data, bukan diagnosis.",
      div(class = "sim",
        tags$article(class = "card sim-form",
          tags$header(class = "card-h", div(h3("Profil Pasien"), p(class = "sub", "Mulai dari contoh atau ubah isian satu per satu"))),
          div(class = "chips-row", role = "group", `aria-label` = "Contoh profil",
              tags$button(type = "button", class = "chip", `data-preset` = "tua", "Lansia dengan hipertensi"),
              tags$button(type = "button", class = "chip", `data-preset` = "muda", "Dewasa muda sehat"),
              tags$button(type = "button", class = "chip", `data-preset` = "jantung", "Penyakit jantung dan glukosa tinggi")),
          div(class = "form",
            rng("s_age", "Usia", 67, 1, 82, 1, " tahun"), rng("s_glu", "Glukosa rata-rata", 190, 55, 272, 1, " mg/dL"),
            rng("s_h", "Tinggi badan", 170, 120, 210, 1, " cm"), rng("s_w", "Berat badan", 90, 30, 180, 1, " kg"),
            uiOutput("s_bmi", class = "bmi-out"),
            seg("s_gender", "Gender", c("Laki-laki", "Perempuan")), seg("s_ht", "Hipertensi", c("Ya", "Tidak")),
            seg("s_hd", "Penyakit jantung", c("Tidak", "Ya")), seg("s_mar", "Pernah menikah", c("Ya", "Tidak")),
            seg("s_urb", "Tempat tinggal", c("Kota", "Desa")), pick("s_work", "Pekerjaan", WK),
            pick("s_smk", "Status merokok", SM, "Pernah merokok"))),
        div(class = "sim-out",
          tags$article(class = "card risk",
            tags$header(class = "card-h", div(h3("Perkiraan risiko stroke"), uiOutput("s_cat", class = "sub")), ask_btn("sim", title = "hasil simulator")),
            div(class = "risk-v", tags$span(id = "riskVal", "0"), tags$small("%")),
            div(class = "ruler", id = "ruler", `aria-hidden` = "true"),
            div(class = "ruler-l", tags$span(class = "z1", "Rendah"), tags$span(class = "z2", "Sedang"), tags$span(class = "z3", "Tinggi"),
                tags$span(class = "rl-n", "| = rata-rata seluruh data ", pct(BR)))),
          tags$article(class = "card",
            tags$header(class = "card-h", div(h3("Yang paling menaikkan skor"), p(class = "sub", "Kontribusi pada logit dibanding pasien rata-rata"))),
            uiOutput("s_fac"),
            p(class = "pnote", "Hasil ini bukan diagnosis medis. Konsultasikan kondisi kesehatan dengan dokter.")))),
      div(class = "grid",
        card("s_wi"),
        tags$article(class = "card", tags$header(class = "card-h", div(h3("Pasien serupa di data"), p(class = "sub", "Berapa banyak yang benar-benar mengalami stroke"))),
                     uiOutput("s_sim")))),

    # ---------------- KUALITAS DATA ----------------
    page("data", "Kualitas data", "Data kosong, outlier, ketidakseimbangan kelas, dan cara BMI yang kosong diisi.", note = filter_note(),
      uiOutput("q_kpis", class = "kpis"),
      div(class = "grid", card("q_imp"), card("q_bmiss"), card("q_bimp"), card("q_box"),
          tags$article(class = "card wide",
            tags$header(class = "card-h", div(h3("Cuplikan data bersih"), p(class = "sub", "12 baris pertama sesuai filter")),
                        downloadButton("q_dl", "Unduh data terfilter (.csv)", class = "btn ghost sm")),
            uiOutput("q_table")))),

    # ---------------- TIM ----------------
    page("tim", "Tentang dashboard", "Disusun untuk Final Project Data Mining dan Visualisasi 2026.",
      div(class = "team",
        div(class = "members", lapply(seq_len(nrow(ANGGOTA)), function(i) div(class = "member", div(class = "ava", substr(ANGGOTA$nama[i], 1, 1)), div(tags$b(ANGGOTA$nama[i]), p(class = "sub", ANGGOTA$nrp[i])))))),
      div(class = "grid",
        tags$article(class = "card", h3("Dataset"), p(sprintf("Stroke Prediction Dataset (Kaggle, fedesoriano): %s pasien setelah satu baris gender “Other” dibuang, 11 variabel klinis dan demografis. Dipakai untuk tujuan pendidikan dengan kredit kepada pembuat dataset.", fmt(nrow(D))))),
        tags$article(class = "card", h3("Batasan"), p(sprintf("Data potong lintang dengan %s kasus stroke, jadi hubungan yang ditemukan adalah asosiasi, bukan sebab-akibat. Negara asal data tidak dicantumkan. BMI kosong diisi dengan %s tanpa memakai kolom stroke.", fmt(sum(D$stroke)), P$imp_method))),
        tags$article(class = "card wide", h3("Definisi"), tags$dl(class = "defs",
          tags$dt("Stroke rate"), tags$dd("Kasus stroke dibagi jumlah pasien pada filter aktif"),
          tags$dt("Selang kepercayaan 95%"), tags$dd("Rentang tempat nilai sebenarnya kemungkinan besar berada (metode Wilson)"),
          tags$dt("Usia 60+"), tags$dd("Usia 60 tahun ke atas"),
          tags$dt("Glukosa tinggi"), tags$dd("≥ 126 mg/dL; pra-diabetes 100–125 mg/dL"),
          tags$dt("Faktor risiko"), tags$dd("Usia ≥ 60, hipertensi, penyakit jantung, glukosa ≥ 126 (0–4 faktor)"),
          tags$dt("Outlier"), tags$dd("Di luar 1,5 × IQR, batas dihitung dari seluruh data"),
          tags$dt("Kategori simulator"), tags$dd("Rendah di bawah rata-rata, Sedang 1–3 kali, Tinggi lebih dari 3 kali rata-rata"))),
        tags$article(class = "card wide", h3("Tentang fitur Tanya AI"), p("Tombol Tanya AI mengirim pertanyaanmu beserta angka grafik yang sedang dilihat (sudah diringkas, tanpa data per pasien) ke Claude, model AI buatan Anthropic. Jawabannya bisa keliru, jadi cek kembali ke grafiknya."))))
  )),

  # ---------------- laci Tanya AI ----------------
  div(class = "scrim", id = "scrim"),
  tags$aside(class = "drawer", id = "drawer", role = "dialog", `aria-modal` = "false", `aria-labelledby` = "aiTitle", `aria-hidden` = "true",
    div(class = "dr-h",
      div(h2(id = "aiTitle", ico("spark"), "Tanya AI"), p(class = "dr-ctx", id = "aiCtx", "Konteks: seluruh dashboard")),
      tags$button(type = "button", id = "aiClose", class = "icon-btn", `aria-label` = "Tutup Tanya AI", ico("close"))),
    div(class = "dr-log", id = "aiLog", `aria-live` = "polite"),
    div(class = "dr-sugg", id = "aiSugg", role = "group", `aria-label` = "Contoh pertanyaan"),
    tags$form(class = "dr-f", id = "aiForm",
      tags$textarea(class = "dr-in", rows = "1", placeholder = "Tulis pertanyaanmu tentang grafik ini", `aria-label` = "Pertanyaan untuk AI"),
      tags$button(type = "submit", class = "send", `aria-label` = "Kirim pertanyaan", ico("send"))),
    p(class = "dr-note", "Jawaban dibuat AI dari angka di dashboard dan bisa keliru. Bukan diagnosis medis.")),
  div(class = "tip", id = "tip", role = "tooltip")
)

# =============================================================================
server <- function(input, output, session) {
  T <- reactive(PAL[[if (identical(input$theme, "dark")) "dark" else "light"]])
  setctl <- function(id, value) session$sendCustomMessage("setctl", list(id = id, value = value))

  # ---------------- filter global ----------------
  fval <- function(id, def = "Semua") input[[id]] %||% def
  age_rng <- reactive({ a <- input$f_age; if (length(a) == 2) as.numeric(a) else c(0, AGE_MAX) })
  fd <- reactive({
    d <- D; a <- age_rng()
    if (fval("f_gender") != "Semua") d <- d[d$jk == fval("f_gender"), ]
    d <- d[d$age >= a[1] & d$age <= a[2], ]
    if (fval("f_res") != "Semua") d <- d[d$tt == fval("f_res"), ]
    if (fval("f_ht") != "Semua") d <- d[d$ht == (fval("f_ht") == "Ya"), ]
    if (fval("f_hd") != "Semua") d <- d[d$hd == (fval("f_hd") == "Ya"), ]
    if (fval("f_smoke") != "Semua") d <- d[d$sm == fval("f_smoke"), ]
    d
  })
  fdesc <- reactive({
    x <- c(); a <- age_rng()
    if (fval("f_gender") != "Semua") x["f_gender"] <- fval("f_gender")
    if (a[1] > 0 || a[2] < AGE_MAX) x["f_age"] <- sprintf("Usia %g–%g tahun", a[1], a[2])
    if (fval("f_res") != "Semua") x["f_res"] <- fval("f_res")
    if (fval("f_ht") != "Semua") x["f_ht"] <- paste(if (fval("f_ht") == "Ya") "Dengan" else "Tanpa", "hipertensi")
    if (fval("f_hd") != "Semua") x["f_hd"] <- paste(if (fval("f_hd") == "Ya") "Dengan" else "Tanpa", "penyakit jantung")
    if (fval("f_smoke") != "Semua") x["f_smoke"] <- paste("Merokok:", tolower(fval("f_smoke")))
    x
  })
  output$chips <- renderUI({
    x <- fdesc(); session$sendCustomMessage("fcount", list(n = length(x)))
    if (!length(x)) return(NULL)
    tagList(tags$span(class = "chips-l", sprintf("%s pasien sesuai filter:", fmt(nrow(fd())))),
            lapply(names(x), function(id) tags$button(type = "button", class = "fchip", `data-clear` = id, `aria-label` = paste("Hapus filter", x[[id]]), x[[id]], ico("close"))))
  })
  outputOptions(output, "chips", suspendWhenHidden = FALSE)   # kosong = tersembunyi, tetap harus dihitung
  reset_f <- function(id) setctl(id, switch(id, f_age = c(0, AGE_MAX), "Semua"))
  observeEvent(input$clear_f, { id <- input$clear_f$id; if (identical(id, "all")) for (i in c("f_gender", "f_age", "f_res", "f_ht", "f_hd", "f_smoke")) reset_f(i) else reset_f(id) })

  # ---------------- titik pasien (hero) ----------------
  session$sendCustomMessage("dots", list(age = D$age, glu = round(D$glucose, 1), bmi = round(D$bmi, 1), s = D$stroke,
                                         g = as.integer(D$gender == "Male"), ht = D$ht, hd = D$hd, miss = D$bmi_missing))
  observe(session$sendCustomMessage("mask", list(m = as.integer(D$id %in% fd()$id))))

  output$hero_h <- renderUI({
    d <- fd(); n <- nrow(d); k <- sum(d$stroke)
    HTML(sprintf('<span class="nw"><span class="hn" data-count="%d">%s</span> pasien,</span> <span class="nw"><span class="hn s" data-count="%d">%s</span> di antaranya</span> mengalami stroke', n, fmt(n), k, fmt(k)))
  })
  kpi <- function(value, label, note = NULL, dec = 0, suf = "", txt = NULL, icon = NULL)
    div(class = "kpi",
        div(class = "kpi-h", if (!is.null(icon)) tags$span(class = "kpi-i", ico(icon)), div(class = "kl", label)),
        div(class = "kv", `data-count` = if (is.null(txt)) value, `data-dec` = dec, `data-suf` = suf, if (is.null(txt)) paste0(fmt(value, dec), suf) else txt),
        if (!is.null(note)) div(class = "kn", HTML(note)))
  output$kpis <- renderUI({
    d <- fd(); r <- rate(d); s <- d[d$stroke == 1, ]; ns <- d[d$stroke == 0, ]
    tagList(
      kpi(100 * r, "Stroke rate", if (length(fdesc())) sprintf("%s rata-rata seluruh data (%s)", kali(r, BR), pct(BR)) else "seluruh data", 1, "%", icon = "pulse"),
      kpi(if (nrow(s)) 100 * mean(s$age >= 60) else NA, "Kasus stroke berusia 60+", sprintf("padahal kelompok ini hanya %s pasien", pct(mean(d$age >= 60), 0)), 0, "%", icon = "elder"),
      kpi(if (nrow(s)) median(s$age) else NA, "Median usia pasien stroke", sprintf("dibanding %s tahun pada yang tidak stroke", fmt(median(ns$age))), 0, " th", icon = "person"),
      kpi(100 * mean(d$ht), "Punya hipertensi", sprintf("stroke rate kelompok ini %s", pct(rate(d[d$ht == 1, ]))), 1, "%", icon = "gauge"),
      kpi(100 * mean(d$hd), "Punya penyakit jantung", sprintf("stroke rate kelompok ini %s", pct(rate(d[d$hd == 1, ]))), 1, "%", icon = "heart"))
  })

  TAKE <- list(); DATA <- list()

  # ============================ RINGKASAN ===========================================
  ra <- reactive(rates_by(fd(), "ag", AG))
  output$r_age <- renderPlotly({
    T <- T(); a <- ra(); rl <- ref_line(T, 100 * BR, paste("rata-rata", pct(BR)))
    plot_ly(a, x = ~l, y = ~r * 100, type = "bar", marker = list(color = T$stroke), error_y = ci_err(a, T),
            customdata = sprintf("%s dari %s pasien (CI %s–%s)", fmt(a$k), fmt(a$n), pct(a$lo), pct(a$hi)),
            hovertemplate = "Usia %{x}: <b>%{y:.1f}%</b><br>%{customdata}<extra></extra>") |>
      lay(T, x = list(title = "", categoryorder = "array", categoryarray = AG), y = list(title = "Stroke rate (%)", rangemode = "tozero"),
          shapes = rl$shapes, bargap = .35,
          annotations = c(rl$annotations, lapply(seq_len(nrow(a)), function(i) list(x = a$l[i], y = 100 * a$hi[i], yanchor = "bottom", showarrow = FALSE, text = pct(a$r[i]), font = list(color = T$ink, size = 13)))))
  })
  TAKE$r_age <- function() { a <- ra(); t <- a[which.max(a$r), ]; y <- a[a$l == "18–39", ]
    paste0(few(fd()), sprintf("Kelompok <b>%s tahun</b> punya stroke rate tertinggi, %s, sekitar %s rata-rata seluruh data. Di usia 18–39 tahun angkanya %s.", t$l, pct(t$r), kali(t$r, BR), pct(y$r, 2))) }
  DATA$r_age <- function() ra()

  curve <- reactive({
    d <- fd(); if (nrow(d) < 30) return(NULL)
    ages <- seq(floor(min(d$age)), floor(max(d$age)))
    do.call(rbind, lapply(ages, function(a) { j <- abs(d$age - a) <= 5; n <- sum(j); k <- sum(d$stroke[j]); ci <- wilson(k, n)
      data.frame(age = a, n = n, k = k, r = if (n) k / n else NA, lo = ci[1], hi = ci[2]) }))
  })
  output$r_curve <- renderPlotly({
    T <- T(); a <- curve(); validate(need(!is.null(a), "Pasien pada filter ini terlalu sedikit."))
    rl <- ref_line(T, 100 * BR, paste("rata-rata", pct(BR)))
    plot_ly(a, x = ~age) |>
      add_ribbons(ymin = ~lo * 100, ymax = ~hi * 100, fillcolor = alpha(T$stroke, .14), line = list(width = 0), hoverinfo = "skip", name = "CI 95%") |>
      add_lines(y = ~r * 100, line = list(color = T$stroke, width = 2.5, shape = "spline"), name = "Stroke rate",
                customdata = ~sprintf("%s dari %s pasien", fmt(k), fmt(n)), hovertemplate = "Usia %{x} (±5 th): <b>%{y:.1f}%</b><br>%{customdata}<extra></extra>") |>
      lay(T, x = list(title = "Usia (tahun)"), y = list(title = "Stroke rate (%)", rangemode = "tozero"), shapes = rl$shapes, annotations = rl$annotations, hovermode = "x")
  })
  TAKE$r_curve <- function() { a <- curve(); d <- fd(); s <- d[d$stroke == 1, ]; if (is.null(a) || !nrow(s)) return("Pasien pada filter ini terlalu sedikit.")
    x <- a$age[which(a$r >= BR)[1]]
    paste0(few(d), sprintf("Stroke rate baru melewati rata-rata seluruh data sekitar usia <b>%s tahun</b> dan terus naik setelahnya. %s kasus stroke terjadi pada usia 50 tahun ke atas.", fmt(x), pct(mean(s$age >= 50), 0))) }
  DATA$r_curve <- function() { a <- curve(); if (is.null(a)) NULL else a[a$age %% 5 == 0, ] }

  rs <- reactive(rates_by(fd(), "fcat", FC))
  output$r_stack <- renderPlotly({
    T <- T(); a <- rs(); rl <- ref_line(T, 100 * BR, paste("rata-rata", pct(BR)))
    plot_ly(a, x = ~factor(l, levels = FC), y = ~r * 100, type = "bar", marker = list(color = T$seq[2:5]), error_y = ci_err(a, T),
            customdata = sprintf("%s dari %s pasien", fmt(a$k), fmt(a$n)), hovertemplate = "%{x}: <b>%{y:.1f}%</b><br>%{customdata}<extra></extra>") |>
      lay(T, x = list(title = ""), y = list(title = "Stroke rate (%)", rangemode = "tozero"), shapes = rl$shapes, bargap = .45,
          annotations = c(rl$annotations, lapply(seq_len(nrow(a)), function(i) list(x = a$l[i], y = 100 * a$hi[i], yanchor = "bottom", showarrow = FALSE, text = pct(a$r[i]), font = list(color = T$ink, size = 13)))))
  })
  TAKE$r_stack <- function() { a <- rs()
    paste0(few(fd()), sprintf("Tanpa satu pun faktor risiko stroke rate hanya <b>%s</b>; dengan 3–4 faktor naik menjadi <b>%s</b>, sekitar %s lipat. Faktor-faktor ini saling menumpuk.", pct(a$r[1], 2), pct(a$r[4]), kali(a$r[4], a$r[1], 0))) }
  DATA$r_stack <- function() rs()

  # ============================ POPULASI ============================================
  dot_tab <- function(d, G) do.call(rbind, lapply(names(G), function(g) cbind(grp = g, rates_by(d, G[[g]][[1]], G[[g]][[2]]), stringsAsFactors = FALSE)))
  GD <- list("Gender" = list("jk", c("Laki-laki", "Perempuan")), "Tempat tinggal" = list("tt", c("Kota", "Desa")),
             "Status menikah" = list("mar", c("Pernah menikah", "Belum menikah")), "Pekerjaan" = list("wk", WK), "Status merokok" = list("sm", SM))
  GK <- list("Tekanan darah" = list("htl", c("Hipertensi", "Tanpa hipertensi")), "Jantung" = list("hdl", c("Penyakit jantung", "Tanpa penyakit jantung")),
             "Glukosa" = list("gc", GC), "BMI" = list("bc", BC))
  dotci <- function(a, T) {
    a <- a[a$n > 0, ]
    cats <- unlist(lapply(unique(a$grp), function(g) c(paste0("<b>", g, "</b>"), a$l[a$grp == g])))
    rl <- ref_line(T, 100 * BR, paste("rata-rata", pct(BR)), axis = "x")
    small <- a$n < 30
    plot_ly(a, x = ~r * 100, y = ~l, type = "scatter", mode = "markers",
            marker = list(size = 11, color = ifelse(small, T$surface, T$stroke), line = list(color = T$stroke, width = 2)),
            error_x = list(type = "data", symmetric = FALSE, array = 100 * (a$hi - a$r), arrayminus = 100 * (a$r - a$lo), color = T$ink2, thickness = 1.3, width = 0),
            customdata = sprintf("%s dari %s pasien, CI %s–%s%s", fmt(a$k), fmt(a$n), pct(a$lo), pct(a$hi), ifelse(small, " (n kecil)", "")),
            hovertemplate = "%{y}: <b>%{x:.1f}%</b><br>%{customdata}<extra></extra>") |>
      lay(T, x = list(title = "Stroke rate (%)", rangemode = "tozero"), y = list(title = "", categoryorder = "array", categoryarray = rev(cats), type = "category", showgrid = FALSE,
                                                                     tickmode = "array", tickvals = cats, ticktext = cats, range = c(-0.6, length(cats) - 0.4), tickfont = list(size = 12)),
          shapes = rl$shapes, annotations = rl$annotations, margin = list(l = 170, r = 20, t = 18, b = 48))
  }
  pdemo <- reactive(dot_tab(fd(), GD))
  output$p_demo <- renderPlotly(dotci(pdemo(), T()))
  TAKE$p_demo <- function() { a <- pdemo(); b <- a[a$n >= 30 & a$l != "Anak-anak", ]; t <- b[which.max(b$r), ]; m <- a[a$grp == "Status menikah", ]
    paste0(few(fd()), sprintf("Stroke rate tertinggi ada pada kelompok <b>%s</b> (%s). Pasien yang pernah menikah %s vs belum menikah %s, tapi ini sebagian besar karena usia: lihat grafik di sebelahnya.", t$l, pct(t$r), pct(m$r[1]), pct(m$r[2]))) }
  DATA$p_demo <- function() pdemo()[, c("grp", "l", "n", "k", "r", "lo", "hi", "age")]

  output$p_conf <- renderPlotly({
    T <- T(); a <- pdemo(); a <- a[a$n >= 10, ]; sz <- 10 + 34 * sqrt(a$n / max(a$n))
    # label hanya kelompok yang jauh dari gerombolan tengah; sisanya lewat hover
    far <- abs(a$r - BR) > 0.012 | a$age < 30
    far[which.max(a$r)] <- TRUE; far[which.min(a$r)] <- TRUE
    pos <- ifelse(a$r >= BR, "top center", "middle right")
    for (i in which(far & a$r >= BR)) {
      nb <- which(far & seq_along(far) != i & abs(a$age - a$age[i]) < 8 & abs(a$r - a$r[i]) < 0.006)
      if (length(nb)) pos[i] <- if (a$age[i] < min(a$age[nb])) "top left" else "top right"
    }
    plot_ly(a, x = ~age, y = ~r * 100, type = "scatter", mode = "markers+text", text = ifelse(far, a$l, ""), textposition = pos, textfont = list(color = T$ink, size = 11),
            marker = list(size = sz, color = alpha(T$stroke, .18), line = list(color = T$stroke, width = 1.5)),
            customdata = sprintf("<b>%s</b> (%s)<br>rata-rata usia %s th, %s pasien", a$l, a$grp, fmt(a$age), fmt(a$n)),
            hovertemplate = "%{customdata}<br>Stroke rate %{y:.1f}%<extra></extra>") |>
      lay(T, x = list(title = "Rata-rata usia kelompok (tahun)", range = c(0, max(a$age) + 10)), y = list(title = "Stroke rate (%)", range = c(-0.6, 100 * max(a$r) * 1.18)), margin = list(l = 56, r = 20, t = 20, b = 48))
  })
  TAKE$p_conf <- function() { a <- pdemo(); a <- a[a$n >= 30, ]; r <- suppressWarnings(cor(a$age, a$r))
    sprintf("Korelasi antara rata-rata usia kelompok dan stroke rate-nya <b>r = %s</b>. %s", fmt(r, 2),
            if (is.finite(r) && r > .7) "Kelompok yang terlihat berisiko (pernah menikah, wiraswasta, mantan perokok) umumnya juga lebih tua. Usia adalah faktor pengganggu utama." else "Usia tidak sepenuhnya menjelaskan perbedaan antarkelompok pada filter ini.") }
  DATA$p_conf <- function() pdemo()[, c("grp", "l", "n", "r", "age")]

  output$p_age <- renderPlotly({
    T <- T(); d <- fd(); xb <- list(start = 0, end = 85, size = 5)
    plot_ly() |>
      add_histogram(x = d$age[d$stroke == 0], name = "Tidak stroke", histnorm = "percent", xbins = xb, marker = list(color = alpha(T$clear, .55), line = list(color = T$surface, width = 1)),
                    hovertemplate = "Usia %{x}: %{y:.1f}% pasien tidak stroke<extra></extra>") |>
      add_histogram(x = d$age[d$stroke == 1], name = "Stroke", histnorm = "percent", xbins = xb, marker = list(color = alpha(T$stroke, .75), line = list(color = T$surface, width = 1)),
                    hovertemplate = "Usia %{x}: %{y:.1f}% pasien stroke<extra></extra>") |>
      lay(T, legend = TRUE, barmode = "overlay", x = list(title = "Usia (tahun)"), y = list(title = "% pasien di kelompoknya"), margin = list(l = 56, r = 20, t = 30, b = 48))
  })
  TAKE$p_age <- function() { d <- fd(); s <- d[d$stroke == 1, ]; n <- d[d$stroke == 0, ]; if (!nrow(s)) return("Tidak ada pasien stroke pada filter ini.")
    paste0(few(d), sprintf("Pasien tidak stroke tersebar di semua usia (median %s tahun), sedangkan pasien stroke menumpuk di usia tua (median %s tahun). %s pasien stroke berusia 60 tahun ke atas.", fmt(median(n$age)), fmt(median(s$age)), pct(mean(s$age >= 60), 0))) }
  DATA$p_age <- function() { d <- fd(); b <- cut(d$age, seq(0, 85, 5), right = FALSE); data.frame(rentang = levels(b), tidak_stroke = as.vector(table(b[d$stroke == 0])), stroke = as.vector(table(b[d$stroke == 1]))) }

  # ============================ KLINIS ==============================================
  COMP <- list(
    "Hipertensi" = list("Hipertensi", "Tanpa hipertensi", function(d) d$ht == 1, function(d) d$ht == 0),
    "Penyakit jantung" = list("Penyakit jantung", "Tanpa penyakit jantung", function(d) d$hd == 1, function(d) d$hd == 0),
    "Glukosa tinggi (≥126)" = list("Glukosa ≥126", "Glukosa <126", function(d) d$glucose >= 126, function(d) d$glucose < 126),
    "Usia 60+" = list("Usia ≥60", "Usia <60", function(d) d$age >= 60, function(d) d$age < 60),
    "Perokok aktif" = list("Perokok aktif", "Tidak pernah merokok", function(d) d$sm == "Perokok aktif", function(d) d$sm == "Tidak pernah"),
    "Obesitas (BMI ≥30)" = list("BMI ≥30", "BMI <30", function(d) d$bmi >= 30, function(d) d$bmi < 30),
    "Pernah menikah" = list("Pernah menikah", "Belum menikah", function(d) d$married == "Yes", function(d) d$married == "No"),
    "Laki-laki" = list("Laki-laki", "Perempuan", function(d) d$gender == "Male", function(d) d$gender == "Female"),
    "Tinggal di kota" = list("Kota", "Desa", function(d) d$residence == "Urban", function(d) d$residence == "Rural"))
  cmpr <- reactive({
    f <- COMP[[input$c_cmp_f %||% "Hipertensi"]] %||% COMP[[1]]; d <- fd()
    A <- d[f[[3]](d), ]; B <- d[f[[4]](d), ]
    nA <- nrow(A); kA <- sum(A$stroke); nB <- nrow(B); kB <- sum(B$stroke)
    tab <- data.frame(l = c(f[[1]], f[[2]]), n = c(nA, nB), k = c(kA, kB), r = c(kA / max(nA, 1), kB / max(nB, 1)))
    ci <- rbind(wilson(kA, nA), wilson(kB, nB)); tab$lo <- ci[, 1]; tab$hi <- ci[, 2]
    rr <- if (kA > 0 && kB > 0) tab$r[1] / tab$r[2] else NA
    se <- if (is.finite(rr)) sqrt(1 / kA - 1 / nA + 1 / kB - 1 / nB) else NA
    p <- if (nA && nB && kA + kB > 0) { m <- matrix(c(kA, nA - kA, kB, nB - kB), 2); if (any(suppressWarnings(chisq.test(m))$expected < 5)) fisher.test(m)$p.value else suppressWarnings(chisq.test(m))$p.value } else NA
    adj <- NULL
    if (!identical(f[[1]], "Usia ≥60") && kA >= 5 && kB >= 5) {
      s <- rbind(transform(A, x = 1), transform(B, x = 0))
      g <- tryCatch(suppressWarnings(glm(stroke ~ x + age, data = s, family = binomial)), error = function(e) NULL)
      if (!is.null(g) && "x" %in% rownames(coef(summary(g)))) { b <- unname(coef(summary(g))["x", ]); adj <- c(or = exp(b[1]), lo = exp(b[1] - 1.96 * b[2]), hi = exp(b[1] + 1.96 * b[2]), p = b[4]) }
    }
    list(tab = tab, rr = rr, rr_ci = if (is.finite(rr)) exp(log(rr) + c(-1.96, 1.96) * se) else c(NA, NA), p = p, adj = adj, f = f)
  })
  pfmt <- function(p) if (!is.finite(p)) "–" else if (p < .001) "< 0,001" else fmt(p, 3)
  output$c_cmp <- renderPlotly({
    T <- T(); x <- cmpr(); a <- x$tab
    plot_ly(a, y = ~factor(l, levels = rev(l)), x = ~r * 100, type = "bar", orientation = "h", marker = list(color = c(T$stroke, T$neutral)),
            error_x = list(type = "data", symmetric = FALSE, array = 100 * (a$hi - a$r), arrayminus = 100 * (a$r - a$lo), color = T$ink2, thickness = 1.3, width = 4),
            customdata = sprintf("%s dari %s pasien, CI %s–%s", fmt(a$k), fmt(a$n), pct(a$lo), pct(a$hi)), hovertemplate = "%{y}: <b>%{x:.1f}%</b><br>%{customdata}<extra></extra>") |>
      lay(T, x = list(title = "Stroke rate (%)", rangemode = "tozero"), y = list(title = ""), bargap = .4, margin = list(l = 170, r = 30, t = 8, b = 48),
          annotations = lapply(1:2, function(i) list(y = a$l[i], x = 100 * a$hi[i], xanchor = "left", showarrow = FALSE, text = paste0("  ", pct(a$r[i])), font = list(color = T$ink, size = 13))))
  })
  output$c_cmp_stats <- renderUI({ x <- cmpr()
    tagList(div(class = "stat", tags$b(if (is.finite(x$rr)) paste0(fmt(x$rr, 2), "×") else "–"), tags$span("rasio risiko"), tags$small(sprintf("CI %s–%s", fmt(x$rr_ci[1], 2), fmt(x$rr_ci[2], 2)))),
            div(class = "stat", tags$b(pfmt(x$p)), tags$span("p-value"), tags$small("uji khi-kuadrat / Fisher")),
            div(class = "stat", tags$b(if (!is.null(x$adj)) fmt(x$adj[["or"]], 2) else "–"), tags$span("odds ratio disesuaikan usia"),
                tags$small(if (!is.null(x$adj)) sprintf("CI %s–%s", fmt(x$adj[["lo"]], 2), fmt(x$adj[["hi"]], 2)) else "tidak dihitung")))
  })
  TAKE$c_cmp <- function() { x <- cmpr(); a <- x$tab; f <- x$f
    s <- sprintf("Stroke rate kelompok <b>%s</b> %s, dibanding %s pada kelompok %s (rasio risiko %s, p %s). ", tolower(f[[1]]), pct(a$r[1]), pct(a$r[2]), tolower(f[[2]]),
                 if (is.finite(x$rr)) paste0(fmt(x$rr, 2), "×") else "–", pfmt(x$p))
    adj <- if (is.null(x$adj)) "" else if (x$adj[["lo"]] > 1) sprintf("Setelah usia diperhitungkan, odds ratio <b>%s</b> dan selangnya tidak mencakup 1: perbedaan ini <b>bertahan</b> pada usia yang setara.", fmt(x$adj[["or"]], 2))
      else if (x$adj[["hi"]] < 1) sprintf("Setelah usia diperhitungkan, odds ratio %s: kelompok ini justru lebih rendah risikonya pada usia yang setara.", fmt(x$adj[["or"]], 2))
      else sprintf("Setelah usia diperhitungkan, odds ratio <b>%s</b> dan selangnya mencakup 1: perbedaan awal <b>sebagian besar dijelaskan oleh usia</b>.", fmt(x$adj[["or"]], 2))
    paste0(few(fd()), s, adj) }
  DATA$c_cmp <- function() { x <- cmpr(); cbind(x$tab, rasio_risiko = c(x$rr, NA), p_value = c(x$p, NA), or_disesuaikan_usia = c(if (is.null(x$adj)) NA else x$adj[["or"]], NA),
                                                or_ci_bawah = c(if (is.null(x$adj)) NA else x$adj[["lo"]], NA), or_ci_atas = c(if (is.null(x$adj)) NA else x$adj[["hi"]], NA)) }

  ccond <- reactive(dot_tab(fd(), GK))
  output$c_cond <- renderPlotly(dotci(ccond(), T()))
  TAKE$c_cond <- function() { a <- ccond(); g <- function(l) a$r[a$l == l]
    paste0(few(fd()), sprintf("Hipertensi %s vs tanpa %s (%s); penyakit jantung %s vs tanpa %s (%s); glukosa tinggi %s vs normal %s. BMI berbeda lebih tipis antarkelompok.",
      pct(g("Hipertensi")), pct(g("Tanpa hipertensi")), kali(g("Hipertensi"), g("Tanpa hipertensi")), pct(g("Penyakit jantung")), pct(g("Tanpa penyakit jantung")),
      kali(g("Penyakit jantung"), g("Tanpa penyakit jantung")), pct(g(GC[3])), pct(g(GC[1])))) }
  DATA$c_cond <- function() ccond()[, c("grp", "l", "n", "k", "r", "lo", "hi")]

  HC <- c("Tanpa keduanya", "Hipertensi saja", "Jantung saja", "Keduanya")
  hm <- reactive({ d <- fd(); d$hc <- factor(HC[ifelse(d$ht & d$hd, 4, ifelse(d$hd, 3, ifelse(d$ht, 2, 1)))], HC)
    do.call(rbind, lapply(AG, function(a) do.call(rbind, lapply(HC, function(h) { g <- d[d$ag == a & d$hc == h, ]; data.frame(usia = a, kondisi = h, n = nrow(g), k = sum(g$stroke), r = rate(g)) })))) })
  output$c_hm <- renderPlotly({ T <- T(); h <- hm()
    z <- matrix(ifelse(h$n >= 20, 100 * h$r, NA), nrow = length(AG), byrow = TRUE)
    tx <- matrix(ifelse(h$n >= 20, pct(h$r), "–"), nrow = length(AG), byrow = TRUE)
    nn <- matrix(sprintf("%s stroke dari %s pasien", fmt(h$k), fmt(h$n)), nrow = length(AG), byrow = TRUE)
    plot_ly(x = HC, y = AG, z = z, type = "heatmap", text = tx, customdata = nn, texttemplate = "%{text}", textfont = list(size = 14),
            hovertemplate = "Usia %{y}, %{x}<br><b>%{text}</b><br>%{customdata}<extra></extra>",
            colorscale = seq_scale(T), showscale = FALSE, xgap = 3, ygap = 3) |>
      lay(T, x = list(title = "", showgrid = FALSE, side = "top"), y = list(title = "Usia", categoryorder = "array", categoryarray = rev(AG), showgrid = FALSE), margin = list(l = 60, r = 10, t = 40, b = 20)) })
  TAKE$c_hm <- function() { h <- hm(); g <- h[h$usia == "60+", ]; v <- function(k) { x <- g[g$kondisi == k, ]; if (x$n >= 20) pct(x$r) else "(n < 20)" }
    paste0(few(fd()), sprintf("Pada usia 60+, stroke rate tanpa hipertensi maupun penyakit jantung %s, dengan hipertensi saja %s, dengan penyakit jantung saja %s. Jadi kedua kondisi tetap berkaitan dengan risiko lebih tinggi di usia yang sama.", v("Tanpa keduanya"), v("Hipertensi saja"), v("Jantung saja"))) }
  DATA$c_hm <- function() hm()

  cd <- reactive({ d <- fd(); list(d = d, y = d[d$stroke == 1, ], n = d[d$stroke == 0, ]) })
  output$c_glu <- renderPlotly({ T <- T(); x <- cd()
    plot_ly() |>
      add_trace(type = "violin", y = x$n$glucose, name = "Tidak stroke", box = list(visible = TRUE, width = .12), line = list(color = T$clear, width = 1.5), fillcolor = alpha(T$clear, .22), points = FALSE, spanmode = "hard", hoveron = "violins+kde") |>
      add_trace(type = "violin", y = x$y$glucose, name = "Stroke", box = list(visible = TRUE, width = .12), line = list(color = T$stroke, width = 1.5), fillcolor = alpha(T$stroke, .22), points = FALSE, spanmode = "hard", hoveron = "violins+kde") |>
      lay(T, x = list(title = ""), y = list(title = "Glukosa (mg/dL)"), violingap = .25) })
  TAKE$c_glu <- function() { x <- cd(); if (!nrow(x$y)) return("Tidak ada pasien stroke pada filter ini.")
    paste0(few(x$d), sprintf("Median glukosa pasien stroke <b>%s mg/dL</b>, dibanding %s mg/dL pada yang tidak stroke. Yang paling mencolok adalah ekor atas: %s pasien stroke berglukosa di atas 180 mg/dL, dibanding %s pada yang tidak stroke.",
                             fmt(median(x$y$glucose)), fmt(median(x$n$glucose)), pct(mean(x$y$glucose > 180), 0), pct(mean(x$n$glucose > 180), 0))) }
  DATA$c_glu <- function() { x <- cd(); q <- function(v) quantile(v, c(.1, .25, .5, .75, .9)); data.frame(kuantil = c("10%", "25%", "median", "75%", "90%"), stroke = q(x$y$glucose), tidak_stroke = q(x$n$glucose), row.names = NULL) }

  output$c_sc <- renderPlotly({ T <- T(); x <- cd(); rl <- ref_line(T, 126, "126 mg/dL")
    plot_ly() |>
      add_markers(data = x$n, x = ~age, y = ~glucose, name = "Tidak stroke", type = "scattergl", marker = list(color = alpha(T$clear, .35), size = 5),
                  text = ~paste0(jk, ", ", fmt(age), " th, glukosa ", fmt(glucose)), hoverinfo = "text") |>
      add_markers(data = x$y, x = ~age, y = ~glucose, name = "Stroke", type = "scattergl", marker = list(color = T$stroke, size = 8, line = list(color = T$surface, width = 1.5)),
                  text = ~paste0("Stroke · ", jk, ", ", fmt(age), " th, glukosa ", fmt(glucose)), hoverinfo = "text") |>
      lay(T, legend = TRUE, x = list(title = "Usia (tahun)"), y = list(title = "Glukosa (mg/dL)"), shapes = rl$shapes, annotations = rl$annotations, margin = list(l = 56, r = 20, t = 30, b = 48)) })
  TAKE$c_sc <- function() { x <- cd(); if (!nrow(x$y)) return("Tidak ada pasien stroke pada filter ini.")
    paste0(few(x$d), sprintf("%s pasien stroke berusia 50 tahun ke atas, dan %s di antaranya berada di atas garis glukosa 126 mg/dL. Di sisi kiri (usia muda) titik biru tua hampir tidak ada.", pct(mean(x$y$age >= 50), 0), pct(mean(x$y$glucose >= 126), 0))) }
  DATA$c_sc <- function() { x <- cd(); data.frame(kelompok = c("stroke", "tidak stroke"), n = c(nrow(x$y), nrow(x$n)), usia_median = c(median(x$y$age), median(x$n$age)),
                                                  glukosa_median = c(median(x$y$glucose), median(x$n$glucose)), persen_glukosa_126 = c(mean(x$y$glucose >= 126), mean(x$n$glucose >= 126))) }

  cor_m <- reactive({ d <- fd(); V <- data.frame(Usia = d$age, Glukosa = d$glucose, BMI = d$bmi, Hipertensi = d$ht, Jantung = d$hd, Stroke = d$stroke); suppressWarnings(cor(V)) })
  output$c_cor <- renderPlotly({ T <- T(); C <- cor_m()
    plot_ly(x = colnames(C), y = colnames(C), z = C, type = "heatmap", zmin = -1, zmax = 1, colorscale = list(list(0, T$neg), list(.5, T$soft), list(1, T$stroke)),
            text = fmt(C, 2), texttemplate = "%{text}", textfont = list(color = T$ink), hovertemplate = "%{x} × %{y}: %{z:.2f}<extra></extra>", showscale = FALSE, xgap = 2, ygap = 2) |>
      lay(T, y = list(autorange = "reversed", title = "", showgrid = FALSE), x = list(title = "", showgrid = FALSE), margin = list(l = 80, r = 10, t = 10, b = 60)) })
  TAKE$c_cor <- function() { C <- cor_m(); s <- sort(C[1:5, 6], decreasing = TRUE)
    paste0(sprintf("Korelasi terkuat dengan stroke dimiliki <b>%s</b> (r = %s), diikuti %s (%s). ", names(s)[1], fmt(s[1], 2), names(s)[2], fmt(s[2], 2)),
           if (max(abs(s), na.rm = TRUE) < .3) "Semua korelasi dengan stroke lemah (di bawah 0,3) karena stroke adalah kejadian langka; korelasi kecil tidak berarti faktornya tidak penting." else "") }
  DATA$c_cor <- function() as.data.frame(round(cor_m(), 3))

  # ============================ MODEL ==============================================
  mk <- reactive(if (identical(input$m_m, "XGBoost")) "xgb" else "lr")
  observeEvent(mk(), setctl("m_t", round(M$th[[mk()]], 3)), ignoreInit = TRUE)
  observeEvent(input$m_best, setctl("m_t", round(M$th[[mk()]], 3)))
  evalm <- function(p, y, t) { h <- p >= t; tp <- sum(h & y == 1); fp <- sum(h & y == 0); fn <- sum(!h & y == 1); tn <- sum(!h & y == 0); pr <- if (tp + fp) tp / (tp + fp) else 0; re <- tp / (tp + fn)
    list(tp = tp, fp = fp, fn = fn, tn = tn, acc = (tp + tn) / length(y), pr = pr, re = re, f1 = if (pr + re) 2 * pr * re / (pr + re) else 0) }
  thr <- reactive(as.numeric(input$m_t %||% M$th[[mk()]]))
  ev <- reactive(evalm(te[[paste0("p_", mk())]], te$y, thr()))
  rocd <- function(p, y) { o <- order(-p); y <- y[o]; data.frame(fpr = c(0, cumsum(1 - y) / sum(1 - y)), tpr = c(0, cumsum(y) / sum(y)), prec = c(1, cumsum(y) / seq_along(y))) }
  mname <- function(k) if (k == "lr") "Logistic Regression" else "XGBoost"
  output$m_kpis <- renderUI({ e <- ev(); m <- M$metrics[[mk()]]
    tagList(kpi(100 * e$re, "Recall", sprintf("%d dari %d kasus ditemukan", e$tp, e$tp + e$fn), 1, "%"),
            kpi(100 * e$acc, "Accuracy", sprintf("menebak “tidak” semua: %s", pct(1 - mean(te$y))), 1, "%"),
            kpi(100 * e$pr, "Precision", sprintf("%d dari %d tebakan benar", e$tp, e$tp + e$fp), 1, "%"), kpi(e$f1, "F1-Score", NULL, 3),
            kpi(m$auc, "ROC-AUC", sprintf("CI %s–%s", fmt(m$auc_ci[1], 3), fmt(m$auc_ci[2], 3)), 3), kpi(m$ap, "PR-AUC", sprintf("acak: %s", fmt(mean(te$y), 3)), 3)) })
  output$m_cm <- renderPlotly({ T <- T(); e <- ev()
    plot_ly(x = c("Ditebak: tidak", "Ditebak: stroke"), y = c("Aktual: tidak", "Aktual: stroke"), z = matrix(c(0, 1, 2, 0), 2), type = "heatmap", zmin = 0, zmax = 2, showscale = FALSE, xgap = 4, ygap = 4,
            colorscale = list(list(0, T$soft), list(.33, T$soft), list(.33, alpha(T$crit, .45)), list(.66, alpha(T$crit, .45)), list(.66, alpha(T$amber, .45)), list(1, alpha(T$amber, .45))),
            text = matrix(c(paste0("<b>", e$tn, "</b><br>benar"), paste0("<b>", e$fn, "</b><br>terlewat"), paste0("<b>", e$fp, "</b><br>alarm palsu"), paste0("<b>", e$tp, "</b><br>ditemukan")), 2),
            texttemplate = "%{text}", textfont = list(size = 17, family = FONT, color = T$ink), hovertemplate = "%{y}, %{x}: %{text}<extra></extra>") |>
      lay(T, y = list(autorange = "reversed", title = "", showgrid = FALSE), x = list(title = "", showgrid = FALSE, side = "top"), margin = list(l = 100, r = 10, t = 36, b = 10)) })
  TAKE$m_cm <- function() { e <- ev(); sprintf("Pada threshold %s, model menemukan <b>%d</b> pasien stroke dan melewatkan <b>%d</b>, dengan %d alarm palsu. Menurunkan threshold menemukan lebih banyak kasus, tapi alarm palsu ikut bertambah.", fmt(thr(), 3), e$tp, e$fn, e$fp) }
  DATA$m_cm <- function() { e <- ev(); data.frame(model = mname(mk()), threshold = thr(), TN = e$tn, FN = e$fn, FP = e$fp, TP = e$tp, recall = e$re, precision = e$pr, f1 = e$f1, accuracy = e$acc) }

  output$m_roc <- renderPlotly({ T <- T(); p <- plot_ly()
    for (k in c("lr", "xgb")) { r <- rocd(te[[paste0("p_", k)]], te$y); on <- k == mk()
      p <- p |> add_lines(data = r, x = ~fpr, y = ~tpr, name = sprintf("%s (AUC %s)", mname(k), fmt(M$metrics[[k]]$auc, 3)), line = list(color = if (on) T$ink else T$neutral, width = if (on) 2.5 else 1.8),
                          hovertemplate = "FPR %{x:.2f}, TPR %{y:.2f}<extra></extra>") }
    p |> add_lines(x = c(0, 1), y = c(0, 1), name = "Tebakan acak", line = list(color = T$axis, dash = "dot", width = 1.5), hoverinfo = "skip") |>
      lay(T, legend = TRUE, x = list(title = "False positive rate"), y = list(title = "True positive rate (recall)"), margin = list(l = 56, r = 20, t = 10, b = 48)) |>
      layout(legend = list(x = .98, xanchor = "right", y = .04, yanchor = "bottom", orientation = "v", bgcolor = alpha(T$surface, .85))) })
  dci <- M$metrics$diff_ci; tie <- dci[1] <= 0 && dci[2] >= 0
  TAKE$m_roc <- function() sprintf("Kedua model jauh di atas garis acak (LR %s, XGBoost %s). Selang 95%% selisih AUC %s sampai %s %s",
                                   fmt(M$metrics$lr$auc, 3), fmt(M$metrics$xgb$auc, 3), fmt(dci[1], 3), fmt(dci[2], 3), if (tie) "mencakup nol, jadi <b>tidak ada model yang jelas lebih baik</b>." else "tidak mencakup nol, jadi satu model memang lebih baik.")
  DATA$m_roc <- function() data.frame(model = c("Logistic Regression", "XGBoost"), roc_auc = c(M$metrics$lr$auc, M$metrics$xgb$auc), ci_bawah = c(M$metrics$lr$auc_ci[1], M$metrics$xgb$auc_ci[1]),
                                      ci_atas = c(M$metrics$lr$auc_ci[2], M$metrics$xgb$auc_ci[2]), cv_auc = c(M$metrics$cv_lr, M$metrics$cv_xgb))

  output$m_pr <- renderPlotly({ T <- T(); r <- rocd(te[[paste0("p_", mk())]], te$y)[-1, ]; e <- ev()
    plot_ly() |> add_lines(data = r, x = ~tpr, y = ~prec, line = list(color = T$ink, width = 2), hovertemplate = "Recall %{x:.2f}, precision %{y:.2f}<extra></extra>") |>
      add_markers(x = e$re, y = e$pr, marker = list(color = T$stroke, size = 13, line = list(color = T$surface, width = 2)), hovertemplate = "Threshold aktif: recall %{x:.2f}, precision %{y:.2f}<extra></extra>") |>
      lay(T, x = list(title = "Recall"), y = list(title = "Precision", range = c(0, 1))) })
  TAKE$m_pr <- function() { e <- ev(); sprintf("Pada threshold aktif, recall %s dengan precision %s. Precision rendah wajar untuk kasus langka: dari setiap 100 tebakan “stroke”, sekitar %s yang benar.", pct(e$re), pct(e$pr), fmt(100 * e$pr)) }
  DATA$m_pr <- function() { r <- rocd(te[[paste0("p_", mk())]], te$y)[-1, ]; r[unique(round(seq(1, nrow(r), length.out = 15))), c("tpr", "prec")] }

  imp <- reactive({ v <- if (mk() == "xgb") head(M$xgb_imp, 10) else { v <- M$coef_std; head(v[order(-abs(v))], 10) }; data.frame(f = fname(names(v)), v = unname(v)) })
  output$m_fi <- renderPlotly({ T <- T(); a <- imp()[10:1, ]; a <- a[!is.na(a$v), ]; gx <- mk() == "xgb"
    plot_ly(a, y = ~factor(f, levels = f), x = ~v, type = "bar", orientation = "h", hovertemplate = if (gx) "%{y}: %{x:.1%}<extra></extra>" else "%{y}: %{x:.3f}<extra></extra>",
            marker = list(color = if (gx) ifelse(rank(-a$v) <= 3, T$stroke, T$neutral) else ifelse(a$v >= 0, T$stroke, T$neg))) |>
      lay(T, x = list(title = if (gx) "Porsi gain" else "Koefisien terstandar", tickformat = if (gx) ".0%" else NULL), y = list(title = ""), margin = list(l = 160, r = 20, t = 8, b = 48)) })
  TAKE$m_fi <- function() { a <- imp(); art <- intersect(head(a$f, 3), c("Anak-anak", "BMI kosong", "Pernah menikah"))
    paste0(sprintf("<b>%s</b> paling berpengaruh di %s, diikuti %s dan %s.", a$f[1], mname(mk()), a$f[2], a$f[3]),
           if (length(art)) sprintf(" Catatan: “%s” lebih mencerminkan pola data (usia, data kosong) daripada penyebab stroke.", paste(art, collapse = "” dan “")) else "") }
  DATA$m_fi <- function() imp()

  output$m_lift <- renderPlotly({ T <- T(); p <- te[[paste0("p_", mk())]]; y <- te$y[order(-p)]; g <- cumsum(y); P_ <- sum(y); n <- length(y); k <- 100
    plot_ly() |> add_lines(x = seq_len(n), y = g, name = "Model", line = list(color = T$ink, width = 2.2), hovertemplate = "%{x} pasien teratas: %{y} stroke<extra></extra>") |>
      add_lines(x = c(0, n), y = c(0, P_), name = "Acak", line = list(color = T$axis, dash = "dot"), hoverinfo = "skip") |>
      add_markers(x = k, y = g[k], marker = list(color = T$stroke, size = 11, line = list(color = T$surface, width = 2)), hoverinfo = "skip") |>
      lay(T, x = list(title = "Pasien teratas yang diperiksa"), y = list(title = "Kasus stroke ditemukan"),
          annotations = list(list(x = k, y = g[k], text = sprintf("%d dari %d", g[k], P_), showarrow = TRUE, arrowcolor = T$ink2, ax = 46, ay = -28, font = list(color = T$ink)))) })
  TAKE$m_lift <- function() { p <- te[[paste0("p_", mk())]]; y <- te$y[order(-p)]; g <- sum(y[1:100]); r <- 100 * mean(te$y)
    sprintf("Bila hanya 100 pasien berskor tertinggi yang diperiksa, <b>%d dari %d</b> kasus stroke sudah ditemukan, dibanding sekitar %s bila dipilih acak (%s lebih efektif).", g, sum(y), fmt(r), kali(g, r)) }
  DATA$m_lift <- function() { p <- te[[paste0("p_", mk())]]; y <- te$y[order(-p)]; k <- c(50, 100, 200, 300, 500, length(y)); data.frame(diperiksa = k, ditemukan = cumsum(y)[k], acak = round(k * mean(y), 1)) }

  output$m_dist <- renderPlotly({ T <- T(); p <- te[[paste0("p_", mk())]]; t <- thr(); xb <- list(start = 0, end = 1, size = .02)
    plot_ly() |> add_histogram(x = p[te$y == 0], name = "Tidak stroke", histnorm = "percent", xbins = xb, marker = list(color = alpha(T$clear, .55))) |>
      add_histogram(x = p[te$y == 1], name = "Stroke", histnorm = "percent", xbins = xb, marker = list(color = alpha(T$stroke, .7))) |>
      lay(T, legend = TRUE, barmode = "overlay", x = list(title = "Skor prediksi", range = c(0, .7)), y = list(title = "% pasien di kelompoknya"), margin = list(l = 56, r = 20, t = 30, b = 48),
          shapes = list(list(type = "line", x0 = t, x1 = t, yref = "paper", y0 = 0, y1 = 1, line = list(color = T$ink, dash = "dash", width = 1.5)))) })
  TAKE$m_dist <- function() { p <- te[[paste0("p_", mk())]]
    sprintf("Median skor pasien stroke %s, pasien tidak stroke %s. Skor stroke umumnya lebih tinggi, tapi kedua kelompok masih bertumpuk, sehingga threshold mana pun akan menghasilkan sebagian kesalahan.", fmt(median(p[te$y == 1]), 3), fmt(median(p[te$y == 0]), 3)) }
  DATA$m_dist <- function() { p <- te[[paste0("p_", mk())]]; q <- function(v) quantile(v, c(.1, .25, .5, .75, .9)); data.frame(kuantil = c("10%", "25%", "median", "75%", "90%"), stroke = q(p[te$y == 1]), tidak_stroke = q(p[te$y == 0]), row.names = NULL) }

  output$m_table <- renderUI({ rows <- lapply(c("lr", "xgb"), function(k) { m <- M$metrics[[k]]; e <- evalm(te[[paste0("p_", k)]], te$y, M$th[[k]])
      tags$tr(tags$td(mname(k)), tags$td(class = "n", fmt(M$th[[k]], 3)), tags$td(class = "n", pct(e$re)), tags$td(class = "n", pct(e$acc)), tags$td(class = "n", pct(e$pr)), tags$td(class = "n", fmt(e$f1, 3)),
              tags$td(class = "n", sprintf("%s (%s–%s)", fmt(m$auc, 3), fmt(m$auc_ci[1], 3), fmt(m$auc_ci[2], 3))), tags$td(class = "n", sprintf("%s (%s–%s)", fmt(m$ap, 3), fmt(m$ap_ci[1], 3), fmt(m$ap_ci[2], 3))),
              tags$td(class = "n", fmt(M$metrics[[paste0("cv_", k)]], 3))) })
    div(class = "scroll", tags$table(tags$thead(tags$tr(tags$th("Model"), tags$th(class = "n", "Threshold"), tags$th(class = "n", "Recall"), tags$th(class = "n", "Accuracy"), tags$th(class = "n", "Precision"), tags$th(class = "n", "F1"),
                                                        tags$th(class = "n", "ROC-AUC uji (95% CI)"), tags$th(class = "n", "PR-AUC uji (95% CI)"), tags$th(class = "n", "ROC-AUC CV"))), tags$tbody(rows))) })

  # ============================ SIMULATOR ==========================================
  PRESET <- list(tua = list(s_age = 72, s_glu = 205, s_h = 165, s_w = 79, s_ht = "Ya", s_hd = "Tidak", s_smk = "Pernah merokok"),
                 muda = list(s_age = 28, s_glu = 88, s_h = 172, s_w = 68, s_ht = "Tidak", s_hd = "Tidak", s_smk = "Tidak pernah"),
                 jantung = list(s_age = 63, s_glu = 230, s_h = 168, s_w = 93, s_ht = "Tidak", s_hd = "Ya", s_smk = "Perokok aktif"))
  observeEvent(input$preset, { pr <- PRESET[[input$preset$k]]; for (n in names(pr)) setctl(n, pr[[n]]) })
  bmi_calc <- reactive({ h <- as.numeric(input$s_h %||% 170) / 100; w <- as.numeric(input$s_w %||% 90); round(w / h^2, 1) })
  bmi_cat <- function(b) if (b < 18.5) "kurus" else if (b < 25) "normal" else if (b < 30) "berat berlebih" else "obesitas"
  output$s_bmi <- renderUI({ b <- bmi_calc(); HTML(sprintf("BMI dihitung otomatis: <b>%s</b> (%s). <span>BMI = berat (kg) ÷ tinggi (m)²</span>", fmt(b, 1), bmi_cat(b))) })
  prof <- reactive(list(age = as.numeric(input$s_age %||% 67), glucose = as.numeric(input$s_glu %||% 190), bmi = bmi_calc(), ht = as.integer(identical(input$s_ht %||% "Ya", "Ya")),
                        hd = as.integer(identical(input$s_hd, "Ya")), gender = if (identical(input$s_gender, "Perempuan")) "Female" else "Male",
                        married = if (identical(input$s_mar, "Tidak")) "No" else "Yes", work = levels(D$work)[match(input$s_work %||% "Swasta", WK)],
                        residence = if (identical(input$s_urb, "Desa")) "Rural" else "Urban", smoking = levels(D$smoking)[match(input$s_smk %||% "Pernah merokok", SM)]))
  nd <- function(f) data.frame(age = f$age, ht = f$ht, hd = f$hd, glucose = f$glucose, bmi = f$bmi, bmi_missing = 0L, gender = factor(f$gender, levels(D$gender)), married = factor(f$married, levels(D$married)),
                               work = factor(f$work, levels(D$work)), residence = factor(f$residence, levels(D$residence)), smoking = factor(f$smoking, levels(D$smoking)))
  lrp <- function(f) as.numeric(predict(M$lr, nd(f), type = "response"))
  sp <- reactive(lrp(prof()))
  catg <- reactive({ p <- sp(); if (p >= 3 * BR) "Tinggi" else if (p >= BR) "Sedang" else "Rendah" })
  observe({ p <- sp(); session$sendCustomMessage("risk", list(p = p, br = BR, max = max(.3, min(1, ceiling(p * 10) / 10 + .1)), cat = catg())) })
  output$s_cat <- renderUI(HTML(sprintf('<span class="pill %s">%s</span> %s stroke rate seluruh data (%s)', tolower(catg()), catg(), kali(sp(), BR), pct(BR))))
  contrib <- reactive({ X <- model.matrix(delete.response(terms(M$lr)), nd(prof()), xlev = M$lr$xlevels)[1, -1]; mu <- colMeans(model.matrix(M$lr)[, -1]); b <- coef(M$lr)[-1]
    v <- b * (X[names(b)] - mu[names(b)]); v <- v[!is.na(v)]; sort(v[v > 0], decreasing = TRUE) })
  output$s_fac <- renderUI({ v <- head(contrib(), 4); if (!length(v)) return(p(class = "pnote", "Tidak ada faktor yang menaikkan skor di atas pasien rata-rata."))
    mx <- max(v); tags$ul(class = "bars", lapply(names(v), function(n) tags$li(tags$span(fname(n)), div(class = "bar", tags$i(style = sprintf("width:%.0f%%", 100 * v[[n]] / mx))), tags$b(paste0("+", fmt(v[[n]], 2)))))) })
  wi <- reactive({ f <- prof(); sc <- list()
    if (f$glucose >= 100) sc[["Glukosa normal (95 mg/dL)"]] <- list(glucose = 95)
    if (f$ht == 1) sc[["Tanpa hipertensi"]] <- list(ht = 0L)
    if (f$smoking == "smokes") sc[["Berhenti merokok"]] <- list(smoking = "formerly smoked")
    if (f$bmi > 25) sc[["BMI normal (24)"]] <- list(bmi = 24)
    if (length(sc) > 1) sc[["Semua skenario di atas"]] <- do.call(c, unname(sc))
    data.frame(l = c("Kondisi saat ini", names(sc)), p = c(sp(), vapply(sc, function(s) lrp(modifyList(f, s)), 0))) })
  output$s_wi <- renderPlotly({ T <- T(); a <- wi()[nrow(wi()):1, ]; rl <- ref_line(T, 100 * BR, "rata-rata", axis = "x")
    plot_ly(a, y = ~factor(l, levels = l), x = ~p * 100, type = "bar", orientation = "h", marker = list(color = ifelse(a$l == "Kondisi saat ini", T$stroke, T$neutral)),
            text = pct(a$p), textposition = "outside", textfont = list(color = T$ink), cliponaxis = FALSE, hovertemplate = "%{y}: %{x:.1f}%<extra></extra>") |>
      lay(T, x = list(title = "Skor prediksi (%)", range = c(0, max(10, max(a$p) * 125))), y = list(title = ""), bargap = .4, margin = list(l = 180, r = 40, t = 18, b = 48),
          shapes = rl$shapes, annotations = rl$annotations) })
  TAKE$s_wi <- function() { a <- wi(); if (nrow(a) == 1) return("Glukosa, tekanan darah, rokok, dan BMI profil ini sudah di kisaran normal, jadi tidak ada skenario yang dibandingkan.")
    b <- a[-1, ][which.min(a$p[-1]), ]
    sprintf("Skor model turun paling jauh pada skenario <b>%s</b> (%s menjadi %s). Ini simulasi dari pola data, bukan bukti bahwa mengubah faktor itu pasti menurunkan risiko.", tolower(b$l), pct(a$p[1]), pct(b$p)) }
  DATA$s_wi <- function() wi()
  sim <- reactive({ f <- prof(); g <- findInterval(f$glucose, c(100, 126))
    s <- D[abs(D$age - f$age) <= 5 & D$ht == f$ht & D$hd == f$hd & findInterval(D$glucose, c(100, 126)) == g, ]; c1 <- "usia ±5 tahun, status hipertensi dan penyakit jantung sama, kategori glukosa sama"
    if (nrow(s) < 30) { s <- D[abs(D$age - f$age) <= 5 & D$ht == f$ht & D$hd == f$hd, ]; c1 <- "usia ±5 tahun, status hipertensi dan penyakit jantung sama" }
    list(d = s, c = c1) })
  output$s_sim <- renderUI({ s <- sim(); d <- s$d; r <- rate(d); k <- sum(d$stroke)
    tagList(div(class = "simbig", tags$span(class = "hn", `data-count` = k, fmt(k)), tags$small(paste(" dari", fmt(nrow(d))))),
            p(class = "sub", sprintf("pasien serupa mengalami stroke (%s, %s rata-rata seluruh data)", pct(r), kali(r, BR))),
            div(class = "mini", role = "img", `aria-label` = sprintf("Sekitar %s dari 100 pasien serupa mengalami stroke", fmt(100 * r)),
                lapply(1:100, function(i) tags$i(class = if (is.finite(r) && i <= round(100 * r)) "on"))),
            p(class = "pnote", paste0("Profil serupa: ", s$c, ".", if (k < 10) " Jumlah kasusnya sedikit, jadi baca angka ini dengan hati-hati." else ""))) })

  # ============================ KUALITAS DATA =====================================
  qd <- reactive({ d <- fd(); list(d = d, bm = d[d$bmi_missing == 1, ], bo = d[d$bmi_missing == 0, ],
                                    og = sum(d$glucose < IQR_G[1] | d$glucose > IQR_G[2]), ob = sum(d$bmi_raw < IQR_B[1] | d$bmi_raw > IQR_B[2], na.rm = TRUE),
                                    rc = if (sum(d$stroke)) (nrow(d) - sum(d$stroke)) / sum(d$stroke) else NA) })
  output$q_kpis <- renderUI({ q <- qd(); d <- q$d
    tagList(kpi(nrow(q$bm), "Nilai BMI kosong", sprintf("%s dari pasien terpilih; kolom lain lengkap", pct(nrow(q$bm) / max(1, nrow(d))))),
            kpi(sum(duplicated(d[, c("gender", "age", "ht", "hd", "married", "work", "residence", "glucose", "bmi_raw", "smoking", "stroke")])), "Baris duplikat", "dicek di semua kolom kecuali id"),
            kpi(q$og, "Outlier glukosa", "di luar 1,5 × IQR; tetap dipakai"), kpi(q$ob, "Outlier BMI", "di luar 1,5 × IQR; tetap dipakai"),
            kpi(0, "Rasio kelas", "tidak stroke : stroke", txt = if (is.na(q$rc)) "–" else paste0("1 : ", fmt(q$rc, 1)))) })
  output$q_imp <- renderPlotly({ T <- T(); im <- P$imp_rmse[order(-P$imp_rmse$rmse), ]
    plot_ly(im, y = ~factor(method, levels = method), x = ~rmse, type = "bar", orientation = "h", marker = list(color = ifelse(im$rmse == min(im$rmse), T$ink, T$neutral)),
            text = fmt(im$rmse, 2), textposition = "outside", textfont = list(color = T$ink), cliponaxis = FALSE, hovertemplate = "%{y}: RMSE %{x:.2f}<extra></extra>") |>
      lay(T, x = list(range = c(6, 8.3), title = "RMSE (satuan BMI)"), y = list(title = ""), margin = list(l = 170, r = 36, t = 8, b = 48)) })
  TAKE$q_imp <- function() "missForest punya RMSE terkecil (6,76), sekitar 14% lebih akurat daripada median (7,88), jadi dipilih untuk mengisi BMI kosong."
  DATA$q_imp <- function() P$imp_rmse
  output$q_bmiss <- renderPlotly({ T <- T(); q <- qd(); a <- data.frame(l = c("BMI tercatat", "BMI kosong"), n = c(nrow(q$bo), nrow(q$bm)), k = c(sum(q$bo$stroke), sum(q$bm$stroke)))
    a$r <- a$k / pmax(a$n, 1); ci <- rbind(wilson(a$k[1], a$n[1]), wilson(a$k[2], a$n[2])); a$lo <- ci[, 1]; a$hi <- ci[, 2]; rl <- ref_line(T, 100 * BR, paste("rata-rata", pct(BR)))
    plot_ly(a, x = ~l, y = ~r * 100, type = "bar", marker = list(color = c(T$neutral, T$amber)), error_y = ci_err(a, T),
            customdata = sprintf("%s dari %s pasien", fmt(a$k), fmt(a$n)), hovertemplate = "%{x}: <b>%{y:.1f}%</b><br>%{customdata}<extra></extra>") |>
      lay(T, x = list(title = ""), y = list(title = "Stroke rate (%)", rangemode = "tozero"), bargap = .5, shapes = rl$shapes,
          annotations = c(rl$annotations, lapply(1:2, function(i) list(x = a$l[i], y = 100 * a$hi[i], yanchor = "bottom", showarrow = FALSE, text = pct(a$r[i]), font = list(color = T$ink, size = 13))))) })
  TAKE$q_bmiss <- function() { q <- qd(); sprintf("Pasien tanpa data BMI punya stroke rate <b>%s</b>, %s pasien dengan BMI tercatat (%s). Kekosongannya tidak acak, jadi kolom penanda bmi_missing ikut dipakai model.", pct(rate(q$bm)), cmp(rate(q$bm), rate(q$bo)), pct(rate(q$bo))) }
  DATA$q_bmiss <- function() { q <- qd(); data.frame(kelompok = c("BMI tercatat", "BMI kosong"), n = c(nrow(q$bo), nrow(q$bm)), stroke = c(sum(q$bo$stroke), sum(q$bm$stroke)), rate = c(rate(q$bo), rate(q$bm))) }
  output$q_bimp <- renderPlotly({ T <- T(); q <- qd(); xb <- list(start = 10, end = 70, size = 2)
    plot_ly() |> add_histogram(x = q$bo$bmi_raw, name = "Data asli", xbins = xb, marker = list(color = T$soft)) |>
      add_histogram(x = q$d$bmi, name = "Sesudah imputasi", xbins = xb, marker = list(color = "rgba(0,0,0,0)", line = list(color = T$ink, width = 1.5))) |>
      add_histogram(x = q$bm$bmi, name = "Nilai isian saja", xbins = xb, marker = list(color = T$amber)) |>
      lay(T, legend = TRUE, barmode = "overlay", x = list(title = "BMI", range = c(10, 62)), y = list(title = "Jumlah pasien"), margin = list(l = 56, r = 20, t = 30, b = 48)) })
  TAKE$q_bimp <- function() { q <- qd(); sprintf("Median BMI %s pada data asli dan %s sesudah imputasi, jadi bentuk sebarannya terjaga. Nilai isian rata-rata %s.", fmt(median(q$bo$bmi_raw), 1), fmt(median(q$d$bmi), 1), fmt(mean(q$bm$bmi), 1)) }
  DATA$q_bimp <- function() { q <- qd(); data.frame(versi = c("asli", "sesudah imputasi", "isian saja"), n = c(nrow(q$bo), nrow(q$d), nrow(q$bm)), median = c(median(q$bo$bmi_raw), median(q$d$bmi), median(q$bm$bmi)), mean = c(mean(q$bo$bmi_raw), mean(q$d$bmi), mean(q$bm$bmi))) }
  output$q_box <- renderPlotly({ T <- T(); q <- qd()
    subplot(plot_ly(y = q$d$glucose, type = "box", name = "Glukosa (mg/dL)", marker = list(color = T$ink2, size = 3), line = list(color = T$ink, width = 1.3), fillcolor = T$soft),
            plot_ly(y = q$bo$bmi_raw, type = "box", name = "BMI", marker = list(color = T$ink2, size = 3), line = list(color = T$ink, width = 1.3), fillcolor = T$soft), nrows = 1, margin = .08) |> lay(T) })
  TAKE$q_box <- function() { q <- qd(); sprintf("Glukosa punya ekor panjang ke kanan: %d nilai di atas %s mg/dL ditandai outlier, tapi masih masuk akal secara medis (penderita diabetes) sehingga tidak dihapus. BMI lebih simetris dengan median %s.", q$og, fmt(IQR_G[2]), fmt(median(q$bo$bmi_raw), 1)) }
  DATA$q_box <- function() { q <- qd(); data.frame(variabel = c("glukosa", "BMI"), q1 = c(quantile(q$d$glucose, .25), quantile(q$bo$bmi_raw, .25)), median = c(median(q$d$glucose), median(q$bo$bmi_raw)), q3 = c(quantile(q$d$glucose, .75), quantile(q$bo$bmi_raw, .75)), outlier = c(q$og, q$ob)) }
  output$q_table <- renderUI({ d <- head(qd()$d, 12)
    div(class = "scroll", tags$table(tags$thead(tags$tr(lapply(c("Gender", "Usia", "Hipertensi", "Jantung", "Pekerjaan", "Glukosa", "BMI", "Merokok", "Stroke"), tags$th))),
      tags$tbody(lapply(seq_len(nrow(d)), function(i) { r <- d[i, ]; tags$tr(tags$td(r$jk), tags$td(class = "n", fmt(r$age)), tags$td(if (r$ht) "Ya" else "Tidak"), tags$td(if (r$hd) "Ya" else "Tidak"), tags$td(as.character(r$wk)),
        tags$td(class = "n", fmt(r$glucose, 1)), tags$td(class = "n", if (r$bmi_missing) tags$span(class = "imp", fmt(r$bmi, 1), "*") else fmt(r$bmi, 1)), tags$td(as.character(r$sm)),
        tags$td(if (r$stroke) tags$span(class = "yes", "Ya") else "Tidak")) }))),
      p(class = "pnote", "* nilai hasil imputasi")) })
  output$q_dl <- downloadHandler(filename = function() "stroke_data_terfilter.csv",
    content = function(f) write.csv(fd()[, c("id", "gender", "age", "ht", "hd", "married", "work", "residence", "glucose", "bmi", "bmi_missing", "smoking", "stroke")], f, row.names = FALSE))

  # ---------------- kesimpulan di bawah tiap grafik ----------------
  for (id in names(TAKE)) local({ i <- id
    output[[paste0(i, "_tk")]] <- renderUI(HTML(paste0("<p>", tryCatch(TAKE[[i]](), error = function(e) "Tidak ada data untuk filter ini."), "</p>")))
  })

  # ============================ TANYA AI ===========================================
  strip <- function(x) gsub("<[^>]+>", "", x)
  ctx_text <- function(id) {
    d <- fd(); f <- fdesc()
    filt <- sprintf("FILTER AKTIF: %s. Pasien terpilih %s dari %s, %d kasus stroke, stroke rate %s.\n",
                    if (length(f)) paste(f, collapse = "; ") else "tidak ada (seluruh data)", fmt(nrow(d)), fmt(nrow(D)), sum(d$stroke), pct(rate(d), 2))
    body <- if (identical(id, "umum")) {
      paste0("KONTEKS: pengguna bertanya tentang dashboard secara umum.\nRingkasan pada filter aktif:\n",
             "- Per kelompok usia:\n", df_text(ra()), "\n- Per kondisi klinis:\n", df_text(DATA$c_cond()), "\n- Per jumlah faktor risiko:\n", df_text(rs()))
    } else if (identical(id, "sim")) {
      f <- prof(); v <- head(contrib(), 4); s <- sim()
      paste0("KONTEKS: hasil Simulator risiko (model Logistic Regression, tidak dipengaruhi filter).\n",
             sprintf("Profil: usia %s, glukosa %s mg/dL, BMI %s, hipertensi %s, penyakit jantung %s, %s, %s menikah, pekerjaan %s, tinggal di %s, merokok: %s.\n",
                     f$age, f$glucose, f$bmi, if (f$ht) "ya" else "tidak", if (f$hd) "ya" else "tidak", input$s_gender %||% "Laki-laki", if (f$married == "Yes") "pernah" else "belum",
                     input$s_work %||% "Swasta", input$s_urb %||% "Kota", input$s_smk %||% "Pernah merokok"),
             sprintf("Perkiraan skor: %s, kategori %s, %s stroke rate seluruh data (%s).\n", pct(sp(), 2), catg(), kali(sp(), BR), pct(BR, 2)),
             "Faktor yang paling menaikkan skor (kontribusi logit vs pasien rata-rata): ", if (length(v)) paste(fname(names(v)), fmt(v, 2), collapse = "; ") else "tidak ada", ".\n",
             "Skenario bagaimana kalau:\n", df_text(wi()), "\n",
             sprintf("Pasien serupa di data (%s): %d dari %s mengalami stroke (%s).\n", s$c, sum(s$d$stroke), fmt(nrow(s$d)), pct(rate(s$d))))
    } else {
      m <- CARDS[[id]]
      paste0("KONTEKS: grafik yang sedang dilihat pengguna.\nJudul: ", m$title, "\nKeterangan: ", m$sub, "\nCara membaca: ", m$how,
             "\nKesimpulan otomatis yang tampil di bawah grafik: ", strip(tryCatch(TAKE[[id]](), error = function(e) "-")),
             "\nData di balik grafik (r = stroke rate sebagai proporsi, lo/hi = batas CI 95%, n = jumlah pasien, k = kasus):\n", tryCatch(df_text(DATA[[id]]()), error = function(e) "-"),
             if (startsWith(id, "m_")) sprintf("\nModel aktif: %s, threshold %s.", mname(mk()), fmt(thr(), 3)) else "")
    }
    paste0(FACTS, "\n", if (!startsWith(id, "m_") && !identical(id, "sim")) filt else "", body)
  }
  ctx_title <- function(id) if (identical(id, "umum")) "seluruh dashboard" else if (identical(id, "sim")) "hasil simulator" else CARDS[[id]]$title
  ai <- reactiveValues(id = "umum", msgs = list())
  observeEvent(input$ai_open, {
    id <- input$ai_open$id; if (is.null(id) || !(id %in% c("umum", "sim", names(CARDS)))) id <- "umum"
    ai$id <- id; ai$msgs <- list()
    session$sendCustomMessage("ai_ctx", list(title = ctx_title(id), sugg = as.list(sugg_for(id)), ready = ai_ready()))
  })
  observeEvent(input$ai_send, {
    q <- trimws(substr(input$ai_send$text %||% "", 1, 1500)); n <- input$ai_send$n; if (!nzchar(q)) return()
    session$sendCustomMessage("ai_start", list(n = n))
    if (!ai_ready()) {
      id <- ai$id
      tk <- if (id %in% names(TAKE)) strip(TAKE[[id]]()) else if (identical(id, "sim")) sprintf("Perkiraan model %s (%s), %s stroke rate seluruh data.", pct(sp()), catg(), kali(sp(), BR)) else
        sprintf("Pada filter aktif ada %s pasien dengan stroke rate %s. Faktor yang paling menonjol: usia, penyakit jantung, hipertensi, dan glukosa tinggi.", fmt(nrow(fd())), pct(rate(fd())))
      how <- if (id %in% names(CARDS)) paste0("\n\n**Cara membaca:** ", CARDS[[id]]$how) else ""
      txt <- paste0("Fitur AI belum aktif karena kunci API belum diatur (lihat README, bagian *Mengaktifkan Tanya AI*). Sementara itu, ini penjelasan otomatis dari dashboard:\n\n", tk, how)
      session$sendCustomMessage("ai_done", list(n = n, html = md_html(txt), offline = TRUE)); return()
    }
    msgs <- c(ai$msgs, list(list(role = "user", content = q)))
    sys <- paste0(AI_SYSTEM, "\n\n", ctx_text(ai$id))
    res <- tryCatch(ai_stream(sys, msgs, function(t) session$sendCustomMessage("ai_delta", list(n = n, t = t))), error = function(e) e)
    if (inherits(res, "error")) { session$sendCustomMessage("ai_done", list(n = n, html = md_html(conditionMessage(res)), error = TRUE)); return() }
    txt <- res$text
    if (identical(res$stop_reason, "refusal") && !nzchar(txt)) txt <- "Maaf, pertanyaan ini tidak bisa dijawab. Coba tanyakan dengan cara lain atau seputar grafik di dashboard."
    if (identical(res$stop_reason, "max_tokens")) txt <- paste0(txt, "\n\n*(Jawaban terpotong karena terlalu panjang.)*")
    ai$msgs <- c(msgs, list(list(role = "assistant", content = txt)))
    session$sendCustomMessage("ai_done", list(n = n, html = md_html(txt)))
  })
}

shinyApp(ui, server)
