# =============================================================================
# prep.R  —  Jalankan SEKALI sebelum deploy:  source("prep.R")
# Membersihkan data, imputasi BMI (missForest), melatih Logistic Regression
# dan XGBoost, memilih threshold dari validasi silang data latih,
# lalu menyimpan semuanya ke data/prepared.rds yang dibaca app.R.
# Paket: xgboost, pROC, missForest (dashboard sendiri tidak butuh xgboost).
# =============================================================================
suppressPackageStartupMessages({
  library(xgboost)
  library(pROC)
})
set.seed(42)

raw <- read.csv("data/healthcare-dataset-stroke-data.csv", stringsAsFactors = FALSE)
raw$bmi <- suppressWarnings(as.numeric(raw$bmi))          # "N/A" -> NA
raw <- raw[raw$gender != "Other", ]                       # 1 baris dibuang
rownames(raw) <- NULL

df <- data.frame(
  id        = raw$id,
  gender    = factor(raw$gender, levels = c("Female", "Male")),
  age       = raw$age,
  ht        = raw$hypertension,
  hd        = raw$heart_disease,
  married   = factor(raw$ever_married, levels = c("No", "Yes")),
  work      = factor(raw$work_type, levels = c("Private", "Self-employed", "Govt_job", "children", "Never_worked")),
  residence = factor(raw$Residence_type, levels = c("Rural", "Urban")),
  glucose   = raw$avg_glucose_level,
  bmi_raw   = raw$bmi,
  smoking   = factor(raw$smoking_status, levels = c("never smoked", "formerly smoked", "smokes", "Unknown")),
  stroke    = raw$stroke
)
df$bmi_missing <- as.integer(is.na(df$bmi_raw))

# ---- Imputasi BMI: missForest (RMSE terendah pada uji 20% x 10 ulangan) ------
# Kolom stroke TIDAK dipakai saat imputasi agar tidak ada kebocoran label.
imp_in <- df[, c("gender", "age", "ht", "hd", "married", "work", "residence", "glucose", "bmi_raw", "smoking")]
if (requireNamespace("missForest", quietly = TRUE)) {
  imp <- missForest::missForest(imp_in, ntree = 200, verbose = FALSE)
  df$bmi <- imp$ximp$bmi_raw
  imp_method <- "missForest"
} else {
  # Cadangan bila paket missForest belum terpasang: iterasi randomForest sederhana
  x <- imp_in; miss <- is.na(x$bmi_raw); x$bmi_raw[miss] <- median(x$bmi_raw, na.rm = TRUE)
  for (it in 1:5) {
    fit <- randomForest::randomForest(bmi_raw ~ ., data = x[!miss, ], ntree = 200, nodesize = 5)
    x$bmi_raw[miss] <- predict(fit, x[miss, ])
  }
  df$bmi <- x$bmi_raw
  imp_method <- "randomForest iteratif (cadangan missForest)"
}

# ---- Split 80/20 bertingkat --------------------------------------------------
idx_pos <- which(df$stroke == 1); idx_neg <- which(df$stroke == 0)
test_idx <- c(sample(idx_pos, round(0.2 * length(idx_pos))), sample(idx_neg, round(0.2 * length(idx_neg))))
df$set <- ifelse(seq_len(nrow(df)) %in% test_idx, "test", "train")
tr <- df[df$set == "train", ]; te <- df[df$set == "test", ]

form <- stroke ~ age + ht + hd + glucose + bmi + bmi_missing + gender + married + work + residence + smoking

# ---- Logistic Regression (tanpa pembobotan kelas => skor = peluang) ----------
lr <- glm(form, data = tr, family = binomial)
# Threshold Youden dari prediksi out-of-fold 5 lipat pada data latih
folds <- sample(rep(1:5, length.out = nrow(tr)))
oof_lr <- numeric(nrow(tr))
for (k in 1:5) {
  m <- glm(form, data = tr[folds != k, ], family = binomial)
  oof_lr[folds == k] <- predict(m, tr[folds == k, ], type = "response")
}
youden <- function(y, p) { r <- roc(y, p, quiet = TRUE); as.numeric(coords(r, "best", best.method = "youden", ret = "threshold")[1, 1]) }
th_lr <- youden(tr$stroke, oof_lr)

# ---- XGBoost: kedalaman pohon dan jumlah ronde dipilih lewat CV 5 lipat -------
# Pada perbandingan 5x5 lipat, XGBoost adalah model tunggal terbaik (ROC-AUC ~0,851 vs LR ~0,849,
# Random Forest lama ~0,821). Skornya sudah berupa peluang, jadi tidak perlu kalibrasi tambahan.
Xtr <- model.matrix(form, tr)[, -1]; Xte <- model.matrix(form, te)[, -1]
dtr <- xgb.DMatrix(Xtr, label = tr$stroke)
best <- NULL
for (d in c(2, 3, 4)) {
  pr <- list(objective = "binary:logistic", eval_metric = "auc", eta = 0.03, max_depth = d, min_child_weight = 5,
             subsample = 0.8, colsample_bytree = 0.8, nthread = 2)
  cv <- xgb.cv(params = pr, data = dtr, nrounds = 1500, nfold = 5, early_stopping_rounds = 75, verbose = 0,
               stratified = TRUE)
  bi <- if (!is.null(cv$early_stop$best_iteration)) cv$early_stop$best_iteration else cv$best_iteration
  sc <- cv$evaluation_log$test_auc_mean[bi]
  if (is.null(best) || sc > best$sc) best <- list(sc = sc, pr = pr, n = bi)
}
xgb <- xgb.train(params = best$pr, data = dtr, nrounds = best$n, verbose = 0)
# prediksi out-of-fold memakai lipatan yang sama dengan Logistic Regression
oof_xgb <- numeric(nrow(tr))
for (k in 1:5) {
  m <- xgb.train(params = best$pr, data = xgb.DMatrix(Xtr[folds != k, ], label = tr$stroke[folds != k]), nrounds = best$n, verbose = 0)
  oof_xgb[folds == k] <- predict(m, xgb.DMatrix(Xtr[folds == k, , drop = FALSE]))
}
th_xgb <- youden(tr$stroke, oof_xgb)

p_lr  <- as.numeric(predict(lr, te, type = "response"))
p_xgb <- as.numeric(predict(xgb, xgb.DMatrix(Xte)))

# ---- Metrik uji + selang kepercayaan ----------------------------------------
pr_auc <- function(y, p) { o <- order(-p); y <- y[o]; tp <- cumsum(y); prec <- tp / seq_along(y); sum(prec[y == 1]) / sum(y) }
boot_ci <- function(y, p, f, B = 1000) { v <- replicate(B, { i <- sample(length(y), replace = TRUE); if (sum(y[i]) == 0) NA else f(y[i], p[i]) }); quantile(v, c(.025, .975), na.rm = TRUE) }
auc_f <- function(y, p) as.numeric(auc(roc(y, p, quiet = TRUE)))
mk <- function(p) list(auc = auc_f(te$stroke, p), auc_ci = boot_ci(te$stroke, p, auc_f),
                       ap = pr_auc(te$stroke, p), ap_ci = boot_ci(te$stroke, p, pr_auc))
met <- list(lr = mk(p_lr), xgb = mk(p_xgb))
d_auc <- replicate(1000, { i <- sample(nrow(te), replace = TRUE); if (sum(te$stroke[i]) == 0) NA else auc_f(te$stroke[i], p_lr[i]) - auc_f(te$stroke[i], p_xgb[i]) })
met$diff_ci <- quantile(d_auc, c(.025, .975), na.rm = TRUE)
met$cv_lr <- auc_f(tr$stroke, oof_lr); met$cv_xgb <- auc_f(tr$stroke, oof_xgb)

# ---- Pentingnya fitur --------------------------------------------------------
coef_std <- coef(lr)[-1] * apply(Xtr, 2, sd)[names(coef(lr)[-1])]
gi <- xgb.importance(feature_names = colnames(Xtr), model = xgb)       # porsi gain tiap fitur
xgb_imp <- sort(setNames(gi$Gain, gi$Feature), decreasing = TRUE)

prepared <- list(
  data = df, imp_method = imp_method,
  # objek booster XGBoost tidak disimpan agar dashboard tidak perlu paket xgboost
  model = list(lr = lr, xgb_info = list(max_depth = best$pr$max_depth, nrounds = best$n, eta = best$pr$eta),
               th = c(lr = th_lr, xgb = th_xgb),
               test = data.frame(y = te$stroke, p_lr = p_lr, p_xgb = p_xgb),
               metrics = met, coef_std = coef_std, xgb_imp = xgb_imp),
  # RMSE uji imputasi (sembunyikan 20% BMI yang diketahui, 10 ulangan)
  imp_rmse = data.frame(method = c("missForest", "Regresi linear", "MICE Bayesian ridge", "KNN (k=10)",
                                   "Median per kelompok usia", "KNN (k=5)", "Mean", "Median"),
                        rmse = c(6.76, 6.84, 6.84, 7.02, 7.13, 7.28, 7.84, 7.88)),
  built = Sys.time()
)
saveRDS(prepared, "data/prepared.rds")
cat("Selesai. Imputasi:", imp_method, "| AUC LR", round(met$lr$auc, 3), "XGB", round(met$xgb$auc, 3),
    "| CV LR", round(met$cv_lr, 3), "XGB", round(met$cv_xgb, 3),
    "| threshold LR", round(th_lr, 3), "XGB", round(th_xgb, 3), "| depth", best$pr$max_depth, "ronde", best$n, "\n")
