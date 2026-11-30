# PENGUKURAN WAKTU KOMPUTASI GLM GAMMA - FULL (MIM)
# HANYA GLOBAL, RJ, RI
# TANPA INVERSE GAUSSIAN / NO MISSING / TUNING

# 1. VALIDASI DATA
if (!exists("hasil_split")) {
  stop("Objek hasil_split belum tersedia.")
}

skenario_pilihan <- c(
  "Global_Full",
  "RJ_Full",
  "RI_Full"
)

if (!all(skenario_pilihan %in% names(hasil_split))) {
  stop("Ada skenario Full yang tidak tersedia dalam hasil_split.")
}

# 2. FORMULA PERSIS SEPERTI SCRIPT ASLI
formula_waktu <- ClaimSeverity ~
  umur + Kelamin + PISA + TKP +
  NamaKPmPPK + ICD_Chapter + Tahun_num
variabel_kategorik_waktu <- c(
  "Kelamin", "PISA", "TKP",
  "NamaKPmPPK", "ICD_Chapter", "Tahun_num"
)

variabel_wajib <- c(
  "NoSJP", all.vars(formula_waktu)
)

# 3. FUNGSI PENYIAPAN FAKTOR
# Sama dengan mekanisme pada script asli
siapkan_faktor_waktu <- function(train, test) {

  for (var in variabel_kategorik_waktu) {
    train[[var]] <- droplevels(
      factor(as.character(train[[var]]))
    )
    test[[var]] <- factor(
      as.character(test[[var]]),
      levels = levels(train[[var]])
    )
  }
  list(train = train, test = test)
}

# 4. WADAH HASIL
hasil_waktu_glm <- list()

# 5. PENGUKURAN UNTUK TIGA SKENARIO
for (skenario in skenario_pilihan) {

  cat("\n========================================\n")
  cat("SKENARIO:", skenario, "\n")
  cat("MODEL: GLM GAMMA - LOG LINK\n")
  cat("========================================\n")
  split <- hasil_split[[skenario]]
  train <- split$training
  test  <- split$testing
  if (is.null(train) || is.null(test)) {
    stop("Training/testing tidak tersedia: ", skenario)
  }
  if (!all(variabel_wajib %in% names(train)) ||
      !all(variabel_wajib %in% names(test))) {
    stop("Kolom model tidak lengkap: ", skenario)
  }
  if (anyNA(train[, all.vars(formula_waktu), drop = FALSE]) ||
      anyNA(test[, all.vars(formula_waktu), drop = FALSE])) {
    stop("Terdapat NA pada variabel model: ", skenario)
  }
  if (any(!is.finite(train$ClaimSeverity) |
          train$ClaimSeverity <= 0) ||
      any(!is.finite(test$ClaimSeverity) |
          test$ClaimSeverity <= 0)) {
    stop("ClaimSeverity harus positif dan finite.")
  }
  # Persiapan data di luar pengukuran waktu
  data_siap <- siapkan_faktor_waktu(train, test)
  train <- data_siap$train
  test  <- data_siap$test
  n_train <- nrow(train)
  n_test  <- nrow(test)
  cat("N Training:", n_train, "\n")
  cat("N Testing :", n_test, "\n")
  # A. UKUR WAKTU FINAL TRAINING
  gc()
  waktu_training <- system.time({
    model_gamma <- glm(
      formula = formula_waktu,
      family = Gamma(link = "log"),
      data = train,
      na.action = na.fail,
      control = glm.control(
        maxit = 50,
        epsilon = 1e-8
      ),
      model = TRUE,
      x = TRUE,
      y = TRUE
    )
  })[["elapsed"]]
  if (!isTRUE(model_gamma$converged) ||
      anyNA(coef(model_gamma)) ||
      any(!is.finite(coef(model_gamma)))) {
    stop("Model GLM Gamma tidak valid: ", skenario)
  }
  cat(
    "Training:",
    round(waktu_training, 4),
    "detik\n"
  )
  # B. UKUR WAKTU PREDICTION
  gc()
  waktu_prediksi <- system.time({
    pred_test <- as.numeric(
      predict(
        model_gamma,
        newdata = test,
        type = "response"
      )
    )
  })[["elapsed"]]
  if (length(pred_test) != n_test ||
      any(!is.finite(pred_test) | pred_test <= 0)) {
    stop("Prediksi testing tidak lengkap/valid: ", skenario)
  }
  cat(
    "Prediction:",
    round(waktu_prediksi, 4),
    "detik\n"
  )
  # C. HITUNG METRIK UNTUK VERIFIKASI
  aktual <- test$ClaimSeverity
  mae <- mean(abs(aktual - pred_test))
  rmse <- sqrt(
    mean((aktual - pred_test)^2)
  )
  mape <- mean(
    abs((aktual - pred_test) / aktual)
  ) * 100
  waktu_total <- waktu_training + waktu_prediksi
  cat("MAE  :", round(mae, 2), "\n")
  cat("RMSE :", round(rmse, 2), "\n")
  cat("MAPE :", round(mape, 4), "%\n")
  cat(
    "TOTAL WAKTU:",
    round(waktu_total, 4),
    "detik\n"
  )
  # D. SIMPAN HASIL
  hasil_waktu_glm[[skenario]] <- data.frame(
    Model = "GLM Gamma",
    Skenario = skenario,
    Tipe_Data = "Full_MIM",
    N_Training = n_train,
    N_Testing = n_test,
    Iterasi_GLM = model_gamma$iter,
    Waktu_Training_Detik = waktu_training,
    Waktu_Prediksi_Detik = waktu_prediksi,
    Waktu_Total_Detik = waktu_total,
    MAE_Testing = mae,
    RMSE_Testing = rmse,
    MAPE_Testing = mape,
    stringsAsFactors = FALSE
  )
}

# 6. GABUNGKAN HASIL
TABEL_WAKTU_GLM_GAMMA <- do.call(
  rbind,
  hasil_waktu_glm
)

rownames(TABEL_WAKTU_GLM_GAMMA) <- NULL

print(
  TABEL_WAKTU_GLM_GAMMA,
  row.names = FALSE
)

View(TABEL_WAKTU_GLM_GAMMA)
