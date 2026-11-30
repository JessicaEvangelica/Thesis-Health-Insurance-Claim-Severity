# 4.5 GENERALIZED LINEAR MODEL

library(dplyr)
library(purrr)
library(tibble)
library(car)

# 1. Persiapan Dataset dan Formula Model
formula_glm <- ClaimSeverity ~ umur + Kelamin + PISA + TKP +
  NamaKPmPPK + ICD_Chapter + Tahun_num

variabel_kategorik <- c("Kelamin", "PISA", "TKP", "NamaKPmPPK",
                        "ICD_Chapter", "Tahun_num")
variabel_prediktor <- setdiff(all.vars(formula_glm), "ClaimSeverity")
kolom_wajib <- c("NoSJP", all.vars(formula_glm))

if (!exists("semua_dataset") || !exists("hasil_split")) {
  stop("Jalankan pembagian data dan winsorization terlebih dahulu.")
}
if (length(semua_dataset) != 6 ||
    !all(names(semua_dataset) %in% names(hasil_split))) {
  stop("hasil_split harus tersedia untuk keenam dataset.")
}

# 2. Penyesuaian Factor Levels Training dan Testing
siapkan_faktor <- function(train, test, skenario) {
  kategori_baru <- tibble(Skenario = character(), Variabel = character(),
                          Kategori = character())
  for (var in variabel_kategorik) {
    train[[var]] <- droplevels(factor(as.character(train[[var]])))
    nilai_test <- as.character(test[[var]])
    level_train <- levels(train[[var]])
    baru <- setdiff(unique(nilai_test), level_train)
    baru <- baru[!is.na(baru)]
    if (length(baru)) {
      kategori_baru <- bind_rows(kategori_baru,
                                 tibble(Skenario = skenario, Variabel = var, Kategori = baru))
    }
    test[[var]] <- factor(nilai_test, levels = level_train)
  }
  list(train = train, test = test, kategori_baru = kategori_baru)
}

# 3. Fungsi Estimasi dan Prediksi GLM
fit_glm <- function(train, family, start = NULL) {
  warning_fit <- character()
  error_fit <- NA_character_
  args <- list(
    formula = formula_glm, family = family, data = train,
    na.action = na.fail,
    control = glm.control(maxit = 50, epsilon = 1e-8),
    model = TRUE, x = TRUE, y = TRUE
  )
  if (!is.null(start)) args$start <- start
  model <- tryCatch(
    withCallingHandlers(
      do.call(glm, args),
      warning = function(w) {
        warning_fit <<- c(warning_fit, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      error_fit <<- conditionMessage(e)
      NULL
    }
  )
  list(model = model, error = error_fit, warning = unique(warning_fit))
}

fit_valid <- function(x) {
  !is.null(x$model) && isTRUE(x$model$converged) &&
    !anyNA(coef(x$model)) && all(is.finite(coef(x$model)))
}

prediksi_aman <- function(model, data) {
  pred <- rep(NA_real_, nrow(data))
  layak <- complete.cases(data[, variabel_prediktor, drop = FALSE])
  if (is.null(model) || !any(layak)) return(pred)
  hasil <- tryCatch(
    as.numeric(predict(model, newdata = data[layak, , drop = FALSE],
                       type = "response")),
    error = function(e) NULL
  )
  if (!is.null(hasil) && length(hasil) == sum(layak)) {
    pred[layak] <- hasil
  }
  pred
}

buat_prediksi <- function(data, pred, skenario, distribusi, set) {
  tibble(
    NoSJP = data$NoSJP, Aktual = data$ClaimSeverity, Prediksi = pred,
    Skenario = skenario, Distribusi = distribusi, Set = set
  )
}

simpan_model <- function(fit, train, test, skenario, distribusi, metode_awal) {
  pred_train <- prediksi_aman(fit$model, train)
  pred_test <- prediksi_aman(fit$model, test)
  list(
    model = fit$model,
    status_fit = if (fit_valid(fit)) "Konvergen" else "Gagal/tidak konvergen",
    metode_awal = metode_awal,
    error_fit = fit$error,
    warning_fit = fit$warning,
    status_train = if (all(is.finite(pred_train) & pred_train > 0)) "Lengkap" else "Parsial",
    status_test = if (all(is.finite(pred_test) & pred_test > 0)) "Lengkap" else "Parsial",
    error_pred_train = NA_character_,
    error_pred_test = NA_character_,
    pred_train = buat_prediksi(train, pred_train, skenario, distribusi, "Training"),
    pred_test = buat_prediksi(test, pred_test, skenario, distribusi, "Testing")
  )
}

buat_diagnostik_ig <- function(skenario, metode, fit = NULL, alasan = NA_character_) {
  dicoba <- !is.null(fit)
  tibble(
    Skenario = skenario,
    Metode = metode,
    Dicoba = dicoba,
    Konvergen = if (dicoba) fit_valid(fit) else NA,
    Iterasi = if (dicoba && !is.null(fit$model)) fit$model$iter else NA_integer_,
    Error = if (dicoba) fit$error else alasan,
    Warning = if (dicoba) paste(fit$warning, collapse = " || ") else NA_character_
  )
}

# 4. Estimasi GLM Gamma dan Inverse Gaussian
hasil_model <- list()
diagnostik_ig <- list()
kategori_testing_tidak_dikenal <- tibble(
  Skenario = character(), Variabel = character(), Kategori = character()
)

for (skenario in names(semua_dataset)) {
  train <- hasil_split[[skenario]]$training
  test <- hasil_split[[skenario]]$testing
  
  if (is.null(train) || is.null(test)) {
    stop("Training/testing tidak tersedia: ", skenario)
  }
  if (!all(kolom_wajib %in% names(train)) ||
      !all(kolom_wajib %in% names(test))) {
    stop("Kolom model tidak lengkap: ", skenario)
  }
  if (anyNA(train[, all.vars(formula_glm), drop = FALSE]) ||
      anyNA(test[, all.vars(formula_glm), drop = FALSE])) {
    stop("Ada NA pada variabel model sebelum fitting: ", skenario)
  }
  if (any(!is.finite(train$ClaimSeverity) | train$ClaimSeverity <= 0) ||
      any(!is.finite(test$ClaimSeverity) | test$ClaimSeverity <= 0)) {
    stop("ClaimSeverity harus positif dan finite: ", skenario)
  }
  
  id_data <- as.character(semua_dataset[[skenario]]$NoSJP)
  id_train <- as.character(train$NoSJP)
  id_test <- as.character(test$NoSJP)
  if (anyDuplicated(id_train) || anyDuplicated(id_test) ||
      length(intersect(id_train, id_test)) > 0 ||
      !setequal(id_data, c(id_train, id_test))) {
    stop("Split atau ID bermasalah: ", skenario)
  }
  
  data_fit <- siapkan_faktor(train, test, skenario)
  train <- data_fit$train
  test <- data_fit$test
  kategori_testing_tidak_dikenal <- bind_rows(
    kategori_testing_tidak_dikenal, data_fit$kategori_baru
  )
  
  # 4.1 GLM Gamma
  gamma_fit <- fit_glm(train, Gamma(link = "log"))
  gamma_ok <- fit_valid(gamma_fit)
  
  hasil_model[[paste(skenario, "Gamma", sep = "__")]] <-
    simpan_model(gamma_fit, train, test, skenario, "Gamma", "Standar")
  
  # 4.2 GLM Inverse Gaussian
  ig_standar <- fit_glm(train, inverse.gaussian(link = "log"))
  ig_standar_ok <- fit_valid(ig_standar)
  ig_gamma <- NULL
  alasan_fallback <- NA_character_
  
  if (ig_standar_ok) {
    ig_final <- ig_standar
    metode_ig <- "Standar"
  } else if (gamma_ok) {
    # Koefisien Gamma digunakan sebagai nilai awal estimasi ulang IG
    ig_gamma <- fit_glm(train, inverse.gaussian(link = "log"),
                        start = coef(gamma_fit$model))
    ig_final <- ig_gamma
    metode_ig <- "Koefisien Gamma (fallback)"
  } else {
    ig_final <- ig_standar
    metode_ig <- "Standar; fallback tidak tersedia karena Gamma gagal"
    alasan_fallback <- "Gamma tidak valid"
  }
  
  diagnostik_ig[[paste0(skenario, "_standar")]] <-
    buat_diagnostik_ig(skenario, "Standar", ig_standar)
  diagnostik_ig[[paste0(skenario, "_gamma")]] <-
    buat_diagnostik_ig(skenario, "Mulai dari koefisien Gamma",
                       ig_gamma, alasan_fallback)
  
  hasil_model[[paste(skenario, "Inverse_Gaussian", sep = "__")]] <-
    simpan_model(ig_final, train, test, skenario, "Inverse_Gaussian", metode_ig)
}

diagnostik_ig <- bind_rows(diagnostik_ig)

# 5. Evaluasi Model pada Data Training dan Testing
hitung_metrik <- function(data, valid = NULL) {
  if (is.null(valid)) {
    valid <- is.finite(data$Aktual) & data$Aktual > 0 &
      is.finite(data$Prediksi) & data$Prediksi > 0
  }
  n_valid <- sum(valid)
  n_total <- nrow(data)
  aktual <- data$Aktual[valid]
  pred <- data$Prediksi[valid]
  tibble(
    N_Total = n_total,
    N_Prediksi_Valid = n_valid,
    N_Tidak_Dievaluasi = n_total - n_valid,
    Cakupan_Prediksi = if (n_valid) round(100 * n_valid / n_total, 5) else 0,
    MAE = if (n_valid) mean(abs(aktual - pred)) else NA_real_,
    RMSE = if (n_valid) sqrt(mean((aktual - pred)^2)) else NA_real_,
    MAPE = if (n_valid) mean(abs((aktual - pred) / aktual)) * 100 else NA_real_,
    Status_Metrik = if (n_valid == 0) "Tidak ada prediksi valid"
    else if (n_valid == n_total) "Lengkap"
    else "Parsial: hanya prediksi valid"
  )
}

tabel_evaluasi_model <- imap_dfr(hasil_model, function(x, nama) {
  bind_rows(
    hitung_metrik(x$pred_train) %>% mutate(Model = nama, Set = "Training"),
    hitung_metrik(x$pred_test) %>% mutate(Model = nama, Set = "Testing")
  )
}) %>%
  select(Model, Set, N_Total, N_Prediksi_Valid, N_Tidak_Dievaluasi,
         Cakupan_Prediksi, MAE, RMSE, MAPE, Status_Metrik)

# 6. Ringkasan Estimasi, AIC, dan BIC
tabel_model <- imap_dfr(hasil_model, function(x, nama) {
  m <- x$model
  tibble(
    Model = nama,
    Status_Fit = x$status_fit,
    Metode_Awal = x$metode_awal,
    Iterasi = if (is.null(m)) NA_integer_ else m$iter,
    N_Training = if (is.null(m)) NA_integer_ else nobs(m),
    AIC = if (fit_valid(x)) AIC(m) else NA_real_,
    BIC = if (fit_valid(x)) BIC(m) else NA_real_,
    Error = x$error_fit,
    Warning = if (length(x$warning_fit)) paste(x$warning_fit, collapse = " || ")
    else NA_character_
  )
})

# 7. Koefisien dan P-Value
tabel_koefisien <- imap_dfr(hasil_model, function(x, nama) {
  if (!fit_valid(x)) {
    return(tibble(
      Model = nama, Term = NA_character_, Estimate = NA_real_,
      Std_Error = NA_real_, Statistik = NA_real_, P_Value = NA_real_
    ))
  }
  co <- coef(summary(x$model))
  tibble(
    Model = nama,
    Term = rownames(co),
    Estimate = co[, 1],
    Std_Error = co[, 2],
    Statistik = co[, 3],
    P_Value = co[, ncol(co)]
  )
})

# 8. Pemeriksaan Multikolinearitas
hitung_gvif <- function(model, nama_model) {
  if (is.null(model) || !fit_valid(list(model = model))) {
    return(tibble(
      Model = nama_model, Variabel = NA_character_, GVIF = NA_real_,
      Df = NA_real_, GVIF_Adjusted = NA_real_, Status = "Tidak tersedia"
    ))
  }
  hasil <- tryCatch(car::vif(model), error = function(e) e)
  if (inherits(hasil, "error")) {
    return(tibble(
      Model = nama_model, Variabel = NA_character_, GVIF = NA_real_,
      Df = NA_real_, GVIF_Adjusted = NA_real_, Status = conditionMessage(hasil)
    ))
  }
  if (is.matrix(hasil) || is.data.frame(hasil)) {
    hasil <- as.data.frame(hasil)
    variabel <- rownames(hasil)
    gvif <- hasil$GVIF
    df <- hasil$Df
  } else {
    variabel <- names(hasil)
    gvif <- as.numeric(hasil)
    df <- rep(1, length(gvif))
  }
  tibble(
    Model = nama_model,
    Variabel = variabel,
    GVIF = as.numeric(gvif),
    Df = as.numeric(df),
    GVIF_Adjusted = as.numeric(gvif)^(1 / (2 * as.numeric(df))),
    Status = "Berhasil"
  )
}

tabel_gvif <- imap_dfr(hasil_model, function(x, nama) {
  hitung_gvif(x$model, nama)
})

# 9. Perbandingan Strategi Global dan Terpisah
evaluasi_global_vs_gabungan <- function(tipe, distribusi) {
  nama_global <- paste0("Global_", tipe, "__", distribusi)
  nama_rj <- paste0("RJ_", tipe, "__", distribusi)
  nama_ri <- paste0("RI_", tipe, "__", distribusi)
  
  global <- hasil_model[[nama_global]]$pred_test %>%
    select(NoSJP, Aktual, Prediksi)
  gabungan <- bind_rows(
    hasil_model[[nama_rj]]$pred_test %>% select(NoSJP, Aktual, Prediksi),
    hasil_model[[nama_ri]]$pred_test %>% select(NoSJP, Aktual, Prediksi)
  )
  
  # Penyelarasan observasi berdasarkan NoSJP
  id_global <- as.character(global$NoSJP)
  id_gabungan <- as.character(gabungan$NoSJP)
  id_sama <- !anyDuplicated(id_global) && !anyDuplicated(id_gabungan) &&
    setequal(id_global, id_gabungan)
  if (!id_sama) stop("ID Global dan gabungan RJ+RI tidak cocok: ", tipe)
  
  gabungan <- gabungan[match(id_global, id_gabungan), , drop = FALSE]
  aktual_sama <- isTRUE(all.equal(global$Aktual, gabungan$Aktual,
                                  tolerance = 1e-8))
  if (!aktual_sama) stop("Nilai aktual Global dan gabungan RJ+RI tidak cocok: ", tipe)
  
  # Evaluasi menggunakan observasi yang valid pada kedua strategi
  valid_bersama <- is.finite(global$Aktual) & global$Aktual > 0 &
    is.finite(global$Prediksi) & global$Prediksi > 0 &
    is.finite(gabungan$Prediksi) & gabungan$Prediksi > 0
  
  buat_baris <- function(data, pendekatan) {
    hitung_metrik(data, valid = valid_bersama) %>%
      transmute(
        Tipe_Data = tipe,
        Distribusi = if (distribusi == "Inverse_Gaussian") "Inverse Gaussian" else "Gamma",
        Pendekatan = pendekatan,
        N_Total,
        N_Dievaluasi = N_Prediksi_Valid,
        N_Tidak_Dievaluasi,
        Cakupan_Prediksi = round(100 * N_Prediksi_Valid / N_Total, 5),
        MAE, RMSE, MAPE
      )
  }
  bind_rows(
    buat_baris(global, "Global"),
    buat_baris(gabungan, "Gabungan RJ + RI")
  )
}

tabel_perbandingan <- map_dfr(c("Gamma", "Inverse_Gaussian"), function(distribusi) {
  bind_rows(
    evaluasi_global_vs_gabungan("Full", distribusi),
    evaluasi_global_vs_gabungan("NoMissing", distribusi)
  )
})

# 10. Spesifikasi Prediktor dan Kategori Referensi
audit_kategori_glm <- imap_dfr(hasil_split, function(split, nama_dataset) {
  map_dfr(variabel_kategorik, function(var) {
    faktor <- factor(as.character(split$training[[var]]))
    tibble(
      Dataset = nama_dataset,
      Variabel = var,
      Jumlah_Kategori = nlevels(faktor),
      Kategori_Referensi = levels(faktor)[1],
      Daftar_Kategori = paste(levels(faktor), collapse = " | ")
    )
  })
})

# 11. Frekuensi Kategori Model GLM Gamma MIM
model_gamma_mim <- list(
  Global_MIM = hasil_model[["Global_Full__Gamma"]]$model,
  RJ_MIM = hasil_model[["RJ_Full__Gamma"]]$model,
  RI_MIM = hasil_model[["RI_Full__Gamma"]]$model
)

frekuensi_kategori_glm <- imap_dfr(model_gamma_mim, function(model, nama) {
  data_train <- model.frame(model)
  map_dfr(variabel_kategorik, function(var) {
    frek <- table(data_train[[var]])
    tibble(
      Model = nama,
      Variabel = var,
      Kategori = names(frek),
      N = as.integer(frek),
      Persen = round(100 * as.integer(frek) / nrow(data_train), 2)
    )
  })
})

# 12. Ringkasan Hasil Pemodelan
print(tabel_model, n = Inf, width = Inf)
print(filter(tabel_evaluasi_model, Set == "Testing"), n = Inf, width = Inf)
print(tabel_perbandingan, n = Inf, width = Inf)

if (nrow(kategori_testing_tidak_dikenal)) {
  print(kategori_testing_tidak_dikenal, n = Inf)
}