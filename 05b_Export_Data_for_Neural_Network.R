# EKSPOR DATA DAN PREDIKSI GLM UNTUK NEURAL NETWORK

library(dplyr)

# 1. Persiapan Data Ekspor
folder_export <- "INPUT"

kolom_cann <- c("ClaimSeverity", "umur", "Kelamin", "PISA", "TKP",
                "NamaKPmPPK", "ICD_Chapter", "Tahun_num")
kolom_kategorik <- c("Kelamin", "PISA", "TKP", "NamaKPmPPK",
                     "ICD_Chapter", "Tahun_num")
kolom_wajib <- c("NoSJP", "ClaimSeverity_Original", kolom_cann)
daftar_skenario <- c(GLOBAL = "Global_Full", RJ = "RJ_Full", RI = "RI_Full")

if (!exists("semua_dataset") || !exists("hasil_split") ||
    !exists("hasil_model") || !exists("fit_valid")) {
  stop("Jalankan pembagian data, winsorization, dan pemodelan GLM terlebih dahulu.")
}
if (!exists("batas_P1") || length(batas_P1) != 1L ||
    !is.finite(batas_P1) || batas_P1 <= 0) {
  stop("Batas winsorization P1 tidak tersedia atau tidak valid.")
}

sama_kolom <- function(a, b) {
  if (is.factor(a) || is.factor(b) || is.character(a) || is.character(b)) {
    identical(as.character(a), as.character(b))
  } else {
    isTRUE(all.equal(a, b, check.attributes = FALSE))
  }
}

# 2. Validasi Data dan Model GLM Gamma MIM
file_yang_akan_diekspor <- list()

for (label in names(daftar_skenario)) {
  skenario <- unname(daftar_skenario[[label]])
  nama_model <- paste(skenario, "Gamma", sep = "__")
  sumber <- semua_dataset[[skenario]]
  split <- hasil_split[[skenario]]
  model_wrapper <- hasil_model[[nama_model]]
  
  if (is.null(sumber) || is.null(split$training) || is.null(split$testing)) {
    stop("Dataset tidak tersedia: ", skenario)
  }
  if (!all(kolom_wajib %in% names(sumber)) ||
      !all(kolom_wajib %in% names(split$training)) ||
      !all(kolom_wajib %in% names(split$testing))) {
    stop("Kolom wajib tidak lengkap: ", skenario)
  }
  
  id_sumber <- as.character(sumber$NoSJP)
  id_split <- c(as.character(split$training$NoSJP),
                as.character(split$testing$NoSJP))
  
  if (anyNA(id_sumber) || anyDuplicated(id_sumber) ||
      anyNA(id_split) || anyDuplicated(id_split) ||
      !setequal(id_sumber, id_split)) {
    stop("ID sumber dan hasil split tidak sesuai: ", skenario)
  }
  
  if (is.null(model_wrapper) || !fit_valid(model_wrapper)) {
    stop("Model GLM tidak valid: ", nama_model)
  }
  
  model <- model_wrapper$model
  if (!inherits(model, "glm") ||
      tolower(model$family$family) != "gamma" ||
      tolower(model$family$link) != "log" ||
      !identical(model_wrapper$status_fit, "Konvergen") ||
      nobs(model) != nrow(split$training)) {
    stop("Spesifikasi model Gamma-log tidak sesuai: ", nama_model)
  }
  
  # 3. Persiapan Dataset dan Prediksi Training/Testing
  for (jenis in c("training", "testing")) {
    data <- split[[jenis]]
    tipe <- if (jenis == "training") "TRAIN" else "TEST"
    pred <- if (jenis == "training") model_wrapper$pred_train
    else model_wrapper$pred_test
    
    # Validasi kesesuaian data dengan sumber berdasarkan NoSJP
    id_data <- as.character(data$NoSJP)
    indeks <- match(id_data, id_sumber)
    
    for (kolom in setdiff(kolom_wajib, c("ClaimSeverity", "ClaimSeverity_Original"))) {
      if (!sama_kolom(sumber[[kolom]][indeks], data[[kolom]])) {
        stop("Isi kolom tidak sesuai: ", skenario, " - ", kolom)
      }
    }
    
    if (!sama_kolom(sumber$ClaimSeverity[indeks], data$ClaimSeverity_Original) ||
        !sama_kolom(pmax(data$ClaimSeverity_Original, batas_P1), data$ClaimSeverity)) {
      stop("Claim severity tidak sesuai dengan hasil winsorization: ", skenario)
    }
    if (anyNA(data[, kolom_cann, drop = FALSE])) {
      stop("Ada NA pada data ekspor: ", skenario, " - ", jenis)
    }
    
    # Validasi kesesuaian observasi dan prediksi GLM
    if (!is.data.frame(pred) ||
        !all(c("NoSJP", "Aktual", "Prediksi") %in% names(pred))) {
      stop("Prediksi GLM tidak tersedia atau tidak lengkap: ", nama_model)
    }
    if (!identical(id_data, as.character(pred$NoSJP)) ||
        !sama_kolom(data$ClaimSeverity, pred$Aktual)) {
      stop("Urutan ID atau nilai aktual prediksi tidak sesuai: ", nama_model)
    }
    if (!is.numeric(pred$Prediksi) ||
        any(!is.finite(pred$Prediksi) | pred$Prediksi <= 0)) {
      stop("Terdapat prediksi GLM tidak valid: ", nama_model)
    }
    
    # Dataset untuk neural network
    data_export <- data[, kolom_cann, drop = FALSE]
    data_export[kolom_kategorik] <- lapply(data_export[kolom_kategorik], as.character)
    data_export <- data.frame(
      row_id = seq_len(nrow(data_export)),
      data_export, check.names = FALSE
    )
    
    # Prediksi GLM pada skala asli dan logaritmik
    pred_export <- data.frame(
      row_id = seq_len(nrow(pred)),
      ClaimSeverity = pred$Aktual,
      GLM_Pred = pred$Prediksi,
      GLM_LogPred = log(pred$Prediksi)
    )
    
    file_yang_akan_diekspor[[paste0(tipe, "_", label, "_FULL.csv")]] <- data_export
    file_yang_akan_diekspor[[paste0("GLM_PRED_", tipe, "_", label, "_FULL.csv")]] <- pred_export
  }
}

# 4. Penyimpanan 12 File CSV
stopifnot(length(file_yang_akan_diekspor) == 12L)

dir.create(folder_export, showWarnings = FALSE, recursive = TRUE)
if (!dir.exists(folder_export)) stop("Folder ekspor tidak tersedia.")

# Mencegah penimpaan file CSV yang sudah tersedia
if (length(list.files(folder_export, pattern = "\\.csv$",
                      all.files = TRUE, ignore.case = TRUE))) {
  stop("Folder ekspor sudah berisi CSV. Gunakan folder kosong.")
}

for (nama_file in names(file_yang_akan_diekspor)) {
  write.csv(
    file_yang_akan_diekspor[[nama_file]],
    file.path(folder_export, nama_file),
    row.names = FALSE, na = ""
  )
}

nama_file_aktual <- list.files(folder_export, pattern = "\\.csv$")
stopifnot(setequal(nama_file_aktual, names(file_yang_akan_diekspor)))
print(sort(nama_file_aktual))