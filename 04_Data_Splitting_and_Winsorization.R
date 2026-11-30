# 4.4 PEMBAGIAN DATA TRAINING DAN TESTING SERTA ONE-SIDED WINSORIZATION P1

library(dplyr)
library(purrr)
library(moments)

# 1. Persiapan Dataset
semua_dataset <- list(
  Global_Full = DATA_GLOBAL_FULL,
  Global_NoMissing = DATA_GLOBAL_NO_MISSING,
  RJ_Full = DATA_RJ_FULL,
  RJ_NoMissing = DATA_RJ_NO_MISSING,
  RI_Full = DATA_RI_FULL,
  RI_NoMissing = DATA_RI_NO_MISSING
)

# Memastikan claim severity masih berada pada skala asli
stopifnot(all(map_lgl(semua_dataset, function(data) {
  identical(data$ClaimSeverity_Original, data$ClaimSeverity)
})))

# 2. Pembagian ID Training dan Testing (80:20)
set.seed(123)

id_seluruh_data <- unique(semua_dataset$Global_Full$NoSJP)
id_training <- sample(id_seluruh_data, size = floor(0.8 * length(id_seluruh_data)))
id_testing <- setdiff(id_seluruh_data, id_training)

# 3. Penerapan Split pada Seluruh Dataset
hasil_split_raw <- map(semua_dataset, function(data) {
  list(
    training = data %>% filter(NoSJP %in% id_training),
    testing = data %>% filter(NoSJP %in% id_testing)
  )
})

# 4. Penentuan Batas Winsorization P1
# Batas dihitung berdasarkan claim severity training Global MIM
y_train_p1 <- hasil_split_raw$Global_Full$training$ClaimSeverity_Original
y_train_p1 <- y_train_p1[is.finite(y_train_p1) & y_train_p1 > 0]

if (length(y_train_p1) == 0) {
  stop("Tidak ada claim severity positif pada training Global MIM.")
}

batas_P1 <- unname(quantile(y_train_p1, probs = 0.01, na.rm = TRUE, type = 7))
print(batas_P1)

# 5. Penerapan One-Sided Winsorization P1
# Batas yang sama diterapkan pada seluruh training dan testing
hasil_split <- map(hasil_split_raw, function(split) {
  map(split, function(data) {
    data %>%
      mutate(ClaimSeverity = pmax(ClaimSeverity_Original, batas_P1))
  })
})

# 6. Pembentukan Dataset Pemodelan
TRAIN_GLOBAL_FULL       <- hasil_split$Global_Full$training
TEST_GLOBAL_FULL        <- hasil_split$Global_Full$testing
TRAIN_GLOBAL_NO_MISSING <- hasil_split$Global_NoMissing$training
TEST_GLOBAL_NO_MISSING  <- hasil_split$Global_NoMissing$testing

TRAIN_RJ_FULL           <- hasil_split$RJ_Full$training
TEST_RJ_FULL            <- hasil_split$RJ_Full$testing
TRAIN_RJ_NO_MISSING     <- hasil_split$RJ_NoMissing$training
TEST_RJ_NO_MISSING      <- hasil_split$RJ_NoMissing$testing

TRAIN_RI_FULL           <- hasil_split$RI_Full$training
TEST_RI_FULL            <- hasil_split$RI_Full$testing
TRAIN_RI_NO_MISSING     <- hasil_split$RI_NoMissing$training
TEST_RI_NO_MISSING      <- hasil_split$RI_NoMissing$testing

# 7. Audit Pembagian Data dan Winsorization
audit_split <- imap_dfr(hasil_split, function(split, nama) {
  raw <- hasil_split_raw[[nama]]
  n_total <- nrow(semua_dataset[[nama]])
  n_train <- nrow(split$training)
  n_test <- nrow(split$testing)
  tibble(
    Dataset = nama,
    N_Total = n_total,
    N_Training = n_train,
    N_Testing = n_test,
    Persen_Training = round(100 * n_train / n_total, 2),
    Persen_Testing = round(100 * n_test / n_total, 2),
    SJP_Tumpang_Tindih = length(intersect(split$training$NoSJP, split$testing$NoSJP)),
    Training_Terdampak_P1 = sum(raw$training$ClaimSeverity_Original < batas_P1, na.rm = TRUE),
    Testing_Terdampak_P1 = sum(raw$testing$ClaimSeverity_Original < batas_P1, na.rm = TRUE)
  )
})
print(audit_split, n = Inf, width = Inf)

# Validasi konsistensi pembagian data
stopifnot(
  all(audit_split$SJP_Tumpang_Tindih == 0),
  all(audit_split$N_Total == audit_split$N_Training + audit_split$N_Testing)
)

# 8. Statistika Deskriptif Setelah Winsorization
ringkasan_winsor <- imap_dfr(hasil_split, function(split, nama) {
  imap_dfr(split, function(data, jenis_data) {
    x <- data$ClaimSeverity
    x <- x[is.finite(x)]
    tibble(
      Dataset = nama,
      Data = jenis_data,
      N = length(x),
      Mean = mean(x),
      SD = sd(x),
      Minimum = min(x),
      Q1 = unname(quantile(x, 0.25)),
      Median = median(x),
      Q3 = unname(quantile(x, 0.75)),
      Maksimum = max(x),
      Skewness = moments::skewness(x),
      Kurtosis = moments::kurtosis(x)
    )
  })
})
print(ringkasan_winsor, n = Inf, width = Inf)