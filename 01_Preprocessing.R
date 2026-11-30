# 4.1 PREPROCESSING DATA

library(dplyr)
library(lubridate)

# 1. Pembersihan Data Duplikat
DATA_TA_clean <- DATA_TA %>%
  filter(Source.Name != "DataClaim (32).mdb")

jumlah_setelah_source <- nrow(DATA_TA_clean)
DATA_TA_clean <- DATA_TA_clean %>% distinct()

audit_duplikasi <- tibble(
  Tahapan = c("Data awal", "Setelah pengecualian sumber duplikat",
              "Setelah penghapusan duplikasi identik"),
  Jumlah_Transaksi = c(nrow(DATA_TA), jumlah_setelah_source, nrow(DATA_TA_clean))
)
print(audit_duplikasi)

# 2. Seleksi Variabel dan Pembersihan Format
claim_transaksi <- DATA_TA_clean %>%
  select(NoSJP, Tgl_Pelayanan, Tgl_Lhr, Kelamin, PISA, TKP,
         NamaKPmPPK, KdDiagRS, Biaya_Stj) %>%
  mutate(
    across(c(Kelamin, PISA, TKP, NamaKPmPPK, KdDiagRS),
           ~ na_if(trimws(as.character(.x)), "")),
    across(c(Kelamin, PISA, TKP, KdDiagRS), toupper),
    Kelamin = case_when(
      Kelamin %in% c("L", "P") ~ Kelamin,
      is.na(Kelamin) ~ NA_character_,
      TRUE ~ "UNMAPPED"
    ),
    Tgl_Pelayanan = as.Date(Tgl_Pelayanan),
    Tgl_Lhr = as.Date(Tgl_Lhr),
    Biaya_Stj = suppressWarnings(as.numeric(as.character(Biaya_Stj)))
  )

audit_transaksi <- claim_transaksi %>%
  summarise(
    Jumlah_Transaksi = n(),
    SJP_Unik = n_distinct(NoSJP, na.rm = TRUE),
    NoSJP_Missing = sum(is.na(NoSJP)),
    Biaya_Missing = sum(is.na(Biaya_Stj)),
    Biaya_Nonfinite = sum(!is.na(Biaya_Stj) & !is.finite(Biaya_Stj)),
    Biaya_Nol = sum(Biaya_Stj == 0, na.rm = TRUE),
    Biaya_Negatif = sum(Biaya_Stj < 0, na.rm = TRUE),
    Total_Biaya = sum(Biaya_Stj, na.rm = TRUE)
  )
print(audit_transaksi)

# 3. Pemeriksaan Konsistensi dan Agregasi Data per SJP
first_nonmissing <- function(x) {
  idx <- which(!is.na(x))
  if (length(idx) == 0) return(x[NA_integer_][1])
  x[idx[1]]
}

# Pemeriksaan konflik informasi dalam setiap SJP
audit_konflik <- claim_transaksi %>%
  filter(!is.na(NoSJP)) %>%
  group_by(NoSJP) %>%
  summarise(
    across(c(Tgl_Lhr, Kelamin, PISA, TKP, NamaKPmPPK, KdDiagRS),
           ~ n_distinct(.x, na.rm = TRUE) > 1),
    .groups = "drop"
  ) %>%
  summarise(across(-NoSJP, ~ sum(.x)))
print(audit_konflik)

# Agregasi transaksi menjadi satu observasi per SJP
DATA_SJP_LENGKAP <- claim_transaksi %>%
  filter(!is.na(NoSJP)) %>%
  group_by(NoSJP) %>%
  summarise(
    Tgl_Pelayanan_Pertama = if (all(is.na(Tgl_Pelayanan))) {
      as.Date(NA)
    } else {
      min(Tgl_Pelayanan, na.rm = TRUE)
    },
    Tgl_Lhr = first_nonmissing(Tgl_Lhr),
    Kelamin = first_nonmissing(Kelamin),
    PISA = first_nonmissing(PISA),
    TKP = first_nonmissing(TKP),
    NamaKPmPPK = first_nonmissing(NamaKPmPPK),
    KdDiagRS = first_nonmissing(KdDiagRS),
    ClaimSeverity = if (anyNA(Biaya_Stj)) NA_real_ else sum(Biaya_Stj),
    Jumlah_Transaksi = n(),
    Jumlah_Biaya_Missing = sum(is.na(Biaya_Stj)),
    .groups = "drop"
  )

audit_agregasi <- DATA_SJP_LENGKAP %>%
  summarise(
    Jumlah_SJP = n(),
    SJP_Unik = n_distinct(NoSJP),
    Diagnosis_Missing = sum(is.na(KdDiagRS)),
    Severity_Missing = sum(is.na(ClaimSeverity)),
    Severity_Positif = sum(ClaimSeverity > 0, na.rm = TRUE),
    Severity_Nol = sum(ClaimSeverity == 0, na.rm = TRUE),
    Severity_Negatif = sum(ClaimSeverity < 0, na.rm = TRUE),
    Total_Severity = sum(ClaimSeverity, na.rm = TRUE)
  )
print(audit_agregasi)

# 4. Validasi Tanggal dan Pembentukan Variabel Prediktor
audit_tanggal_tidak_valid <- DATA_SJP_LENGKAP %>%
  filter(!is.na(Tgl_Lhr), !is.na(Tgl_Pelayanan_Pertama),
         Tgl_Lhr > Tgl_Pelayanan_Pertama)

ID_SJP_TANGGAL_TIDAK_VALID <- audit_tanggal_tidak_valid %>% select(NoSJP)

DATA_SJP_VALID <- DATA_SJP_LENGKAP %>%
  filter(is.na(Tgl_Lhr) | is.na(Tgl_Pelayanan_Pertama) |
           Tgl_Lhr <= Tgl_Pelayanan_Pertama) %>%
  mutate(
    Tahun_num = year(Tgl_Pelayanan_Pertama),
    # Perhitungan umur dengan penyesuaian tanggal ulang tahun
    umur = if_else(
      !is.na(Tgl_Lhr) & !is.na(Tgl_Pelayanan_Pertama),
      as.numeric(year(Tgl_Pelayanan_Pertama) - year(Tgl_Lhr) -
                   as.integer(format(Tgl_Pelayanan_Pertama, "%m%d") <
                                format(Tgl_Lhr, "%m%d"))),
      NA_real_
    ),
    umur = if_else(!is.na(umur) & (umur < 0 | umur > 120), NA_real_, umur),
    # Pemetaan status peserta
    PISA = case_when(
      PISA %in% as.character(1:6) ~ "Anak",
      PISA == "I" ~ "Istri",
      PISA == "P" ~ "Pegawai",
      PISA == "S" ~ "Suami",
      is.na(PISA) ~ NA_character_,
      TRUE ~ "UNMAPPED"
    )
  )

audit_umur <- DATA_SJP_VALID %>%
  summarise(
    Jumlah_SJP = n(),
    Tanggal_Tidak_Valid = nrow(audit_tanggal_tidak_valid),
    Tahun_Missing = sum(is.na(Tahun_num)),
    Umur_Missing = sum(is.na(umur)),
    Umur_Min = if (all(is.na(umur))) NA_real_ else min(umur, na.rm = TRUE),
    Umur_Median = median(umur, na.rm = TRUE),
    Umur_Max = if (all(is.na(umur))) NA_real_ else max(umur, na.rm = TRUE)
  )
print(audit_umur)

# 5. Pengelompokan Diagnosis Berdasarkan ICD-10
icd_to_chapter <- function(icd) {
  icd <- toupper(trimws(as.character(icd)))
  format_valid <- !is.na(icd) & grepl("^[A-Z][0-9]{2}(\\.[0-9A-Z]+)?$", icd)
  letter <- substr(icd, 1, 1)
  number <- suppressWarnings(as.integer(substr(icd, 2, 3)))
  
  case_when(
    is.na(icd) | icd == "" ~ "Diagnosis Tidak Diketahui",
    !format_valid ~ "UNMAPPED",
    letter %in% c("A", "B") ~ "1",
    letter == "C" ~ "2",
    letter == "D" & number <= 49 ~ "2",
    letter == "D" & number >= 50 & number <= 89 ~ "3",
    letter == "E" & number <= 90 ~ "4",
    letter == "F" ~ "5",
    letter == "G" ~ "6",
    letter == "H" & number <= 59 ~ "7",
    letter == "H" & number >= 60 ~ "8",
    letter == "I" ~ "9",
    letter == "J" ~ "10",
    letter == "K" ~ "11",
    letter == "L" ~ "12",
    letter == "M" ~ "13",
    letter == "N" ~ "14",
    letter == "O" ~ "15",
    letter == "P" ~ "16",
    letter == "Q" ~ "17",
    letter == "R" ~ "18",
    letter == "S" ~ "19",
    letter == "T" & number <= 98 ~ "19",
    letter == "V" & number >= 1 ~ "20",
    letter %in% c("W", "X") ~ "20",
    letter == "Y" & number <= 98 ~ "20",
    letter == "Z" ~ "21",
    letter == "U" ~ "22",
    TRUE ~ "UNMAPPED"
  )
}

DATA_SJP_VALID <- DATA_SJP_VALID %>%
  mutate(ICD_Chapter = icd_to_chapter(KdDiagRS))

audit_icd <- DATA_SJP_VALID %>%
  summarise(
    Diagnosis_Tidak_Diketahui = sum(ICD_Chapter == "Diagnosis Tidak Diketahui"),
    Diagnosis_Unmapped = sum(ICD_Chapter == "UNMAPPED")
  )
print(audit_icd)

# 6. Seleksi Observasi Berdasarkan Claim Severity
DATA_SJP_POSITIF <- DATA_SJP_VALID %>%
  filter(!is.na(ClaimSeverity), is.finite(ClaimSeverity), ClaimSeverity > 0) %>%
  mutate(ClaimSeverity_Original = ClaimSeverity)

audit_positif <- DATA_SJP_POSITIF %>%
  summarise(
    Jumlah_SJP = n(),
    SJP_Unik = n_distinct(NoSJP),
    Severity_Min = min(ClaimSeverity_Original),
    Severity_Median = median(ClaimSeverity_Original),
    Severity_Mean = mean(ClaimSeverity_Original),
    Severity_Max = max(ClaimSeverity_Original)
  )
print(audit_positif)

# 7. Pembentukan Dataset MIM dan LD
prepare_model_data <- function(data) {
  data %>%
    mutate(
      Kelamin = factor(Kelamin, levels = c("L", "P", "UNMAPPED")),
      across(c(PISA, TKP, NamaKPmPPK, ICD_Chapter, Tahun_num), factor)
    ) %>%
    select(NoSJP, ClaimSeverity, ClaimSeverity_Original, umur,
           Kelamin, PISA, TKP, NamaKPmPPK, ICD_Chapter, Tahun_num)
}

# Missing Indicator Method (MIM)
DATA_MODEL_FULL <- DATA_SJP_POSITIF %>%
  mutate(ICD_Chapter = if_else(is.na(ICD_Chapter),
                               "Diagnosis Tidak Diketahui", ICD_Chapter)) %>%
  prepare_model_data()

# Listwise Deletion (LD)
DATA_MODEL_NO_MISSING <- DATA_SJP_POSITIF %>%
  filter(!is.na(KdDiagRS)) %>%
  prepare_model_data()

# 8. Validasi Akhir Dataset Pemodelan
audit_satu_dataset <- function(data, nama_dataset) {
  data %>%
    summarise(
      Dataset = nama_dataset,
      Jumlah_Observasi = n(),
      SJP_Unik = n_distinct(NoSJP),
      across(c(umur, Kelamin, PISA, TKP, NamaKPmPPK,
               ICD_Chapter, Tahun_num, ClaimSeverity),
             ~ sum(is.na(.x)), .names = "{.col}_Missing"),
      ICD_Tidak_Diketahui = sum(ICD_Chapter == "Diagnosis Tidak Diketahui", na.rm = TRUE),
      ICD_Unmapped = sum(ICD_Chapter == "UNMAPPED", na.rm = TRUE),
      Severity_Nonpositif = sum(ClaimSeverity <= 0, na.rm = TRUE)
    )
}

audit_model <- bind_rows(
  audit_satu_dataset(DATA_MODEL_FULL, "MIM"),
  audit_satu_dataset(DATA_MODEL_NO_MISSING, "LD")
)
print(audit_model)