# 4.2 PEMBENTUKAN SKENARIO PEMODELAN

library(dplyr)

# 1. Penentuan Kelompok Jenis Perawatan
TKP_RAWAT_JALAN <- c("RJTP", "RJTL", "OBAT RJTP", "OBAT RJTL")
TKP_RAWAT_INAP <- c("RITP", "RITL", "OBAT RITP", "OBAT RITL")
TKP_TERDEFINISI <- c(TKP_RAWAT_JALAN, TKP_RAWAT_INAP)

# 2. Pembentukan Dataset Global
DATA_GLOBAL_FULL <- DATA_MODEL_FULL
DATA_GLOBAL_NO_MISSING <- DATA_MODEL_NO_MISSING

# 3. Pembentukan Dataset Terpisah
# Rawat Jalan
DATA_RJ_FULL <- DATA_MODEL_FULL %>%
  filter(TKP %in% TKP_RAWAT_JALAN) %>% droplevels()

DATA_RJ_NO_MISSING <- DATA_MODEL_NO_MISSING %>%
  filter(TKP %in% TKP_RAWAT_JALAN) %>% droplevels()

# Rawat Inap
DATA_RI_FULL <- DATA_MODEL_FULL %>%
  filter(TKP %in% TKP_RAWAT_INAP) %>% droplevels()

DATA_RI_NO_MISSING <- DATA_MODEL_NO_MISSING %>%
  filter(TKP %in% TKP_RAWAT_INAP) %>% droplevels()

# 4. Pemeriksaan Cakupan Jenis Perawatan
audit_tkp_tidak_tercakup <- DATA_MODEL_FULL %>%
  filter(is.na(TKP) | !(TKP %in% TKP_TERDEFINISI)) %>%
  count(TKP, name = "Jumlah_Observasi")
print(audit_tkp_tidak_tercakup)

# 5. Audit Jumlah Observasi dan Keunikan SJP
dataset_skenario <- list(
  DATA_GLOBAL_FULL = DATA_GLOBAL_FULL,
  DATA_GLOBAL_NO_MISSING = DATA_GLOBAL_NO_MISSING,
  DATA_RJ_FULL = DATA_RJ_FULL,
  DATA_RJ_NO_MISSING = DATA_RJ_NO_MISSING,
  DATA_RI_FULL = DATA_RI_FULL,
  DATA_RI_NO_MISSING = DATA_RI_NO_MISSING
)

audit_skenario <- tibble(
  Skenario = c("Global MIM", "Global LD", "Rawat Jalan MIM",
               "Rawat Jalan LD", "Rawat Inap MIM", "Rawat Inap LD"),
  Dataset = names(dataset_skenario),
  Jumlah_Observasi = sapply(dataset_skenario, nrow),
  Jumlah_SJP_Unik = sapply(dataset_skenario, function(x) n_distinct(x$NoSJP))
) %>%
  mutate(
    Selisih = Jumlah_Observasi - Jumlah_SJP_Unik,
    Status = if_else(Selisih == 0, "OK", "PERIKSA")
  )
print(audit_skenario)

# 6. Validasi Konsistensi Skenario
validasi_jumlah <- tibble(
  Pemeriksaan = c(
    "Global MIM = RJ MIM + RI MIM",
    "Global LD = RJ LD + RI LD",
    "Seluruh dataset memiliki satu baris per SJP",
    "Seluruh kategori TKP tercakup"
  ),
  Hasil = c(
    nrow(DATA_GLOBAL_FULL) == nrow(DATA_RJ_FULL) + nrow(DATA_RI_FULL),
    nrow(DATA_GLOBAL_NO_MISSING) == nrow(DATA_RJ_NO_MISSING) + nrow(DATA_RI_NO_MISSING),
    all(audit_skenario$Selisih == 0),
    nrow(audit_tkp_tidak_tercakup) == 0
  )
) %>%
  mutate(Status = if_else(Hasil, "OK", "PERIKSA"))
print(validasi_jumlah)

if (any(!validasi_jumlah$Hasil)) {
  stop("Validasi skenario gagal. Periksa cakupan TKP dan jumlah observasi.")
}