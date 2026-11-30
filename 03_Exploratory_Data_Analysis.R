# 4.3 EKSPLORASI DATA

library(dplyr)
library(purrr)
library(ggplot2)
library(moments)

# 1. Persiapan Dataset
DATASET <- list(
  Global_Full = DATA_GLOBAL_FULL,
  Global_NoMissing = DATA_GLOBAL_NO_MISSING,
  RJ_Full = DATA_RJ_FULL,
  RJ_NoMissing = DATA_RJ_NO_MISSING,
  RI_Full = DATA_RI_FULL,
  RI_NoMissing = DATA_RI_NO_MISSING
)

VAR_KATEGORIK <- c("Kelamin", "PISA", "TKP", "NamaKPmPPK",
                   "ICD_Chapter", "Tahun_num")
VAR_NUMERIK <- c("ClaimSeverity", "umur")

# 2. Pemeriksaan Frekuensi dan Identifikasi Kategori Langka
hitung_frekuensi <- function(dataset) {
  imap_dfr(dataset, function(data, nama) {
    map_dfr(VAR_KATEGORIK, function(v) {
      tibble(Kategori = as.character(data[[v]])) %>%
        mutate(Kategori = if_else(is.na(Kategori) | trimws(Kategori) == "",
                                  "(Missing)", Kategori)) %>%
        count(Kategori, name = "Frekuensi") %>%
        mutate(
          Persentase = 100 * Frekuensi / sum(Frekuensi),
          Dataset = nama,
          Variabel = v,
          .before = 1
        )
    })
  })
}

audit_kategori <- hitung_frekuensi(DATASET) %>%
  select(-Persentase)

audit_kategori_langka <- audit_kategori %>%
  filter(Frekuensi < 10) %>%
  arrange(Variabel, Kategori, Dataset)
print(audit_kategori_langka, n = Inf)

# 3. Penggabungan Kategori Langka
rapikan_kategori <- function(data) {
  data %>%
    mutate(
      ICD_Chapter = case_when(
        as.character(ICD_Chapter) %in% c("5", "17", "20", "22") ~ "Lainnya",
        TRUE ~ as.character(ICD_Chapter)
      ),
      TKP = case_when(
        as.character(TKP) == "OBAT RITP" ~ "RITP",
        TRUE ~ as.character(TKP)
      ),
      ICD_Chapter = factor(ICD_Chapter),
      TKP = factor(TKP)
    )
}

DATASET_FINAL <- map(DATASET, rapikan_kategori)

DATA_GLOBAL_FULL       <- DATASET_FINAL$Global_Full
DATA_GLOBAL_NO_MISSING <- DATASET_FINAL$Global_NoMissing
DATA_RJ_FULL           <- DATASET_FINAL$RJ_Full
DATA_RJ_NO_MISSING     <- DATASET_FINAL$RJ_NoMissing
DATA_RI_FULL           <- DATASET_FINAL$RI_Full
DATA_RI_NO_MISSING     <- DATASET_FINAL$RI_NoMissing

DATASET <- DATASET_FINAL

# 4. Statistik Deskriptif Variabel Numerik
statistik_numerik <- imap_dfr(DATASET, function(data, nama) {
  map_dfr(VAR_NUMERIK, function(v) {
    x <- data[[v]]
    x <- x[is.finite(x)]
    tibble(
      Dataset = nama,
      Variabel = v,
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

statistik_numerik_tampil <- statistik_numerik %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(statistik_numerik_tampil, n = Inf, width = Inf)

# 5. Distribusi Variabel Kategorik
frekuensi_kategorik <- hitung_frekuensi(DATASET)

# 6. Persiapan Data Visualisasi Claim Severity
nama_data <- c("Global_Full", "Global_NoMissing", "RJ_Full",
               "RJ_NoMissing", "RI_Full", "RI_NoMissing")

label_data <- c("Global - MIM", "Global - Listwise Deletion",
                "Rawat Jalan - MIM", "Rawat Jalan - Listwise Deletion",
                "Rawat Inap - MIM", "Rawat Inap - Listwise Deletion")

label_dataset <- setNames(label_data, nama_data)

df_hist_ta <- imap_dfr(DATASET, function(data, nama) {
  tibble(
    Kelompok = unname(label_dataset[nama]),
    Severity = data$ClaimSeverity,
    Metode = if (endsWith(nama, "_Full")) "MIM" else "Listwise Deletion"
  )
}) %>%
  filter(is.finite(Severity), Severity > 0) %>%
  mutate(Kelompok = factor(Kelompok, levels = label_data))

warna_metode <- c("MIM" = "#3978A6", "Listwise Deletion" = "#D99948")

# Penanganan error graphics device saat menampilkan grafik
tampilkan_grafik <- function(grafik) {
  tryCatch(
    print(grafik),
    error = function(e) {
      if (!grepl("no applicable method for 'depth'",
                 conditionMessage(e), fixed = TRUE)) stop(e)
      graphics.off()
      invisible(gc())
      print(grafik)
    }
  )
}

# 7. Histogram Claim Severity
tema_ta <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    strip.text = element_text(face = "bold", size = 10),
    strip.background = element_rect(fill = "#EDF2F7", color = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.spacing = grid::unit(1.3, "lines"),
    legend.position = "bottom"
  )

dasar_hist <- ggplot(df_hist_ta, aes(x = Severity, fill = Metode)) +
  geom_histogram(bins = 50, color = "white", linewidth = 0.2) +
  facet_wrap(~ Kelompok, ncol = 2, scales = "free_y") +
  scale_fill_manual(values = warna_metode) +
  labs(y = "Frekuensi", fill = "Pendekatan") +
  tema_ta

# Histogram skala asli
hist_asli <- dasar_hist +
  scale_x_continuous(labels = function(x) paste0(round(x / 1e6), " jt")) +
  labs(title = "Distribusi Claim Severity pada Enam Dataset",
       x = "Claim Severity (Rp juta)")
tampilkan_grafik(hist_asli)

# Histogram skala logaritmik
hist_log <- dasar_hist +
  scale_x_log10(
    breaks = c(1, 100, 1e4, 1e6, 1e8),
    labels = c("1", "100", "10 rb", "1 jt", "100 jt")
  ) +
  labs(title = "Distribusi Claim Severity pada Skala Logaritmik",
       x = "Claim Severity (Rp, skala log10)")
tampilkan_grafik(hist_log)

# 8. Boxplot Claim Severity
df_boxplot_ta <- df_hist_ta %>%
  mutate(Kelompok = factor(Kelompok, levels = rev(label_data)))

dasar_boxplot <- ggplot(df_boxplot_ta,
                        aes(x = Severity, y = Kelompok, fill = Metode)) +
  geom_boxplot(
    orientation = "y", width = 0.55,
    color = "#344054", linewidth = 0.65,
    outlier.shape = 16, outlier.color = "#344054",
    outlier.alpha = 0.65, outlier.size = 1.15
  ) +
  scale_fill_manual(values = warna_metode) +
  labs(x = "Claim Severity (Rp juta)", y = NULL, fill = "Pendekatan") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    axis.text.y = element_text(size = 11, color = "#344054"),
    axis.text.x = element_text(size = 10),
    axis.title.x = element_text(size = 11),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#E5E7EB"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.margin = margin(15, 18, 15, 15)
  )

# Boxplot skala penuh
grafik_boxplot_ta <- dasar_boxplot +
  scale_x_continuous(
    breaks = c(0, 5e7, 1e8, 1.5e8, 2e8),
    labels = c("0", "50 jt", "100 jt", "150 jt", "200 jt"),
    expand = expansion(mult = c(0.005, 0.02))
  ) +
  labs(title = "Boxplot Claim Severity pada Enam Dataset")
tampilkan_grafik(grafik_boxplot_ta)

# Boxplot rentang Rp0-20 juta
grafik_boxplot_zoom <- dasar_boxplot +
  coord_cartesian(xlim = c(0, 20000000)) +
  scale_x_continuous(
    breaks = seq(0, 20000000, 5000000),
    labels = c("0", "5 jt", "10 jt", "15 jt", "20 jt"),
    expand = expansion(mult = c(0.005, 0.02))
  ) +
  labs(title = "Boxplot Claim Severity pada Rentang Rp0-20 Juta")
tampilkan_grafik(grafik_boxplot_zoom)