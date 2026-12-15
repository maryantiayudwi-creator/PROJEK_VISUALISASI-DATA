library(tidyverse)
library(readxl)
library(sf)
library(geodata)
library(patchwork)  

dir.create("hasil", showWarnings = FALSE)
dir.create("data", showWarnings = FALSE)

# Pembagian wilayah mengikuti pengelompokan pulau/kepulauan BPS:
# Sumatera, Jawa, Bali-Nusa Tenggara, Kalimantan, Sulawesi, Maluku-Papua
warna <- c(Sumatera = "#42529B",
           Jawa = "#D91D62",
           "Bali-Nusa Tenggara" = "#DB8802",
           Kalimantan = "#2A9D8F",
           Sulawesi = "#7B5EA7",
           "Maluku-Papua" = "#8C6D46")

# 1. Import data dari Excel BPS
kapasitas <- read_excel(
  "C:/Users/LENOVO/Downloads/Kapasitas Terpasang Pembangkit Listrik Menurut Provinsi, 2024.xlsx",
  skip = 3,
  col_names = c("provinsi", "kapasitas_mw"))

akses <- read_excel(
  "C:/Users/LENOVO/Downloads/Persentase Rumah Tangga menurut Provinsi dan Sumber Penerangan Utama dari Listrik, 2024.xlsx",
  skip = 3,
  col_names = c("provinsi", "akses_listrik_persen"))

# Angka di file BPS tersimpan sebagai teks (chr), jadi diubah ke numerik
kapasitas <- kapasitas |> mutate(kapasitas_mw = as.numeric(kapasitas_mw))
akses <- akses |> mutate(akses_listrik_persen = as.numeric(akses_listrik_persen))

glimpse(kapasitas)
glimpse(akses)

nasional_mw <- kapasitas |> filter(provinsi == "INDONESIA") |> pull(kapasitas_mw)
nasional_akses <- akses |> filter(provinsi == "INDONESIA") |> pull(akses_listrik_persen)


# 2. Penggabungan dan validasi data
listrik <- kapasitas |>
  inner_join(akses, by = "provinsi") |>
  filter(provinsi != "INDONESIA") |>
  mutate(
    wilayah = case_when(
      provinsi %in% c("ACEH", "SUMATERA UTARA", "SUMATERA BARAT", "RIAU",
                      "JAMBI", "SUMATERA SELATAN", "BENGKULU", "LAMPUNG",
                      "KEP. BANGKA BELITUNG", "KEP. RIAU") ~ "Sumatera",
      provinsi %in% c("DKI JAKARTA", "JAWA BARAT", "JAWA TENGAH",
                      "DI YOGYAKARTA", "JAWA TIMUR", "BANTEN") ~ "Jawa",
      provinsi %in% c("BALI", "NUSA TENGGARA BARAT",
                      "NUSA TENGGARA TIMUR") ~ "Bali-Nusa Tenggara",
      grepl("^KALIMANTAN", provinsi) ~ "Kalimantan",
      grepl("^SULAWESI|GORONTALO", provinsi) ~ "Sulawesi",
      TRUE ~ "Maluku-Papua"),
    wilayah = factor(wilayah, levels = names(warna)),
    kategori_akses = case_when(
      akses_listrik_persen >= 99 ~ ">= 99%",
      akses_listrik_persen >= 95 ~ "95 - <99%",
      TRUE ~ "< 95%"),
    kategori_akses = factor(kategori_akses,
                            levels = c(">= 99%", "95 - <99%", "< 95%")))

stopifnot(nrow(listrik) == 38,
          !anyNA(listrik$kapasitas_mw),
          !anyNA(listrik$akses_listrik_persen),
          abs(sum(listrik$kapasitas_mw) - nasional_mw) < 0.01)

# Cek duplikat provinsi
stopifnot(!anyDuplicated(listrik$provinsi))

count(listrik, wilayah)
head(listrik)

write_csv(listrik, "data/data_bersih_listrik_2024.csv")


# 3. Statistik deskriptif
vars <- listrik[c("kapasitas_mw", "akses_listrik_persen")]
summary(vars)
sapply(vars, mean)
sapply(vars, median)
sapply(vars, sd)
sapply(vars, quantile)

listrik |> slice_max(kapasitas_mw, n = 5) |> select(provinsi, kapasitas_mw)
listrik |> slice_min(kapasitas_mw, n = 5) |> select(provinsi, kapasitas_mw)
listrik |> slice_min(akses_listrik_persen, n = 9) |>
  select(provinsi, akses_listrik_persen)

listrik |>
  group_by(wilayah) |>
  summarise(n = n(),
            total_mw = sum(kapasitas_mw),
            median_mw = median(kapasitas_mw),
            median_akses = median(akses_listrik_persen),
            min_akses = min(akses_listrik_persen),
            max_akses = max(akses_listrik_persen))

listrik |>
  count(kategori_akses) |>
  mutate(Persentase = n / sum(n) * 100)


# 4. Analisis statistik inferensia
# 4.1 Uji normalitas Shapiro-Wilk (H0: data normal; tolak H0 jika p < 0,05)
sw_kap <- shapiro.test(listrik$kapasitas_mw)
sw_akses <- shapiro.test(listrik$akses_listrik_persen)
sw_kap
sw_akses

# 4.2 Pemilihan Pearson vs Spearman
#     Pearson : mengukur hubungan LINEAR; syarat kedua variabel (bivariat)
#               berdistribusi normal; sensitif terhadap pencilan.
#     Spearman: mengukur hubungan MONOTON berbasis peringkat; tanpa asumsi
#               normalitas; tahan terhadap pencilan.
#     Aturan: jika salah satu variabel tidak normal (p Shapiro < 0,05) -> Spearman.
pakai_spearman <- sw_kap$p.value < 0.05 | sw_akses$p.value < 0.05
cat("Metode terpilih:", ifelse(pakai_spearman, "Spearman", "Pearson"), "\n")

uji_spearman <- cor.test(listrik$kapasitas_mw, listrik$akses_listrik_persen,
                         method = "spearman", exact = FALSE)
uji_pearson <- cor.test(listrik$kapasitas_mw, listrik$akses_listrik_persen,
                        method = "pearson")
# Pearson pada kapasitas yang ditransformasi log10 (pembanding; Spearman tidak
# berubah oleh transformasi monoton seperti log karena berbasis peringkat)
uji_pearson_log <- cor.test(log10(listrik$kapasitas_mw), listrik$akses_listrik_persen,
                            method = "pearson")

# Tabel perbandingan ketiganya
perbandingan <- tibble(
  metode = c("Spearman (data asli)", "Pearson (data asli)", "Pearson (log10 kapasitas)"),
  koefisien = c(uji_spearman$estimate, uji_pearson$estimate, uji_pearson_log$estimate),
  p_value = c(uji_spearman$p.value, uji_pearson$p.value, uji_pearson_log$p.value))
print(perbandingan)

# 4.3 Uji Kruskal-Wallis: akses listrik antarwilayah
#     H0: median akses listrik sama di semua wilayah
kw <- kruskal.test(akses_listrik_persen ~ wilayah, data = listrik)
kw
# (Opsional) uji lanjut jika Kruskal-Wallis signifikan
pairwise.wilcox.test(listrik$akses_listrik_persen, listrik$wilayah,
                     p.adjust.method = "holm", exact = FALSE)


# 5. Visualisasi
sumber_bps <- "Sumber: BPS, 2024"

listrik <- listrik |>
  mutate(prov_label = str_to_title(provinsi),
         prov_label = str_replace(prov_label, "^Dki ", "DKI "),
         prov_label = str_replace(prov_label, "^Di ", "DI "))


# Visualisasi 1. Bar Chart: kapasitas terpasang per provinsi
g1 <- listrik |>
  mutate(prov_label = fct_reorder(prov_label, kapasitas_mw)) |>
  ggplot(aes(x = kapasitas_mw, y = prov_label, fill = wilayah)) +
  geom_col() +
  geom_text(aes(label = format(round(kapasitas_mw, 1),
                               big.mark = ".", decimal.mark = ",")),
            hjust = -0.1, size = 2.8) +
  scale_fill_manual(values = warna) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Kapasitas pembangkit terkonsentrasi di Pulau Jawa",
       subtitle = "Kapasitas terpasang pembangkit listrik menurut provinsi, 2024",
       x = "Kapasitas terpasang (MW)", y = NULL,
       fill = "Wilayah", caption = sumber_bps) +
  theme_minimal(base_size = 11)
g1
ggsave("hasil/01_bar_kapasitas.png", g1, width = 8, height = 9, dpi = 300, bg = "white")


# Visualisasi 2. Scatter Plot + korelasi (analisis scatter dan korelasi digabung)
#     Sumbu x skala log10 karena kapasitas sangat menceng.
metode_label <- if (pakai_spearman) "Spearman" else "Pearson"
uji_pakai <- if (pakai_spearman) uji_spearman else uji_pearson
g2 <- ggplot(listrik,
             aes(x = kapasitas_mw, y = akses_listrik_persen, colour = wilayah)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_text(data = filter(listrik, akses_listrik_persen < 95 |
                            provinsi == "DI YOGYAKARTA"),
            aes(label = prov_label),
            size = 3, hjust = -0.15, show.legend = FALSE) +
  scale_colour_manual(values = warna) +
  scale_x_log10(labels = scales::label_comma(big.mark = ".", decimal.mark = ",")) +
  labs(title = "Provinsi berkapasitas rendah cenderung memiliki akses listrik lebih rendah",
       subtitle = paste0("Korelasi ", metode_label, ": ",
                         ifelse(pakai_spearman, "rho = ", "r = "),
                         round(uji_pakai$estimate, 2),
                         ", p-value = ", signif(uji_pakai$p.value, 2)),
       x = "Kapasitas terpasang (MW, skala log)",
       y = "Rumah tangga berlistrik (%)",
       colour = "Wilayah", caption = sumber_bps) +
  theme_minimal(base_size = 11)
g2
ggsave("hasil/02_scatter_kapasitas_akses.png", g2, width = 9, height = 6, dpi = 300, bg = "white")


