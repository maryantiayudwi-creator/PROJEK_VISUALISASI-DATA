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
  "C:/Users/Ayu Dwi/Downloads/Kapasitas Terpasang Pembangkit Listrik Menurut Provinsi, 2024 (1).xlsx",
  skip = 3,
  col_names = c("provinsi", "kapasitas_mw"))

akses <- read_excel(
  "C:/Users/Ayu Dwi/Downloads/Persentase Rumah Tangga menurut Provinsi dan Sumber Penerangan Utama dari Listrik, 2024 (1).xlsx",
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


# Visualisasi 3. Box Plot akses listrik per wilayah (pendukung Kruskal-Wallis)
#     Panel kiri : skala penuh (terlihat sebaran Maluku-Papua yang rendah)
#     Panel kanan: skala diperbesar ke 94-100% agar sebaran wilayah lain terbaca
buat_box <- function(d) {
  ggplot(d, aes(x = wilayah, y = akses_listrik_persen, fill = wilayah)) +
    geom_boxplot(alpha = 0.6, show.legend = FALSE, outlier.shape = NA) +
    geom_jitter(width = 0.1, size = 1.8, alpha = 0.7, show.legend = FALSE) +
    scale_fill_manual(values = warna) +
    theme_minimal(base_size = 11) +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

g3a <- buat_box(listrik) +
  labs(subtitle = "Skala penuh",
       x = NULL, y = "Rumah tangga berlistrik (%)")

g3b <- buat_box(listrik) +
  coord_cartesian(ylim = c(94, 100)) +
  labs(subtitle = "Diperbesar (94-100%)", x = NULL, y = NULL)

g3 <- g3a + g3b +
  plot_annotation(
    title = "Sebaran akses listrik paling lebar di Maluku-Papua",
    subtitle = "Persentase rumah tangga berlistrik menurut wilayah, 2024",
    caption = paste0(sumber_bps, " | Pembagian wilayah mengikuti pengelompokan pulau BPS"))
g3
ggsave("hasil/03_boxplot_wilayah.png", g3, width = 11, height = 5.5, dpi = 300, bg = "white")


# 6. Data spasial: peta 38 provinsi dari GADM
indo <- geodata::gadm(country = "IDN", level = 2, path = "data",
                      version = "4.1", resolution = 2)
indo_sf <- st_as_sf(indo)
names(indo_sf)

kab <- tolower(indo_sf$NAME_2)
indo_sf <- indo_sf |>
  mutate(provinsi_38 = case_when(
    NAME_1 == "Papua" &
      grepl("merauke|boven|mappi|asmat", kab) ~ "Papua Selatan",
    NAME_1 == "Papua" &
      grepl("nabire|puncak|paniai|mimika|dogiyai|intan jaya|deiyai",
            kab) ~ "Papua Tengah",
    NAME_1 == "Papua" &
      grepl("jayawijaya|bintang|yahukimo|tolikara|m[ae]mberamo tengah|yalimo|lann?y|lani|nduga",
            kab) ~ "Papua Pegunungan",
    NAME_1 == "Papua Barat" &
      grepl("sorong|raja ampat|maybrat|tambrau", kab) ~ "Papua Barat Daya",
    TRUE ~ NAME_1))

indo_sf |>
  st_drop_geometry() |>
  filter(NAME_1 %in% c("Papua", "Papua Barat")) |>
  count(NAME_1, provinsi_38)

sf_use_s2(FALSE)
indo_sf <- st_make_valid(indo_sf)

prov_sf <- indo_sf |>
  group_by(provinsi_38) |>
  summarise(geometry = st_union(geometry), .groups = "drop")
stopifnot(nrow(prov_sf) == 38)


# 6.1 Menyeragamkan nama provinsi (BPS vs GADM)
rapikan_nama <- function(x) {
  x <- tolower(x)
  x <- trimws(x)
  x <- gsub("\\s+", " ", x)
  x <- gsub("^kep\\.\\s*", "kepulauan ", x)
  x <- gsub("^dki\\s+|^di\\s+|^daerah istimewa\\s+", "", x)
  x[x == "jakarta raya"] <- "jakarta"
  x[x == "kepulauan bangka belitung"] <- "bangka belitung"
  return(x)
}

listrik <- listrik |> mutate(kode_wilayah = rapikan_nama(provinsi))
prov_sf <- prov_sf |> mutate(kode_wilayah = rapikan_nama(provinsi_38))


# 6.2 Validasi dan join
print(prov_sf |> st_drop_geometry() |> anti_join(listrik, by = "kode_wilayah"))   # harus kosong
print(listrik |> anti_join(st_drop_geometry(prov_sf), by = "kode_wilayah") |>
        select(provinsi, kode_wilayah))                                          # harus kosong

peta_listrik <- prov_sf |>
  left_join(listrik |>
              select(kode_wilayah, provinsi, kapasitas_mw,
                     akses_listrik_persen, kategori_akses),
            by = "kode_wilayah")

stopifnot(nrow(peta_listrik) == 38,
          !anyNA(peta_listrik$akses_listrik_persen))


# 6.3 Tema peta
tema_peta <- theme_void(base_size = 13) +
  theme(
    plot.title = element_text(size = 17, face = "bold", colour = "#26336B"),
    plot.subtitle = element_text(size = 11, colour = "gray40"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.caption = element_text(colour = "gray50", hjust = 1),
    plot.margin = margin(15, 15, 15, 15)
  )


# Visualisasi 4. Peta Choropleth kategorik: akses listrik rumah tangga
#     (peta kapasitas dihapus; peta akses kontinu diganti kategorik)
g4 <- ggplot(peta_listrik) +
  geom_sf(aes(fill = kategori_akses), colour = "white", linewidth = 0.2) +
  scale_fill_manual(
    values = c(">= 99%" = "#42529B",
               "95 - <99%" = "#F4B942",
               "< 95%" = "#D91D62"),
    name = "Rumah tangga berlistrik",
    drop = FALSE) +
  labs(
    title = "Kategori Akses Listrik Rumah Tangga, 2024",
    subtitle = "Provinsi dengan akses di bawah 95% seluruhnya berada di Papua",
    caption = "Sumber: BPS, 2024 | Batas: GADM 4.1") +
  tema_peta
g4
ggsave("hasil/04_peta_akses_kategori.png", g4, width = 11, height = 5, dpi = 300, bg = "white")

