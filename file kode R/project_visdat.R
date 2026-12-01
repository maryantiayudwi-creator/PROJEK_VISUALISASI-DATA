library(tidyverse)
library(readxl)
library(dplyr)
library(sf)
library(geodata)

dir.create("hasil", showWarnings = FALSE)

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

# Simpan nilai nasional untuk dibandingkan, lalu buang dari data provinsi
nasional_mw <- kapasitas |> filter(provinsi == "INDONESIA") |> pull(kapasitas_mw)
nasional_akses <- akses |> filter(provinsi == "INDONESIA") |> pull(akses_listrik_persen)


# 2. Penggabungan dan validasi data
listrik <- kapasitas |>
  inner_join(akses, by = "provinsi") |>
  filter(provinsi != "INDONESIA") |>
  mutate(
    # Kelompok wilayah (kategorik nominal)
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
    # Kategori akses (kategorik ordinal)
    kategori_akses = case_when(
      akses_listrik_persen >= 99 ~ ">= 99%",
      akses_listrik_persen >= 95 ~ "95 - <99%",
      TRUE ~ "< 95%"),
    kategori_akses = factor(kategori_akses,
                            levels = c(">= 99%", "95 - <99%", "< 95%")))

# Cek: 38 provinsi, tidak ada NA, jumlah kapasitas = angka nasional
stopifnot(nrow(listrik) == 38,
          !anyNA(listrik$kapasitas_mw),
          !anyNA(listrik$akses_listrik_persen),
          abs(sum(listrik$kapasitas_mw) - nasional_mw) < 0.01)

count(listrik, wilayah)
head(listrik)

# Simpan dataset bersih 
write_csv(listrik, "data/data_bersih_listrik_2024.csv")

# 3. Statistik deskriptif
vars <- listrik[c("kapasitas_mw", "akses_listrik_persen")]
summary(vars)
sapply(vars, mean)
sapply(vars, median)
sapply(vars, sd)
sapply(vars, quantile)

# Provinsi dengan nilai tertinggi dan terendah
listrik |> slice_max(kapasitas_mw, n = 5) |> select(provinsi, kapasitas_mw)
listrik |> slice_min(kapasitas_mw, n = 5) |> select(provinsi, kapasitas_mw)
listrik |> slice_min(akses_listrik_persen, n = 9) |>
  select(provinsi, akses_listrik_persen)

# Ringkasan per wilayah
listrik |>
  group_by(wilayah) |>
  summarise(n = n(),
            total_mw = sum(kapasitas_mw),
            median_mw = median(kapasitas_mw),
            median_akses = median(akses_listrik_persen),
            min_akses = min(akses_listrik_persen))

# Distribusi kategori akses
listrik |>
  count(kategori_akses) |>
  mutate(Persentase = n / sum(n) * 100)

# 4. Analisis statistik inferensia
# 4.1 Uji normalitas Shapiro-Wilk
#     H0: data berdistribusi normal; tolak H0 jika p-value < 0,05
shapiro.test(listrik$kapasitas_mw)
shapiro.test(listrik$akses_listrik_persen)

# 4.2 Korelasi Spearman (dipakai karena data tidak normal)
#     H0: tidak ada hubungan monoton antara kapasitas dan akses (rho = 0)
#     exact = FALSE karena ada nilai kembar (ties) pada akses listrik
uji_spearman <- cor.test(listrik$kapasitas_mw,
                         listrik$akses_listrik_persen,
                         method = "spearman",
                         exact = FALSE)
uji_spearman

# Pembanding: Pearson (tidak dipakai sebagai kesimpulan, hanya
# menunjukkan pengaruh pencilan pada data yang tidak normal)
cor.test(listrik$kapasitas_mw,
         listrik$akses_listrik_persen,
         method = "pearson")

# 4.3 (Tambahan) Uji Kruskal-Wallis: apakah akses listrik berbeda
#     antarwilayah? H0: median akses listrik sama di semua wilayah
kruskal.test(akses_listrik_persen ~ wilayah, data = listrik)


# 5. Visualisasi
sumber_bps <- "Sumber: BPS, 2024"

# Nama provinsi dibuat Title Case agar lebih mudah dibaca di grafik
listrik <- listrik |>
  mutate(prov_label = str_to_title(provinsi),
         prov_label = str_replace(prov_label, "^Dki ", "DKI "),
         prov_label = str_replace(prov_label, "^Di ", "DI "))


# 5.1 Bar Chart: kapasitas terpasang per provinsi (diurutkan)
#     Sumbu nilai dimulai dari nol agar panjang batang proporsional.
g1 <- listrik |>
  mutate(prov_label = fct_reorder(prov_label, kapasitas_mw)) |>
  ggplot(aes(x = kapasitas_mw,
             y = prov_label,
             fill = wilayah)) +
  geom_col() +
  geom_text(aes(label = format(round(kapasitas_mw, 1),
                               big.mark = ".", decimal.mark = ",")),
            hjust = -0.1, size = 2.8) +
  scale_fill_manual(values = warna) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Kapasitas pembangkit terkonsentrasi di Pulau Jawa",
       subtitle = "Kapasitas terpasang pembangkit listrik menurut provinsi, 2024",
       x = "Kapasitas terpasang (MW)",
       y = NULL,
       fill = "Wilayah",
       caption = sumber_bps) +
  theme_minimal(base_size = 11)
g1
ggsave("hasil/01_bar_kapasitas.png", g1, width = 8, height = 9, dpi = 300, bg = "white")


# 5.2 Dot Plot: akses listrik rumah tangga per provinsi
#     Dot plot dipilih karena ringkas untuk 38 kategori. Sumbu x tidak
#     dari nol: dot plot tidak membandingkan panjang batang.
g2 <- listrik |>
  mutate(prov_label = fct_reorder(prov_label, akses_listrik_persen)) |>
  ggplot(aes(x = akses_listrik_persen,
             y = prov_label)) +
  geom_segment(aes(x = 50, xend = akses_listrik_persen,
                   yend = prov_label),
               colour = "grey70") +
  geom_point(aes(colour = kategori_akses), size = 3) +
  geom_vline(xintercept = nasional_akses,
             linetype = "dashed", colour = "grey40") +
  annotate("text", x = nasional_akses, y = 3,
           label = paste0("Nasional\n", nasional_akses, "%"),
           hjust = 1.1, size = 3, colour = "grey30") +
  scale_colour_manual(values = c(">= 99%" = "#42529B",
                                 "95 - <99%" = "#DB8802",
                                 "< 95%" = "#D91D62")) +
  scale_x_continuous(limits = c(50, 100)) +
  labs(title = "Tiga provinsi di Papua tertinggal jauh dalam akses listrik",
       subtitle = "Persentase rumah tangga dengan sumber penerangan utama listrik, 2024",
       x = "Rumah tangga berlistrik (%)",
       y = NULL,
       colour = "Kategori akses",
       caption = sumber_bps) +
  theme_minimal(base_size = 11)
g2
ggsave("hasil/02_dotplot_akses.png", g2, width = 8, height = 9, dpi = 300, bg = "white")


# 5.3 Scatter Plot: kapasitas vs akses listrik
#     Sumbu x memakai skala log10 karena kapasitas sangat menceng
#     (0,78 MW sampai 12.814 MW). Provinsi dengan akses < 95% dan DI Yogyakarta diberi label.
g3 <- ggplot(listrik,
             aes(x = kapasitas_mw,
                 y = akses_listrik_persen,
                 colour = wilayah)) +
  geom_point(size = 3, alpha = 0.8) +
  geom_text(data = filter(listrik, akses_listrik_persen < 95 |
                            provinsi == "DI YOGYAKARTA"),
            aes(label = prov_label),
            size = 3, hjust = -0.15, show.legend = FALSE) +
  scale_colour_manual(values = warna) +
  scale_x_log10(labels = scales::label_comma(big.mark = ".",
                                             decimal.mark = ",")) +
  labs(title = "Provinsi berkapasitas rendah cenderung memiliki akses listrik lebih rendah",
       subtitle = paste0("Korelasi Spearman: rho = ",
                         round(uji_spearman$estimate, 2),
                         ", p-value = ",
                         signif(uji_spearman$p.value, 2)),
       x = "Kapasitas terpasang (MW, skala log)",
       y = "Rumah tangga berlistrik (%)",
       colour = "Wilayah",
       caption = sumber_bps) +
  theme_minimal(base_size = 11)
g3
ggsave("hasil/03_scatter_kapasitas_akses.png", g3, width = 9, height = 6, dpi = 300, bg = "white")


# 5.4 Grouped Box Plot: akses listrik menurut wilayah (pendukung Kruskal-Wallis)
g4 <- ggplot(listrik,
             aes(x = wilayah,
                 y = akses_listrik_persen,
                 fill = wilayah)) +
  geom_boxplot(alpha = 0.6,
               show.legend = FALSE) +
  geom_jitter(width = 0.1, size = 1.8, alpha = 0.7,
              show.legend = FALSE) +
  scale_fill_manual(values = warna) +
  labs(title = "Sebaran akses listrik paling lebar di Maluku-Papua",
       subtitle = "Persentase rumah tangga berlistrik menurut wilayah, 2024",
       x = "Wilayah",
       y = "Rumah tangga berlistrik (%)",
       caption = sumber_bps) +
  theme_minimal(base_size = 11)
g4
ggsave("hasil/04_boxplot_wilayah.png", g4, width = 8, height = 5, dpi = 300, bg = "white")


# 6. Data spasial: peta 38 provinsi dari GADM
dir.create("data", showWarnings = FALSE)
indo <- geodata::gadm(
  country = "IDN",
  level = 2,
  path = "data",
  version = "4.1",
  resolution = 2
)
indo_sf <- st_as_sf(indo)
names(indo_sf)

# Kabupaten/kota -> provinsi baru di Papua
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

# Periksa hasil pengelompokan kabupaten di Papua
indo_sf |>
  st_drop_geometry() |>
  filter(NAME_1 %in% c("Papua", "Papua Barat")) |>
  count(NAME_1, provinsi_38)

sf_use_s2(FALSE)
indo_sf <- st_make_valid(indo_sf)

prov_sf <- indo_sf |>
  group_by(provinsi_38) |>
  summarise(geometry = st_union(geometry), .groups = "drop")
nrow(prov_sf)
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

listrik <- listrik |>
  mutate(kode_wilayah = rapikan_nama(provinsi))
prov_sf <- prov_sf |>
  mutate(kode_wilayah = rapikan_nama(provinsi_38))


# 6.2 Validasi dan join
tidak_cocok_gadm <- prov_sf |>
  st_drop_geometry() |>
  anti_join(listrik, by = "kode_wilayah")
print(tidak_cocok_gadm)     # harus kosong

tidak_cocok_bps <- listrik |>
  anti_join(st_drop_geometry(prov_sf), by = "kode_wilayah") |>
  select(provinsi, kode_wilayah)
print(tidak_cocok_bps)      # harus kosong

peta_listrik <- prov_sf |>
  left_join(listrik |>
              select(kode_wilayah, provinsi, kapasitas_mw,
                     akses_listrik_persen, kategori_akses),
            by = "kode_wilayah")

stopifnot(nrow(peta_listrik) == 38,
          !anyNA(peta_listrik$kapasitas_mw),
          !anyNA(peta_listrik$akses_listrik_persen))


# 6.3 Tema peta
tema_peta <- theme_void(base_size = 13) +
  theme(
    plot.title = element_text(
      size = 17, face = "bold",
      colour = "#26336B"),
    plot.subtitle = element_text(
      size = 11, colour = "gray40"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.caption = element_text(
      colour = "gray50", hjust = 1),
    plot.margin = margin(15, 15, 15, 15)
  )


# 6.4 Choropleth Map: akses listrik (data kontinu)
p1 <- ggplot(peta_listrik) +
  geom_sf(aes(fill = akses_listrik_persen),
          colour = "white",
          linewidth = 0.2) +
  scale_fill_gradient(
    low = "#D91D62", high = "#DCE6F5",
    name = "Rumah tangga\nberlistrik (%)") +
  labs(
    title = "Akses Listrik Rumah Tangga Menurut Provinsi, 2024",
    subtitle = "Warna merah menunjukkan akses listrik lebih rendah",
    caption = "Sumber: BPS, 2024 | Batas: GADM 4.1") +
  tema_peta +
  theme(legend.key.width = unit(1.5, "cm"))
p1
ggsave("hasil/05_peta_akses_kontinu.png", p1, width = 11, height = 5, dpi = 300, bg = "white")


# 6.5 Choropleth Map: kategori akses (data kategorik ordinal)
p2 <- ggplot(peta_listrik) +
  geom_sf(aes(fill = kategori_akses),
          colour = "white",
          linewidth = 0.2) +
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
p2
ggsave("hasil/06_peta_akses_kategori.png", p2, width = 11, height = 5, dpi = 300, bg = "white")


# 6.6 Choropleth Map: kapasitas terpasang (data kontinu, skala log)
p3 <- ggplot(peta_listrik) +
  geom_sf(aes(fill = kapasitas_mw),
          colour = "white",
          linewidth = 0.2) +
  scale_fill_gradient(
    low = "#FFF1C1", high = "#DB8802",
    trans = "log10",
    labels = scales::label_comma(big.mark = ".", decimal.mark = ","),
    name = "Kapasitas\n(MW, skala log)") +
  labs(
    title = "Kapasitas Terpasang Pembangkit Listrik, 2024",
    subtitle = "Kapasitas mencerminkan lokasi pembangkit, bukan konsumsi warga provinsi",
    caption = "Sumber: BPS, 2024 | Batas: GADM 4.1") +
  tema_peta +
  theme(legend.key.width = unit(1.5, "cm"))
p3
ggsave("hasil/07_peta_kapasitas.png", p3, width = 11, height = 5, dpi = 300, bg = "white")

