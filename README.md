# Fuzzy Time Series - Koridor 2

Analisis dan peramalan (forecasting) jumlah penumpang bus Koridor 2 menggunakan
metode **Fuzzy Time Series (FTS) Lee & Chen**, diimplementasikan dengan R.

Repo ini adalah hasil rapi-rapi dari export project RStudio Cloud. Beberapa
script berikut merupakan **iterasi/percobaan berbeda** dari metode yang sama
(bukan pipeline berurutan), jadi jangan dijalankan sebagai satu alur — masing-masing
bisa dijalankan berdiri sendiri.

## Struktur Folder

```
fuzzy-time-series-koridor2/
├── R/
│   ├── 01_eksplorasi_coba.R          # Percobaan awal / eksplorasi FTS Lee, data Feb
│   ├── 02_fuzzy_lee_k2.R             # FTS Lee untuk data Koridor 2, periode 2018-2023
│   ├── 03_fuzzy_lee_chen_averaged.R  # FTS Lee & Chen (Averaged-based), periode 2012-2022
│   └── 04_fuzzy_lee_final.R          # Versi paling lengkap (Lee, Orde 1-3 + perhitungan MAPE)
├── data/
│   ├── koridor_2_feb.csv             # Data jumlah penumpang (62 observasi)
│   └── koridor_2_jp.csv              # Data jumlah penumpang (67 observasi, superset dari file di atas)
├── project.Rproj
└── README.md
```

## Deskripsi Script

| Script | Data yang dipakai | Keterangan |
|---|---|---|
| `01_eksplorasi_coba.R` | `koridor_2_feb.csv` | Versi percobaan/eksplorasi awal metode FTS Lee |
| `02_fuzzy_lee_k2.R` | `koridor_2_feb.csv` | FTS Lee, parameter himpunan semesta disesuaikan (z2=100) |
| `03_fuzzy_lee_chen_averaged.R` | ⚠️ **Sumber data belum lengkap** — lihat catatan di dalam script | FTS Lee & Chen metode Averaged-based, periode 2012-2022 |
| `04_fuzzy_lee_final.R` | `koridor_2_jp.csv` | Versi paling lengkap: FTS Lee Orde 1, 2, dan 3 + perhitungan error MAPE |

> **Catatan penting:** `03_fuzzy_lee_chen_averaged.R` awalnya memakai `file.choose()`
> untuk memilih file data secara manual, dan mengacu ke dataset dengan kolom & rentang
> baris yang berbeda dari CSV di folder `data/`. File data aslinya tampaknya tidak
> ikut ter-export dari RStudio Cloud. Cek komentar di bagian atas script tersebut.

## Cara Menjalankan

1. Buka `project.Rproj` di RStudio (akan otomatis set working directory ke root repo).
2. Buka script yang diinginkan di folder `R/`.
3. Jalankan baris per baris (`Ctrl+Enter` / `Cmd+Enter`) — script ini gaya eksploratif,
   bukan fungsi/pipeline otomatis, jadi disarankan dijalankan bertahap sambil melihat output.

## Konteks Data

Data berupa jumlah penumpang harian/periodik pada Koridor 2 (kemungkinan TransJakarta).
Kolom: `Jumlah Penumpang`.

## To-Do / Belum Rapi

- [ ] Cari & tambahkan file data sumber untuk `03_fuzzy_lee_chen_averaged.R`
- [ ] Pertimbangkan konsolidasi fungsi FTS yang berulang di tiap script menjadi 1 file fungsi bersama (`R/fungsi_fts.R`) agar tidak duplikasi kode
- [ ] Tambahkan dokumentasi metodologi (rumus fuzzifikasi, defuzzifikasi) di sini kalau untuk keperluan publikasi/skripsi
