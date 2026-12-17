# AgriPanen

Sistem manajemen panen, stok, dan penjualan pertanian industri (Scala 3 + Cask).

## Menjalankan

Syarat: JDK 17 atau lebih baru dan [sbt](https://www.scala-sbt.org/).

```
sbt run     # server di http://localhost:8080
sbt test    # pengujian unit (MUnit)
```

Data tersimpan di folder `data/` (panen.json, stok.json, penjualan.json) dan dibuat otomatis
dari data simulasi awal saat pertama dijalankan. Hapus folder `data/` untuk mengembalikan data awal.

## Struktur

| Berkas | Isi |
|---|---|
| `model/Models.scala` | Case class dan enum `Grade` (immutable) |
| `logic/*.scala` | Logika bisnis murni (tanpa println, I/O, var) |
| `io/Repository.scala` | Satu-satunya tempat state dan I/O (JSON) |
| `web/Routes.scala`, `web/Views.scala` | Rute Cask dan pembuat HTML |
| `Main.scala` | Titik masuk |

## Asumsi yang tidak ada di laporan

Nilai berikut dipilih agar sesuai contoh dan wireframe di laporan; ubah di kodenya jika perlu.

- Kategori panen: `Panen Banyak` jika jumlah >= 50 kg (`PanenLogic.tentukanKategori`).
- Diskon volume: 5% jika pesanan >= 100 kg (`PenjualanLogic.BatasDiskonKg`, `DiskonPersen`).
- Biaya operasional: Rp45.000 per batch (`PenjualanLogic.BiayaPerBatch`), sehingga laba contoh = Rp520.000.
- Stok menipis: di bawah 20 kg per tanaman (`StokLogic.BatasMenipis`).
