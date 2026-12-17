package agripanen.model

import upickle.default.*

/** Kategori mutu. A = terbaik. Urutan enum dipakai untuk membandingkan "grade minimal". */
enum Grade:
  case A, B, C

object Grade:
  given ReadWriter[Grade] = readwriter[String].bimap[Grade](_.toString, Grade.valueOf)

  def dari(teks: String): Option[Grade] =
    Grade.values.find(_.toString == teks.trim.toUpperCase)

/** Hasil panen satu batch. */
case class PanenBatch(
    id: String,
    tanaman: String,
    tanggal: String,
    jumlah: Int,
    reject: Int,
    harga: Int,
    grade: Grade
) derives ReadWriter

/** Stok per batch (dasar alokasi FIFO). */
case class StokBatch(
    batchId: String,
    tanaman: String,
    grade: Grade,
    sisaKg: Int,
    hargaKg: Int,
    tanggal: String
) derives ReadWriter

/** Permintaan pembeli. */
case class Pesanan(
    id: String,
    pembeli: String,
    tanaman: String,
    jumlahKg: Int,
    gradeMin: Grade
) derives ReadWriter

/** Hasil alokasi stok dari satu batch untuk satu pesanan. */
case class ItemAlokasi(batchId: String, kg: Int, hargaKg: Int) derives ReadWriter

/** Transaksi pesanan (terpenuhi atau stok kurang). */
case class Penjualan(
    pesananId: String,
    pembeli: String,
    tanaman: String,
    jumlahKg: Int,
    items: List[ItemAlokasi],
    tagihan: Int,
    status: String
) derives ReadWriter

/** Seluruh keadaan aplikasi pada satu saat. Selalu diganti, tidak pernah diubah di tempat. */
case class Data(
    panen: List[PanenBatch],
    stok: List[StokBatch],
    penjualan: List[Penjualan]
)
