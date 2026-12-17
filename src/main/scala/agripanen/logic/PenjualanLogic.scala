package agripanen.logic

import agripanen.model.*
import scala.annotation.tailrec

/** Logika penjualan dan keuangan (M4). Murni: tanpa I/O, tanpa var. */
object PenjualanLogic:

  val StatusTerpenuhi: String = "Terpenuhi"
  val StatusStokKurang: String = "Stok kurang"

  /** Pesanan dengan total berat minimal ini mendapat diskon volume. */
  val BatasDiskonKg: Int = 100
  val DiskonPersen: Int = 5

  /** Biaya operasional tetap per batch panen (Rp). */
  val BiayaPerBatch: Int = 45000

  def idPesanan(daftar: List[Penjualan]): String = f"P-${daftar.size + 1}%03d"

  def buatPesanan(
      id: String,
      pembeli: String,
      tanaman: String,
      jumlah: String,
      gradeMin: String
  ): Either[String, Pesanan] =
    for
      nama <- if pembeli.trim.isEmpty then Left("Nama pembeli tidak boleh kosong") else Right(pembeli.trim)
      kg   <- PanenLogic.parseAngka("Jumlah pesanan", jumlah)
      g    <- Grade.dari(gradeMin).toRight("Grade minimal harus A, B, atau C")
    yield Pesanan(id, nama, PanenLogic.olahNama(tanaman), kg, g)

  /** Menolak pesanan jika tidak valid atau stok kurang. Tanpa efek samping. */
  def validasiPesanan(p: Pesanan, stok: List[StokBatch]): Either[String, Pesanan] =
    val tersedia = StokLogic.hitungStokTanaman(stok, p.tanaman, p.gradeMin)
    if p.jumlahKg <= 0 then Left("Jumlah pesanan harus lebih dari 0 kg")
    else if tersedia < p.jumlahKg then
      Left(s"Stok kurang: tersedia $tersedia kg (grade minimal ${p.gradeMin}), diminta ${p.jumlahKg} kg")
    else Right(p)

  // --- Tagihan: function composition (andThen) ---
  val jumlahkanSubtotal: List[ItemAlokasi] => (Int, Int) =
    items => items.foldLeft((0, 0))((acc, i) => (acc._1 + i.kg * i.hargaKg, acc._2 + i.kg))

  val terapkanDiskonVolume: ((Int, Int)) => Int = { case (subtotal, totalKg) =>
    if totalKg >= BatasDiskonKg then subtotal * (100 - DiskonPersen) / 100 else subtotal
  }

  val hitungTagihan: List[ItemAlokasi] => Int = jumlahkanSubtotal andThen terapkanDiskonVolume

  /** Memproses pesanan: validasi, alokasi FIFO, tagihan. Mengembalikan transaksi dan stok terbaru. */
  def prosesPesanan(p: Pesanan, stok: List[StokBatch]): Either[String, (Penjualan, List[StokBatch])] =
    validasiPesanan(p, stok).map { valid =>
      val kandidat           = StokLogic.urutTertua(stok, valid.tanaman, valid.gradeMin)
      val (items, stokBaru)  = StokLogic.alokasiStok(valid.jumlahKg, kandidat)
      val penjualan = Penjualan(valid.id, valid.pembeli, valid.tanaman, valid.jumlahKg, items, hitungTagihan(items), StatusTerpenuhi)
      (penjualan, StokLogic.perbaruiStok(stok, stokBaru))
    }

  def penjualanDitolak(p: Pesanan): Penjualan =
    Penjualan(p.id, p.pembeli, p.tanaman, p.jumlahKg, Nil, 0, StatusStokKurang)

  /** Mencatat pesanan ke keadaan aplikasi. Pesanan yang ditolak tetap dicatat dengan status "Stok kurang". */
  def catatPesanan(d: Data, p: Pesanan): (Data, Either[String, Penjualan]) =
    prosesPesanan(p, d.stok) match
      case Right((penjualan, stokBaru)) =>
        (d.copy(stok = stokBaru, penjualan = d.penjualan :+ penjualan), Right(penjualan))
      case Left(alasan) =>
        (d.copy(penjualan = d.penjualan :+ penjualanDitolak(p)), Left(alasan))

  // --- Laporan ---
  def kgTerjual(p: Penjualan): Int = p.items.map(_.kg).sum

  /** Rekursi ekor: menjumlahkan tagihan penjualan yang terpenuhi. */
  @tailrec
  def totalPendapatan(daftar: List[Penjualan], akum: Int = 0): Int = daftar match
    case Nil => akum
    case p :: sisa =>
      totalPendapatan(sisa, if p.status == StatusTerpenuhi then akum + p.tagihan else akum)

  def biayaOperasional(panen: List[PanenBatch]): Int = panen.size * BiayaPerBatch

  def hitungLaba(pendapatan: Int, biaya: Int): Int = pendapatan - biaya

  /** (tanaman, kg terjual, pendapatan) untuk semua tanaman yang pernah dipanen, pendapatan terbesar dulu. */
  def ringkasanPerTanaman(panen: List[PanenBatch], penjualan: List[Penjualan]): List[(String, Int, Int)] =
    val terjual = penjualan.filter(_.status == StatusTerpenuhi).groupBy(_.tanaman)
    panen
      .map(_.tanaman)
      .distinct
      .map { t =>
        val ps = terjual.getOrElse(t, Nil)
        (t, ps.map(kgTerjual).sum, totalPendapatan(ps))
      }
      .sortBy(r => -r._3)

  private def sel(teks: String): String =
    if teks.exists(c => c == ',' || c == '"' || c == '\n') then "\"" + teks.replace("\"", "\"\"") + "\"" else teks

  def laporanCsv(baris: List[(String, Int, Int)]): String =
    val isi = baris.map((t, kg, rp) => s"${sel(t)},$kg,$rp")
    ("tanaman,terjual_kg,pendapatan_rp" :: isi).mkString("\n") + "\n"
