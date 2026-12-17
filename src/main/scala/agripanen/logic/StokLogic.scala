package agripanen.logic

import agripanen.model.*
import scala.annotation.tailrec

/** Logika inventaris stok (M3). Murni: tanpa I/O, tanpa var. */
object StokLogic:

  /** Stok di bawah batas ini (kg per tanaman) diberi peringatan "menipis". */
  val BatasMenipis: Int = 20

  /** Batch yang sudah dinilai menjadi stok baru. */
  def buatStok(b: PanenBatch): StokBatch =
    StokBatch(b.id, b.tanaman, b.grade, GradingLogic.jumlahBersih(b), GradingLogic.hargaEfektif(b), b.tanggal)

  /** Daftar lama tidak diubah; hasilnya List baru. */
  def tambahStok(stok: List[StokBatch], b: PanenBatch): List[StokBatch] = stok :+ buatStok(b)

  private def layak(s: StokBatch, tanaman: String, gradeMin: Grade): Boolean =
    s.tanaman.equalsIgnoreCase(tanaman) && s.grade.ordinal <= gradeMin.ordinal

  /** Memisahkan stok yang memenuhi syarat dan yang tidak (partition). */
  def pisahkanStok(stok: List[StokBatch], tanaman: String, gradeMin: Grade): (List[StokBatch], List[StokBatch]) =
    stok.partition(s => layak(s, tanaman, gradeMin))

  def hitungStokTanaman(stok: List[StokBatch], tanaman: String, gradeMin: Grade = Grade.C): Int =
    pisahkanStok(stok, tanaman, gradeMin)._1.map(_.sisaKg).sum

  /** Batch yang memenuhi syarat dan masih berisi, diurutkan dari yang tertua (dasar FIFO). */
  def urutTertua(stok: List[StokBatch], tanaman: String, gradeMin: Grade): List[StokBatch] =
    pisahkanStok(stok, tanaman, gradeMin)._1
      .filter(_.sisaKg > 0)
      .sortBy(s => (s.tanggal, s.batchId))

  /**
   * Alokasi FIFO secara rekursif (tail-recursive).
   * Basis: sisaPesan sudah 0, atau stok habis.
   * Hasil: (item alokasi, daftar batch dengan sisa terbaru).
   */
  @tailrec
  def alokasiStok(
      sisaPesan: Int,
      stok: List[StokBatch],
      akum: List[ItemAlokasi] = Nil,
      diproses: List[StokBatch] = Nil
  ): (List[ItemAlokasi], List[StokBatch]) =
    if sisaPesan <= 0 then (akum.reverse, diproses.reverse ++ stok)
    else
      stok match
        case Nil => (akum.reverse, diproses.reverse)
        case b :: sisa =>
          val ambil = math.min(sisaPesan, b.sisaKg)
          val baru  = b.copy(sisaKg = b.sisaKg - ambil)
          val akum2 = if ambil > 0 then ItemAlokasi(b.batchId, ambil, b.hargaKg) :: akum else akum
          alokasiStok(sisaPesan - ambil, sisa, akum2, baru :: diproses)

  /** Mengganti batch lama dengan versi baru berdasarkan batchId; batch lain tidak berubah. */
  def perbaruiStok(semua: List[StokBatch], baru: List[StokBatch]): List[StokBatch] =
    val peta = baru.map(s => s.batchId -> s).toMap
    semua.map(s => peta.getOrElse(s.batchId, s))

  def stokPerTanaman(stok: List[StokBatch]): List[(String, Int)] =
    stok.groupBy(_.tanaman).map((t, ss) => (t, ss.map(_.sisaKg).sum)).toList.sortBy(_._1)

  def totalStok(stok: List[StokBatch]): Int = stok.foldLeft(0)((total, s) => total + s.sisaKg)

  def menipis(kg: Int): Boolean = kg < BatasMenipis
