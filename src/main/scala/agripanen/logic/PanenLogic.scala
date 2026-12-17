package agripanen.logic

import agripanen.model.*
import java.time.LocalDate
import scala.util.Try

/** Logika manajemen panen (M1). Murni: tanpa I/O, tanpa var. */
object PanenLogic:

  // --- Normalisasi nama: function composition (andThen) ---
  val hapusSpasi: String => String = s => s.trim.replaceAll("\\s+", " ")
  val hurufKecil: String => String = s => s.toLowerCase
  val kapitalisasi: String => String = s => s.split(" ").map(_.capitalize).mkString(" ")
  val olahNama: String => String = hapusSpasi andThen hurufKecil andThen kapitalisasi

  // --- Validasi input (Either, tanpa exception) ---
  def parseAngka(label: String, teks: String): Either[String, Int] =
    teks.trim.toIntOption match
      case None              => Left(s"$label harus berupa angka bulat")
      case Some(n) if n < 0  => Left(s"$label tidak boleh negatif")
      case Some(n)           => Right(n)

  def validasiTanggal(teks: String): Either[String, String] =
    Try(LocalDate.parse(teks.trim)).toOption match
      case Some(t) => Right(t.toString)
      case None    => Left("Tanggal harus berformat yyyy-MM-dd")

  /** Mengembalikan (nama rapi, tanggal, jumlah, reject, harga) atau pesan kesalahan pertama. */
  def validasiBatch(
      tanaman: String,
      tanggal: String,
      jumlah: String,
      reject: String,
      harga: String
  ): Either[String, (String, String, Int, Int, Int)] =
    for
      nama <- if olahNama(tanaman).isEmpty then Left("Nama tanaman tidak boleh kosong") else Right(olahNama(tanaman))
      tgl  <- validasiTanggal(tanggal)
      j    <- parseAngka("Jumlah panen", jumlah)
      r    <- parseAngka("Jumlah reject", reject)
      h    <- parseAngka("Harga dasar", harga)
      _    <- if j == 0 then Left("Jumlah panen harus lebih dari 0") else Right(())
      _    <- if r > j then Left("Jumlah reject tidak boleh melebihi jumlah panen") else Right(())
    yield (nama, tgl, j, r, h)

  def idBatch(daftar: List[PanenBatch]): String = f"B-${daftar.size + 1}%03d"

  def buatBatch(id: String, nama: String, tanggal: String, jumlah: Int, reject: Int, harga: Int): PanenBatch =
    PanenBatch(id, olahNama(nama), tanggal, jumlah, reject, harga, GradingLogic.gradeDari(jumlah, reject))

  def tentukanKategori(jumlah: Int): String =
    if jumlah >= 50 then "Panen Banyak" else "Panen Sedikit"

  // --- Higher-order function ---
  def prosesData[A](data: List[PanenBatch], f: PanenBatch => A): List[A] = data.map(f)

  def filterPanen(data: List[PanenBatch])(syarat: PanenBatch => Boolean): List[PanenBatch] =
    data.filter(syarat)

  def cariPanen(data: List[PanenBatch], kata: String, grade: Option[Grade]): List[PanenBatch] =
    filterPanen(data)(b =>
      b.tanaman.toLowerCase.contains(kata.trim.toLowerCase) && grade.forall(_ == b.grade)
    )

  // --- Rekursi struktural ---
  def totalPanen(data: List[PanenBatch]): Int = data match
    case Nil          => 0
    case b :: sisa    => b.jumlah + totalPanen(sisa)

  def panenTerbanyak(data: List[PanenBatch]): Option[PanenBatch] = data.maxByOption(_.jumlah)
