package agripanen.io

import agripanen.logic.DataAwal
import agripanen.model.*
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import upickle.default.*

/** Satu-satunya tempat state dan I/O: memuat/menyimpan berkas JSON dan memegang data saat ini. */
object Repository:

  private val dir: Path        = Paths.get("data")
  private val berkasPanen: Path     = dir.resolve("panen.json")
  private val berkasStok: Path      = dir.resolve("stok.json")
  private val berkasPenjualan: Path = dir.resolve("penjualan.json")

  private var data: Data = muat()

  private def bacaDaftar[A: Reader](p: Path): Option[List[A]] =
    if Files.exists(p) then Some(read[List[A]](new String(Files.readAllBytes(p), StandardCharsets.UTF_8))) else None

  private def tulisDaftar[A: Writer](p: Path, isi: List[A]): Unit =
    Files.write(p, write(isi, indent = 2).getBytes(StandardCharsets.UTF_8))
    ()

  private def simpan(d: Data): Unit =
    Files.createDirectories(dir)
    tulisDaftar(berkasPanen, d.panen)
    tulisDaftar(berkasStok, d.stok)
    tulisDaftar(berkasPenjualan, d.penjualan)

  /** Memuat dari berkas JSON di folder data; jika belum ada, memakai data simulasi awal dan langsung menyimpannya. */
  private def muat(): Data =
    val awal = DataAwal.awal
    val d = Data(
      bacaDaftar[PanenBatch](berkasPanen).getOrElse(awal.panen),
      bacaDaftar[StokBatch](berkasStok).getOrElse(awal.stok),
      bacaDaftar[Penjualan](berkasPenjualan).getOrElse(awal.penjualan)
    )
    if !Files.exists(berkasPanen) then simpan(d)
    d

  def ambil: Data = synchronized(data)

  /** Menjalankan fungsi murni terhadap data saat ini; jika hasilnya berbeda, disimpan ke berkas. */
  def transaksi[A](f: Data => (Data, A)): A = synchronized {
    val (baru, hasil) = f(data)
    if baru != data then
      data = baru
      simpan(baru)
    hasil
  }
