package agripanen.logic

import agripanen.model.*

/** Data simulasi awal (selada, kangkung, bayam). Dibangun dengan fungsi logika yang sama dengan aplikasi. */
object DataAwal:

  private val contohPanen: List[(String, String, Int, Int, Int)] = List(
    ("selada", "2026-11-02", 50, 2, 10000),
    ("kangkung", "2026-11-03", 40, 4, 6000),
    ("bayam", "2026-11-04", 60, 0, 8000),
    ("selada", "2026-11-05", 40, 0, 10000)
  )

  def awal: Data =
    val panen = contohPanen.zipWithIndex.map { case ((nama, tgl, jumlah, reject, harga), i) =>
      PanenLogic.buatBatch(f"B-${i + 1}%03d", nama, tgl, jumlah, reject, harga)
    }
    val kosong = Data(panen, panen.map(StokLogic.buatStok), Nil)
    val d1     = pesan(kosong, "CV Segar Sejahtera", "Selada", 70, Grade.A)
    pesan(d1, "Toko Hijau", "Kangkung", 30, Grade.A)

  private def pesan(d: Data, pembeli: String, tanaman: String, kg: Int, gradeMin: Grade): Data =
    PenjualanLogic.catatPesanan(d, Pesanan(PenjualanLogic.idPesanan(d.penjualan), pembeli, tanaman, kg, gradeMin))._1
