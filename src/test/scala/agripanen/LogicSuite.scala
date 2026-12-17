package agripanen

import agripanen.logic.*
import agripanen.model.*

class LogicSuite extends munit.FunSuite:

  private def stok(id: String, tanggal: String, sisa: Int, grade: Grade = Grade.A, tanaman: String = "Selada") =
    StokBatch(id, tanaman, grade, sisa, 10000, tanggal)

  // ---------- Grading ----------
  test("tentukanGrade: batas 5% dan 15%") {
    assertEquals(GradingLogic.gradeDari(100, 4), Grade.A)
    assertEquals(GradingLogic.gradeDari(100, 5), Grade.B)
    assertEquals(GradingLogic.gradeDari(100, 15), Grade.B)
    assertEquals(GradingLogic.gradeDari(100, 16), Grade.C)
  }

  test("contoh laporan: selada 4% grade A, kangkung 10% grade B") {
    assertEquals(GradingLogic.gradeDari(50, 2), Grade.A)
    assertEquals(GradingLogic.gradeDari(40, 4), Grade.B)
  }

  test("hitungNilaiBatch: kangkung 36 kg x 6000 x 85% = 183.600") {
    val b = PanenLogic.buatBatch("B-002", "kangkung", "2026-11-03", 40, 4, 6000)
    assertEquals(GradingLogic.hitungNilaiBatch(b), 183600)
  }

  // ---------- Normalisasi dan validasi ----------
  test("olahNama menyeragamkan variasi penulisan") {
    assertEquals(PanenLogic.olahNama("selada"), "Selada")
    assertEquals(PanenLogic.olahNama("  Selada "), "Selada")
    assertEquals(PanenLogic.olahNama("SELADA"), "Selada")
    assertEquals(PanenLogic.olahNama("  bayam   merah "), "Bayam Merah")
  }

  test("validasiBatch menerima input benar dan menolak input salah") {
    assert(PanenLogic.validasiBatch("selada", "2026-11-02", "50", "2", "10000").isRight)
    assert(PanenLogic.validasiBatch("", "2026-11-02", "50", "2", "10000").isLeft)
    assert(PanenLogic.validasiBatch("selada", "2026-11-02", "abc", "2", "10000").isLeft)
    assert(PanenLogic.validasiBatch("selada", "2026-11-02", "", "2", "10000").isLeft)
    assert(PanenLogic.validasiBatch("selada", "2026-11-02", "50", "-1", "10000").isLeft)
    assert(PanenLogic.validasiBatch("selada", "2026-11-02", "50", "60", "10000").isLeft)
    assert(PanenLogic.validasiBatch("selada", "02/11/2026", "50", "2", "10000").isLeft)
  }

  // ---------- Rekursi ----------
  test("totalPanen pada daftar kosong dan berisi") {
    assertEquals(PanenLogic.totalPanen(Nil), 0)
    assertEquals(PanenLogic.totalPanen(DataAwal.awal.panen), 190)
  }

  test("alokasiStok: satu batch") {
    val (items, baru) = StokLogic.alokasiStok(30, List(stok("B-001", "2026-11-02", 48)))
    assertEquals(items, List(ItemAlokasi("B-001", 30, 10000)))
    assertEquals(baru.map(_.sisaKg), List(18))
  }

  test("alokasiStok: beberapa batch, tertua habis lebih dulu") {
    val kandidat = List(stok("B-001", "2026-11-02", 48), stok("B-004", "2026-11-05", 40))
    val (items, baru) = StokLogic.alokasiStok(70, kandidat)
    assertEquals(items, List(ItemAlokasi("B-001", 48, 10000), ItemAlokasi("B-004", 22, 10000)))
    assertEquals(baru.map(_.sisaKg), List(0, 18))
  }

  test("alokasiStok: stok tidak cukup menghabiskan semua batch") {
    val (items, baru) = StokLogic.alokasiStok(100, List(stok("B-001", "2026-11-02", 48)))
    assertEquals(items.map(_.kg).sum, 48)
    assertEquals(baru.map(_.sisaKg), List(0))
  }

  test("alokasiStok: stok kosong dan pesanan 0") {
    assertEquals(StokLogic.alokasiStok(10, Nil), (Nil, Nil))
    assertEquals(StokLogic.alokasiStok(0, List(stok("B-001", "2026-11-02", 5)))._1, Nil)
  }

  test("alokasiStok tidak mengubah daftar asli (immutable)") {
    val asli = List(stok("B-001", "2026-11-02", 48))
    StokLogic.alokasiStok(10, asli)
    assertEquals(asli.map(_.sisaKg), List(48))
  }

  test("totalPendapatan hanya menghitung pesanan terpenuhi") {
    assertEquals(PenjualanLogic.totalPendapatan(Nil), 0)
    assertEquals(PenjualanLogic.totalPendapatan(DataAwal.awal.penjualan), 700000)
  }

  // ---------- Pesanan ----------
  test("validasiPesanan menolak stok kurang dan grade tidak memenuhi") {
    val stokList = DataAwal.awal.panen.map(StokLogic.buatStok)
    val ok       = Pesanan("P-X", "A", "Selada", 70, Grade.A)
    val kurang   = Pesanan("P-X", "A", "Selada", 100, Grade.A)
    val gradeB   = Pesanan("P-X", "A", "Kangkung", 30, Grade.A) // kangkung hanya grade B
    assertEquals(PenjualanLogic.validasiPesanan(ok, stokList), Right(ok))
    assert(PenjualanLogic.validasiPesanan(kurang, stokList).isLeft)
    assert(PenjualanLogic.validasiPesanan(gradeB, stokList).isLeft)
    assert(PenjualanLogic.validasiPesanan(ok.copy(jumlahKg = 0), stokList).isLeft)
  }

  test("hitungTagihan dan diskon volume") {
    assertEquals(PenjualanLogic.hitungTagihan(List(ItemAlokasi("B-001", 48, 10000), ItemAlokasi("B-004", 22, 10000))), 700000)
    assertEquals(PenjualanLogic.hitungTagihan(List(ItemAlokasi("B-001", 100, 10000))), 950000)
    assertEquals(PenjualanLogic.hitungTagihan(Nil), 0)
  }

  // ---------- Alur bisnis ----------
  test("alur 1: panen -> grading -> stok") {
    val d0 = DataAwal.awal
    val b  = PanenLogic.buatBatch(PanenLogic.idBatch(d0.panen), "  BAYAM ", "2026-11-10", 20, 5, 8000)
    val d1 = d0.copy(panen = d0.panen :+ b, stok = StokLogic.tambahStok(d0.stok, b))
    assertEquals(b.tanaman, "Bayam")
    assertEquals(b.grade, Grade.C) // 25% reject
    assertEquals(d1.stok.last.sisaKg, 15)
    assertEquals(d1.stok.last.hargaKg, 5600) // 8000 x 70%
    assertEquals(d0.stok.size, 4) // daftar lama tidak berubah
  }

  test("alur 2: contoh 70 kg selada dari B-001 dan B-004, tagihan Rp700.000") {
    val d  = DataAwal.awal
    val p1 = d.penjualan.head
    assertEquals(p1.status, PenjualanLogic.StatusTerpenuhi)
    assertEquals(p1.items.map(i => (i.batchId, i.kg)), List(("B-001", 48), ("B-004", 22)))
    assertEquals(p1.tagihan, 700000)
    assertEquals(d.stok.find(_.batchId == "B-004").map(_.sisaKg), Some(18))
    assertEquals(d.penjualan(1).status, PenjualanLogic.StatusStokKurang)
  }

  test("dashboard: total stok 114 kg dan estimasi laba Rp520.000") {
    val d          = DataAwal.awal
    val pendapatan = PenjualanLogic.totalPendapatan(d.penjualan)
    assertEquals(StokLogic.totalStok(d.stok), 114)
    assertEquals(PenjualanLogic.hitungLaba(pendapatan, PenjualanLogic.biayaOperasional(d.panen)), 520000)
  }

  test("laporan per tanaman dan CSV") {
    val d      = DataAwal.awal
    val ringk  = PenjualanLogic.ringkasanPerTanaman(d.panen, d.penjualan)
    assertEquals(ringk.head, ("Selada", 70, 700000))
    assert(ringk.contains(("Kangkung", 0, 0)))
    assert(PenjualanLogic.laporanCsv(ringk).startsWith("tanaman,terjual_kg,pendapatan_rp\nSelada,70,700000"))
  }

  test("catatPesanan: pesanan ditolak tetap dicatat dan stok tidak berubah") {
    val d = DataAwal.awal
    val (d2, hasil) = PenjualanLogic.catatPesanan(d, Pesanan("P-003", "X", "Bayam", 500, Grade.A))
    assert(hasil.isLeft)
    assertEquals(d2.stok, d.stok)
    assertEquals(d2.penjualan.size, d.penjualan.size + 1)
  }

  // ---------- Higher-order ----------
  test("filterPanen dan cariPanen") {
    val panen = DataAwal.awal.panen
    assertEquals(PanenLogic.filterPanen(panen)(_.grade == Grade.A).size, 3)
    assertEquals(PanenLogic.cariPanen(panen, "selada", None).size, 2)
    assertEquals(PanenLogic.cariPanen(panen, "", Some(Grade.B)).map(_.id), List("B-002"))
    assertEquals(PanenLogic.prosesData(panen, GradingLogic.jumlahBersih).sum, 184)
  }
