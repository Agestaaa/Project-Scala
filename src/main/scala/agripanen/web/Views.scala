package agripanen.web

import agripanen.logic.*
import agripanen.model.*

/** Fungsi yang mengubah data menjadi HTML. Tanpa logika bisnis dan tanpa efek samping. */
object Views:

  def esc(s: String): String =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;").replace("'", "&#39;")

  def rp(n: Int): String = "Rp" + "%,d".formatLocal(java.util.Locale.US, n).replace(',', '.')

  private val menu: List[(String, String)] = List(
    "Dashboard"  -> "/",
    "Data Panen" -> "/panen",
    "Stok"       -> "/stok",
    "Penjualan"  -> "/penjualan",
    "Laporan"    -> "/laporan"
  )

  private val css: String =
    """body{background:#f4f6f4}
      |.navbar-brand{font-weight:600}
      |.kartu-angka{font-size:1.5rem;font-weight:600}
      |.batang{background:#6c757d;height:14px;border-radius:2px}
      |.menipis{color:#b02a37;font-weight:600}
      |table th,table td{vertical-align:middle}""".stripMargin

  def layout(aktif: String, ok: String, err: String, isi: String): String =
    val tab = menu.map { (nama, url) =>
      val kelas = if nama == aktif then "nav-link active" else "nav-link"
      s"""<li class="nav-item"><a class="$kelas" href="$url">${esc(nama)}</a></li>"""
    }.mkString
    val pesanOk  = if ok.nonEmpty then s"""<div class="alert alert-success">${esc(ok)}</div>""" else ""
    val pesanErr = if err.nonEmpty then s"""<div class="alert alert-danger">${esc(err)}</div>""" else ""
    s"""<!DOCTYPE html>
       |<html lang="id">
       |<head>
       |<meta charset="utf-8">
       |<meta name="viewport" content="width=device-width, initial-scale=1">
       |<title>AgriPanen - ${esc(aktif)}</title>
       |<link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/bootstrap@5.3.3/dist/css/bootstrap.min.css">
       |<style>$css</style>
       |</head>
       |<body>
       |<nav class="navbar navbar-dark bg-dark px-3"><span class="navbar-brand">AgriPanen - Manajemen Panen &amp; Penjualan</span></nav>
       |<div class="container py-3">
       |<ul class="nav nav-tabs mb-3">$tab</ul>
       |$pesanOk$pesanErr
       |$isi
       |</div>
       |</body>
       |</html>""".stripMargin

  private def tabel(judul: List[String], baris: List[List[String]]): String =
    val kepala = judul.map(j => s"<th>${esc(j)}</th>").mkString
    val isi =
      if baris.isEmpty then s"""<tr><td colspan="${judul.size}" class="text-muted">Belum ada data.</td></tr>"""
      else baris.map(b => "<tr>" + b.map(c => s"<td>$c</td>").mkString + "</tr>").mkString
    s"""<table class="table table-sm table-bordered bg-white"><thead class="table-light"><tr>$kepala</tr></thead><tbody>$isi</tbody></table>"""

  private def kartu(judul: String, nilai: String): String =
    s"""<div class="col-6 col-md-3"><div class="card text-center"><div class="card-body py-2"><div class="text-muted small">${esc(judul)}</div><div class="kartu-angka">${esc(nilai)}</div></div></div></div>"""

  private def lencana(g: Grade): String = s"""<span class="badge text-bg-secondary">$g</span>"""

  private def stokPerTanamanHtml(stok: List[StokBatch]): String =
    val per   = StokLogic.stokPerTanaman(stok)
    val maks  = math.max(1, per.map(_._2).maxOption.getOrElse(1))
    val baris = per.map { (t, kg) =>
      val lebar = kg * 100 / maks
      val tanda = if StokLogic.menipis(kg) then s""" <span class="menipis">(stok menipis)</span>""" else ""
      s"""<div class="mb-2"><div>${esc(t)}: <b>$kg kg</b>$tanda</div><div class="batang" style="width:$lebar%"></div></div>"""
    }.mkString
    if baris.isEmpty then """<p class="text-muted">Belum ada stok.</p>""" else baris

  private def laporanTanamanHtml(d: Data): String =
    val baris = PenjualanLogic.ringkasanPerTanaman(d.panen, d.penjualan).map { (t, kg, pendapatan) =>
      List(esc(t), s"$kg kg", rp(pendapatan))
    }
    tabel(List("Tanaman", "Terjual", "Pendapatan"), baris)

  // ---------------- Dashboard ----------------
  def dashboard(d: Data, ok: String, err: String): String =
    val pendapatan = PenjualanLogic.totalPendapatan(d.penjualan)
    val laba       = PenjualanLogic.hitungLaba(pendapatan, PenjualanLogic.biayaOperasional(d.panen))
    val terbanyak = PanenLogic.panenTerbanyak(d.panen) match
      case Some(b) => s"Panen terbanyak: ${esc(b.tanaman)} (${b.jumlah} kg)"
      case None    => "Belum ada panen"
    val isi =
      s"""<div class="row g-3 mb-3">
         |${kartu("Total Panen", PanenLogic.totalPanen(d.panen) + " kg")}
         |${kartu("Total Stok Tersedia", StokLogic.totalStok(d.stok) + " kg")}
         |${kartu("Total Pendapatan", rp(pendapatan))}
         |${kartu("Estimasi Laba", rp(laba))}
         |</div>
         |<p class="text-muted">$terbanyak</p>
         |<div class="row g-3">
         |<div class="col-md-6"><div class="card"><div class="card-body"><h6>Stok per Tanaman</h6>${stokPerTanamanHtml(d.stok)}</div></div></div>
         |<div class="col-md-6"><div class="card"><div class="card-body"><h6>Laporan Pendapatan per Tanaman</h6>${laporanTanamanHtml(d)}<a class="btn btn-sm btn-secondary" href="/laporan.csv">Unduh CSV</a></div></div></div>
         |</div>""".stripMargin
    layout("Dashboard", ok, err, isi)

  // ---------------- Data Panen ----------------
  def panen(d: Data, kata: String, gradeSaring: String, hariIni: String, ok: String, err: String): String =
    val grade    = Grade.dari(gradeSaring)
    val tampil   = PanenLogic.cariPanen(d.panen, kata, grade)
    val opsiGrade = ("" :: Grade.values.map(_.toString).toList).map { g =>
      val label = if g.isEmpty then "Semua" else g
      val pilih = if g == gradeSaring.trim.toUpperCase then " selected" else ""
      s"""<option value="$g"$pilih>$label</option>"""
    }.mkString
    val baris = tampil.map { b =>
      List(
        esc(b.id), esc(b.tanaman), esc(b.tanggal), s"${b.jumlah} kg", s"${b.reject} kg",
        PanenLogic.tentukanKategori(b.jumlah), lencana(b.grade), rp(GradingLogic.hitungNilaiBatch(b))
      )
    }
    val terbanyak = PanenLogic.panenTerbanyak(tampil) match
      case Some(b) => s" | Panen terbanyak: <b>${esc(b.tanaman)} (${b.jumlah} kg)</b>"
      case None    => ""
    val isi =
      s"""<div class="row g-3">
         |<div class="col-md-4"><div class="card"><div class="card-body">
         |<h6>Input Batch Panen</h6>
         |<form method="post" action="/panen">
         |<div class="mb-2"><label class="form-label">Nama tanaman</label><input class="form-control form-control-sm" name="tanaman" placeholder="mis. selada" required></div>
         |<div class="mb-2"><label class="form-label">Tanggal panen</label><input class="form-control form-control-sm" name="tanggal" value="${esc(hariIni)}" required></div>
         |<div class="mb-2"><label class="form-label">Jumlah panen (kg)</label><input class="form-control form-control-sm" name="jumlah" required></div>
         |<div class="mb-2"><label class="form-label">Jumlah reject (kg)</label><input class="form-control form-control-sm" name="reject" value="0" required></div>
         |<div class="mb-2"><label class="form-label">Harga dasar per kg (Rp)</label><input class="form-control form-control-sm" name="harga" required></div>
         |<button class="btn btn-primary btn-sm" type="submit">Simpan</button> <button class="btn btn-outline-secondary btn-sm" type="reset">Reset</button>
         |<div class="small text-danger mt-2">Nama dinormalisasi otomatis (olahNama)</div>
         |</form></div></div></div>
         |<div class="col-md-8"><div class="card"><div class="card-body">
         |<h6>Daftar Batch Panen</h6>
         |<form class="row g-2 mb-2" method="get" action="/panen">
         |<div class="col"><input class="form-control form-control-sm" name="q" placeholder="Cari tanaman..." value="${esc(kata)}"></div>
         |<div class="col-3"><select class="form-select form-select-sm" name="grade">$opsiGrade</select></div>
         |<div class="col-auto"><button class="btn btn-secondary btn-sm" type="submit">Filter</button></div>
         |</form>
         |${tabel(List("ID", "Tanaman", "Tanggal", "Jumlah", "Reject", "Kategori", "Grade", "Nilai (Rp)"), baris)}
         |<div>Total panen: <b>${PanenLogic.totalPanen(tampil)} kg</b>$terbanyak</div>
         |</div></div></div>
         |</div>""".stripMargin
    layout("Data Panen", ok, err, isi)

  // ---------------- Stok ----------------
  def stok(d: Data, ok: String, err: String): String =
    val baris = d.stok.map { s =>
      List(esc(s.batchId), esc(s.tanaman), lencana(s.grade), esc(s.tanggal), s"${s.sisaKg} kg", rp(s.hargaKg))
    }
    val isi =
      s"""<div class="row g-3">
         |<div class="col-md-8"><div class="card"><div class="card-body"><h6>Stok per Batch (FIFO: tanggal tertua keluar lebih dulu)</h6>
         |${tabel(List("Batch", "Tanaman", "Grade", "Tanggal", "Sisa", "Harga/kg"), baris)}
         |</div></div></div>
         |<div class="col-md-4"><div class="card"><div class="card-body"><h6>Stok per Tanaman</h6>${stokPerTanamanHtml(d.stok)}</div></div></div>
         |</div>""".stripMargin
    layout("Stok", ok, err, isi)

  // ---------------- Penjualan ----------------
  def penjualan(d: Data, dipilih: String, ok: String, err: String): String =
    val daftarTanaman = d.stok.map(_.tanaman).distinct.sorted
    val opsiTanaman   = daftarTanaman.map(t => s"""<option value="${esc(t)}">${esc(t)}</option>""").mkString
    val opsiGrade     = Grade.values.map(g => s"""<option value="$g">$g</option>""").mkString
    val terpilih      = d.penjualan.find(_.pesananId == dipilih).orElse(d.penjualan.lastOption)
    val detail = terpilih match
      case None => """<p class="text-muted">Belum ada pesanan.</p>"""
      case Some(p) =>
        val baris = p.items.map { i =>
          val sisa = d.stok.find(_.batchId == i.batchId).map(_.sisaKg).getOrElse(0)
          List(esc(i.batchId), s"${i.kg} kg", s"$sisa kg", rp(i.kg * i.hargaKg))
        }
        s"""<h6>Hasil Alokasi Stok (Pesanan ${esc(p.pesananId)})</h6>
           |${tabel(List("Batch", "Diambil", "Sisa Stok", "Subtotal (Rp)"), baris)}
           |<div>Status: <span class="badge text-bg-secondary">${esc(p.status)}</span> Total tagihan: <b>${rp(p.tagihan)}</b></div>""".stripMargin
    val riwayat = d.penjualan.map { p =>
      List(
        s"""<a href="/penjualan?id=${esc(p.pesananId)}">${esc(p.pesananId)}</a>""",
        esc(p.pembeli), esc(p.tanaman), s"${p.jumlahKg} kg",
        if p.status == PenjualanLogic.StatusTerpenuhi then rp(p.tagihan) else "-",
        esc(p.status)
      )
    }
    val isi =
      s"""<div class="row g-3">
         |<div class="col-md-4"><div class="card"><div class="card-body">
         |<h6>Buat Pesanan Baru</h6>
         |<form method="post" action="/penjualan">
         |<div class="mb-2"><label class="form-label">Nama pembeli</label><input class="form-control form-control-sm" name="pembeli" required></div>
         |<div class="mb-2"><label class="form-label">Tanaman</label><select class="form-select form-select-sm" name="tanaman">$opsiTanaman</select></div>
         |<div class="mb-2"><label class="form-label">Jumlah dipesan (kg)</label><input class="form-control form-control-sm" name="jumlah" required></div>
         |<div class="mb-2"><label class="form-label">Grade minimal</label><select class="form-select form-select-sm" name="gradeMin">$opsiGrade</select></div>
         |<button class="btn btn-primary btn-sm" type="submit">Proses Pesanan</button>
         |<div class="small text-danger mt-2">Validasi stok + alokasi FIFO antar batch</div>
         |</form></div></div></div>
         |<div class="col-md-8">
         |<div class="card mb-3"><div class="card-body">$detail</div></div>
         |<div class="card"><div class="card-body"><h6>Riwayat Pesanan</h6>
         |${tabel(List("ID", "Pembeli", "Tanaman", "Kg", "Total", "Status"), riwayat)}
         |</div></div>
         |</div></div>""".stripMargin
    layout("Penjualan", ok, err, isi)

  // ---------------- Laporan ----------------
  def laporan(d: Data, ok: String, err: String): String =
    val pendapatan = PenjualanLogic.totalPendapatan(d.penjualan)
    val biaya      = PenjualanLogic.biayaOperasional(d.panen)
    val laba       = PenjualanLogic.hitungLaba(pendapatan, biaya)
    val ringkasan = tabel(
      List("Komponen", "Nilai"),
      List(
        List("Total pendapatan", rp(pendapatan)),
        List(s"Biaya operasional (${d.panen.size} batch x ${rp(PenjualanLogic.BiayaPerBatch)})", rp(biaya)),
        List("<b>Estimasi laba</b>", s"<b>${rp(laba)}</b>")
      )
    )
    val isi =
      s"""<div class="card mb-3"><div class="card-body"><h6>Ringkasan Keuangan</h6>$ringkasan</div></div>
         |<div class="card"><div class="card-body"><h6>Laporan Pendapatan per Tanaman</h6>${laporanTanamanHtml(d)}
         |<a class="btn btn-sm btn-secondary" href="/laporan.csv">Unduh CSV</a></div></div>""".stripMargin
    layout("Laporan", ok, err, isi)
