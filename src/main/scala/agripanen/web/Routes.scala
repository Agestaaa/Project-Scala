package agripanen.web

import agripanen.io.Repository
import agripanen.logic.*
import java.net.URLEncoder
import java.time.LocalDate

/** Rute Cask: membaca parameter, memanggil fungsi logika, menyimpan hasil lewat Repository. */
object Routes extends cask.Routes:

  private def html(isi: String): cask.Response[String] =
    cask.Response(isi, headers = Seq("Content-Type" -> "text/html; charset=utf-8"))

  private def kembali(path: String, ok: String = "", err: String = "") =
    val param = List("ok" -> ok, "err" -> err)
      .filter(_._2.nonEmpty)
      .map((k, v) => k + "=" + URLEncoder.encode(v, "UTF-8"))
    cask.Redirect(if param.isEmpty then path else path + "?" + param.mkString("&"))

  @cask.get("/")
  def dashboard(ok: String = "", err: String = ""): cask.Response[String] =
    html(Views.dashboard(Repository.ambil, ok, err))

  // ---- M1/M2: Panen dan grading ----
  @cask.get("/panen")
  def panen(q: String = "", grade: String = "", ok: String = "", err: String = ""): cask.Response[String] =
    html(Views.panen(Repository.ambil, q, grade, LocalDate.now.toString, ok, err))

  @cask.postForm("/panen")
  def tambahPanen(tanaman: String, tanggal: String, jumlah: String, reject: String, harga: String) =
    PanenLogic.validasiBatch(tanaman, tanggal, jumlah, reject, harga) match
      case Left(alasan) => kembali("/panen", err = alasan)
      case Right((nama, tgl, j, r, h)) =>
        val batch = Repository.transaksi { d =>
          val b = PanenLogic.buatBatch(PanenLogic.idBatch(d.panen), nama, tgl, j, r, h)
          (d.copy(panen = d.panen :+ b, stok = StokLogic.tambahStok(d.stok, b)), b)
        }
        kembali("/panen", ok = s"Batch ${batch.id} tersimpan: grade ${batch.grade}, stok bertambah ${GradingLogic.jumlahBersih(batch)} kg")

  // ---- M3: Stok ----
  @cask.get("/stok")
  def stok(ok: String = "", err: String = ""): cask.Response[String] =
    html(Views.stok(Repository.ambil, ok, err))

  // ---- M4: Penjualan ----
  @cask.get("/penjualan")
  def penjualan(id: String = "", ok: String = "", err: String = ""): cask.Response[String] =
    html(Views.penjualan(Repository.ambil, id, ok, err))

  @cask.postForm("/penjualan")
  def tambahPesanan(pembeli: String, tanaman: String, jumlah: String, gradeMin: String) =
    val hasil = Repository.transaksi[Either[String, String]] { d =>
      PenjualanLogic.buatPesanan(PenjualanLogic.idPesanan(d.penjualan), pembeli, tanaman, jumlah, gradeMin) match
        case Left(alasan) => (d, Left(alasan))
        case Right(p) =>
          val (baru, hasilPesanan) = PenjualanLogic.catatPesanan(d, p)
          (baru, hasilPesanan.map(_.pesananId).left.map(a => s"${p.id} ditolak. $a"))
    }
    hasil match
      case Left(alasan) => kembali("/penjualan", err = alasan)
      case Right(id)    => kembali(s"/penjualan?id=$id", ok = s"Pesanan $id terpenuhi")

  // ---- Laporan ----
  @cask.get("/laporan")
  def laporan(ok: String = "", err: String = ""): cask.Response[String] =
    html(Views.laporan(Repository.ambil, ok, err))

  @cask.get("/laporan.csv")
  def laporanCsv(): cask.Response[String] =
    val d = Repository.ambil
    cask.Response(
      PenjualanLogic.laporanCsv(PenjualanLogic.ringkasanPerTanaman(d.panen, d.penjualan)),
      headers = Seq(
        "Content-Type"        -> "text/csv; charset=utf-8",
        "Content-Disposition" -> "attachment; filename=\"laporan-agripanen.csv\""
      )
    )

  initialize()
