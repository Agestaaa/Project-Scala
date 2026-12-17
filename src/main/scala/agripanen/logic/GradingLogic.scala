package agripanen.logic

import agripanen.model.*

/** Logika grading dan harga. Murni: tanpa I/O, tanpa var. */
object GradingLogic:

  /** < 5% reject = A, 5% sampai 15% = B, > 15% = C (dihitung dengan bilangan bulat agar batas tepat). */
  def gradeDari(jumlah: Int, reject: Int): Grade =
    if jumlah <= 0 then Grade.C
    else if reject * 100 < 5 * jumlah then Grade.A
    else if reject * 100 <= 15 * jumlah then Grade.B
    else Grade.C

  def tentukanGrade(b: PanenBatch): Grade = gradeDari(b.jumlah, b.reject)

  /** First-class function: tiap grade punya fungsi penyesuaian harga sendiri. */
  val strategiHarga: Map[Grade, Int => Int] = Map(
    Grade.A -> ((h: Int) => h),
    Grade.B -> ((h: Int) => h * 85 / 100),
    Grade.C -> ((h: Int) => h * 70 / 100)
  )

  def jumlahBersih(b: PanenBatch): Int = b.jumlah - b.reject

  def hargaEfektif(b: PanenBatch): Int = strategiHarga(b.grade)(b.harga)

  def hitungNilaiBatch(b: PanenBatch): Int = jumlahBersih(b) * hargaEfektif(b)
