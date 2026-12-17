package agripanen

import agripanen.io.Repository
import agripanen.web.Routes

/** Titik masuk: memuat data awal lalu menjalankan server Cask di http://localhost:8080 */
object Main extends cask.Main:
  val allRoutes = Seq(Routes)

  override def host: String = "localhost"
  override def port: Int    = 8080

  override def main(args: Array[String]): Unit =
    Repository.ambil // memuat berkas JSON di folder data (atau membuat data simulasi awal)
    super.main(args)
