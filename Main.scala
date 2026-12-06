//> using scala 3.3.4
//> using dep com.lihaoyi::cask:0.9.4
//> using mainClass panenku.Main
// Jalankan dari folder ini:  scala-cli run .   (lalu buka http://localhost:8080)

package panenku

import java.time.LocalDate
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}
import scala.annotation.tailrec
import scala.util.Try

// ---------------------------------------------------------------------
// DOMAIN LAYER – Models
// ---------------------------------------------------------------------
/** Model data immutable (case class). Perubahan dilakukan dengan .copy(...) */
final case class DataProduksiBiaya(
    idProduksi: String,
    luasLahanM2: Double,
    hasilPanenKg: Double,
    biayaBenih: Double,
    biayaPupuk: Double,
    biayaTenagaKerja: Double,
    biayaLain: Double
)

final case class TransaksiPenjualan(
    idPenjualan: String,
    idProduksi: String,
    jumlahKg: Double,
    hargaPerKg: Double,
    tanggal: String
)
      
final case class AnalisisKeuntungan(
    idAnalisis: String,
    totalBiaya: Double,
    totalPendapatan: Double,
    keuntunganBersih: Double,
    hppPerKg: Double,
    marginKeuntungan: Double,
    statusProfit: String
)

final case class LaporanKeuangan(
    periode: String,
    daftarProduksi: List[DataProduksiBiaya],
    daftarPenjualan: List[TransaksiPenjualan],
    ringkasanAnalisis: AnalisisKeuntungan
)

/** Input mentah dari pengguna (belum punya ID). */
final case class ProduksiInput(
    luasLahanM2: Double,
    hasilPanenKg: Double,
    biayaBenih: Double,
    biayaPupuk: Double,
    biayaTenagaKerja: Double,
    biayaLain: Double
)

final case class PenjualanInput(
    idProduksi: String,
    jumlahKg: Double,
    hargaPerKg: Double,
    tanggal: String
)

// ---------------------------------------------------------------------
// DOMAIN LAYER – AnalysisEngine (fungsi murni)
// ---------------------------------------------------------------------
/** Domain Layer: seluruh logika bisnis berupa fungsi murni (tanpa efek samping). */
object AnalysisEngine:

  // ===== 1. PURE FUNCTION (6 fungsi murni) =====
  def hitungTotalBiayaProduksi(bBenih: Double, bPupuk: Double, bKerja: Double, bLain: Double): Double =
    bBenih + bPupuk + bKerja + bLain

  def hitungTotalPendapatan(jumlahKg: Double, hargaPerKg: Double): Double =
    jumlahKg * hargaPerKg

  def hitungKeuntunganBersih(totalPendapatan: Double, totalBiaya: Double): Double =
    totalPendapatan - totalBiaya

  def hitungHargaPokokProduksi(totalBiaya: Double, totalPanenKg: Double): Double =
    if totalPanenKg > 0.0 then totalBiaya / totalPanenKg else 0.0

  def hitungMarginKeuntungan(keuntungan: Double, totalPendapatan: Double): Double =
    if totalPendapatan > 0.0 then (keuntungan / totalPendapatan) * 100.0 else 0.0

  def evaluasiKelayakanUsaha(margin: Double): String =
    if margin >= 20.0 then "Sangat Layak"
    else if margin > 0.0 then "Layak"
    else if margin == 0.0 then "BEP"
    else "Rugi"

  // ===== 3. FIRST-CLASS FUNCTION =====
  /** Fungsi disimpan dalam variabel: potongan 5% untuk omzet besar. */
  val hitungDiskonGrosir: Double => Double =
    omzet => if omzet >= 2000000.0 then omzet * 0.05 else 0.0

  // ===== 4. LAMBDA EXPRESSION =====
  val omzetTransaksi: TransaksiPenjualan => Double =
    t => hitungTotalPendapatan(t.jumlahKg, t.hargaPerKg)

  def transaksiBesar(list: List[TransaksiPenjualan], batas: Double = 1000000.0): List[TransaksiPenjualan] =
    list.filter(p => p.jumlahKg * p.hargaPerKg > batas)

  // ===== 5. HIGHER-ORDER FUNCTION =====
  def olahTransaksi(
      list: List[TransaksiPenjualan],
      predikat: TransaksiPenjualan => Boolean,
      transform: TransaksiPenjualan => Double
  ): List[Double] =
    list.filter(predikat).map(transform)

  // ===== 6. FUNCTION COMPOSITION (andThen) =====
  val hitungTotalBiayaFn: DataProduksiBiaya => Double =
    p => hitungTotalBiayaProduksi(p.biayaBenih, p.biayaPupuk, p.biayaTenagaKerja, p.biayaLain)

  def hitungHPPPerBiaya(panenKg: Double): Double => Double =
    totalBiaya => hitungHargaPokokProduksi(totalBiaya, panenKg)

  val hitungHPPDirect: DataProduksiBiaya => Double =
    p => hitungTotalBiayaFn.andThen(hitungHPPPerBiaya(p.hasilPanenKg))(p)

  // ===== 7. FUNCTION CHAINING + 8. OPERASI KOLEKSI =====
  /** filter -> map -> foldLeft */
  def totalOmzetGradeA(list: List[TransaksiPenjualan], minHarga: Double = 25000.0): Double =
    list.filter(_.hargaPerKg >= minHarga).map(p => p.jumlahKg * p.hargaPerKg).foldLeft(0.0)(_ + _)

  def trenOmzetHarian(list: List[TransaksiPenjualan]): List[(String, Double)] =
    list.groupBy(_.tanggal).toList.sortBy(_._1).map((tgl, trx) => tgl -> trx.map(omzetTransaksi).sum)

  def terjualPerProduksi(list: List[TransaksiPenjualan]): Map[String, Double] =
    list.groupBy(_.idProduksi).view.mapValues(_.map(_.jumlahKg).sum).toMap

  // ===== 9. REKURSI =====
  /** Daftar proyeksi keuntungan tiap siklus (rekursi biasa). */
  def proyeksiPerPeriode(keuntunganAwal: Double, persen: Double, periode: Int): List[Double] =
    if periode <= 0 then Nil
    else keuntunganAwal :: proyeksiPerPeriode(keuntunganAwal * (1.0 + persen / 100.0), persen, periode - 1)

  /** Total proyeksi kumulatif (tail recursion dengan akumulator). */
  def hitungProyeksiKeuntunganKumulatif(keuntunganAwal: Double, persenPertumbuhan: Double, periodeSiklus: Int): Double =
    @tailrec
    def loop(sisa: Int, saatIni: Double, acc: Double): Double =
      if sisa <= 0 then acc
      else loop(sisa - 1, saatIni * (1.0 + persenPertumbuhan / 100.0), acc + saatIni)
    loop(math.max(periodeSiklus, 1), keuntunganAwal, 0.0)

  // ===== Analisis gabungan =====
  def analisis(
      id: String,
      produksi: List[DataProduksiBiaya],
      penjualan: List[TransaksiPenjualan]
  ): AnalisisKeuntungan =
    val totalBiaya = produksi.map(hitungTotalBiayaFn).foldLeft(0.0)(_ + _)
    val pendapatan = penjualan.map(omzetTransaksi).foldLeft(0.0)(_ + _)
    val panenKg    = produksi.map(_.hasilPanenKg).foldLeft(0.0)(_ + _)
    val untung     = hitungKeuntunganBersih(pendapatan, totalBiaya)
    val margin     = hitungMarginKeuntungan(untung, pendapatan)
    val status     = if penjualan.isEmpty then "Belum Ada Penjualan" else evaluasiKelayakanUsaha(margin)
    AnalisisKeuntungan(id, totalBiaya, pendapatan, untung, hitungHargaPokokProduksi(totalBiaya, panenKg), margin, status)

// ---------------------------------------------------------------------
// DOMAIN LAYER – Validator
// ---------------------------------------------------------------------
/** Validasi murni: mengembalikan Either, tidak melempar exception. */
object Validator:

  private def valid(x: Double): Boolean = x.isFinite

  def validasiProduksi(in: ProduksiInput): Either[String, ProduksiInput] =
    val biaya = List(
      "Biaya benih"        -> in.biayaBenih,
      "Biaya pupuk"        -> in.biayaPupuk,
      "Biaya tenaga kerja" -> in.biayaTenagaKerja,
      "Biaya lain"         -> in.biayaLain
    )
    if !valid(in.luasLahanM2) || in.luasLahanM2 <= 0 then Left("Luas lahan harus lebih dari 0")
    else if !valid(in.hasilPanenKg) || in.hasilPanenKg < 0 then Left("Hasil panen tidak boleh negatif")
    else
      biaya.find((_, v) => !valid(v) || v < 0) match
        case Some((nama, _)) => Left(s"$nama tidak boleh negatif")
        case None            => Right(in)

  def validasiPenjualan(
      in: PenjualanInput,
      daftarProduksi: List[DataProduksiBiaya],
      daftarPenjualan: List[TransaksiPenjualan]
  ): Either[String, PenjualanInput] =
    daftarProduksi.find(_.idProduksi == in.idProduksi) match
      case None => Left("Data produksi tidak ditemukan. Catat produksi terlebih dahulu")
      case Some(prod) =>
        val terjual = daftarPenjualan.filter(_.idProduksi == in.idProduksi).map(_.jumlahKg).sum
        val sisa    = prod.hasilPanenKg - terjual
        if !valid(in.jumlahKg) || in.jumlahKg <= 0 then Left("Jumlah terjual harus lebih dari 0")
        else if !valid(in.hargaPerKg) || in.hargaPerKg <= 0 then Left("Harga jual per kg tidak valid")
        else if Try(LocalDate.parse(in.tanggal)).isFailure then Left("Tanggal tidak valid (format yyyy-MM-dd)")
        else if in.jumlahKg > sisa + 1e-9 then Left(f"Jumlah melebihi sisa panen ($sisa%.2f kg)")
        else Right(in)

// ---------------------------------------------------------------------
// DATA LAYER – In-Memory Repository
// ---------------------------------------------------------------------
/** Data Layer: koleksi immutable Scala yang dibungkus AtomicReference (tanpa database eksternal). */
final class InMemoryRepository:
  private val produksiRef  = AtomicReference(List.empty[DataProduksiBiaya])
  private val penjualanRef = AtomicReference(List.empty[TransaksiPenjualan])
  private val produksiSeq  = AtomicInteger(0)
  private val penjualanSeq = AtomicInteger(0)

  def semuaProduksi(): List[DataProduksiBiaya]   = produksiRef.get()
  def semuaPenjualan(): List[TransaksiPenjualan] = penjualanRef.get()

  def simpanProduksi(buat: String => DataProduksiBiaya): DataProduksiBiaya =
    val baru = buat(f"P-${produksiSeq.incrementAndGet()}%03d")
    produksiRef.updateAndGet(_ :+ baru)
    baru

  def simpanPenjualan(buat: String => TransaksiPenjualan): TransaksiPenjualan =
    val baru = buat(f"S-${penjualanSeq.incrementAndGet()}%03d")
    penjualanRef.updateAndGet(_ :+ baru)
    baru

  def hapusProduksi(id: String): Boolean =
    val ada = produksiRef.get().exists(_.idProduksi == id)
    produksiRef.updateAndGet(_.filterNot(_.idProduksi == id))
    penjualanRef.updateAndGet(_.filterNot(_.idProduksi == id))
    ada

  def hapusPenjualan(id: String): Boolean =
    val ada = penjualanRef.get().exists(_.idPenjualan == id)
    penjualanRef.updateAndGet(_.filterNot(_.idPenjualan == id))
    ada

  def kosongkan(): Unit =
    produksiRef.set(Nil); penjualanRef.set(Nil)
    produksiSeq.set(0); penjualanSeq.set(0)

// ---------------------------------------------------------------------
// APPLICATION LAYER – Service
// ---------------------------------------------------------------------
final case class AnalisisPerProduksi(
    idProduksi: String,
    analisis: AnalisisKeuntungan,
    terjualKg: Double,
    sisaKg: Double
)
final case class TrenHarian(tanggal: String, omzet: Double)
final case class Dashboard(
    produksi: List[DataProduksiBiaya],
    penjualan: List[TransaksiPenjualan],
    ringkasan: AnalisisKeuntungan,
    perProduksi: List[AnalisisPerProduksi],
    tren: List[TrenHarian],
    laporan: LaporanKeuangan
)
final case class Proyeksi(keuntunganAwal: Double, persen: Double, periode: Int, perPeriode: List[Double], total: Double)

/** Application Layer: mengkoordinasikan validasi, fungsi murni domain, dan repository. */
final class PanenkuService(repo: InMemoryRepository):
  import AnalysisEngine.*

  def tambahProduksi(in: ProduksiInput): Either[String, DataProduksiBiaya] =
    Validator.validasiProduksi(in).map { v =>
      repo.simpanProduksi(id =>
        DataProduksiBiaya(id, v.luasLahanM2, v.hasilPanenKg, v.biayaBenih, v.biayaPupuk, v.biayaTenagaKerja, v.biayaLain)
      )
    }

  def tambahPenjualan(in: PenjualanInput): Either[String, TransaksiPenjualan] =
    Validator.validasiPenjualan(in, repo.semuaProduksi(), repo.semuaPenjualan()).map { v =>
      repo.simpanPenjualan(id => TransaksiPenjualan(id, v.idProduksi, v.jumlahKg, v.hargaPerKg, v.tanggal))
    }

  def hapusProduksi(id: String): Either[String, Unit] =
    if repo.hapusProduksi(id) then Right(()) else Left("Data produksi tidak ditemukan")

  def hapusPenjualan(id: String): Either[String, Unit] =
    if repo.hapusPenjualan(id) then Right(()) else Left("Data penjualan tidak ditemukan")

  def dashboard(): Dashboard =
    val produksi  = repo.semuaProduksi()
    val penjualan = repo.semuaPenjualan()
    val ringkasan = analisis("A-TOTAL", produksi, penjualan)
    val terjual   = terjualPerProduksi(penjualan)

    val perProduksi = produksi.map { p =>
      val jual = penjualan.filter(_.idProduksi == p.idProduksi)
      val kg   = terjual.getOrElse(p.idProduksi, 0.0)
      AnalisisPerProduksi(p.idProduksi, analisis(s"A-${p.idProduksi}", List(p), jual), kg, p.hasilPanenKg - kg)
    }

    val tren = trenOmzetHarian(penjualan).map((t, o) => TrenHarian(t, o))
    val periode =
      penjualan.map(_.tanggal).sorted match
        case Nil  => "Belum ada penjualan"
        case list => s"${list.head} s/d ${list.last}"

    Dashboard(produksi, penjualan, ringkasan, perProduksi, tren, LaporanKeuangan(periode, produksi, penjualan, ringkasan))

  def proyeksi(persen: Double, periode: Int): Either[String, Proyeksi] =
    if !persen.isFinite || persen < -100.0 || persen > 1000.0 then Left("Persentase pertumbuhan tidak valid")
    else if periode < 1 || periode > 60 then Left("Periode harus antara 1 sampai 60 siklus")
    else
      val awal = analisis("A-TOTAL", repo.semuaProduksi(), repo.semuaPenjualan()).keuntunganBersih
      Right(
        Proyeksi(awal, persen, periode, proyeksiPerPeriode(awal, persen, periode),
          hitungProyeksiKeuntunganKumulatif(awal, persen, periode))
      )

  /** Muat data contoh agar dashboard tidak kosong saat pertama dijalankan. */
  def muatDataContoh(): Unit =
    repo.kosongkan()
    val hasil =
      for
        p1 <- tambahProduksi(ProduksiInput(1000.0, 500.0, 500000.0, 750000.0, 1000000.0, 250000.0))
        p2 <- tambahProduksi(ProduksiInput(2000.0, 900.0, 900000.0, 1200000.0, 1800000.0, 400000.0))
        _  <- tambahPenjualan(PenjualanInput(p1.idProduksi, 200.0, 28000.0, "2026-05-02"))
        _  <- tambahPenjualan(PenjualanInput(p1.idProduksi, 150.0, 30000.0, "2026-05-09"))
        _  <- tambahPenjualan(PenjualanInput(p2.idProduksi, 400.0, 24000.0, "2026-05-16"))
      yield ()
    hasil.left.foreach(e => System.err.println(s"Gagal memuat data contoh: $e"))

// ---------------------------------------------------------------------
// WEB LAYER – JSON Codec
// ---------------------------------------------------------------------
/** Konversi model <-> JSON (ujson bawaan Cask). */
object JsonCodec:
  private def s(x: String): ujson.Value = ujson.Str(x)
  private def n(x: Double): ujson.Value = ujson.Num(x)
  private def arr[A](xs: List[A])(f: A => ujson.Value): ujson.Value = ujson.Arr(xs.map(f)*)

  def produksi(p: DataProduksiBiaya): ujson.Value = ujson.Obj(
    "idProduksi"       -> s(p.idProduksi),
    "luasLahanM2"      -> n(p.luasLahanM2),
    "hasilPanenKg"     -> n(p.hasilPanenKg),
    "biayaBenih"       -> n(p.biayaBenih),
    "biayaPupuk"       -> n(p.biayaPupuk),
    "biayaTenagaKerja" -> n(p.biayaTenagaKerja),
    "biayaLain"        -> n(p.biayaLain),
    "totalBiaya"       -> n(AnalysisEngine.hitungTotalBiayaFn(p))
  )

  def penjualan(t: TransaksiPenjualan): ujson.Value = ujson.Obj(
    "idPenjualan" -> s(t.idPenjualan),
    "idProduksi"  -> s(t.idProduksi),
    "jumlahKg"    -> n(t.jumlahKg),
    "hargaPerKg"  -> n(t.hargaPerKg),
    "tanggal"     -> s(t.tanggal),
    "omzet"       -> n(AnalysisEngine.omzetTransaksi(t))
  )

  def analisis(a: AnalisisKeuntungan): ujson.Value = ujson.Obj(
    "idAnalisis"       -> s(a.idAnalisis),
    "totalBiaya"       -> n(a.totalBiaya),
    "totalPendapatan"  -> n(a.totalPendapatan),
    "keuntunganBersih" -> n(a.keuntunganBersih),
    "hppPerKg"         -> n(a.hppPerKg),
    "marginKeuntungan" -> n(a.marginKeuntungan),
    "statusProfit"     -> s(a.statusProfit)
  )

  def dashboard(d: Dashboard): ujson.Value = ujson.Obj(
    "produksi"  -> arr(d.produksi)(produksi),
    "penjualan" -> arr(d.penjualan)(penjualan),
    "ringkasan" -> analisis(d.ringkasan),
    "perProduksi" -> arr(d.perProduksi)(x =>
      ujson.Obj(
        "idProduksi" -> s(x.idProduksi),
        "analisis"   -> analisis(x.analisis),
        "terjualKg"  -> n(x.terjualKg),
        "sisaKg"     -> n(x.sisaKg)
      )
    ),
    "tren" -> arr(d.tren)(t => ujson.Obj("tanggal" -> s(t.tanggal), "omzet" -> n(t.omzet))),
    "laporan" -> ujson.Obj(
      "periode"   -> s(d.laporan.periode),
      "jumlahProduksi"  -> n(d.laporan.daftarProduksi.size.toDouble),
      "jumlahPenjualan" -> n(d.laporan.daftarPenjualan.size.toDouble),
      "ringkasan" -> analisis(d.laporan.ringkasanAnalisis)
    )
  )

  def proyeksi(p: Proyeksi): ujson.Value = ujson.Obj(
    "keuntunganAwal" -> n(p.keuntunganAwal),
    "persen"         -> n(p.persen),
    "periode"        -> n(p.periode.toDouble),
    "perPeriode"     -> arr(p.perPeriode)(n),
    "total"          -> n(p.total)
  )

  // ---------- parsing input ----------
  private def field(js: ujson.Value, key: String): Option[ujson.Value] =
    Try(js.obj.get(key)).toOption.flatten

  private def num(js: ujson.Value, key: String): Either[String, Double] =
    field(js, key) match
      case Some(ujson.Num(d)) => Right(d)
      case Some(ujson.Str(t)) => t.trim.toDoubleOption.toRight(s"Field '$key' harus berupa angka")
      case _                  => Left(s"Field '$key' wajib diisi")

  private def str(js: ujson.Value, key: String): Either[String, String] =
    field(js, key) match
      case Some(ujson.Str(t)) if t.trim.nonEmpty => Right(t.trim)
      case _                                     => Left(s"Field '$key' wajib diisi")

  private def baca(body: String): Either[String, ujson.Value] =
    Try(ujson.read(body)).toEither.left.map(_ => "Format JSON tidak valid")

  def parseProduksi(body: String): Either[String, ProduksiInput] =
    baca(body).flatMap { js =>
      for
        luas   <- num(js, "luasLahanM2")
        panen  <- num(js, "hasilPanenKg")
        benih  <- num(js, "biayaBenih")
        pupuk  <- num(js, "biayaPupuk")
        kerja  <- num(js, "biayaTenagaKerja")
        lain   <- num(js, "biayaLain")
      yield ProduksiInput(luas, panen, benih, pupuk, kerja, lain)
    }

  def parsePenjualan(body: String): Either[String, PenjualanInput] =
    baca(body).flatMap { js =>
      for
        id      <- str(js, "idProduksi")
        jumlah  <- num(js, "jumlahKg")
        harga   <- num(js, "hargaPerKg")
        tanggal <- str(js, "tanggal")
      yield PenjualanInput(id, jumlah, harga, tanggal)
    }

  def parseId(body: String): Either[String, String] =
    baca(body).flatMap(js => str(js, "id"))

// ---------------------------------------------------------------------
// WEB LAYER – Cask Routes
// ---------------------------------------------------------------------
/** Communication Layer: endpoint HTTP Cask. Hanya menerjemahkan HTTP <-> Service. */
class PanenkuRoutes(service: PanenkuService) extends cask.Routes:

  private val jsonHeader = Seq("Content-Type" -> "application/json; charset=utf-8")
  private val htmlHeader = Seq("Content-Type" -> "text/html; charset=utf-8")

  private def ok(v: ujson.Value): cask.Response[String] =
    cask.Response(ujson.write(v), 200, jsonHeader)

  private def gagal(kode: Int, pesan: String): cask.Response[String] =
    cask.Response(ujson.write(ujson.Obj("error" -> ujson.Str(pesan))), kode, jsonHeader)

  private def hasil[A](e: Either[String, A])(f: A => ujson.Value): cask.Response[String] =
    e.fold(gagal(400, _), a => ok(f(a)))

  private val pesanOk: Unit => ujson.Value = _ => ujson.Obj("ok" -> ujson.True)

  /** Membaca berkas frontend (index.html, style.css, script.js) dari folder kerja. */
  private def baca(nama: String): String =
    java.nio.file.Files.readString(java.nio.file.Path.of(nama))

  @cask.get("/")
  def index(): cask.Response[String] = cask.Response(baca("index.html"), 200, htmlHeader)

  @cask.get("/style.css")
  def css(): cask.Response[String] =
    cask.Response(baca("style.css"), 200, Seq("Content-Type" -> "text/css; charset=utf-8"))

  @cask.get("/script.js")
  def js(): cask.Response[String] =
    cask.Response(baca("script.js"), 200, Seq("Content-Type" -> "application/javascript; charset=utf-8"))

  @cask.get("/api/dashboard")
  def dashboard(): cask.Response[String] =
    ok(JsonCodec.dashboard(service.dashboard()))

  @cask.post("/api/produksi")
  def tambahProduksi(request: cask.Request): cask.Response[String] =
    val e = JsonCodec.parseProduksi(request.text()).flatMap(service.tambahProduksi)
    hasil(e)(JsonCodec.produksi)

  @cask.post("/api/produksi/hapus")
  def hapusProduksi(request: cask.Request): cask.Response[String] =
    hasil(JsonCodec.parseId(request.text()).flatMap(service.hapusProduksi))(pesanOk)

  @cask.post("/api/penjualan")
  def tambahPenjualan(request: cask.Request): cask.Response[String] =
    val e = JsonCodec.parsePenjualan(request.text()).flatMap(service.tambahPenjualan)
    hasil(e)(JsonCodec.penjualan)

  @cask.post("/api/penjualan/hapus")
  def hapusPenjualan(request: cask.Request): cask.Response[String] =
    hasil(JsonCodec.parseId(request.text()).flatMap(service.hapusPenjualan))(pesanOk)

  @cask.get("/api/proyeksi")
  def proyeksi(persen: Double = 5.0, periode: Int = 6): cask.Response[String] =
    hasil(service.proyeksi(persen, periode))(JsonCodec.proyeksi)

  @cask.post("/api/contoh")
  def contoh(): cask.Response[String] =
    service.muatDataContoh()
    ok(ujson.Obj("ok" -> ujson.True))

  initialize()

// ---------------------------------------------------------------------
// ENTRY POINT
// ---------------------------------------------------------------------
object Main extends cask.Main:
  private val repository = InMemoryRepository()
  private val service    = PanenkuService(repository)
  service.muatDataContoh()

  val allRoutes = Seq(PanenkuRoutes(service))

  override def host: String = "0.0.0.0"
  override def port: Int    = sys.env.get("PORT").flatMap(_.toIntOption).getOrElse(8080)
