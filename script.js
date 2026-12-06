"use strict";

const rp  = n => new Intl.NumberFormat("id-ID", {style:"currency", currency:"IDR", maximumFractionDigits:0}).format(n || 0);
const num = (n, d = 2) => new Intl.NumberFormat("id-ID", {maximumFractionDigits:d}).format(n || 0);
const $   = s => document.querySelector(s);
const esc = s => String(s).replace(/[&<>"']/g, c => ({"&":"&amp;","<":"&lt;",">":"&gt;",'"':"&quot;","'":"&#39;"}[c]));

let state = null;

async function api(url, opts) {
  const res = await fetch(url, opts);
  let data = {};
  try { data = await res.json(); } catch (_) {}
  if (!res.ok) throw new Error(data.error || "Terjadi kesalahan pada server");
  return data;
}
const post = (url, body) => api(url, {method:"POST", headers:{"Content-Type":"application/json"}, body:JSON.stringify(body || {})});

function toast(msg, isErr = false) {
  const t = $("#toast");
  t.textContent = msg;
  t.className = "show" + (isErr ? " err" : "");
  clearTimeout(toast.timer);
  toast.timer = setTimeout(() => t.className = "", 2600);
}

function badge(status) {
  const cls = {"Sangat Layak":"b-sangat","Layak":"b-layak","BEP":"b-bep","Rugi":"b-rugi"}[status] || "b-none";
  return `<span class="badge ${cls}">${esc(status)}</span>`;
}
const signed = n => `<span class="${n >= 0 ? "pos" : "neg"}">${rp(n)}</span>`;

/* ---------- Navigasi ---------- */
document.querySelectorAll("#nav button").forEach(b => b.addEventListener("click", () => {
  document.querySelectorAll("#nav button").forEach(x => x.classList.toggle("active", x === b));
  document.querySelectorAll(".tab").forEach(t => t.classList.toggle("active", t.id === "tab-" + b.dataset.tab));
}));

/* ---------- Render ---------- */
function renderCards(r) {
  $("#c-biaya").textContent = rp(r.totalBiaya);
  $("#c-pendapatan").textContent = rp(r.totalPendapatan);
  $("#c-untung").innerHTML = signed(r.keuntunganBersih);
  $("#c-status").innerHTML = badge(r.statusProfit);
  $("#a-hpp").textContent = rp(r.hppPerKg) + " /kg";
  $("#a-margin").textContent = num(r.marginKeuntungan, 1) + " %";
  $("#a-status").innerHTML = badge(r.statusProfit);
}

function renderChart(tren) {
  const el = $("#chart");
  if (!tren.length) { el.innerHTML = '<p class="empty">Belum ada data penjualan.</p>'; return; }
  const W = 560, H = 230, pad = {l:56, r:10, t:14, b:44};
  const max = Math.max(...tren.map(t => t.omzet)) || 1;
  const bw = (W - pad.l - pad.r) / tren.length;
  let svg = `<svg viewBox="0 0 ${W} ${H}" role="img" aria-label="Grafik omzet">`;
  for (let i = 0; i <= 4; i++) {
    const y = pad.t + (H - pad.t - pad.b) * (1 - i / 4);
    svg += `<line x1="${pad.l}" x2="${W - pad.r}" y1="${y}" y2="${y}" stroke="#e2e9e0"/>`;
    svg += `<text x="${pad.l - 6}" y="${y + 4}" font-size="10" text-anchor="end" fill="#6b7a6d">${num(max * i / 4 / 1000, 0)}k</text>`;
  }
  tren.forEach((t, i) => {
    const h = (H - pad.t - pad.b) * t.omzet / max;
    const x = pad.l + i * bw + bw * 0.15, w = bw * 0.7, y = H - pad.b - h;
    svg += `<rect x="${x}" y="${y}" width="${w}" height="${h}" rx="4" fill="#2e7d32"><title>${esc(t.tanggal)}: ${rp(t.omzet)}</title></rect>`;
    svg += `<text x="${x + w / 2}" y="${H - pad.b + 16}" font-size="10" text-anchor="middle" fill="#6b7a6d">${esc(t.tanggal.slice(5))}</text>`;
  });
  el.innerHTML = svg + "</svg>";
}

function renderRecent(list) {
  const el = $("#recent");
  if (!list.length) { el.innerHTML = '<p class="empty">Belum ada transaksi.</p>'; return; }
  el.innerHTML = list.slice(-5).reverse().map(t =>
    `<div class="recent-item"><div>${esc(t.idPenjualan)} · ${esc(t.idProduksi)}<small>${esc(t.tanggal)} · ${num(t.jumlahKg)} kg × ${rp(t.hargaPerKg)}</small></div><strong>${rp(t.omzet)}</strong></div>`
  ).join("");
}

function renderProduksi(list) {
  const el = $("#tbl-produksi");
  if (!list.length) { el.innerHTML = '<tr><td class="empty">Belum ada data produksi.</td></tr>'; return; }
  el.innerHTML = `<tr><th>ID</th><th class="num">Lahan (m²)</th><th class="num">Panen (kg)</th><th class="num">Benih</th><th class="num">Pupuk</th><th class="num">Tenaga Kerja</th><th class="num">Lain</th><th class="num">Total Biaya</th><th></th></tr>` +
    list.map(p => `<tr><td>${esc(p.idProduksi)}</td><td class="num">${num(p.luasLahanM2)}</td><td class="num">${num(p.hasilPanenKg)}</td><td class="num">${rp(p.biayaBenih)}</td><td class="num">${rp(p.biayaPupuk)}</td><td class="num">${rp(p.biayaTenagaKerja)}</td><td class="num">${rp(p.biayaLain)}</td><td class="num"><strong>${rp(p.totalBiaya)}</strong></td><td><button class="btn del" data-del-produksi="${esc(p.idProduksi)}">Hapus</button></td></tr>`).join("");
}

function renderPenjualan(list) {
  const el = $("#tbl-penjualan");
  if (!list.length) { el.innerHTML = '<tr><td class="empty">Belum ada data penjualan.</td></tr>'; return; }
  el.innerHTML = `<tr><th>ID</th><th>Produksi</th><th>Tanggal</th><th class="num">Jumlah (kg)</th><th class="num">Harga/kg</th><th class="num">Omzet</th><th></th></tr>` +
    list.slice().reverse().map(t => `<tr><td>${esc(t.idPenjualan)}</td><td>${esc(t.idProduksi)}</td><td>${esc(t.tanggal)}</td><td class="num">${num(t.jumlahKg)}</td><td class="num">${rp(t.hargaPerKg)}</td><td class="num"><strong>${rp(t.omzet)}</strong></td><td><button class="btn del" data-del-penjualan="${esc(t.idPenjualan)}">Hapus</button></td></tr>`).join("");
}

function renderSelect(perProduksi) {
  const sel = $("#sel-produksi"), cur = sel.value;
  sel.innerHTML = perProduksi.length
    ? perProduksi.map(p => `<option value="${esc(p.idProduksi)}">${esc(p.idProduksi)} (sisa ${num(p.sisaKg)} kg)</option>`).join("")
    : '<option value="">Belum ada produksi</option>';
  if (cur) sel.value = cur;
}

function renderAnalisis(perProduksi) {
  const el = $("#tbl-analisis");
  if (!perProduksi.length) { el.innerHTML = '<tr><td class="empty">Belum ada data.</td></tr>'; return; }
  el.innerHTML = `<tr><th>Produksi</th><th class="num">Biaya</th><th class="num">Pendapatan</th><th class="num">Keuntungan</th><th class="num">HPP/kg</th><th class="num">Margin</th><th class="num">Terjual (kg)</th><th class="num">Sisa (kg)</th><th>Status</th></tr>` +
    perProduksi.map(p => { const a = p.analisis;
      return `<tr><td>${esc(p.idProduksi)}</td><td class="num">${rp(a.totalBiaya)}</td><td class="num">${rp(a.totalPendapatan)}</td><td class="num">${signed(a.keuntunganBersih)}</td><td class="num">${rp(a.hppPerKg)}</td><td class="num">${num(a.marginKeuntungan, 1)}%</td><td class="num">${num(p.terjualKg)}</td><td class="num">${num(p.sisaKg)}</td><td>${badge(a.statusProfit)}</td></tr>`; }).join("");
}

function renderLaporan(l) {
  const r = l.ringkasan;
  $("#a-periode").textContent = l.periode;
  $("#laporan").innerHTML = `<div class="report">
    <div>Periode</div><div>${esc(l.periode)}</div>
    <div>Jumlah catatan produksi</div><div>${l.jumlahProduksi}</div>
    <div>Jumlah transaksi penjualan</div><div>${l.jumlahPenjualan}</div>
    <div class="sep"></div><div class="sep"></div>
    <div>Total pendapatan</div><div>${rp(r.totalPendapatan)}</div>
    <div>Total biaya produksi</div><div>${rp(r.totalBiaya)}</div>
    <div>Keuntungan / (Kerugian)</div><div>${signed(r.keuntunganBersih)}</div>
    <div>HPP per kg</div><div>${rp(r.hppPerKg)}</div>
    <div>Margin keuntungan</div><div>${num(r.marginKeuntungan, 1)}%</div>
    <div>Evaluasi</div><div>${badge(r.statusProfit)}</div></div>`;
}

async function muat() {
  state = await api("/api/dashboard");
  renderCards(state.ringkasan);
  renderChart(state.tren);
  renderRecent(state.penjualan);
  renderProduksi(state.produksi);
  renderPenjualan(state.penjualan);
  renderSelect(state.perProduksi);
  renderAnalisis(state.perProduksi);
  renderLaporan(state.laporan);
  hitungProyeksi();
}

/* ---------- Form Produksi ---------- */
const formProduksi = $("#form-produksi");
const prevBiaya = () => {
  const f = new FormData(formProduksi);
  const total = ["biayaBenih","biayaPupuk","biayaTenagaKerja","biayaLain"].reduce((s, k) => s + (parseFloat(f.get(k)) || 0), 0);
  $("#prev-biaya").textContent = rp(total);
};
formProduksi.addEventListener("input", prevBiaya);
formProduksi.addEventListener("submit", async e => {
  e.preventDefault();
  const body = Object.fromEntries(new FormData(formProduksi));
  try { await post("/api/produksi", body); formProduksi.reset(); prevBiaya(); toast("Produksi tersimpan ✔"); await muat(); }
  catch (err) { toast(err.message, true); }
});

/* ---------- Form Penjualan ---------- */
const formPenjualan = $("#form-penjualan");
$("#inp-tanggal").value = new Date().toISOString().slice(0, 10);
const prevOmzet = () => {
  const f = new FormData(formPenjualan);
  const omzet = (parseFloat(f.get("jumlahKg")) || 0) * (parseFloat(f.get("hargaPerKg")) || 0);
  $("#prev-omzet").textContent = rp(omzet);
  $("#prev-diskon").textContent = omzet >= 2000000 ? `(estimasi potongan grosir 5%: ${rp(omzet * 0.05)})` : "";
};
formPenjualan.addEventListener("input", prevOmzet);
formPenjualan.addEventListener("submit", async e => {
  e.preventDefault();
  const body = Object.fromEntries(new FormData(formPenjualan));
  try { await post("/api/penjualan", body); formPenjualan.querySelectorAll("input[type=number]").forEach(i => i.value = ""); prevOmzet(); toast("Penjualan tersimpan ✔"); await muat(); }
  catch (err) { toast(err.message, true); }
});

/* ---------- Hapus ---------- */
document.addEventListener("click", async e => {
  const dp = e.target.dataset.delProduksi, dj = e.target.dataset.delPenjualan;
  if (!dp && !dj) return;
  if (!confirm(dp ? `Hapus ${dp} beserta seluruh penjualannya?` : `Hapus transaksi ${dj}?`)) return;
  try { await post(dp ? "/api/produksi/hapus" : "/api/penjualan/hapus", {id: dp || dj}); toast("Data dihapus"); await muat(); }
  catch (err) { toast(err.message, true); }
});

/* ---------- Proyeksi ---------- */
async function hitungProyeksi() {
  const f = new FormData($("#form-proyeksi"));
  try {
    const p = await api(`/api/proyeksi?persen=${encodeURIComponent(f.get("persen"))}&periode=${encodeURIComponent(f.get("periode"))}`);
    $("#proyeksi").innerHTML = `<p>Keuntungan awal: <strong>${signed(p.keuntunganAwal)}</strong> · Total proyeksi ${p.periode} siklus: <strong>${signed(p.total)}</strong></p>
      <div class="scroll"><table><tr><th>Siklus</th>${p.perPeriode.map((_, i) => `<th class="num">${i + 1}</th>`).join("")}</tr>
      <tr><td>Keuntungan</td>${p.perPeriode.map(v => `<td class="num">${rp(v)}</td>`).join("")}</tr></table></div>`;
  } catch (err) { $("#proyeksi").innerHTML = `<p class="neg">${esc(err.message)}</p>`; }
}
$("#form-proyeksi").addEventListener("submit", e => { e.preventDefault(); hitungProyeksi(); });

$("#btn-contoh").addEventListener("click", async () => {
  if (!confirm("Semua data saat ini akan diganti dengan data contoh. Lanjutkan?")) return;
  try { await post("/api/contoh"); toast("Data contoh dimuat"); await muat(); } catch (err) { toast(err.message, true); }
});

muat().catch(err => toast(err.message, true));
