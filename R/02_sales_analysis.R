# ==============================================================================
# 02_sales_analysis.R
# 売上分析 / Analisis Penjualan
#
# Tujuan : Menganalisis data penjualan dari berbagai sudut pandang
# 目的   : 売上データを多角的に分析する
# ==============================================================================

# ==============================================================================
# BAGIAN 1: AGREGASI DATA / データの集計
# ==============================================================================

# group_by(kolom) %>% summarise(...)
# → Mengelompokkan data lalu menghitung ringkasan per kelompok
# → データをグループ化して、グループごとの集計値を計算する
# Contoh / 例: group_by(月度) → hitung ringkasan untuk tiap bulan

# --- Ringkasan penjualan BULANAN / 月次売上サマリー ---
monthly_sales <- sales_data %>%

  # Kelompokkan berdasarkan bulan, tahun, dan nomor bulan
  # 月度・年・月でグループ化する
  group_by(月度, 年, 月) %>%

  summarise(
    # n() → Menghitung jumlah BARIS dalam kelompok
    # n() → グループ内の行数（件数）を数える
    取引件数 = n(),

    # sum(kolom) → Menjumlahkan semua nilai dalam kolom
    # sum(列) → 列のすべての値を合計する
    売上合計 = sum(割引後売上),

    # mean(kolom) → Menghitung rata-rata nilai dalam kolom
    # mean(列) → 列の値の平均を計算する
    平均売上 = mean(割引後売上),

    数量合計 = sum(数量),
    .groups  = "drop"   # Hapus pengelompokan setelah summarise / 集計後にグループ化を解除
  ) %>%

  # Urutkan berdasarkan kolom 月度 (format "YYYY-MM")
  # 月度列（"YYYY-MM"形式）で昇順に並べる
  arrange(月度) %>%

  mutate(
    # lag(kolom) → Mengambil nilai dari BARIS SEBELUMNYA
    # lag(列) → ひとつ前の行の値を取得する
    # Digunakan untuk hitung perubahan vs bulan lalu
    # 前月比の計算に使用する
    # Rumus / 計算式: (bulan_ini / bulan_lalu - 1) * 100
    前月比   = round((売上合計 / lag(売上合計) - 1) * 100, 1),

    # cumsum(kolom) → Menghitung AKUMULASI (jumlah kumulatif)
    # cumsum(列) → 累積合計を計算する
    # Contoh / 例: c(10,20,30) → c(10,30,60)
    累計売上 = cumsum(売上合計)
  )

# --- Penjualan per KOTA / 都市別売上 ---
city_sales <- sales_data %>%
  group_by(都市) %>%
  summarise(
    取引件数 = n(),
    売上合計 = sum(割引後売上),
    平均売上 = mean(割引後売上),
    .groups  = "drop"
  ) %>%

  # arrange(desc(kolom)) → Urutkan dari BESAR ke KECIL
  # arrange(desc(列)) → 降順（大きい順）で並べ替える
  arrange(desc(売上合計)) %>%

  mutate(
    # Hitung persentase kontribusi tiap kota / 各都市の構成比を計算
    # Rumus / 計算式: penjualan_kota / total_semua_kota * 100
    構成比     = round(売上合計 / sum(売上合計) * 100, 1),

    # cumsum untuk analisis Pareto (80/20 rule)
    # パレート分析（80/20ルール）のための累積構成比
    累計構成比 = cumsum(構成比)
  )

# --- Penjualan per KATEGORI / カテゴリ別売上 ---
category_sales <- sales_data %>%
  group_by(カテゴリ, 年) %>%    # Kelompok per kategori DAN tahun / カテゴリと年でグループ化
  summarise(
    取引件数 = n(),
    売上合計 = sum(割引後売上),
    数量合計 = sum(数量),
    .groups  = "drop"
  ) %>%
  arrange(年, desc(売上合計))   # Urutkan: tahun dulu, lalu penjualan terbesar / 年順、売上降順

# --- Penjualan per TENAGA PENJUAL / 担当者別売上 ---
rep_sales <- sales_data %>%
  group_by(担当者, 年) %>%
  summarise(
    取引件数 = n(),
    売上合計 = sum(割引後売上),
    平均単価 = mean(単価),        # Rata-rata harga per transaksi / 平均取引単価
    .groups  = "drop"
  ) %>%
  arrange(年, desc(売上合計))

# --- Analisis per JENIS PELANGGAN / 顧客区分別分析 ---
# Silang antara jenis pelanggan (法人/個人) dan kategori produk
# 顧客区分（法人/個人）と商品カテゴリのクロス集計
customer_sales <- sales_data %>%
  group_by(顧客区分, カテゴリ) %>%
  summarise(
    取引件数 = n(),
    売上合計 = sum(割引後売上),
    .groups  = "drop"
  )

# --- Perbandingan TAHUN KE TAHUN (YoY) / 前年同月比較 ---
yoy_comparison <- sales_data %>%
  group_by(年, 月) %>%
  summarise(
    売上合計 = sum(割引後売上),
    取引件数 = n(),
    .groups  = "drop"
  ) %>%

  # pivot_wider(names_from, values_from)
  # → Mengubah format data dari PANJANG ke LEBAR (long → wide)
  # → データ形式を縦長から横長に変換する（ロング→ワイド）
  # Sebelum / 変換前: satu baris per (bulan, tahun)
  # Sesudah / 変換後: satu baris per bulan, kolom terpisah per tahun
  pivot_wider(
    names_from  = 年,                         # Nilai kolom 年 jadi nama kolom baru
    values_from = c(売上合計, 取引件数),       # Nilai yang akan diperlebar
    names_sep   = "_"                          # Pemisah nama: "売上合計_2023", "売上合計_2024"
  ) %>%
  mutate(
    # Pertumbuhan YoY: (2024 / 2023 - 1) * 100
    # 前年比成長率: (2024年 / 2023年 - 1) * 100
    売上前年比 = round((売上合計_2024 / 売上合計_2023 - 1) * 100, 1)
  )

# ==============================================================================
# BAGIAN 2: MEMBUAT TEKS LAPORAN / レポートテキストの作成
# ==============================================================================

# Vektor teks untuk laporan / レポート用のテキストベクター
# c() digunakan terus untuk menambah baris laporan
# c()を繰り返してレポートの行を追加していく
report_lines <- c(
  "============================================================",
  "  売上分析レポート / Laporan Analisis Penjualan",
  # sprintf("format", nilai) → Format string dengan nilai dinamis
  # sprintf("フォーマット", 値) → 動的な値を文字列に埋め込む
  # Sys.time() → Waktu sistem saat ini / 現在のシステム時刻
  # format(waktu, "%Y年%m月%d日") → Format tanggal ke gaya Jepang
  sprintf("  出力日時 / Tanggal Cetak: %s",
          format(Sys.time(), "%Y年%m月%d日 %H:%M")),
  "============================================================",
  "",
  "【年間売上サマリー / Ringkasan Penjualan Tahunan】",
  ""
)

# Hitung ringkasan tahunan / 年次サマリーの計算
annual_summary <- sales_data %>%
  group_by(年) %>%
  summarise(
    総売上   = sum(割引後売上),
    取引件数 = n(),
    平均売上 = mean(割引後売上),
    .groups  = "drop"
  )

# for (i in 1:n) { ... }
# → Perulangan: jalankan kode sebanyak n kali dengan i = 1, 2, 3, ...
# → ループ: i = 1, 2, 3, ... と変えながらコードをn回繰り返す
for (i in 1:nrow(annual_summary)) {
  # c(vektor_lama, baris_baru) → Tambahkan baris ke vektor yang ada
  # c(既存ベクター, 新しい行) → 既存のベクターに行を追加する
  report_lines <- c(report_lines,
    sprintf("  %d年 / Tahun %d:", annual_summary$年[i], annual_summary$年[i]),
    # format(angka, big.mark=",") → Tambahkan pemisah ribuan: 1,234,567
    # format(数値, big.mark=",") → 千区切りを追加する: 1,234,567
    sprintf("    Total Penjualan / 総売上   : ¥%s",
            format(round(annual_summary$総売上[i]), big.mark = ",")),
    sprintf("    Jumlah Transaksi / 取引件数: %s 件",
            format(annual_summary$取引件数[i], big.mark = ",")),
    sprintf("    Rata-rata / 平均売上       : ¥%s",
            format(round(annual_summary$平均売上[i]), big.mark = ",")),
    ""
  )
}

# Tambahkan ranking kota ke laporan / レポートに都市ランキングを追加
report_lines <- c(report_lines,
  "【都市別売上ランキング / Ranking Penjualan per Kota】", "")

for (i in 1:nrow(city_sales)) {
  report_lines <- c(report_lines,
    sprintf("  %d. %s  ¥%s  (Kontribusi/構成比: %s%%)",
            i, city_sales$都市[i],
            format(round(city_sales$売上合計[i]), big.mark = ","),
            city_sales$構成比[i])
  )
}

# Tambahkan ranking sales 2024 / 2024年担当者ランキングを追加
report_lines <- c(report_lines, "",
  "【担当者別売上ランキング 2024 / Ranking Tenaga Penjual 2024】", "")

# filter(kondisi) → Menyaring baris yang memenuhi kondisi saja
# filter(条件) → 条件を満たす行だけを残す
# head(n) → Ambil n baris pertama saja / 先頭n行だけ取得する
top_reps_2024 <- rep_sales %>%
  filter(年 == 2024) %>%
  arrange(desc(売上合計)) %>%
  head(6)

for (i in 1:nrow(top_reps_2024)) {
  report_lines <- c(report_lines,
    sprintf("  %d. %s  ¥%s  (%d transaksi/件)",
            i, top_reps_2024$担当者[i],
            format(round(top_reps_2024$売上合計[i]), big.mark = ","),
            top_reps_2024$取引件数[i])
  )
}

# writeLines(vektor_teks, "path/file.txt")
# → Menulis vektor teks ke file, satu elemen per baris
# → テキストベクターをファイルに書き込む（1要素=1行）
writeLines(report_lines, "output/reports/sales_report.txt")

cat("  ✓ Analisis bulanan selesai / 月次売上集計完了\n")
cat("  ✓ Analisis kota, kategori, tenaga penjual selesai / 都市・カテゴリ・担当者別分析完了\n")
cat("  ✓ Laporan disimpan / レポート保存: output/reports/sales_report.txt\n")
