# ==============================================================================
# 05_financial.R
# 財務分析 / Analisis Keuangan
#
# Tujuan : Menganalisis laporan laba rugi, tren, dan break-even point
# 目的   : 損益・トレンド・損益分岐点を分析する
# ==============================================================================

# ==============================================================================
# BAGIAN 1: PERSIAPAN DATA KEUANGAN / 財務データの準備
# ==============================================================================

# Tambahkan kolom tahun dan bulan dari kolom 年月
# 年月列から年と月の列を追加する
finance_data <- finance_data %>%
  mutate(
    # substr(teks, awal, akhir) → Ambil sebagian karakter dari teks
    # substr(テキスト, 開始, 終了) → テキストの一部を取り出す
    # Contoh / 例: substr("2024-03", 1, 4) → "2024"
    # as.integer() → Ubah teks menjadi bilangan bulat
    # as.integer() → テキストを整数に変換する
    年 = as.integer(substr(年月, 1, 4)),   # Ambil 4 karakter pertama = tahun / 最初の4文字=年
    月 = as.integer(substr(年月, 6, 7))    # Ambil karakter ke-6 sampai 7 = bulan / 6〜7文字目=月
  )

# ==============================================================================
# BAGIAN 2: ANALISIS KEUANGAN / 財務分析
# ==============================================================================

# --- Ringkasan keuangan TAHUNAN / 年次財務サマリー ---
annual_finance <- finance_data %>%
  group_by(年) %>%
  summarise(
    # sum() → Jumlahkan nilai seluruh bulan dalam setahun
    # sum() → 1年分の月次データを合計する
    売上高合計     = sum(売上高),          # Total pendapatan tahunan / 年間総売上高
    売上原価合計   = sum(売上原価),        # Total harga pokok tahunan / 年間総売上原価
    販管費合計     = sum(販管費),          # Total biaya operasional / 年間総販管費
    売上総利益合計 = sum(売上総利益),      # Total laba kotor / 年間総売上総利益
    営業利益合計   = sum(営業利益),        # Total laba operasional / 年間総営業利益
    経常利益合計   = sum(経常利益),        # Total laba bersih / 年間総経常利益

    # mean() → Rata-rata dari semua bulan dalam setahun
    # mean() → 1年間の月次平均を計算する
    平均粗利率     = round(mean(粗利率), 1),
    平均営業利益率 = round(mean(営業利益率), 1),
    .groups        = "drop"
  )

# --- Tren BULANAN / 月次トレンド ---
monthly_finance <- finance_data %>%
  arrange(年月) %>%     # Urutkan dari bulan paling lama / 古い月から順に並べる
  mutate(
    # lag(kolom) → Nilai dari baris SEBELUMNYA
    # lag(列) → ひとつ前の行の値（前月の値）
    # Rumus pertumbuhan: (bulan_ini / bulan_lalu - 1) * 100
    # 成長率の計算式: (今月 / 先月 - 1) * 100
    売上成長率   = round((売上高   / lag(売上高)   - 1) * 100, 1),
    利益成長率   = round((営業利益 / lag(営業利益) - 1) * 100, 1),

    # ave(kolom, kelompok, FUN=fungsi)
    # → Terapkan fungsi per kelompok, hasilnya sama panjang dengan data asli
    # → グループごとに関数を適用し、元のデータと同じ長さの結果を返す
    # Digunakan untuk kumulatif per tahun (reset tiap tahun baru)
    # 年度ごとに累計をリセットするために使用する
    # cumsum = cumulative sum = jumlah kumulatif berjalan
    年累計売上   = ave(売上高, 年, FUN = cumsum)
  )

# --- Perbandingan TAHUN KE TAHUN / 前年比較 ---
yoy_finance <- finance_data %>%
  group_by(月) %>%
  summarise(
    # Conditional sum: sum hanya baris yang tahunnya = 2023
    # 条件付きsum: 年が2023の行だけを合計する
    # Contoh / 例: sum(売上高[年 == 2023]) = jumlah penjualan 2023 untuk bulan ini
    売上高_2023   = sum(売上高[年 == 2023]),
    売上高_2024   = sum(売上高[年 == 2024]),
    営業利益_2023 = sum(営業利益[年 == 2023]),
    営業利益_2024 = sum(営業利益[年 == 2024]),
    .groups       = "drop"
  ) %>%
  mutate(
    # Pertumbuhan YoY penjualan / 売上高前年比成長率
    売上前年比  = round((売上高_2024   / 売上高_2023   - 1) * 100, 1),
    # Pertumbuhan YoY laba / 営業利益前年比成長率
    利益前年比  = round((営業利益_2024 / 営業利益_2023 - 1) * 100, 1)
  )

# --- Analisis TITIK IMPAS (Break-Even Point) / 損益分岐点分析 ---
# BEP = titik di mana pendapatan = total biaya (tidak untung tidak rugi)
# BEP = 売上 = 総費用（損益がゼロになる売上高）

bep_analysis <- annual_finance %>%
  mutate(
    # Estimasi biaya: 60% dari 販管費 dianggap biaya TETAP
    # 費用の推定: 販管費の60%を固定費とみなす
    # Biaya tetap = tidak berubah walaupun penjualan berubah (sewa, gaji tetap, dll)
    # 固定費 = 売上に関係なく発生する費用（家賃・固定給など）
    固定費推定     = round(販管費合計 * 0.60, -3),

    # 40% sisanya dianggap biaya VARIABEL
    # 残り40%を変動費とみなす
    # Biaya variabel = berubah sesuai volume penjualan (komisi, bahan, dll)
    # 変動費 = 売上に比例して変わる費用（歩合給・原材料など）
    変動費推定     = round(販管費合計 * 0.40, -3),

    # Rasio margin kontribusi = proporsi dari penjualan yang menutup biaya tetap
    # 限界利益率 = 売上高のうち固定費回収と利益に充てられる割合
    # Rumus / 計算式: (laba_kotor - biaya_variabel) / penjualan * 100
    限界利益率     = round((売上総利益合計 - 変動費推定) / 売上高合計 * 100, 1),

    # BEP = biaya tetap / rasio margin kontribusi
    # 損益分岐点 = 固定費 ÷ 限界利益率
    # Artinya: perlu jual sebanyak ini untuk tutup semua biaya tetap
    # つまり：固定費を全てカバーするために必要な最低売上高
    損益分岐点売上 = round(固定費推定 / (限界利益率 / 100), -3),

    # Margin of safety = seberapa jauh penjualan aktual di atas BEP (%)
    # 安全余裕率 = 実際の売上高がBEPをどれだけ上回っているかの割合
    # Semakin tinggi = semakin aman dari risiko rugi / 高いほど損失リスクが低い
    安全余裕率     = round((売上高合計 - 損益分岐点売上) / 売上高合計 * 100, 1)
  )

# ==============================================================================
# BAGIAN 3: MEMBUAT LAPORAN / レポートの作成
# ==============================================================================

fin_report <- c(
  "============================================================",
  "  財務分析レポート / Laporan Analisis Keuangan",
  "  対象期間 / Periode: 2023年1月 ～ 2024年12月",
  sprintf("  出力日時 / Dicetak: %s",
          format(Sys.time(), "%Y年%m月%d日 %H:%M")),
  "============================================================",
  "",
  "【損益計算書サマリー / Ringkasan Laporan Laba Rugi (P&L)】",
  ""
)

# Loop untuk tiap tahun dalam data keuangan / 財務データの各年についてループ
for (i in 1:nrow(annual_finance)) {
  yr <- annual_finance$年[i]

  # Hitung persentase harga pokok dari penjualan / 売上原価率の計算
  cogs_pct <- annual_finance$売上原価合計[i] / annual_finance$売上高合計[i] * 100

  fin_report <- c(fin_report,
    sprintf("  ── %d年 / Tahun %d ──────────────────────────", yr, yr),
    sprintf("  Pendapatan       / 売上高     : ¥%s",
            format(annual_finance$売上高合計[i], big.mark = ",")),
    sprintf("  Harga Pokok      / 売上原価   : ¥%s  (%.1f%%)",
            format(annual_finance$売上原価合計[i], big.mark = ","),
            cogs_pct),
    sprintf("  Laba Kotor       / 売上総利益 : ¥%s  (粗利率 %.1f%%)",
            format(annual_finance$売上総利益合計[i], big.mark = ","),
            annual_finance$平均粗利率[i]),
    sprintf("  Biaya Operasional/ 販管費     : ¥%s",
            format(annual_finance$販管費合計[i], big.mark = ",")),
    sprintf("  Laba Operasional / 営業利益   : ¥%s  (利益率 %.1f%%)",
            format(annual_finance$営業利益合計[i], big.mark = ","),
            annual_finance$平均営業利益率[i]),
    sprintf("  Laba Bersih      / 経常利益   : ¥%s",
            format(annual_finance$経常利益合計[i], big.mark = ",")),
    ""
  )
}

# Bagian analisis BEP / 損益分岐点セクション
fin_report <- c(fin_report,
  "━━━ 損益分岐点分析 / Analisis Break-Even Point ━━━━━━━━",
  ""
)
for (i in 1:nrow(bep_analysis)) {
  fin_report <- c(fin_report,
    sprintf("  %d年 / Tahun %d:", bep_analysis$年[i], bep_analysis$年[i]),
    sprintf("    Titik Impas    / 損益分岐点  : ¥%s",
            format(bep_analysis$損益分岐点売上[i], big.mark = ",")),
    sprintf("    Margin of Safety / 安全余裕率: %.1f%%", bep_analysis$安全余裕率[i]),
    sprintf("    Margin Kontribusi / 限界利益率: %.1f%%", bep_analysis$限界利益率[i]),
    ""
  )
}

# Ringkasan pertumbuhan YoY / 前年比成長率サマリー
# mean(x, na.rm=TRUE) → Rata-rata dengan abaikan NA
# mean(x, na.rm=TRUE) → NAを無視して平均を計算する
avg_sales_growth  <- round(mean(yoy_finance$売上前年比,  na.rm = TRUE), 1)
avg_profit_growth <- round(mean(yoy_finance$利益前年比,  na.rm = TRUE), 1)

fin_report <- c(fin_report,
  "━━━ 前年比成長率 / Tingkat Pertumbuhan vs Tahun Lalu ━━━",
  "",
  # %+.1f%% → Format angka dengan tanda + untuk positif, - untuk negatif
  # %+.1f%% → 正の値には+、負の値には-を付けてフォーマットする
  sprintf("  Pertumbuhan Penjualan / 売上高成長率   : %+.1f%%", avg_sales_growth),
  sprintf("  Pertumbuhan Laba      / 営業利益成長率 : %+.1f%%", avg_profit_growth),
  ""
)

writeLines(fin_report, "output/reports/financial_report.txt")

cat("  ✓ Analisis laba rugi selesai / 損益分析完了\n")
cat("  ✓ Analisis break-even point selesai / 損益分岐点分析完了\n")
cat("  ✓ Perbandingan YoY selesai / 前年比較完了\n")
cat("  ✓ Laporan disimpan / レポート保存: output/reports/financial_report.txt\n")
