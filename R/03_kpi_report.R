# ==============================================================================
# 03_kpi_report.R
# KPIレポート / Laporan KPI (Key Performance Indicator)
#
# Tujuan : Menghitung indikator kinerja utama bisnis dan membuat laporan
# 目的   : 主要業績指標（KPI）を計算してレポートを作成する
# ==============================================================================

# ==============================================================================
# BAGIAN 1: MENGHITUNG KPI / KPIの計算
# ==============================================================================

# --- KPI TAHUNAN / 年次KPI ---
# Menghitung berbagai metrik performa bisnis per tahun
# 年ごとのビジネスパフォーマンス指標を計算する
kpi_annual <- sales_data %>%
  group_by(年) %>%
  summarise(
    # sum() → Total nilai kolom dalam kelompok
    # sum() → グループ内の列の合計値
    総売上高             = sum(割引後売上),

    # n() → Hitung jumlah baris (= jumlah transaksi)
    # n() → 行数（取引件数）を数える
    取引件数             = n(),

    販売数量             = sum(数量),

    # n_distinct(kolom) → Hitung jumlah nilai UNIK dalam kolom
    # n_distinct(列) → 列内のユニーク値の数を数える
    # Contoh / 例: c("A","B","A","C") → 3 nilai unik / 3つのユニーク値
    アクティブ担当者数   = n_distinct(担当者),

    # mean() → Rata-rata nilai kolom
    # mean() → 列の平均値
    平均売上単価         = mean(単価),
    一件当たり売上       = mean(割引後売上),

    # Penjualan per orang = total / jumlah orang unik
    # 一人当たり売上 = 合計 / ユニークな担当者数
    担当者一人当たり売上 = sum(割引後売上) / n_distinct(担当者),

    # Rata-rata diskon dalam persen / 平均割引率（パーセント）
    平均割引率           = mean(割引率) * 100,

    # Total kerugian dari diskon / 割引による損失合計
    値引き総額           = sum(売上金額 - 割引後売上),

    .groups = "drop"
  )

# --- KPI BULAN TERBARU / 最新月のKPI ---

# max(kolom) → Ambil nilai TERBESAR dari kolom
# max(列) → 列の最大値を取得する
# Dipakai untuk cari bulan paling baru / 最新の月を取得するために使用
latest_month <- max(sales_data$月度)

# as.Date(paste0(bulan, "-01")) - 1
# → Trik mendapat bulan sebelumnya:
#    1. Gabungkan "2024-12" + "-01" → "2024-12-01" (tanggal pertama bulan ini)
#    2. Kurangi 1 hari → "2024-11-30" (hari terakhir bulan lalu)
#    3. Format ke "YYYY-MM" → "2024-11"
# → 前月を取得するテクニック：今月1日から1日引いて前月末日を求めフォーマットする
prev_month <- format(as.Date(paste0(latest_month, "-01")) - 1, "%Y-%m")

kpi_monthly <- sales_data %>%
  # %in% c(...) → Cek apakah nilai ADA dalam daftar
  # %in% c(...) → 値がリストの中に含まれているか確認する
  filter(月度 %in% c(latest_month, prev_month)) %>%
  group_by(月度) %>%
  summarise(
    売上合計 = sum(割引後売上),
    取引件数 = n(),
    平均売上 = mean(割引後売上),
    .groups  = "drop"
  )

# --- PENCAPAIAN TARGET / 目標達成率 ---
# Tentukan target penjualan bulanan / 月次売上目標を設定する
monthly_target <- 15000000  # ¥15,000,000 = 15 juta yen / 1500万円

# Bandingkan hasil aktual vs target / 実績と目標を比較する
target_achievement <- monthly_sales %>%
  mutate(
    月次目標   = monthly_target,

    # Pencapaian = (aktual / target) * 100
    # 達成率 = (実績 / 目標) * 100
    目標達成率 = round(売上合計 / monthly_target * 100, 1),

    # Selisih positif = melewati target / プラスなら目標超過
    目標差額   = 売上合計 - monthly_target,

    # ifelse(kondisi, nilai_jika_TRUE, nilai_jika_FALSE)
    # → Seperti IF sederhana: kalau kondisi benar → nilai1, salah → nilai2
    # → 単純なIF文：条件が真なら値1、偽なら値2を返す
    達成判定   = ifelse(売上合計 >= monthly_target, "達成 ✓", "未達成 ✗")
  )

# --- KPI PER TENAGA PENJUAL / 担当者別KPI ---
rep_kpi <- sales_data %>%
  filter(年 == 2024) %>%       # Fokus tahun 2024 saja / 2024年のみに絞る
  group_by(担当者) %>%
  summarise(
    売上合計   = sum(割引後売上),
    取引件数   = n(),
    平均売上   = mean(割引後売上),
    平均割引率 = round(mean(割引率) * 100, 1),

    # mean(kondisi) → Hitung proporsi (TRUE dihitung sebagai 1, FALSE sebagai 0)
    # mean(条件) → 割合を計算する（TRUEは1、FALSEは0として計算）
    # Contoh / 例: mean(c(TRUE,TRUE,FALSE)) = 0.667 = 66.7%
    法人比率   = round(mean(顧客区分 == "法人") * 100, 1),
    .groups    = "drop"
  ) %>%
  mutate(
    # dense_rank(desc(kolom)) → Beri peringkat dari nilai terbesar
    # dense_rank(desc(列)) → 最大値から順位をつける（同順位あり）
    # desc() → Balik urutan jadi terbesar = peringkat 1
    売上ランク = dense_rank(desc(売上合計)),

    # Sistem evaluasi berdasarkan persentil / パーセンタイルに基づく評価システム
    # quantile(x, 0.8) → Nilai di posisi 80% dari data (persentil ke-80)
    # quantile(x, 0.8) → データの80パーセンタイル値
    評価       = case_when(
      売上合計 >= quantile(売上合計, 0.8) ~ "S",   # Top 20% / 上位20%
      売上合計 >= quantile(売上合計, 0.6) ~ "A",   # Top 40% / 上位40%
      売上合計 >= quantile(売上合計, 0.4) ~ "B",   # Tengah / 中間
      TRUE                                ~ "C"    # Bawah 40% / 下位40%
    )
  ) %>%
  arrange(売上ランク)   # Urutkan dari peringkat 1 / 1位から順に並べる

# ==============================================================================
# BAGIAN 2: MEMBUAT LAPORAN / レポートの作成
# ==============================================================================

# BUG FIX: Operator %+% harus didefinisikan SEBELUM dipakai di bawah
# BUG FIX: Operator %+% must be defined BEFORE it is used below
# Operator %+% buatan sendiri untuk menempel string
# 文字列を結合するための自作演算子
`%+%` <- function(a, b) paste0(a, b)

kpi_report <- c(
  "============================================================",
  "  KPI レポート / Laporan KPI",
  "  対象期間 / Periode: 2023年1月 ～ 2024年12月",
  sprintf("  出力日時 / Dicetak: %s",
          format(Sys.time(), "%Y年%m月%d日 %H:%M")),
  "============================================================", ""
)

# Loop untuk tiap tahun dalam data KPI / KPIデータの各年についてループ
for (i in 1:nrow(kpi_annual)) {
  yr <- kpi_annual$年[i]
  kpi_report <- c(kpi_report,
    sprintf("━━━ %d年 KPI ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━", yr),
    sprintf("  [売上高 / Total Penjualan]"),
    sprintf("    ¥%s", format(round(kpi_annual$総売上高[i]), big.mark = ",")),
    "",
    sprintf("  [取引件数 / Jumlah Transaksi]"),
    sprintf("    %s 件", format(kpi_annual$取引件数[i], big.mark = ",")),
    "",
    sprintf("  [一件当たり売上 / Rata-rata per Transaksi]"),
    sprintf("    ¥%s", format(round(kpi_annual$一件当たり売上[i]), big.mark = ",")),
    "",
    sprintf("  [担当者一人当たり売上 / Rata-rata per Sales]"),
    sprintf("    ¥%s", format(round(kpi_annual$担当者一人当たり売上[i]), big.mark = ",")),
    "",
    sprintf("  [平均割引率 / Rata-rata Diskon]"),
    sprintf("    %.1f%%", kpi_annual$平均割引率[i]),
    "",
    sprintf("  [値引き総額 / Total Nilai Diskon Diberikan]"),
    sprintf("    ¥%s", format(round(kpi_annual$値引き総額[i]), big.mark = ",")),
    ""
  )
}

# Header tabel evaluasi / 評価テーブルのヘッダー
# strrep("karakter", n) → Ulangi karakter sebanyak n kali
# strrep("文字", n) → 文字をn回繰り返す
# Contoh / 例: strrep("-", 5) → "-----"
kpi_report <- c(kpi_report,
  "━━━ 担当者別評価 2024 / Evaluasi Sales 2024 ━━━━━━━━━━",
  sprintf("  %-12s  %-13s  %-8s  %-8s  %s",
          "担当者/Nama", "売上/Penjualan", "件数/Trx", "割引率", "評価"),
  "  " %+% strrep("-", 58)
)

# %-12s → Format teks rata KIRI dengan lebar 12 karakter
# %-12s → 幅12文字で左揃えにフォーマットする
# ¥%-11s → Format angka dengan ¥ di depan, lebar 11 karakter
for (i in 1:nrow(rep_kpi)) {
  kpi_report <- c(kpi_report,
    sprintf("  %-12s  ¥%-12s  %-8d  %-7.1f%%  [%s]",
            rep_kpi$担当者[i],
            format(round(rep_kpi$売上合計[i]), big.mark = ","),
            rep_kpi$取引件数[i],
            rep_kpi$平均割引率[i],
            rep_kpi$評価[i])
  )
}

# Hitung jumlah bulan yang mencapai target / 目標達成月数を計算する
# sum(kondisi) → Hitung berapa banyak TRUE dalam vektor logika
# sum(条件) → 論理ベクター内のTRUEの数を数える
bulan_tercapai <- sum(target_achievement$達成判定 == "達成 ✓", na.rm = TRUE)

# na.rm = TRUE → Abaikan nilai NA saat menghitung
# na.rm = TRUE → 計算時にNA値を無視する

# is.na(x) → Cek apakah nilai adalah NA (kosong/tidak ada)
# is.na(x) → 値がNA（欠損値）かどうかを確認する
# !is.na(x) → Bukan NA / NAではない
total_bulan <- sum(!is.na(target_achievement$達成判定))

kpi_report <- c(kpi_report, "",
  "━━━ 目標達成サマリー / Ringkasan Pencapaian Target ━━━━━",
  sprintf("  Target Bulanan / 月次目標     : ¥%s",
          format(monthly_target, big.mark = ",")),
  sprintf("  Bulan Tercapai / 達成月数     : %d / %d bulan",
          bulan_tercapai, total_bulan),
  sprintf("  Tingkat Pencapaian / 達成率   : %.1f%%",
          bulan_tercapai / total_bulan * 100),
  ""
)

writeLines(kpi_report, "output/reports/kpi_report.txt")

cat("  ✓ KPI tahunan & bulanan dihitung / 年次・月次KPI計算完了\n")
cat("  ✓ Evaluasi sales selesai / 担当者評価完了\n")
cat("  ✓ Laporan disimpan / レポート保存: output/reports/kpi_report.txt\n")
