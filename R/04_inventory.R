# ==============================================================================
# 04_inventory.R
# 在庫分析 / Analisis Stok (Inventaris)
#
# Tujuan : Menganalisis kondisi stok dan identifikasi barang kritis/berlebih
# 目的   : 在庫状況を分析し、不足品・過剰品を特定する
# ==============================================================================

# ==============================================================================
# BAGIAN 1: ANALISIS STATUS STOK / 在庫状況の分析
# ==============================================================================

# --- Ringkasan per STATUS STOK / 在庫ステータス別まとめ ---
stock_status_summary <- inventory_data %>%

  # Kelompokkan berdasarkan status stok (欠品/要発注/適正/過剰)
  # 在庫ステータス（欠品/要発注/適正/過剰）でグループ化する
  group_by(在庫状況) %>%

  summarise(
    商品数       = n(),                  # Berapa jenis barang per status / ステータスごとの商品数
    在庫金額合計 = sum(在庫金額),        # Total nilai stok per status / ステータスごとの在庫金額
    平均在庫数   = round(mean(現在庫数), 1),  # Rata-rata jumlah unit / 平均在庫数
    .groups      = "drop"
  ) %>%
  mutate(
    # Persentase jumlah barang per status dari total
    # 全商品に対する各ステータスの割合
    商品構成比 = round(商品数 / sum(商品数) * 100, 1)
  )

# --- Daftar barang PERLU DIPESAN / 要発注・欠品リスト ---
reorder_list <- inventory_data %>%

  # filter dengan %in% → Ambil baris yang statusnya ada di daftar berikut
  # %in%でフィルター → 指定したリストのいずれかに一致する行を残す
  filter(在庫状況 %in% c("欠品", "要発注")) %>%

  # Urutkan dari stok paling sedikit (paling kritis di atas)
  # 在庫数が少ない順に並べる（最も緊急なものを上に）
  arrange(現在庫数) %>%

  mutate(
    # pmax(a, b) → Ambil nilai TERBESAR antara a dan b, per baris
    # pmax(a, b) → aとbのうち大きい方の値を行ごとに返す
    # Digunakan agar nilai tidak negatif (minimal 0) / 負の値にならないよう最低0にする
    # Rumus / 計算式: stok_aman × 2 - stok_sekarang
    推奨発注数   = pmax(安全在庫数 * 2 - 現在庫数, 0),

    # Estimasi total biaya pemesanan / 発注予定金額の推定
    発注予定金額 = 推奨発注数 * 単価
  ) %>%

  # select(kolom1, kolom2, ...) → Pilih kolom yang ingin ditampilkan saja
  # select(列1, 列2, ...) → 表示したい列だけを選択する
  select(商品コード, 商品名, カテゴリ, 現在庫数,
         安全在庫数, 推奨発注数, 単価, 発注予定金額, 仕入先, 在庫状況)

# --- Daftar barang STOK BERLEBIH / 過剰在庫リスト ---
overstock_list <- inventory_data %>%
  filter(在庫状況 == "過剰") %>%         # Ambil hanya yang berstatus berlebih / 過剰在庫のみ
  arrange(desc(在庫金額)) %>%            # Nilai terbesar dulu (prioritas pengurangan)
  mutate(
    # Hitung berapa unit yang bisa dikurangi / 削減可能な在庫数を計算
    # Stok ideal = 2× stok aman, lebihnya bisa dikurangi
    # 理想在庫 = 安全在庫×2、それを超えた分が削減可能
    削減可能数   = 現在庫数 - 安全在庫数 * 2,

    # Nilai uang dari stok yang bisa dikurangi / 削減によって回収できる金額
    削減可能金額 = 削減可能数 * 単価
  )

# --- Analisis per KATEGORI / カテゴリ別在庫分析 ---
category_inventory <- inventory_data %>%
  group_by(カテゴリ) %>%
  summarise(
    商品数     = n(),
    総在庫数   = sum(現在庫数),

    # sum(kondisi_logika) → Hitung baris yang memenuhi kondisi
    # sum(論理条件) → 条件を満たす行の数を数える
    # Contoh / 例: sum(在庫状況 == "欠品") → berapa item yang habis
    欠品数     = sum(在庫状況 == "欠品"),
    要発注数   = sum(在庫状況 == "要発注"),
    適正数     = sum(在庫状況 == "適正"),
    過剰数     = sum(在庫状況 == "過剰"),
    総在庫金額 = sum(在庫金額),
    .groups    = "drop"
  ) %>%
  arrange(desc(総在庫金額))   # Kategori dengan nilai terbesar di atas / 在庫金額が大きい順

# --- Analisis per PEMASOK / 仕入先別分析 ---
supplier_analysis <- inventory_data %>%
  group_by(仕入先) %>%
  summarise(
    取扱商品数 = n(),
    総在庫金額 = sum(在庫金額),
    欠品件数   = sum(在庫状況 == "欠品"),  # Berapa item dari pemasok ini habis
    .groups    = "drop"
  ) %>%
  arrange(desc(総在庫金額))

# ==============================================================================
# BAGIAN 2: MEMBUAT LAPORAN / レポートの作成
# ==============================================================================

inv_report <- c(
  "============================================================",
  "  在庫分析レポート / Laporan Analisis Stok",
  sprintf("  出力日時 / Dicetak: %s",
          format(Sys.time(), "%Y年%m月%d日 %H:%M")),
  "============================================================",
  "",
  "【在庫ステータス概要 / Ringkasan Status Stok】",
  ""
)

# Loop untuk tiap status stok / 各在庫ステータスについてループ
for (i in 1:nrow(stock_status_summary)) {
  status_jp <- stock_status_summary$在庫状況[i]

  # switch(nilai, "case1" = hasil1, "case2" = hasil2, ...)
  # → Pilih hasil berdasarkan nilai variabel, seperti switch/case di bahasa lain
  # → 変数の値に応じて結果を返す（他の言語のswitch/caseに相当）
  status_id <- switch(status_jp,
    "欠品"   = "Habis",
    "要発注" = "Perlu Pesan",
    "適正"   = "Normal",
    "過剰"   = "Berlebih",
    status_jp  # Default: tampilkan nilai aslinya / デフォルト：元の値を表示
  )

  inv_report <- c(inv_report,
    sprintf("  %s / %s:", status_jp, status_id),
    sprintf("    Jumlah Produk / 商品数 : %d 品目 (%.1f%%)",
            stock_status_summary$商品数[i],
            stock_status_summary$商品構成比[i]),
    sprintf("    Nilai Stok / 在庫金額 : ¥%s",
            format(stock_status_summary$在庫金額合計[i], big.mark = ",")),
    ""
  )
}

# Total biaya pemesanan darurat / 緊急発注総額
# sum(kolom, na.rm=TRUE) → Jumlahkan sambil abaikan nilai NA
# sum(列, na.rm=TRUE) → NA値を無視して合計する
total_order_amount <- sum(reorder_list$発注予定金額, na.rm = TRUE)

inv_report <- c(inv_report,
  "━━━ 要発注・欠品リスト / Daftar Barang Perlu Dipesan ━━━━",
  sprintf("  Total %d produk / %d 商品 perlu dipesan segera",
          nrow(reorder_list), nrow(reorder_list)),
  sprintf("  Estimasi Biaya / 推定発注金額: ¥%s",
          format(round(total_order_amount), big.mark = ",")),
  ""
)

# Tampilkan max 10 item teratas / 最大10件だけ表示する
# min(a, b) → Ambil nilai terkecil antara a dan b
# min(a, b) → aとbのうち小さい方を返す（10件以下の場合に対応）
if (nrow(reorder_list) > 0) {
  for (i in 1:min(10, nrow(reorder_list))) {
    inv_report <- c(inv_report,
      sprintf("  [%s] %s  (%s)",
              reorder_list$在庫状況[i],
              reorder_list$商品名[i],
              reorder_list$カテゴリ[i]),
      sprintf("    Stok/現在庫: %d unit  |  Pesan/発注推奨: %d unit  |  Pemasok/仕入先: %s",
              reorder_list$現在庫数[i],
              reorder_list$推奨発注数[i],
              reorder_list$仕入先[i])
    )
  }
}

# Tambahkan tabel nilai stok per kategori / カテゴリ別在庫金額テーブルを追加
inv_report <- c(inv_report, "",
  "━━━ カテゴリ別在庫状況 / Status Stok per Kategori ━━━━━━",
  ""
)

for (i in 1:nrow(category_inventory)) {
  inv_report <- c(inv_report,
    sprintf("  %-14s  ¥%-12s  [欠品:%d 要発注:%d 適正:%d 過剰:%d]",
            category_inventory$カテゴリ[i],
            format(category_inventory$総在庫金額[i], big.mark = ","),
            category_inventory$欠品数[i],
            category_inventory$要発注数[i],
            category_inventory$適正数[i],
            category_inventory$過剰数[i])
  )
}

# Tambahkan tabel per pemasok / 仕入先別テーブルを追加
inv_report <- c(inv_report, "",
  "━━━ 仕入先別在庫金額 / Nilai Stok per Pemasok ━━━━━━━━━",
  ""
)
for (i in 1:nrow(supplier_analysis)) {
  inv_report <- c(inv_report,
    sprintf("  %s  ¥%s  (欠品:%d件 / %d item habis)",
            supplier_analysis$仕入先[i],
            format(supplier_analysis$総在庫金額[i], big.mark = ","),
            supplier_analysis$欠品件数[i],
            supplier_analysis$欠品件数[i])
  )
}

writeLines(inv_report, "output/reports/inventory_report.txt")

cat("  ✓ Analisis status stok selesai / 在庫ステータス分析完了\n")
cat(sprintf("  ✓ %d produk perlu dipesan / 要発注・欠品: %d 商品\n",
            nrow(reorder_list), nrow(reorder_list)))
cat(sprintf("  ✓ %d produk stok berlebih / 過剰在庫: %d 商品\n",
            nrow(overstock_list), nrow(overstock_list)))
cat("  ✓ Laporan disimpan / レポート保存: output/reports/inventory_report.txt\n")
