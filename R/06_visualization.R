# ==============================================================================
# 06_visualization.R
# データ可視化 / Visualisasi Data
#
# Tujuan : Membuat grafik dari data penjualan, stok, dan keuangan
# 目的   : 売上・在庫・財務データのグラフを作成する
# ==============================================================================

# ==============================================================================
# PENGATURAN TEMA GRAFIK / グラフのテーマ設定
# ==============================================================================

# theme_set() → Atur tema default untuk semua grafik ggplot2 berikutnya
# theme_set() → 以降の全ggplot2グラフのデフォルトテーマを設定する
#
# theme_minimal() → Tema bersih tanpa garis kotak tebal (cocok untuk laporan)
# theme_minimal() → 枠線のないシンプルなテーマ（レポート向き）
theme_set(theme_minimal(base_size = 11))

# Palet warna korporat (warna-warna profesional)
# コーポレートカラーパレット（プロフェッショナルな色調）
corp_colors <- c("#1a3a5c", "#2e86ab", "#a23b72", "#f18f01",
                 "#c73e1d", "#3b1f2b", "#44bba4", "#e94f37")

# ==============================================================================
# GRAFIK 1: TREN PENJUALAN BULANAN / 月次売上トレンドグラフ
# ==============================================================================

# ggplot(data, aes(x=kolom_x, y=kolom_y))
# → Inisialisasi kanvas grafik dengan data dan sumbu
# → データと軸を指定してグラフのキャンバスを初期化する
#
# aes() = aesthetics → Pemetaan kolom data ke elemen visual (x, y, warna, dll)
# aes() = aesthetics → データ列を視覚的要素（x軸・y軸・色など）にマッピングする

plot1 <- ggplot(monthly_sales,
                aes(x = 月度, y = 売上合計, group = factor(年), color = factor(年))) +

  # geom_line(linewidth=n) → Tambahkan garis penghubung antar titik data
  # geom_line(linewidth=n) → データ点を結ぶ折れ線を追加する
  # BUG FIX: 'size' deprecated di ggplot2 ≥3.4, ganti ke 'linewidth' untuk garis
  # BUG FIX: 'size' is deprecated in ggplot2 ≥3.4, use 'linewidth' for lines
  geom_line(linewidth = 1.2) +

  # geom_point(size=n) → Tambahkan titik bulat di tiap data point
  # geom_point(size=n) → 各データ点に丸い点を追加する
  geom_point(size = 2.5) +

  # scale_y_continuous(labels=...) → Format label sumbu Y
  # scale_y_continuous(labels=...) → Y軸のラベルをフォーマットする
  # scales::label_comma() → Tambahkan pemisah ribuan: 1,000,000
  # scales::label_comma() → 千区切り記号を追加する: 1,000,000
  scale_y_continuous(labels = scales::label_comma()) +

  # scale_color_manual(values=...) → Tentukan warna secara manual
  # scale_color_manual(values=...) → 色を手動で指定する
  scale_color_manual(values = corp_colors[1:2], name = "年 / Tahun") +

  # labs(...) → Atur judul dan label grafik
  # labs(...) → グラフのタイトルとラベルを設定する
  labs(
    title    = "月次売上トレンド / Tren Penjualan Bulanan",
    subtitle = "2023年〜2024年 前年比較 / Perbandingan 2023 vs 2024",
    x        = "月度 / Bulan",
    y        = "売上合計 (¥) / Total Penjualan"
  ) +

  # theme() → Kustomisasi elemen tema grafik
  # theme() → グラフのテーマ要素をカスタマイズする
  #
  # element_text(angle=45, hjust=1) → Miringkan teks sumbu X 45 derajat
  # element_text(angle=45, hjust=1) → X軸のテキストを45度傾ける
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title  = element_text(face = "bold", size = 13))

# ggsave("path/file.png", plot=..., width=..., height=..., dpi=...)
# → Simpan grafik ke file gambar PNG
# → グラフをPNG画像ファイルとして保存する
# dpi=150 → Resolusi gambar (dots per inch), semakin tinggi semakin tajam
# dpi=150 → 画像の解像度（高いほど鮮明）
ggsave("output/plots/01_monthly_sales_trend.png",
       plot = plot1, width = 12, height = 5, dpi = 150)

# ==============================================================================
# GRAFIK 2: PENJUALAN PER KOTA (BAR CHART) / 都市別売上棒グラフ
# ==============================================================================

# reorder(kolom, nilai) → Urutkan faktor berdasarkan nilai lain
# reorder(列, 値) → 別の値に基づいてファクターを並べ替える
# Dipakai agar bar chart urut dari besar ke kecil
# 棒グラフを大きい順に並べるために使用する

plot2 <- ggplot(city_sales,
                aes(x = reorder(都市, 売上合計), y = 売上合計, fill = 都市)) +

  # geom_col() → Bar chart dari nilai yang sudah dihitung (beda dengan geom_bar)
  # geom_col() → 集計済みの値から棒グラフを作成する（geom_barとの違い）
  geom_col(show.legend = FALSE) +

  # geom_text(aes(label=...), hjust=...) → Tambahkan label teks di dalam/luar bar
  # geom_text(aes(label=...), hjust=...) → バーの内側/外側にテキストラベルを追加する
  # paste0("¥", ...) → Gabungkan simbol ¥ dengan angka
  # scales::comma() → Tambahkan pemisah ribuan tanpa desimal
  geom_text(aes(label = paste0("¥", scales::comma(round(売上合計 / 1e6, 1)), "M")),
            hjust = -0.1, size = 3.5) +

  # scale_fill_manual() → Warna bar dari palet yang sudah dibuat
  # scale_fill_manual() → 作成したパレットからバーの色を指定する
  scale_fill_manual(values = corp_colors) +

  scale_x_discrete() +
  scale_y_continuous(labels = scales::label_comma(),
                     # expand → Tambahkan ruang ekstra di tepi grafik
                     # expand → グラフの端に余白を追加する
                     expand = expansion(mult = c(0, 0.15))) +

  # coord_flip() → Balik sumbu X dan Y (bar jadi horizontal)
  # coord_flip() → X軸とY軸を入れ替える（棒を横向きにする）
  coord_flip() +

  labs(title    = "都市別売上ランキング / Ranking Penjualan per Kota",
       subtitle = "2023-2024年合計 / Total 2023-2024",
       x        = "都市 / Kota",
       y        = "売上合計 (¥) / Total Penjualan") +

  theme(plot.title = element_text(face = "bold", size = 13))

ggsave("output/plots/02_city_sales_ranking.png",
       plot = plot2, width = 10, height = 6, dpi = 150)

# ==============================================================================
# GRAFIK 3: PENJUALAN PER KATEGORI (GROUPED BAR) / カテゴリ別売上グループ棒グラフ
# ==============================================================================

# BUG FIX: category_sales memiliki data per tahun, reorder() bisa ambigu
# karena ada duplikat カテゴリ. Buat ringkasan total dulu untuk grafik ini.
# BUG FIX: category_sales has per-year data so カテゴリ is duplicated.
# Create a summary total first to avoid ambiguous reorder().
category_sales_total <- category_sales %>%
  group_by(カテゴリ) %>%
  summarise(売上合計_total = sum(売上合計), .groups = "drop")

# Gabungkan total ke data asli untuk keperluan reorder yang konsisten
# Join total back for consistent ordering
category_sales_plot <- category_sales %>%
  left_join(category_sales_total, by = "カテゴリ")

plot3 <- ggplot(category_sales_plot,
                # fill = factor(年) → Warnai bar berbeda per tahun
                # fill = factor(年) → 年ごとに棒の色を変える
                aes(x = reorder(カテゴリ, 売上合計_total),
                    y = 売上合計, fill = factor(年))) +

  # position = "dodge" → Bar per kelompok disusun BERDAMPINGAN (bukan ditumpuk)
  # position = "dodge" → グループの棒を並べて表示する（積み上げではなく）
  geom_col(position = "dodge") +

  scale_fill_manual(values = corp_colors[1:2], name = "年 / Tahun") +
  scale_y_continuous(labels = scales::label_comma()) +
  coord_flip() +

  labs(title    = "カテゴリ別売上比較 / Perbandingan Penjualan per Kategori",
       subtitle = "2023年 vs 2024年",
       x        = "カテゴリ / Kategori",
       y        = "売上合計 (¥) / Total Penjualan") +

  theme(plot.title = element_text(face = "bold", size = 13))

ggsave("output/plots/03_category_sales_comparison.png",
       plot = plot3, width = 10, height = 6, dpi = 150)

# ==============================================================================
# GRAFIK 4: STATUS STOK (PIE / DONUT CHART) / 在庫ステータス円グラフ
# ==============================================================================

# Tambahkan label posisi untuk pie chart / 円グラフのラベル位置を追加
stock_pie <- stock_status_summary %>%
  mutate(
    # cumsum → Akumulasi dari atas ke bawah
    # cumsum → 上から下への累積合計
    # Trik menghitung posisi tengah tiap irisan pie
    # 各パイスライスの中心位置を計算するテクニック
    pos = cumsum(商品数) - 商品数 / 2
  )

plot4 <- ggplot(stock_status_summary,
                aes(x    = "",          # x kosong untuk pie chart / 円グラフはxを空にする
                    y    = 商品数,
                    fill = 在庫状況)) +

  geom_col(width = 1, color = "white") +

  # coord_polar("y") → Ubah bar chart jadi PIE CHART
  # coord_polar("y") → 棒グラフを円グラフに変換する
  coord_polar("y", start = 0) +

  # scale_fill_brewer(palette=...) → Gunakan palet warna RColorBrewer
  # scale_fill_brewer(palette=...) → RColorBrewerのパレットを使用する
  # "RdYlGn" = Red-Yellow-Green (merah=bahaya, hijau=aman)
  # "RdYlGn" = 赤・黄・緑（赤=危険、緑=安全）
  scale_fill_brewer(palette = "RdYlGn", name = "在庫状況 / Status") +

  # geom_text(position=position_stack(vjust=0.5)) → Teks di tengah tiap irisan
  # geom_text(position=position_stack(vjust=0.5)) → 各スライスの中央にテキストを配置
  geom_text(aes(label = paste0(在庫状況, "\n", 商品数, "品 (", 商品構成比, "%)")),
            position = position_stack(vjust = 0.5), size = 3.5) +

  labs(title    = "在庫ステータス分布 / Distribusi Status Stok",
       subtitle = "商品数の内訳 / Breakdown Jumlah Produk") +

  # theme_void() → Hilangkan semua elemen latar belakang (cocok untuk pie)
  # theme_void() → 背景要素を全て非表示にする（円グラフに適している）
  theme_void() +
  theme(plot.title    = element_text(face = "bold", size = 13, hjust = 0.5),
        plot.subtitle = element_text(size = 10, hjust = 0.5),
        legend.position = "bottom")

ggsave("output/plots/04_inventory_status_pie.png",
       plot = plot4, width = 8, height = 7, dpi = 150)

# ==============================================================================
# GRAFIK 5: TREN KEUANGAN BULANAN / 月次財務トレンド
# ==============================================================================

# pivot_longer() → Ubah format LEBAR ke PANJANG (wide → long)
# pivot_longer() → 横長データを縦長データに変換する（ワイド→ロング）
# Diperlukan agar ggplot bisa membedakan beberapa garis sekaligus
# 複数の折れ線を同時に描くためにggplotが必要とする形式に変換する
finance_long <- finance_data %>%
  select(年月, 売上高, 売上総利益, 営業利益) %>%
  # names_to → Nama kolom baru yang akan menyimpan nama kolom lama
  # names_to → 元の列名を格納する新しい列名
  # values_to → Nama kolom baru yang menyimpan nilai
  # values_to → 値を格納する新しい列名
  pivot_longer(cols      = c(売上高, 売上総利益, 営業利益),
               names_to  = "指標",
               values_to = "金額")

plot5 <- ggplot(finance_long, aes(x = 年月, y = 金額,
                                   color = 指標, group = 指標)) +
  geom_line(linewidth = 1.2) +  # BUG FIX: size → linewidth
  geom_point(size = 2) +
  scale_y_continuous(labels = scales::label_comma()) +
  scale_color_manual(values = corp_colors[1:3],
                     name   = "指標 / Indikator") +
  labs(title    = "月次財務トレンド / Tren Keuangan Bulanan",
       subtitle = "売上高・売上総利益・営業利益の推移 / Pendapatan, Laba Kotor, Laba Operasional",
       x        = "年月 / Bulan",
       y        = "金額 (¥) / Nilai") +
  theme(axis.text.x    = element_text(angle = 45, hjust = 1),
        plot.title      = element_text(face = "bold", size = 13),
        legend.position = "top")

ggsave("output/plots/05_monthly_finance_trend.png",
       plot = plot5, width = 12, height = 5, dpi = 150)

# ==============================================================================
# GRAFIK 6: EVALUASI SALES (LOLLIPOP CHART) / 担当者評価ロリポップチャート
# ==============================================================================

# Lollipop chart = kombinasi geom_segment (garis) + geom_point (titik)
# ロリポップチャート = geom_segment（線）+ geom_point（点）の組み合わせ

plot6 <- ggplot(rep_kpi,
                aes(x = reorder(担当者, 売上合計), y = 売上合計, color = 評価)) +

  # geom_segment(aes(xend=x, yend=0)) → Buat garis dari 0 ke titik data
  # geom_segment(aes(xend=x, yend=0)) → 0からデータ点まで縦線を描く
  geom_segment(aes(xend = reorder(担当者, 売上合計), yend = 0),
               linewidth = 1.5) +  # BUG FIX: size → linewidth (deprecated ggplot2 ≥3.4)

  # geom_point(size=n) → Titik bulat besar di ujung garis (= kepala lollipop)
  # geom_point(size=n) → 線の端に大きな丸点を追加する（ロリポップの頭）
  geom_point(size = 5) +

  # geom_text(aes(label=...), vjust=...) → Label evaluasi di atas titik
  # geom_text(aes(label=...), vjust=...) → 点の上に評価ラベルを表示する
  geom_text(aes(label = paste0("[", 評価, "]")),
            vjust = -1.2, size = 3.5, fontface = "bold") +

  scale_y_continuous(labels = scales::label_comma()) +
  scale_color_manual(values = c("S" = "#1a3a5c", "A" = "#2e86ab",
                                "B" = "#f18f01", "C" = "#c73e1d"),
                     name = "評価 / Evaluasi") +
  coord_flip() +

  labs(title    = "担当者別売上評価 2024 / Evaluasi Sales 2024",
       subtitle = "S=優秀 A=良好 B=普通 C=要改善 / S=Sangat Baik A=Baik B=Cukup C=Perlu Peningkatan",
       x        = "担当者 / Nama",
       y        = "売上合計 (¥) / Total Penjualan") +

  theme(plot.title = element_text(face = "bold", size = 13))

ggsave("output/plots/06_sales_rep_evaluation.png",
       plot = plot6, width = 10, height = 6, dpi = 150)

# ==============================================================================
# GRAFIK 7: TARGET PENCAPAIAN HEATMAP / 目標達成ヒートマップ
# ==============================================================================

# Buat data untuk heatmap (baris = bulan, kolom = tahun)
# ヒートマップ用データ作成（行=月、列=年）
# BUG FIX: filter !is.na(前月比) diganti !is.na(目標達成率) karena kolom
# yang dipakai adalah 目標達成率, bukan 前月比
# BUG FIX: filter changed to !is.na(目標達成率) since that's the column used
heatmap_data <- target_achievement %>%
  filter(!is.na(目標達成率)) %>%           # Buang baris dengan NA / NAの行を除外する
  select(年, 月, 目標達成率) %>%
  mutate(
    月_label = sprintf("%02d月", 月),  # Format bulan: "01月", "02月", dst
    # cut(nilai, breaks, labels) → Kelompokkan nilai ke dalam kategori/bucket
    # cut(値, breaks, labels) → 値をカテゴリ/バケツに分類する
    # Contoh / 例: nilai 95 → masuk bucket "80~100%"
    達成帯   = cut(目標達成率,
                   breaks = c(0, 70, 90, 100, 120, Inf),
                   labels = c("<70%", "70-90%", "90-100%", "100-120%", ">120%"))
  )

plot7 <- ggplot(heatmap_data,
                aes(x = factor(年), y = 月_label, fill = 達成帯)) +

  # geom_tile() → Buat kotak-kotak untuk heatmap
  # geom_tile() → ヒートマップの各セル（四角形）を描く
  # BUG FIX: size → linewidth untuk border tile
  geom_tile(color = "white", linewidth = 0.5) +

  # Tampilkan nilai persentase di dalam tiap kotak / 各セル内にパーセント値を表示
  geom_text(aes(label = paste0(目標達成率, "%")), size = 3.5) +

  # scale_fill_brewer("RdYlGn") → Merah (buruk) ke Hijau (baik)
  # scale_fill_brewer("RdYlGn") → 赤（悪い）から緑（良い）へのカラースケール
  scale_fill_brewer(palette = "RdYlGn", name = "達成率帯 / Range") +

  labs(title    = "月次目標達成率ヒートマップ / Heatmap Pencapaian Target Bulanan",
       subtitle = "赤=未達成 / Merah=Tidak Tercapai  |  緑=達成 / Hijau=Tercapai",
       x        = "年 / Tahun",
       y        = "月 / Bulan") +

  theme(plot.title = element_text(face = "bold", size = 13),
        axis.text  = element_text(size = 10))

ggsave("output/plots/07_target_achievement_heatmap.png",
       plot = plot7, width = 7, height = 8, dpi = 150)

# ==============================================================================
# KONFIRMASI SELESAI / 完了確認
# ==============================================================================

cat("  ✓ Grafik tren penjualan disimpan / 売上トレンドグラフ保存完了\n")
cat("  ✓ Grafik ranking kota disimpan / 都市別ランキンググラフ保存完了\n")
cat("  ✓ Grafik kategori disimpan / カテゴリ別グラフ保存完了\n")
cat("  ✓ Grafik status stok disimpan / 在庫ステータスグラフ保存完了\n")
cat("  ✓ Grafik keuangan disimpan / 財務トレンドグラフ保存完了\n")
cat("  ✓ Grafik evaluasi sales disimpan / 担当者評価グラフ保存完了\n")
cat("  ✓ Heatmap target disimpan / 目標達成ヒートマップ保存完了\n")
cat("  ✓ Semua grafik → output/plots/ / 全グラフ → output/plots/ に保存\n")
