# ==============================================================================
# 01_data_prep.R
# データ前処理 / Persiapan Data
#
# Tujuan : Membuat data sampel penjualan, stok, dan keuangan lalu menyimpannya
# 目的   : 売上・在庫・財務のサンプルデータを生成して保存する
# ==============================================================================

# set.seed(angka)
# → Mengunci angka acak supaya setiap kali dijalankan hasilnya SAMA
# → 乱数を固定して、毎回実行しても同じ結果が出るようにする
set.seed(42)

# c("nilai1", "nilai2", ...)
# → Membuat VECTOR (kumpulan nilai dalam satu variabel)
# → ベクター（複数の値をひとつの変数にまとめたもの）を作成する
cities <- c("東京", "大阪", "名古屋", "福岡", "札幌", "仙台", "広島", "京都")

categories <- c("電子機器", "食料品", "衣類", "家具", "化粧品", "スポーツ用品")
# Terjemahan kategori / カテゴリの翻訳:
# 電子機器=Elektronik, 食料品=Bahan Makanan, 衣類=Pakaian
# 家具=Furnitur, 化粧品=Kosmetik, スポーツ用品=Perlengkapan Olahraga

reps <- c("田中一郎", "鈴木花子", "佐藤健", "山田美咲", "中村大輔", "小林奈々")

# Jumlah baris data yang akan dibuat / 生成するデータ件数
n_records <- 1200

# ==============================================================================
# MEMBUAT DATA PENJUALAN MENTAH / 売上生データの作成
# ==============================================================================

# tibble(...)
# → Membuat tabel data modern (seperti spreadsheet) di R
# → Rの現代的なデータフレーム（スプレッドシートのようなもの）を作成する
sales_raw <- tibble(

  # sprintf("format", nilai)
  # → Memformat teks dengan template, mirip printf di C/Python
  # → テキストをテンプレートでフォーマットする（C/PythonのprintfのようなもM）
  # Contoh / 例: sprintf("TXN-%05d", 3) → "TXN-00003"
  取引ID   = sprintf("TXN-%05d", 1:n_records),

  # sample(x, n, replace=TRUE)
  # → Mengambil nilai secara ACAK sebanyak n dari kumpulan x
  # → xからn個をランダムに抽出する（replace=TRUEで重複あり）
  #
  # seq(dari, sampai, by="step")
  # → Membuat urutan nilai dari tanggal awal sampai akhir
  # → 開始日から終了日まで連続した値を作成する
  #
  # as.Date("2023-01-01")
  # → Mengubah teks "2023-01-01" menjadi tipe data tanggal di R
  # → テキストをRの日付型データに変換する
  日付     = sample(seq(as.Date("2023-01-01"),
                        as.Date("2024-12-31"), by = "day"),
                    n_records, replace = TRUE),

  # prob = c(0.30, 0.20, ...)
  # → Menentukan PROBABILITAS tiap nilai muncul (total harus = 1)
  # → 各値が出る確率を設定する（合計が1になるようにする）
  # Tokyo paling sering muncul (30%) / 東京が最も多い（30%）
  都市     = sample(cities, n_records, replace = TRUE,
                    prob = c(0.30,0.20,0.15,0.10,0.08,0.07,0.05,0.05)),

  カテゴリ = sample(categories, n_records, replace = TRUE),

  担当者   = sample(reps, n_records, replace = TRUE),

  # sample(1:50, n)
  # → Mengambil angka acak antara 1 sampai 50
  # → 1から50の整数をランダムに抽出する
  数量     = sample(1:50, n_records, replace = TRUE),

  # runif(n, min, max)
  # → Membuat angka acak DESIMAL antara min dan max (distribusi uniform)
  # → min〜maxの範囲で小数の乱数を生成する（一様分布）
  #
  # round(x, -2)
  # → Membulatkan ke kelipatan 100 (digit -2 = ratusan)
  # → 100の倍数に丸める（-2は百の位）
  # Contoh / 例: round(12345, -2) → 12300
  単価     = round(runif(n_records, 500, 150000), -2),

  # Diskon yang mungkin diberikan / 付与される可能性のある割引率
  割引率   = sample(c(0, 0.05, 0.10, 0.15, 0.20),
                    n_records, replace = TRUE,
                    # 50% kemungkinan tidak ada diskon / 50%の確率で割引なし
                    prob = c(0.5, 0.2, 0.15, 0.1, 0.05)),

  # 法人=Perusahaan (60%), 個人=Perorangan (40%)
  顧客区分 = sample(c("法人", "個人"), n_records,
                    replace = TRUE, prob = c(0.6, 0.4))
)

# ==============================================================================
# TRANSFORMASI DATA / データ変換
# ==============================================================================

# %>% (pipe operator)
# → Meneruskan hasil fungsi kiri ke fungsi kanan, seperti rantai
# → 左の結果を右の関数に渡す（チェーン処理）
# Contoh / 例: data %>% filter() %>% mutate() artinya: filter dulu, lalu mutate

# mutate(kolom_baru = rumus)
# → Menambahkan atau mengubah kolom dalam tabel
# → テーブルに新しい列を追加・変更する
sales_data <- sales_raw %>%
  mutate(
    # year(tanggal) → Mengambil angka TAHUN dari kolom tanggal
    # year(日付) → 日付列から「年」を取り出す
    年         = year(日付),

    # month(tanggal) → Mengambil angka BULAN (1-12)
    # month(日付) → 日付から月（1〜12）を取り出す
    月         = month(日付),

    # paste0(a, b) → Menggabungkan teks tanpa spasi
    # paste0(a, b) → 文字列をスペースなしで結合する
    # quarter(tanggal) → Mengambil kuartal (1,2,3,4)
    # quarter(日付) → 四半期（1〜4）を取り出す
    # Contoh / 例: "2024Q1", "2024Q2"
    四半期     = paste0(年, "Q", quarter(日付)),

    # Hitung total penjualan kotor / 総売上金額の計算
    売上金額   = 数量 * 単価,

    # Hitung penjualan setelah diskon / 割引後売上の計算
    # (1 - 0.10) = 90% dari harga asli jika diskon 10%
    割引後売上 = 売上金額 * (1 - 割引率),

    # format(tanggal, "%Y-%m") → Format tanggal jadi "2024-03"
    # format(日付, "%Y-%m") → 日付を "2024-03" 形式に変換する
    月度       = format(日付, "%Y-%m"),

    # weekdays(tanggal) → Nama hari dalam seminggu (Senin, Selasa, dst)
    # weekdays(日付) → 曜日名（月曜日、火曜日など）を取得する
    曜日       = weekdays(日付)
  ) %>%

  # arrange(kolom) → Mengurutkan baris dari kecil ke besar
  # arrange(列) → 昇順で行を並べ替える
  arrange(日付)

# ==============================================================================
# MEMBUAT DATA STOK / 在庫データの作成
# ==============================================================================

# LETTERS[1:26] → Vektor huruf A sampai Z di R
# LETTERS[1:26] → RでAからZのアルファベットベクター
inventory_data <- tibble(
  商品コード  = sprintf("ITEM-%03d", 1:50),
  # BUG FIX: LETTERS hanya 26 huruf, butuh 50 → pakai rep() agar cukup
  # LETTERS has only 26 chars, need 50 → use rep() to repeat until enough
  # rep(x, length.out=n) → Ulangi vektor x sampai panjangnya n
  # rep(x, length.out=n) → ベクターxをn個になるまで繰り返す
  商品名      = paste0("商品", rep(LETTERS, length.out = 50),
                        sample(1:9, 50, replace = TRUE)),
  カテゴリ    = sample(categories, 50, replace = TRUE),
  現在庫数    = sample(0:500, 50, replace = TRUE),
  安全在庫数  = sample(20:100, 50, replace = TRUE),
  単価        = round(runif(50, 500, 80000), -2),
  仕入先      = sample(c("サプライヤーA","サプライヤーB",
                          "サプライヤーC","サプライヤーD"),
                        50, replace = TRUE),
  最終入荷日  = sample(seq(as.Date("2024-08-01"),
                            as.Date("2024-12-31"),
                            by = "day"), 50, replace = TRUE)
) %>%
  mutate(
    # case_when(kondisi ~ hasil, ...)
    # → Seperti IF ELSE bertingkat, mengecek kondisi satu per satu
    # → 複数条件のIF-ELSE処理（上から順に条件を評価する）
    在庫状況  = case_when(
      現在庫数 == 0               ~ "欠品",    # Jika = 0, stok habis / 在庫ゼロ
      現在庫数 < 安全在庫数       ~ "要発注",  # Di bawah stok aman / 安全在庫未満
      現在庫数 < 安全在庫数 * 2   ~ "適正",    # Di bawah 2x stok aman / 適正範囲
      TRUE                        ~ "過剰"     # Semua kondisi lain = berlebih
    ),
    在庫金額  = 現在庫数 * 単価                # Nilai total stok / 在庫の総額
  )

# ==============================================================================
# MEMBUAT DATA KEUANGAN BULANAN / 月次財務データの作成
# ==============================================================================

finance_data <- tibble(
  # Membuat 24 periode bulanan (Jan 2023 - Dec 2024)
  # 24ヶ月分の期間を作成する（2023年1月〜2024年12月）
  年月       = format(seq(as.Date("2023-01-01"),
                          as.Date("2024-12-31"), by = "month"), "%Y-%m"),

  売上高     = round(runif(24, 8000000, 25000000), -3),  # Pendapatan / 売上高
  売上原価   = round(runif(24, 4000000, 14000000), -3),  # Harga pokok penjualan / 売上原価
  販管費     = round(runif(24, 1500000, 5000000),  -3),  # Biaya penjualan & umum / 販売管理費
  営業外収益 = round(runif(24, 50000, 500000),     -3),  # Pendapatan non-operasional / 営業外収益
  営業外費用 = round(runif(24, 50000, 300000),     -3)   # Biaya non-operasional / 営業外費用
) %>%
  mutate(
    # Rumus keuangan standar / 標準的な財務計算式
    売上総利益  = 売上高 - 売上原価,                     # Laba kotor / 売上高 - 売上原価
    営業利益    = 売上総利益 - 販管費,                   # Laba operasional / 売上総利益 - 販管費
    経常利益    = 営業利益 + 営業外収益 - 営業外費用,    # Laba sebelum pajak / 経常利益

    # round(x, 1) → Bulatkan ke 1 desimal / 小数第1位に丸める
    粗利率      = round(売上総利益 / 売上高 * 100, 1),   # Gross margin % / 粗利率
    営業利益率  = round(営業利益   / 売上高 * 100, 1)    # Operating margin % / 営業利益率
  )

# ==============================================================================
# SIMPAN DATA KE FILE CSV / CSVファイルへの保存
# ==============================================================================

# write.csv(data, "path/file.csv", row.names=FALSE)
# → Menyimpan tabel ke file CSV
# → テーブルをCSVファイルに保存する
# row.names=FALSE → Jangan simpan nomor baris / 行番号を含めない
# fileEncoding="UTF-8" → Simpan dengan encoding UTF-8 agar huruf Jepang terbaca
#                      → 日本語が文字化けしないようUTF-8で保存する
write.csv(sales_data,     "data/processed/sales_data.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(inventory_data, "data/processed/inventory_data.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(finance_data,   "data/processed/finance_data.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# cat("teks\n") → Mencetak teks ke konsol, \n = baris baru
# cat("テキスト\n") → コンソールにテキストを出力する、\nは改行

# nrow(tabel) → Menghitung jumlah BARIS dalam tabel
# nrow(テーブル) → テーブルの行数を返す
cat("  ✓ Data sampel berhasil dibuat / サンプルデータを生成しました\n")
cat(sprintf("  ✓ Data penjualan : %d baris / 売上データ: %d 件\n",
            nrow(sales_data), nrow(sales_data)))
cat(sprintf("  ✓ Data stok      : %d baris / 在庫データ: %d 件\n",
            nrow(inventory_data), nrow(inventory_data)))
cat(sprintf("  ✓ Data keuangan  : %d baris / 財務データ: %d 件\n",
            nrow(finance_data), nrow(finance_data)))
