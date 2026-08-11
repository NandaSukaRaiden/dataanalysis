# ==============================================================================
# main.R
# メインスクリプト / Script Utama
#
# Tujuan : Menjalankan seluruh proses analisis data dari awal sampai akhir
# 目的   : データ分析の全プロセスを最初から最後まで実行する
#
# Cara pakai / 使い方:
#   1. Buka RStudio / RStudioを開く
#   2. Set working directory ke folder proyek ini / このプロジェクトフォルダにWDを設定する
#      → Session > Set Working Directory > To Source File Location
#   3. Jalankan file ini / このファイルを実行する
#      → Ctrl+Shift+Enter (Windows/Linux)
#      → Cmd+Shift+Enter  (Mac)
# ==============================================================================

# ==============================================================================
# LANGKAH 1: PERIKSA DAN INSTAL PAKET / パッケージの確認とインストール
# ==============================================================================

# Daftar paket yang dibutuhkan / 必要なパッケージのリスト
# Paket = kumpulan fungsi tambahan yang perlu diinstal terpisah
# パッケージ = 別途インストールが必要な追加関数の集まり
required_packages <- c(
  "tidyverse",     # Kumpulan paket untuk manipulasi data modern / データ操作の統合パッケージ群
                   # Termasuk: dplyr, ggplot2, tidyr, readr, dll
  "lubridate",     # Fungsi khusus untuk manipulasi tanggal dan waktu / 日付・時刻操作の専用関数
  "scales",        # Format angka: ribuan, persen, mata uang / 数値フォーマット（千区切り、%、通貨）
  "gridExtra",     # Susun beberapa grafik dalam satu halaman / 複数グラフを1ページに配置
  "RColorBrewer"   # Palet warna profesional untuk grafik / グラフ用のプロフェッショナルカラーパレット
)

# Fungsi untuk instal otomatis jika belum ada
# まだインストールされていない場合に自動インストールする関数
#
# function(pkg) { ... }
# → Mendefinisikan fungsi baru dengan parameter pkg
# → パラメータpkgを持つ新しい関数を定義する
#
# requireNamespace(pkg, quietly=TRUE)
# → Cek apakah paket sudah tersedia, tanpa memuat isinya
# → パッケージが利用可能かどうかを確認する（内容の読み込みなし）
# → quietly=TRUE = jangan tampilkan pesan error / エラーメッセージを表示しない
install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    # Hanya instal jika belum ada / まだインストールされていない場合のみインストール
    message("  Menginstal / インストール中: ", pkg)
    install.packages(pkg, repos = "https://cran.r-project.org")
  }
}

# invisible(lapply(daftar, fungsi))
# → Terapkan fungsi ke setiap elemen daftar
# → リストの各要素に関数を適用する
# → invisible() = jalankan tapi jangan tampilkan hasilnya di konsol
# → invisible() = 実行するがコンソールに結果を表示しない
invisible(lapply(required_packages, install_if_missing))

# ==============================================================================
# LANGKAH 2: MUAT PAKET / パッケージの読み込み
# ==============================================================================

# library(paket) → Aktifkan paket agar fungsinya bisa digunakan
# library(パッケージ) → パッケージを有効化して関数を使えるようにする
# Harus dilakukan setiap kali R dimulai / R起動のたびに実行が必要
library(tidyverse)    # Muat dplyr, ggplot2, tidyr, readr, dll sekaligus
library(lubridate)    # Aktifkan fungsi tanggal: year(), month(), quarter()
library(scales)       # Aktifkan fungsi format: comma(), percent()
library(gridExtra)    # Aktifkan fungsi grid.arrange() untuk gabung grafik
library(RColorBrewer) # Aktifkan fungsi brewer.pal() untuk palet warna

# ==============================================================================
# LANGKAH 3: BUAT FOLDER OUTPUT / 出力フォルダの作成
# ==============================================================================

# Daftar folder yang diperlukan / 必要なフォルダのリスト
dirs <- c("data/raw", "data/processed", "output/reports", "output/plots")

# dir.exists(path) → Cek apakah folder sudah ada / フォルダが存在するか確認する
# dir.create(path, recursive=TRUE)
# → Buat folder, recursive=TRUE = buat folder induk juga jika belum ada
# → フォルダを作成する、recursive=TRUE = 親フォルダも存在しなければ作成する
invisible(lapply(dirs, function(d) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}))

# ==============================================================================
# TAMPILAN HEADER / ヘッダー表示
# ==============================================================================

cat("\n")
cat("====================================================\n")
cat("  日本企業向け R データ分析プロジェクト            \n")
cat("  Proyek Analisis Data R untuk Perusahaan Jepang   \n")
cat("====================================================\n")
cat(sprintf("  Dijalankan pada / 実行日時: %s\n",
            format(Sys.time(), "%Y年%m月%d日 %H:%M:%S")))
cat("====================================================\n\n")

# ==============================================================================
# LANGKAH 4: JALANKAN SEMUA SKRIP / 全スクリプトの実行
# ==============================================================================

# source("file.R") → Jalankan seluruh isi file R lain
# source("ファイル.R") → 別のRファイルの内容を全て実行する
# Seperti meng-copy-paste seluruh kode file tersebut ke sini
# そのファイルのコード全体をここにコピペするのと同じ

# --- Langkah 1: Buat data sampel / ステップ1: サンプルデータ生成 ---
cat(">>> [1/6] Menyiapkan data... / データ準備中...\n")
source("R/01_data_prep.R")

# --- Langkah 2: Analisis penjualan / ステップ2: 売上分析 ---
cat("\n>>> [2/6] Analisis penjualan... / 売上分析中...\n")
source("R/02_sales_analysis.R")

# --- Langkah 3: Laporan KPI / ステップ3: KPIレポート ---
cat("\n>>> [3/6] Membuat laporan KPI... / KPIレポート作成中...\n")
source("R/03_kpi_report.R")

# --- Langkah 4: Analisis stok / ステップ4: 在庫分析 ---
cat("\n>>> [4/6] Analisis stok... / 在庫分析中...\n")
source("R/04_inventory.R")

# --- Langkah 5: Analisis keuangan / ステップ5: 財務分析 ---
cat("\n>>> [5/6] Analisis keuangan... / 財務分析中...\n")
source("R/05_financial.R")

# --- Langkah 6: Buat grafik / ステップ6: グラフ作成 ---
cat("\n>>> [6/6] Membuat grafik... / グラフ作成中...\n")
source("R/06_visualization.R")

# ==============================================================================
# RINGKASAN AKHIR / 最終サマリー
# ==============================================================================

cat("\n")
cat("====================================================\n")
cat("  ✓ Semua proses selesai! / 全処理完了！\n")
cat("====================================================\n")
cat("\n  Hasil output / 出力結果:\n")
cat("  ┌─ output/reports/\n")
cat("  │   ├── sales_report.txt      → Laporan penjualan / 売上レポート\n")
cat("  │   ├── kpi_report.txt        → Laporan KPI / KPIレポート\n")
cat("  │   ├── inventory_report.txt  → Laporan stok / 在庫レポート\n")
cat("  │   └── financial_report.txt  → Laporan keuangan / 財務レポート\n")
cat("  └─ output/plots/\n")
cat("      ├── 01_monthly_sales_trend.png\n")
cat("      ├── 02_city_sales_ranking.png\n")
cat("      ├── 03_category_sales_comparison.png\n")
cat("      ├── 04_inventory_status_pie.png\n")
cat("      ├── 05_monthly_finance_trend.png\n")
cat("      ├── 06_sales_rep_evaluation.png\n")
cat("      └── 07_target_achievement_heatmap.png\n")
cat("\n====================================================\n\n")
