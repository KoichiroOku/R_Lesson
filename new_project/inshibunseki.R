# -------------------------------------------------------------------------
# 1. データの読み込み (Excelでコピーした状態で実行)
# -------------------------------------------------------------------------
# Mac専用：pbpasteを使用し、1列目を車種名(row.names=1)として読み込みます
dat <- read.table(pipe("pbpaste"), header = TRUE, sep = "\t", 
                  check.names = FALSE, row.names = 1)

# データの確認
head(dat)  # 最初の6行を表示
dim(dat)   # 行数と列数を表示

# -------------------------------------------------------------------------
# 2. 因子数の決定 (スクリープロット)
# -------------------------------------------------------------------------
# 相関行列の作成
dat_c <- cor(dat)

# 固有値の計算
d_eigen <- eigen(dat_c)$values

# 固有値の減衰グラフを表示
# グラフがガクンと下がって平坦になる直前の数が、適切な因子数の目安です
plot(d_eigen, type = "b", main = "スクリープロット (因子数の検討)", 
     xlab = "因子数", ylab = "固有値")
abline(h = 1, col = "red", lty = 2) # 固有値1のライン（目安）

# -------------------------------------------------------------------------
# 3. 因子分析の実行 (ここでは因子数を2と仮定)
# -------------------------------------------------------------------------
# factors = 2 の部分は、上のグラフを見て適宜変更してください
dat.fa <- factanal(dat, factors = 2, scores = "Bartlett")

# 結果の表示 (cutoff=0 で全ての負荷量を表示)
print(dat.fa, cutoff = 0)

# 因子得点の計算結果を表示
print("--- 因子得点 (最初の数件) ---")
round(dat.fa$scores, 3) |> head()

# -------------------------------------------------------------------------
# 4. 可視化 (散布図)
# -------------------------------------------------------------------------
# Macの日本語フォント設定
par(family = "HiraginoSans-W3")

# --- (A) 因子負荷量の散布図 (項目の関係性) ---
plot(dat.fa$loadings[, 1:2], type = "n", 
     main = "因子負荷量：項目間の関係", xlab = "第1因子", ylab = "第2因子")
text(dat.fa$loadings[, 1:2], labels = colnames(dat), col = "blue", cex = 0.8)
abline(h = 0, v = 0, col = "gray", lty = 2)

# --- (B) 因子得点の散布図 (車のポジショニング) ---
plot(dat.fa$scores[, 1:2], type = "n", 
     main = "因子得点：車のポジショニング", xlab = "第1因子", ylab = "第2因子")
text(dat.fa$scores[, 1:2], labels = rownames(dat), col = "darkgreen", cex = 0.6)
abline(h = 0, v = 0, col = "gray", lty = 2)

# 因子得点プロットをPDF保存する場合
quartz(type = "pdf", file = "factor_analysis.pdf", width = 10, height = 8)
par(family = "HiraginoSans-W3")
plot(dat.fa$scores[, 1:2], type = "n", main = "因子得点プロット")
text(dat.fa$scores[, 1:2], labels = rownames(dat), col = "darkgreen", cex = 0.6)
dev.off()