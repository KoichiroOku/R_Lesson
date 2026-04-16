# Macのクリップボードからデータを読み込む
# 日本語が含まれる場合は encoding = "UTF-8" を指定すると安定します
df <- read.table(pipe("pbpaste"), header = TRUE, sep = "\t", check.names = FALSE)

# 読み込めているか確認
head(df)

# 数値データのみを抽出（念のため）
df_num <- df[sapply(df, is.numeric)]

# 相関行列の作成
cor_matrix <- cor(df_num, use = "complete.obs")

# 結果を表示
print(cor_matrix)

# 散布図のプロット（項目名は実際のデータに合わせて変えてください）
# 「市街地での走りやすさ」と「加速の滑らかさ」の相関を見たい場合：
plot(df[[1]], df[[2]], 
     xlab = colnames(df)[1], 
     ylab = colnames(df)[2],
     main = "散布図",
     pch = 19, col = "blue")

# 回帰線（赤い線）を追加する場合
abline(lm(df[[2]] ~ df[[1]]), col = "red")
