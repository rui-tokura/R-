# 2025秋ゼミ 所得と通勤時間の回帰分析

install.packages("officer")
install.packages("flextable")
install.packages("systemfonts")

library(tidyverse)
library(readxl)
library(ggplot2)
library(broom)
library(stringr)
library(modelsummary)
library(officer)
library(flextable)

# データ読み込み「-」をnaに変換
commute <- read_excel("commuting time only2023.xlsx", na = "-")
income <- read_excel("taxable income only2023.xlsx", na = "-")
taxpayer <- read_excel("taxpayer only2023.xlsx", na = "-")

# 市区町村コードを文字列とする
commute <- commute %>%
  mutate(municipality_code = as.character(municipality_code))
income <- income %>%
  mutate(municipality_code = as.character(municipality_code))
taxpayer <- taxpayer %>%
  mutate(municipality_code = as.character(municipality_code))

# 欠損値のある行を行ごと削除
commute <- na.omit(commute)
income <- na.omit(income)
taxpayer <- na.omit(taxpayer)

# 中央値を用いて平均通勤時間を作る
commute$avg_time <- (
  commute$under30 * 15 +
  commute$between30_60 * 45 +
  commute$between60_90 * 75 +
  commute$over90 * 105
) / commute$total

# 一人当たり課税対象所得を作る
income_taxpayer <- left_join(income, taxpayer, by ="municipality_code")
income_taxpayer$avg_income <- (
  income_taxpayer$income_thousandyen
  / income_taxpayer$taxpayer
)

# 市区町村コードで結合
income_commute <- left_join(commute, income_taxpayer, by = "municipality_code")

# 回帰分析（単回帰分析）
model1 <- lm(avg_income ~ avg_time, data = income_commute)
summary(model1)

# 散布図と回帰直線
ggplot(income_commute, aes(x = avg_time, y = avg_income)) +
  geom_point(color = "blue", alpha = 0.6) + 
  geom_smooth(method = "lm", col = "red", se = TRUE) + 
  labs(
    x = "平均通勤時間（分）",
    y = "課税対象所得（千円）",
    title = "市区町村別 平均通勤時間と課税対象所得"
  ) +
  theme_minimal()

#その他の変数を読み込む
industry <- read_excel("type of industry only2014.xlsx", na = "-")
academic <- read_excel("academic background only2020.xlsx", na = "-")
population <- read_excel("population by age only2025.xlsx", na = "-")

#市区町村コードを文字列に変換
academic <- academic %>%
  mutate(municipality_code = as.character(municipality_code))
industry <- industry %>%
  mutate(municipality_code = as.character(municipality_code))
population <- population %>%
  mutate(municipality_code = as.character(municipality_code))

#欠損値データを行ごと削除
academic <- na.omit(academic)
industry <- na.omit(industry)
population <- na.omit(population)

#学歴データを比率に変換
academic <- academic %>%
  mutate(
    aca_total          = elementary_junior_high + high +
      junior_college_technical_college + university_graduate,
    pct_junior_high    = elementary_junior_high / aca_total,
    pct_high           = high / aca_total,
    pct_junior_college = junior_college_technical_college / aca_total,
    pct_univercity     = university_graduate / aca_total
  )

#産業構造データを比率に変換
industry <- industry %>%
  mutate(
    total_workers = primary + secondary + tertiary,
    pct_primary   = primary / total_workers,
    pct_secondary = secondary / total_workers,
    pct_tertiary  = tertiary / total_workers
  )

#年齢データを比率に変換

population <- population %>%
  mutate(
    total_pop   = age_15_19 + age_20_24 + age_25_29 + age_30_34 +
      age_35_39 + age_40_44 + age_45_49 + age_50_54 +
      age_55_59 + age_60_64,
    pct_15_19   = age_15_19 / total_pop,
    pct_20_24   = age_20_24 / total_pop,
    pct_25_29   = age_25_29 / total_pop,
    pct_30_34   = age_30_34 / total_pop,
    pct_35_39   = age_35_39 / total_pop,
    pct_40_44   = age_40_44 / total_pop,
    pct_45_49   = age_45_49 / total_pop,
    pct_50_54   = age_50_54 / total_pop,
    pct_55_59   = age_55_59 / total_pop,
    pct_60_64   = age_60_64 / total_pop
  )


#市区町村コードで全データを結合
data_all <- left_join(academic, commute, by = "municipality_code")
data_all <- left_join(data_all, income, by = "municipality_code")
data_all <- left_join(data_all, industry, by = "municipality_code")
data_all <- left_join(data_all, population, by = "municipality_code")
data_all <- left_join(data_all, taxpayer, by = "municipality_code")

# 一人当たり課税対象所得を作る
data_all$avg_income <- (
  data_all$income_thousandyen
  / data_all$taxpayer
)

#一人当たり通勤時間を作る
data_all$avg_time <- (
  data_all$under30 * 15 +
    data_all$between30_60 * 45 +
    data_all$between60_90 * 75 +
    data_all$over90 * 105
) / data_all$total

#重回帰分析をする
model2 <- lm(avg_income ~ avg_time + pct_high + pct_junior_college +
               pct_univercity + pct_primary + pct_secondary +
               pct_20_24 + pct_25_29 + pct_30_34 + 
               pct_35_39 + pct_40_44 + pct_45_49 + pct_50_54 + 
               pct_55_59 + pct_60_64, data = data_all)
summary(model2)

#結果を表にする
tidy(model2)

tidy_model2 <- tidy(model2, conf.int = TRUE)

#95%信頼区間
ggplot(tidy_model2, aes(x = term, y = estimate)) +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  coord_flip() +
  theme_minimal() +
  labs(title = "回帰係数と95%信頼区間",
       x = "説明変数", y = "推定値（千円単位）")

#予測値と実数値のグラフ
data_all$predicted2 <- predict(model2, newdata = data_all)

ggplot(data_all, aes(x = predicted2, y = avg_income)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, color = "red") +
  theme_minimal() +
  labs(title = "予測値と実測値",
       x = "予測平均所得（千円）", y = "実測平均所得（千円）")

#モデル2つを表にする(失敗)
modelsummary(list("単回帰" =　model1, "重回帰" = model2))
result <- modelsummary(list("単回帰" =　model1, "重回帰" = model2),'data.frame')
openxlsx::write.xlsx(result,'result.xlsx')

#モデルをWordに出力する方法
result2 <- modelsummary(
  list("単回帰" = model1, "重回帰" = model2),
  output = "flextable"
)

doc <- read_docx() |> 
  body_add_flextable(result2) |> 
  body_add_par("回帰分析結果", style = "heading 1")

print(doc, target = "regression_results.docx")

#htmlで出力
library(modelsummary)

# 回帰モデルの作成
model1 <- lm(income ~ avg_time, data = df)
model2 <- lm(income ~ avg_time + pct_high + pct_junior_college, data = df)

# 表をHTMLファイルに保存
modelsummary(
  list("単回帰" = model1, "重回帰" = model2),
  output = "result.html"
)
