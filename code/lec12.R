# lec12.R — 第 12 讲（Logistic Regression）平台版脚本
# 由 lec12.qmd 同步生成：建模一律用 brms，模型缓存落在 tmpdata/
# 练习段用 ... 表示留白，需自行补全；答案见课件对应页

# 安装和加载包
options(repos = c(CRAN = "https://mirrors.tuna.tsinghua.edu.cn/CRAN/"))
if (!requireNamespace('pacman', quietly = TRUE)) {
    install.packages('pacman')
}

pacman::p_load("tidyverse","papaja", "bayesplot","brms","ggdist")
options(warn = -1)  # 抑制警告
dir.create(here::here("tmpdata"), showWarnings = FALSE)  # 模型缓存目录

# 导入数据
df <- read.csv(here::here("data", "evans2020JExpPsycholLearn_exp1_full_data.csv"))

# 筛选 subject == 31727 且 percentCoherence 为 10 或 40 的数据

df_clean <- df %>%
  dplyr::filter(subject == 31727, percentCoherence %in% c(10, 40)) %>%
  dplyr::select(subject, percentCoherence, correct)

# 显示结果
df_clean

# 计算每个 percentCoherence 组的 correct 列的平均值
df_summary <- df_clean %>%
  dplyr::group_by(percentCoherence) %>%
  dplyr::summarise(mean_correct = mean(correct, na.rm = TRUE), .groups = 'drop')

# 显示结果
df_summary

# 计算每个 percentCoherence 组的 correct 均值，并绘制条形图
df_clean %>%
  dplyr::group_by(percentCoherence) %>%
  dplyr::summarise(mean_correct = mean(correct, na.rm = TRUE)) %>%
  ggplot(aes(x = factor(percentCoherence), y = mean_correct)) +
  geom_col(fill = "steelblue") +
  labs(x = "Percent Coherence", y = "Accuracy") +
  papaja::theme_apa()

# 数据准备：percentCoherence 转为因子（"10" 为参照，"40" 与之对比）
df_tc <- df_clean %>%
  dplyr::mutate(percentCoherence = factor(percentCoherence))

# 用 brms 拟合贝叶斯 logistic 回归（先验与上文模型定义一致）
fit <- brms::brm(
  formula = correct ~ percentCoherence,
  data = df_tc,
  family = brms::bernoulli(link = "logit"),
  prior = c(
    brms::prior(normal(0, 10), class = "Intercept"),
    brms::prior(normal(0, 10), class = "b")
  ),
  chains = 4,
  iter = 2000,
  warmup = 1000,
  seed = 123,
  cores = 4,
  file = here::here("tmpdata", "lec12_brms_evans")  # 缓存：存在即加载
)

fit_trace <- bayesplot::mcmc_trace(
  fit,
  pars = c("b_Intercept", "b_percentCoherence40")
) +
  papaja::theme_apa()
fit_trace

# 提取后验抽样（4 条链 × 每条链 1000 个 = 4000 个）
post <- posterior::as_draws_df(fit)

# b_percentCoherence40 的 95% 最高密度区间
bayestestR::hdi(post$b_percentCoherence40)

# 两个固定效应的后验摘要：估计值、标准误、95% 可信区间
brms::fixef(fit)

# 设置模拟样本数
set.seed(84735)  # 先验抽样可复现
S <- 10000

# 从先验中抽样
beta_0_prior <- rnorm(S, mean = 0, sd = 10)
beta_1_prior <- rnorm(S, mean = 0, sd = 10)

# 计算先验预测概率
pi_10_prior <- plogis(beta_0_prior)          # x = 0
pi_40_prior <- plogis(beta_0_prior + beta_1_prior)  # x = 1

# 转换为数据框用于绘图
prior_df <- data.frame(
  pi_10 = pi_10_prior,
  pi_40 = pi_40_prior
) %>%
  tidyr::pivot_longer(cols = tidyselect::everything(), names_to = "condition", values_to = "pi")

# 绘图：先验预测概率分布
ggplot(prior_df, aes(x = pi, fill = condition)) +
  geom_histogram(aes(y = after_stat(density)), alpha = 0.7, bins = 100,
                 position = "identity") +
  scale_x_continuous(name = expression("Predicted probability (" * pi * ")")) +
  scale_fill_manual(
    values = c("pi_10" = "skyblue", "pi_40" = "salmon"),
    labels = c("10% coherence", "40% coherence")
  ) +
  labs(
    title = expression("Prior Predictive Distribution of " * pi),
    y = "Density (approx.)",
    fill = "Condition"
  ) +
  papaja::theme_apa()

set.seed(123)

# 要绘制的 percentCoherence 范围
percent_coherence <- seq(0, 50, length.out = 200)

# 随机抽取 50 个样本
n_curves <- 50
sample_idx <- sample(S, n_curves)

# 构建每条直线：只基于 (10, pi10) 和 (40, pi40) 两点线性插值
curve_data <- purrr::map_dfr(sample_idx, ~ {
  pi10 <- plogis(beta_0_prior[.x])              # x = 10 → logit = beta0
  pi40 <- plogis(beta_0_prior[.x] + beta_1_prior[.x])  # x = 40 → logit = beta0 + beta1

  # 线性插值：用两点定义直线 y = a + b * x
  # 已知: (x1=10, y1=pi10), (x2=40, y2=pi40)
  slope <- (pi40 - pi10) / (40 - 10)
  intercept <- pi10 - slope * 10

  tibble::tibble(
    draw = .x,
    percentCoherence = percent_coherence,
    prob_correct = intercept + slope * percent_coherence
  )
})

# 绘图
ggplot(curve_data, aes(x = percentCoherence, y = prob_correct, group = draw)) +
  geom_line(color = "grey60", alpha = 0.7, linewidth = 0.5) +
  # 可选：添加两个关键点的平均值
  geom_point(
    data = tibble::tibble(
      pc = c(10, 40),
      pi_mean = c(
        mean(plogis(beta_0_prior)),
        mean(plogis(beta_0_prior + beta_1_prior))
      )
    ),
    aes(x = pc, y = pi_mean),
    color = "red",
    size = 2,
    inherit.aes = FALSE
  ) +
  labs(
    x = "percentCoherence",
    y = "probability of correct",
    title = "50 Prior Predictive Linear Models",
    subtitle = expression(paste(
      "Each line connects (10%, ", pi[10], ") and (40%, ", pi[40],
      ") with straight line"
    ))
  ) +
  scale_x_continuous(breaks = seq(0, 50, by = 10)) +
  coord_cartesian(ylim = c(0, 1)) +
  papaja::theme_apa()

set.seed(123)
# 定义连续的 percentCoherence
percent_coherence <- seq(0, 50, length.out = 200)
x_continuous <- (percent_coherence - 10) / 30  # 10%→0, 40%→1

# 随机抽取 50 条曲线
n_curves <- 50
sample_idx <- sample(S, n_curves)

# 构建曲线数据
curve_data <- purrr::map_dfr(sample_idx, ~ {
  tibble::tibble(
    draw = .x,
    percentCoherence = percent_coherence,
    prob_correct = plogis(beta_0_prior[.x] + beta_1_prior[.x] * x_continuous)
  )
})

# 绘图
ggplot(curve_data, aes(x = percentCoherence, y = prob_correct, group = draw)) +
  geom_line(color = "grey60", alpha = 0.7, linewidth = 0.5) +
  # 添加两个条件下的平均预测概率（红点）
  geom_point(
    data = tibble::tibble(
      pc = c(10, 40),
      pi_mean = c(
        mean(plogis(beta_0_prior)),
        mean(plogis(beta_0_prior + beta_1_prior))
      )
    ),
    aes(x = pc, y = pi_mean),
    color = "red",
    size = 2,
    inherit.aes = FALSE
  ) +
  labs(
    x = "percentCoherence",
    y = "probability of correct",
    title = "Relationships between percentCoherence and the probability of correct",
    subtitle = paste0("50 prior predictive logistic curves (", n_curves, " draws from prior)")
  ) +
  scale_x_continuous(breaks = seq(0, 50, by = 10)) +
  coord_cartesian(ylim = c(0, 1)) +
  papaja::theme_apa()

# 1. 取两个固定效应的后验抽样（上文已用 posterior::as_draws_df() 抽出）
beta_0_samples <- post$b_Intercept
beta_1_samples <- post$b_percentCoherence40

# 2. 设定绘制多少条曲线（例如 50 条）
n_curves <- 50
set.seed(123)  # 为了可重复性
sample_idx <- sample(length(beta_0_samples), size = n_curves)

# 3. 构建数据框：每条线有2个点（10% 与 40% 两个条件）
coherence_levels <- c(10, 40)

plot_data <- tibble::tibble(
  curve_id = rep(seq_len(n_curves), each = 2),
  coherence = rep(coherence_levels, times = n_curves),
  prob = c(
    plogis(beta_0_samples[sample_idx]),                    # 10% 的预测概率
    plogis(beta_0_samples[sample_idx] + beta_1_samples[sample_idx])  # 40% 的预测概率
  )
)

# 4. 绘图
ggplot(plot_data, aes(x = coherence, y = prob, group = curve_id)) +
  geom_line(color = "grey60", alpha = 0.5) +
  scale_x_continuous(breaks = coherence_levels, name = "Percent Coherence") +
  scale_y_continuous(limits = c(0, 1), name = "Probability of Correct") +
  labs(
    title = paste(n_curves, "Posterior Plausible Models")
  ) +
  papaja::theme_apa()

# 1. 取后验抽样（beta_0 与 beta_1）
beta_0_samp <- post$b_Intercept
beta_1_samp <- post$b_percentCoherence40

# 2. 计算 40% 条件下的预测概率（pi_40）
pi_40_samp <- plogis(beta_0_samp + beta_1_samp)

# 3. 生成后验预测样本：对每个后验样本，模拟一个新观测 y_new ~ Bernoulli(pi_40)
set.seed(123)  # 为了可重复性
y_pred <- rbinom(length(pi_40_samp), size = 1, prob = pi_40_samp)

# 4. 计算 0 和 1 的比例
prop_table <- prop.table(table(y_pred))
prop_df <- data.frame(
  correct = as.integer(names(prop_table)),
  proportion = as.numeric(prop_table)
)

# 5. 绘制柱状图
ggplot(prop_df, aes(x = factor(correct), y = proportion, fill = factor(correct))) +
  geom_col(width = 0.6, show.legend = FALSE) +
  scale_fill_manual(values = c("#70AD47", "#4472C4")) +  # 绿色和蓝色，可自定义
  geom_text(aes(label = scales::percent(proportion, accuracy = 0.1)),
            vjust = -0.4, size = 4) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(
    title = "Out-of-sample Prediction (x = 1)",
    x = "Correct",
    y = "Proportion"
  ) +
  papaja::theme_apa() +
  scale_x_discrete(labels = c("0" = "Incorrect", "1" = "Correct"))

# 不确定性区间（95%预测区间）
quantile(pi_40_samp, c(0.025, 0.975))

# 用同一个模型对原始观测做后验分类
df_cls <- df_tc

# 1. 计算两个条件下的后验平均预测概率
pi_10_mean <- mean(plogis(post$b_Intercept))
pi_40_mean <- mean(plogis(post$b_Intercept + post$b_percentCoherence40))

df_cls$pi <- ifelse(df_cls$percentCoherence == "10", pi_10_mean, pi_40_mean)

# 2. 为每个观测生成一个预测结果（基于其 pi）
set.seed(123)
df_cls$prediction <- rbinom(n = nrow(df_cls), size = 1, prob = df_cls$pi)

# 3. 查看前几行
head(df_cls[, c("subject", "percentCoherence", "correct", "pi", "prediction")])

# 定义计算混淆矩阵函数（TP, TN, FP, FN）
calculate_confusion_table <- function(dat, y_col = "correct", yhat_col = "prediction") {
  # 计算各种情况的数量
  TN <- sum((dat[[y_col]] == 0) & (dat[[yhat_col]] == 0))  # 真阴性
  FP <- sum((dat[[y_col]] == 0) & (dat[[yhat_col]] == 1))  # 假阳性
  FN <- sum((dat[[y_col]] == 1) & (dat[[yhat_col]] == 0))  # 假阴性
  TP <- sum((dat[[y_col]] == 1) & (dat[[yhat_col]] == 1))  # 真阳性

  # 创建 DataFrame 来表示列联表
  contingency_df <- data.frame(
    `$\\hat{Y} = 0$` = c(TN, FN),
    `$\\hat{Y} = 1$` = c(FP, TP),
    row.names = c('$Y=0$', '$Y=1$')
  )

  # 返回结果（R 会把最后一个表达式作为返回值）
  list(
    TN = TN,
    FP = FP,
    FN = FN,
    TP = TP,
    contingency_df = contingency_df
  )
}

# 计算混淆矩阵
cm <- calculate_confusion_table(df_cls, y_col = "correct", yhat_col = "prediction")

cm$contingency_df

# 计算指标 Accuracy, Sensitivity, Specificity
accuracy <- (cm$TP + cm$TN) / nrow(df_cls)
sensitivity <- ifelse(cm$TP + cm$FN > 0, cm$TP / (cm$TP + cm$FN), 0)
specificity <- ifelse(cm$TN + cm$FP > 0, cm$TN / (cm$TN + cm$FP), 0)

cat("\n")
cat("True Positive:", cm$TP, "\n")
cat("False Positive:", cm$FP, "\n")
cat("True Negative:", cm$TN, "\n")
cat("False Negative:", cm$FN, "\n")

cat("准确性:", accuracy, "\n")
cat("敏感性:", sensitivity, "\n")
cat("特异性:", specificity, "\n")

# === 1. 数据加载 ===
df_raw <- read.csv(here::here("data", "Data_Sum_HPP_Multi_Site_Share.csv"))

# === 2. 数据筛选与清洗 ===
df_hpp <- df_raw %>%
  dplyr::filter(Site == "Tsinghua") %>%
  dplyr::select(romantic, avoidance_r, sex) %>%
  dplyr::mutate(
    romantic = ifelse(romantic == 2, 0, 1),  # 2 → "no" → 0; 1 → "yes" → 1
    romantic = factor(romantic, levels = c(0, 1), labels = c("no", "yes")),  # 转换为因子
    index = seq_len(dplyr::n())  # 设置索引（1 到 n）
  )

# === 3. 绘制raincloud图（抖动点 + 箱线图 + 半密度）===
p_raincloud <- ggplot(df_hpp, aes(x = romantic, y = avoidance_r, fill = romantic)) +
  geom_point(shape = 21, size = 1.2, stroke = 0.15, alpha = 0.45, colour = "grey20",
             position = position_jitter(width = 0.10, height = 0, seed = 12),
             aes(x = as.numeric(romantic) - 0.34)) +
  geom_boxplot(width = 0.06, outlier.shape = NA, alpha = 0.9, colour = "grey25",
               linewidth = 0.4, aes(x = as.numeric(romantic) - 0.10)) +
  ggdist::stat_halfeye(adjust = 1, width = 0.40, .width = 0, justification = 0,
               alpha = 0.6, colour = NA, point_colour = NA,
               aes(x = as.numeric(romantic) + 0.02)) +
  scale_fill_manual(values = c("no" = "red", "yes" = "blue")) +
  scale_x_continuous(breaks = c(1, 2), labels = c("no", "yes"),
                     expand = expansion(add = 0.85)) +
  labs(
    x = "Romantic Relationship",
    y = "Avoidance (Reversed)",
    fill = "Romantic"
  ) +
  papaja::theme_apa(base_size = 14) +
  theme(legend.position = "none")

p_raincloud

# ────────────────────────────────
# 练习（留白）：... 处需要你补全，参考答案见课件对应页
# ────────────────────────────────
# === 4. 用 brms 拟合 logistic 回归 ===
fit_hpp <- brms::brm(
  formula = ...,              # 因变量 ~ 自变量
  data = ...,                 # 数据
  family = brms::bernoulli(link = "logit"),
  prior = c(
    brms::prior(normal(0, 0.5), class = "Intercept"),
    brms::prior(normal(0, 0.5), class = "b")
  ),
  chains = 4,
  iter = 5000,
  warmup = 1000,
  seed = 84735,
  cores = 4
)

# ────────────────────────────────
# 练习（留白）：... 处需要你补全，参考答案见课件对应页
# ────────────────────────────────
trace <- bayesplot::mcmc_trace(fit_hpp, pars = c("...", "...")) +
  papaja::theme_apa()
trace

# ────────────────────────────────
# 练习（留白）：... 处需要你补全，参考答案见课件对应页
# ────────────────────────────────
# 后验密度叠加图
post_hpp <- posterior::as_draws_df(fit_hpp)

p_density <- bayesplot::mcmc_dens_overlay(post_hpp, pars = c("...", "...")) +
  papaja::theme_apa()

p_density

# ────────────────────────────────
# 练习（留白）：... 处需要你补全，参考答案见课件对应页
# ────────────────────────────────
# === 8. 绘制后验预测回归线 + 真实数据点 ===
# 从后验抽样中取出两个固定效应（post_hpp 见上一节）
beta_0_samp <- post_hpp$b_Intercept
beta_1_samp <- post_hpp$b_avoidance_r

# 创建网格
x_grid <- seq(min(df_hpp$avoidance_r), max(df_hpp$avoidance_r), length.out = 100)

# 选择 50 条后验曲线
set.seed(123)
idx <- sample(length(beta_0_samp), 50)

# 构建曲线数据
curve_df <- purrr::map_dfr(idx, ~ {
  tibble::tibble(
    draw = .x,
    avoidance_r = x_grid,
    pi = plogis(beta_0_samp[.x] + beta_1_samp[.x] * x_grid)
  )
})

# 绘图
p_posterior_line <- ggplot(curve_df, aes(x = avoidance_r, y = pi, group = draw)) +
  geom_line(color = "grey60", alpha = 0.5) +
  geom_point(data = df_hpp, aes(x = avoidance_r, y = as.integer(romantic == "yes"),
                            color = factor(romantic)),
             size = 2, alpha = 0.7,
             inherit.aes = FALSE) +
  scale_color_manual(values = c("red", "blue"), labels = c("no", "yes")) +
  labs(
    title = "Posterior Predictive Regression Lines",
    x = "avoidance_r",
    y = "P(romantic = yes)"
  ) +
  papaja::theme_apa() +
  theme(legend.position = "top")

p_posterior_line

# ────────────────────────────────
# 练习（留白）：... 处需要你补全，参考答案见课件对应页
# ────────────────────────────────
# === 9. 对新数据 X=1 进行预测（柱状图）===
# 假设新样本的 avoidance_r = 1（标准化后）
new_x <- 1
pi_new <- plogis(... + ... * ...)
y_pred_new <- rbinom(length(pi_new), 1, pi_new)

# 汇总比例
prop_df <- tibble::tibble(
  class = c("no", "yes"),
  proportion = as.numeric(prop.table(table(factor(y_pred_new, levels = 0:1))))
)

p_prediction_bar <- ggplot(prop_df, aes(x = class, y = proportion, fill = class)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  scale_fill_manual(values = c("no" = "#70AD47", "yes" = "#4472C4")) +
  geom_text(aes(label = scales::percent(proportion, accuracy = 0.1)),
            vjust = -0.4, size = 4) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(
    title = "Out-of-sample Prediction (X = 1)",
    x = "Romantic",
    y = "Proportion"
  ) +
  papaja::theme_apa() +
  theme(plot.title = element_text(hjust = 0.5))

p_prediction_bar

# ────────────────────────────────
# 练习（留白）：... 处需要你补全，参考答案见课件对应页
# ────────────────────────────────
# === 10. 后验预测评估：混淆矩阵 & 指标 ===
# 为原始数据生成预测（使用后验均值）
df_hpp$pi_mean <- plogis(mean(...) + mean(...) * df_hpp$avoidance_r)
df_hpp$prediction <- rbinom(nrow(df_hpp), 1, df_hpp$pi_mean)

# 计算指标
tp <- sum(df_hpp$romantic == ... & df_hpp$prediction == ...)
fp <- sum(df_hpp$romantic == ... & df_hpp$prediction == ...)
tn <- sum(df_hpp$romantic == ... & df_hpp$prediction == ...)
fn <- sum(df_hpp$romantic == ... & df_hpp$prediction == ...)

accuracy <- (tp + tn) / nrow(df_hpp)
sensitivity <- ifelse(tp + fn > 0, tp / (tp + fn), 0)
specificity <- ifelse(tn + fp > 0, tn / (tn + fp), 0)

# 打印结果
cat("\n")
cat("True Positive:", tp, "\n")
cat("False Positive:", fp, "\n")
cat("True Negative:", tn, "\n")
cat("False Negative:", fn, "\n")
cat("准确性:", accuracy, "\n")
cat("敏感性:", sensitivity, "\n")
cat("特异性:", specificity, "\n")

# ────────────────────────────────
# 练习（留白）：... 处需要你补全，参考答案见课件对应页
# ────────────────────────────────
# 参考答案（把上面的空白填好之后）
fit_hpp <- brms::brm(
  formula = romantic ~ avoidance_r,
  data = df_hpp,
  family = brms::bernoulli(link = "logit"),
  prior = c(
    brms::prior(normal(0, 0.5), class = "Intercept"),
    brms::prior(normal(0, 0.5), class = "b")
  ),
  chains = 4, iter = 5000, warmup = 1000, seed = 84735, cores = 4
)

# 填空对照：trace = c("b_Intercept", "b_avoidance_r")
# pi_new = plogis(post_hpp$b_Intercept + post_hpp$b_avoidance_r * new_x)
# tp = sum(df_hpp$romantic == "yes" & df_hpp$prediction == 1)，其余同理
