#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| trusted: true
#| collapsed: false
#| jupyter: {}
#| tags: []
#| slideshow: {slide_type: slide}
#| scrolled: false
#| notebookId: 69314bc9acf9f6be535fa68b
#| hide_input: false
# 安装和加载包
options(repos = c(CRAN = "https://mirrors.tuna.tsinghua.edu.cn/CRAN/"))
if (!requireNamespace('pacman', quietly = TRUE)) {
    install.packages('pacman')
}

pacman::p_load("tidyverse","ggplot2", "dplyr","gridExtra","papaja", "patchwork","bayesplot",
               "rstan",'logspline', "easystats","brms","knitr")
options(warn = -1)  # 抑制警告
set.seed(12345)
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: true
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
df <- read.csv('data/brief_self_control_survey.csv')

# 查看数据基本结构（关键：确认被试ID、项目列、作答分数列）
cat("数据维度：", dim(df), "\n")  # 输出数据行数（被试数×项目数）和列数
head(df, 3)  # 查看前3行数据

colnames(df)
nrow(df)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
stan_model_code <- "
data {
  int<lower=1> N;               // 总观测数
  int<lower=1> I;               // 被试数
  int<lower=1> J;               // 题项数
  int<lower=1, upper=I> person[N]; // 每个观测对应的被试索引
  int<lower=1, upper=J> item[N];   // 每个观测对应的题项索引
  int<lower=1, upper=5> y[N];      // 有序响应 (1~5)
}
parameters {
  vector[I] X;                  // 自变量: X_i = theta_i (被试能力)
  vector[J] beta;               // 参数: beta_j (题项难度偏移)
  ordered[4] kappa;             // 参数: 全局阈值
  real<lower=0> sigma_X;        // X 的标准差
  real<lower=0> sigma_beta;     // beta 的标准差
}
model {
  // 先验分布
  sigma_X ~ normal(0, 1) T[0,];
  sigma_beta ~ normal(0, 1) T[0,];
  
  X ~ normal(0, sigma_X);
  beta ~ normal(0, sigma_beta);
  kappa ~ normal(0, 2);

  // 似然
  for (n in 1:N) {
    real eta = X[person[n]] + beta[item[n]]; // 线性预测器 η_n = X_i + β_j
    y[n] ~ ordered_logistic(eta, kappa);
  }
}
"
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 数据清洗：保留核心列+转换为因子

# 随机选择100人，减小计算量
set.seed(12345)
new_sample <- sample(df$worker_id,100)

# 选择这100人的数据并为IRT准备
clean_df <- df %>%
  dplyr::filter(worker_id %in% new_sample) %>%
  dplyr::mutate(
    subject = factor(worker_id),   # 被试ID（对应worker_id）
    item = factor(question_num),   # 项目编号（对应question_num）
    resp = as.integer(response)    # 作答分数（对应response，确保为整数）
  ) %>%
  dplyr::select(subject, item, resp) %>%  # 保留IRT模型必需列
  dplyr::filter(!is.na(resp))       # 删除缺失值

# 查看clean_df关键信息（确认数据结构符合IRT要求）
cat("数据维度：", dim(clean_df), "\n")
cat("被试数量：", n_distinct(clean_df$subject), "\n")
cat("项目数量：", n_distinct(clean_df$item), "\n")
cat("作答分数分布：\n")
table(clean_df$resp)  # 确认是有序多分类（如1-5分）
head(clean_df,3) # 查看前三列
#
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 1. 模型公式（cumulative家族对应GRM，无区分度参数）
irt_formula <- bf(
  resp ~ 1 + (1 | item) + (1 | subject),  # 仅含项目易度和被试特质
  family = brmsfamily("cumulative", link = "logit")  # logit链接适配有序数据
)

# 2. 设定先验（弱信息先验，避免干扰数据）
irt_prior <- c(
  # 被试潜在特质（自我控制水平）标准差：半正态先验（弱信息）
  prior("normal(0, 1)", class = "sd", group = "subject"),
  # 项目易度标准差：半正态先验（控制项目难度差异范围）
  prior("normal(0, 1)", class = "sd", group = "item"),
  # 全局阈值参数：正态先验（确保阈值有序且范围合理）
  prior("normal(0, 2)", class = "Intercept")
)

#get_prior(
  #formula = irt_formula,
  #data = clean_df,
  #family = brmsfamily("cumulative", "logit")
#)

# 3. 拟合模型（MCMC采样，确保收敛性）
irt_fit <- brm(
  formula = irt_formula,
  prior = irt_prior,
  data = clean_df,
  chains = 4,          # 4条链验证收敛
  iter = 2000,         # 总迭代（1000次预热+1000次推断）
  warmup = 1000,
  cores = 4,           # 并行加速
  seed = 1234,         # 结果可重复
  control = list(adapt_delta = 0.95)  # 避免采样发散
)

# 模型一次运行时间较久，建议大家保存模型，避免意外跳出或刷新中断后耗去过长时间🥲。
saveRDS(irt_fit, "fit_1pl_grm_clean.rds")
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
summary(irt_fit)
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 1. 加载已保存的模型
#irt_fit <- readRDS("fit_1pl_grm_clean.rds")

# 2. 提取模型参数
thresholds <- fixef(irt_fit)[, "Estimate"]  # 各分数等级的阈值

# 3. 定义能力参数θ范围
theta_range <- seq(-4, 4, length.out = 200)

# 4. 计算累积概率（修复版本）
n_categories <- length(thresholds) + 1  # 响应类别数

# 计算累积概率矩阵（每列对应一个阈值）
cum_prob <- sapply(thresholds, function(tau) {
  1 / (1 + exp(-(theta_range - tau)))
})

# 构建完整的累积概率矩阵
# 每行是一个θ值，每列是P(Y ≥ k)
category_prob_matrix <- cbind(
  1,                          # P(Y ≥ 1) = 1（所有人）
  cum_prob,                   # P(Y ≥ 2), P(Y ≥ 3), ...
  0                           # P(Y ≥ K+1) = 0（无人）
)

# 计算每个类别的概率：P(Y = k) = P(Y ≥ k) - P(Y ≥ k+1)
prob_matrix <- t(apply(category_prob_matrix, 1, function(row) {
  -diff(row)  # 注意要取负数，因为概率是递减的
}))

# 转换为长格式数据框
prob_df <- data.frame(
  theta = rep(theta_range, n_categories),
  category = rep(1:n_categories, each = length(theta_range)),
  probability = as.vector(prob_matrix)
)

# 检查数据维度（调试用）
cat("theta_range长度:", length(theta_range), "\n")
cat("类别数:", n_categories, "\n")
cat("prob_df维度:", dim(prob_df), "\n")
cat("概率范围:", range(prob_df$probability), "\n")

# 5. 绘制ICC曲线
p1 <- ggplot(prob_df, aes(x = theta, y = probability, color = factor(category))) +
  geom_line(linewidth = 1.2) +

  # 坐标轴设置
  scale_x_continuous(
    name = expression(theta),
    limits = c(-4, 4),
    breaks = seq(-4, 4, 1)
  ) +
  scale_y_continuous(
    name = expression(P(theta * "," * k)),
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2)
  ) +

  # APA主题
  theme_apa() +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10)
  ) +

  # 图例标签
  labs(
    title = "Item Characteristic Curve (ICC)",
    color = "Response\nCategory"
  ) +

  # 颜色调整
  scale_color_viridis_d(option = "plasma", end = 0.9)

print(p1)
#ggsave("icc_curve_grm_apa.png", width = 8, height = 6, dpi = 300)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: true
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
df_raw <- read.csv('data/Data_Raw_HPP_Multi_Site_Share.csv')

# 筛选站点为"Tsinghua"的数据
df <- df_raw %>%
  filter(Site == "Tsinghua")
df
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: true
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 检查 stress1–stress14 是否存在
stress_cols <- paste0("stress", 1:14)
missing <- setdiff(stress_cols, names(df))
if (length(missing) > 0) stop("缺失题目列: ", paste(missing, collapse = ", "))

# 提取题目 + 创建 ID
df_pss <- df %>%
  select(all_of(stress_cols)) %>%
  mutate(person_id = row_number()) %>%
  select(person_id, all_of(stress_cols))

# 反向计分（假设量表为 1–5）
reverse_items <- c(4, 5, 10, 11, 13, 14)
df_pss <- df_pss %>%
  mutate(across(all_of(paste0("stress", reverse_items)), ~ 6 - .x))

# 提取题目 + 创建 ID
set.seed(12345)
df_pss_long <- df %>%
  select(all_of(stress_cols)) %>%
  mutate(subject = row_number()) %>%
  dplyr::mutate(subject = paste("s", subject, sep = "")) %>%
  # 随机选择100个人的数据作为测试
  slice_sample(n=100) %>%
  select(subject, all_of(stress_cols)) %>%
  # 转为长格式
  tidyr::pivot_longer(
      cols=starts_with("stress"),
      names_to = "item",
      values_to = "resp"
  )

head(df_pss_long)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 1. 模型公式（bernoulli("logit")家族对应1PL，无区分度参数）
irt_formula_1pl <- bf(
  resp ~ 1 + (1 | item) + (1 | subject),
  #family = (bernoulli("logit"))
  family = brmsfamily("cumulative", link = "logit")  # logit链接适配有序数据
)

# 2. 设定先验（弱信息先验，避免干扰数据）# 可以先用brms内置的先验
#irt_prior_1pl <- c(
#  # 被试潜在特质标准差
#  prior("normal(0, 2)", class = "...", group = "..."),
#  # 项目易度标准差
#  prior("normal(0, 2)", class = "...", group = "..."),
#  # 全局阈值参数：正态先验（确保阈值有序且范围合理）
#  prior("normal(0, 5)", class = "Intercept")
#)
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 3. 拟合模型（MCMC采样，确保收敛性）
irt_fit_1pl <- brm(
  formula = irt_formula_1pl,
  # prior = ...,
  data = df_pss_long,
  chains = 4,          # 4条链验证收敛
  iter = 2000,         # 总迭代（1000次预热+1000次推断）
  warmup = 1000,
  cores = 4,           # 并行加速
  seed = 1234,         # 结果可重复
  control = list(adapt_delta = 0.95)  # 避免采样发散
)
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 可以查看brms使用的priors是什么
get_prior(
  formula = irt_formula_1pl,
  data = df_pss_long,
  family = (bernoulli("logit"))
)

summary(irt_fit_1pl)
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 1PL 收敛可视化（迹图+密度图）
param_1pl <- c("sd_item__Intercept", "sd_subject__Intercept")

p1_trace <- bayesplot::mcmc_trace(irt_fit_1pl, pars = param_1pl, facet_args = list(ncol = 1)) +
  ggtitle("Trace Plots of 1PL Core Parameters") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))+
  papaja::theme_apa()

p1_dens <- bayesplot::mcmc_dens(irt_fit_1pl, pars = param_1pl, facet_args = list(ncol = 2)) +
  ggtitle("Posterior Density Plots of 1PL Core Parameters") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))+
  papaja::theme_apa()

grid.arrange(p1_trace, p1_dens, ncol = 1, heights = c(2, 1))
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 1. 设定先验（新增区分度参数的先验）
prior_2pl <- c(
  # 被试特质标准差：固定为1（解决模型识别问题，IRT核心设定）
  prior("constant(1)", class = "sd", group = "subject"),
  # 项目易度标准差：与1PL一致，保证可比性
  prior("normal(0, 1)", class = "sd", group = "item"),
  # 项目区分度（disc参数）标准差：对数正态先验（确保αᵢ>0，弱信息）
  prior("normal(0, 0.5)", class = "sd", group = "item", dpar = "disc"),
  # 全局阈值参数：与1PL一致，保证可比性
  prior("normal(0, 2)", class = "Intercept")
)

# 2. 模型公式（新增disc参数预测项目区分度）
formula_2pl <- bf(
  resp ~ 1 + (1 |i| item) + (1 | subject),  # |i|关联项目易度与区分度
  disc ~ 1 + (1 |i| item),                  # 独立估计每个项目的区分度
  family = brmsfamily("cumulative", link = "logit")
)

# 3. 拟合模型（参数与1PL一致，保证对比公平性）
fit_2pl <- brm(
  formula = formula_2pl,
  data = clean_df,
  prior = prior_2pl,
  chains = 4,
  iter = 2000,
  warmup = 1000,
  cores = 4,
  seed = 1234,
  control = list(adapt_delta = 0.95)
)

# again: 模型一次运行时间较久，建议大家保存模型，避免意外跳出或刷新中断后耗去过长时间🥲。
#saveRDS(fit_2pl, "fit_2pl_grm_clean.rds")
#fit_2pl
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 统一可视化风格为APA格式（papaja包的theme_apa()）
theme_set(papaja::theme_apa())

# 加载模型
#fit_1pl <- readRDS("tmpdata/irt_fit_grm_clean.rds")
#fit_2pl <- readRDS("tmpdata/fit_2pl_grm_clean.rds")


# 核心参数提取（用于模型评估可视化）
param_1pl <- c("sd_item__Intercept", "sd_subject__Intercept")
param_2pl <- c("sd_item__Intercept", "sd_subject__Intercept", "sd_item__disc_Intercept")

# 核心数据提取（用于后续对比）
clean_data <- irt_fit$data  # 两种模型使用同一数据，保证对比公平性
n_subj <- n_distinct(clean_data$subject)
n_item <- n_distinct(clean_data$item)
cat(sprintf("分析数据：被试数=%d，项目数=%d，作答记录数=%d\n",
            n_subj, n_item, nrow(clean_data)))
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 1. 1PL GRM收敛可视化（迹图+密度图）
p1_trace <- bayesplot::mcmc_trace(..., pars = ..., facet_args = list(ncol = 1)) +
  ggtitle("Trace Plots of 1PL GRM Core Parameters") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))  # APA标题居中

p1_dens <- bayesplot::mcmc_dens(irt_fit, pars = param_1pl, facet_args = list(ncol = 2)) +
  ggtitle("Posterior Density Plots of 1PL GRM Core Parameters") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))

grid.arrange(p1_trace, p1_dens, ncol = 1, heights = c(2, 1))
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 2. 2PL GRM收敛可视化
p2_trace <- bayesplot::mcmc_trace(..., pars = ..., facet_args = list(ncol = 1)) +
  ggtitle("Trace Plots of 2PL GRM Core Parameters") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))

p2_dens <- bayesplot::mcmc_dens(fit_2pl, pars = param_2pl, facet_args = list(ncol = 3)) +
  ggtitle("Posterior Density Plots of 2PL GRM Core Parameters") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))

grid.arrange(p2_trace, p2_dens, ncol = 1, heights = c(2, 1))
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 计算LOO指标（leave-one-out交叉验证，避免过拟合）
loo::loo(irt_fit,fit_2pl)

#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 生成后验预测样本
ppd_1pl <- brms::posterior_predict(..., draws = 1000)
ppd_2pl <- brms::posterior_predict(..., draws = 1000)

# 1. Density图重叠（实际数据vs预测数据）
p_ppc_dens_1pl <- ppc_dens_overlay(y = clean_data$resp, yrep = ppd_1pl[1:50, ]) +
  labs(x = "Response Score", y = "Density", title = "1PL GRM Posterior Predictive Density Overlap") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))

p_ppc_dens_2pl <- ppc_dens_overlay(y = clean_data$resp, yrep = ppd_2pl[1:50, ]) +
  labs(x = "Response Score", y = "Density", title = "2PL GRM Posterior Predictive Density Overlap") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))

# 2. 均值统计量对比（实际均值vs预测均值分布）
p_ppc_mean_1pl <- ppc_stat(y = clean_data$resp, yrep = ppd_1pl, stat = "mean") +
  labs(x = "Mean Response Score", y = "Density", title = "1PL GRM Posterior Predictive Mean Comparison") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))

p_ppc_mean_2pl <- ppc_stat(y = clean_data$resp, yrep = ppd_2pl, stat = "mean") +
  labs(x = "Mean Response Score", y = "Density", title = "2PL GRM Posterior Predictive Mean Comparison") +
  theme(plot.title = element_text(hjust = 0.5, size = 12))

# 组合PPC图
grid.arrange(p_ppc_dens_1pl, p_ppc_dens_2pl, p_ppc_mean_1pl, p_ppc_mean_2pl,
             ncol = 1, nrow = 4)
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 提取被试随机效应（后验摘要）
subj_ranef_1pl <- ranef(irt_fit, summary = TRUE)$subject
subj_ranef_2pl <- ranef(fit_2pl, summary = TRUE)$subject
# 转换为数据框，并添加行名作为 subject ID
subj_df_1pl <- as.data.frame(subj_ranef_1pl) %>%
  rownames_to_column("subject") %>%
  rename(
    Estimate = Estimate.Intercept,
    Lower = Q2.5.Intercept,
    Upper = Q97.5.Intercept
  ) %>%
  # 按 Estimate 排序
  arrange(Estimate) %>%
  # 添加排序后的编号（Person Number）
  mutate(Person_Number = row_number())

subj_df_2pl <- as.data.frame(subj_ranef_2pl) %>%
  rownames_to_column("subject") %>%
  rename(
    Estimate = Estimate.Intercept,
    Lower = Q2.5.Intercept,
    Upper = Q97.5.Intercept
  ) %>%
  # 按 Estimate 排序
  arrange(Estimate) %>%
  # 添加排序后的编号（Person Number）
  mutate(Person_Number = row_number())

#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 绘制 1pl 森林图（排序后）
p_person_1pl <- ggplot(subj_df_1pl, aes(x = Estimate, y = Person_Number)) +
  # 绘制 95% CI 区间
  geom_errorbar(aes(xmin = Lower, xmax = Upper), width = 0.2, color = "gray50", size = 0.8) +
  # 绘制后验均值点
  geom_point(color = "black", size = 2) +
  # 标题和坐标轴标签
  labs(
    x = "Estimate",
    y = "Person Number (Sorted)",
    title = "Posterior means and 95% credible intervals of person parameters (sorted) as estimated by model fit_1pl."
  ) +
  papaja::theme_apa()

  # 确保 X 轴范围合理
  scale_x_continuous(limits = c(-5, 5))

  p_person_1pl
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 绘制 2pl 森林图（排序后
p_person_2pl <- ggplot(subj_df_2pl, aes(x = Estimate, y = Person_Number)) +
  # 绘制 95% CI 区间
  geom_errorbar(aes(xmin = Lower, xmax = Upper), width = 0.2, color = "gray50", size = 0.8) +
  # 绘制后验均值点
  geom_point(color = "black", size = 2) +
  # 标题和坐标轴标签
  labs(
    x = "Estimate",
    y = "Person Number (Sorted)",
    title = "Posterior means and 95% credible intervals of person parameters (sorted) as estimated by model fit_2pl."
  ) +
  papaja::theme_apa()

  # 确保 X 轴范围合理
  scale_x_continuous(limits = c(-5, 5))

  p_person_2pl
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 1PL: 提取项目易度（随机效应）
ranef_1pl <- ranef(irt_fit, summary = TRUE)$item

# 转换为数据框
df <- as.data.frame(ranef_1pl)

# 根据实际列名重命名
item_1pl <- df %>%
  rownames_to_column("item") %>%
  rename(
    Easiness_Mean = Estimate.Intercept,
    Easiness_Lower = Q2.5.Intercept,
    Easiness_Upper = Q97.5.Intercept
  ) %>%
  mutate(
    Model = "1PL GRM",
    Discrimination_Mean = 1
  ) %>%
  select(Model, item, Easiness_Mean, Easiness_Lower, Easiness_Upper, Discrimination_Mean)

item_1pl
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 2PL: 提取项目易度和区分度
ranef_2pl <- ranef(fit_2pl, summary = TRUE)

# 易度（主公式）
easiness_df <- as.data.frame(ranef_2pl$item) %>%
  rownames_to_column("item") %>%
  rename(
    Easiness_Mean = Estimate.Intercept,
    Easiness_Lower = Q2.5.Intercept,
    Easiness_Upper = Q97.5.Intercept
  )

# 区分度（disc 公式）
disc_df <- as.data.frame(ranef_2pl$item) %>%
  rownames_to_column("item") %>%
  rename(
    Discrimination_Mean = Estimate.disc_Intercept,
    Discrimination_Lower = Q2.5.disc_Intercept,
    Discrimination_Upper = Q97.5.disc_Intercept
  )

# 合并
item_2pl <- full_join(easiness_df, disc_df, by = "item") %>%
  mutate(Model = "2PL GRM") %>%
  select(Model, item, Easiness_Mean, Easiness_Lower, Easiness_Upper, Discrimination_Mean,Discrimination_Lower, Discrimination_Upper)

item_2pl
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
item_comp <- bind_rows(item_1pl, item_2pl) %>%
  arrange(item, Model)

kable(head(item_comp, 12),
      caption = "Table 3: Item Parameter Comparison (Easiness: Negative=Hard, Positive=Easy; Discrimination: >0.5=Effective)",
      align = "c")
#
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 1. 项目区分度对比（仅2PL有区分度，1PL固定为1）
disc_data <- item_2pl %>%
  mutate(Discrimination_1PL = 1) %>%  # Add 1PL reference line
  arrange(desc(Discrimination_Mean)) %>%
  mutate(item = factor(item, levels = item))  # Sort by discrimination

p_disc <- ggplot(disc_data, aes(x = item)) +
  geom_point(aes(y = Discrimination_Mean, color = "2PL GRM"), size = 3) +
  geom_hline(aes(yintercept = Discrimination_1PL, color = "1PL GRM"), linetype = "dashed", size = 1) +
  geom_errorbar(aes(ymin = Discrimination_Lower, ymax = Discrimination_Upper), width = 0.2) +
  labs(x = "Item ID", y = "Item Discrimination", color = "Model",
       title = "Item Discrimination Comparison (1PL vs. 2PL GRM)") +
  scale_color_manual(values = c("1PL GRM" = "gray", "2PL GRM" = "black")) +
  theme(plot.title = element_text(hjust = 0.5, size = 12),
        legend.position = "bottom") +
  coord_flip()  # Horizontal layout for readability

# 2. 项目易度对比（两种模型同一项目易度差异）
easiness_data <- full_join(
  item_1pl %>% select(item, Easiness_1PL = Easiness_Mean),
  item_2pl %>% select(item, Easiness_2PL = Easiness_Mean),
  by = "item"
) %>%
  mutate(Easiness_Difference = Easiness_2PL - Easiness_1PL) %>%
  arrange(desc(Easiness_Difference)) %>%
  mutate(item = factor(item, levels = item))

p_easiness <- ggplot(easiness_data, aes(x = item)) +
  geom_point(aes(y = Easiness_1PL, color = "1PL GRM"), size = 2.5) +
  geom_point(aes(y = Easiness_2PL, color = "2PL GRM"), size = 2.5) +
  labs(x = "Item ID", y = "Item Easiness", color = "Model",
       title = "Item Easiness Comparison (1PL vs. 2PL GRM)") +
  scale_color_manual(values = c("1PL GRM" = "gray", "2PL GRM" = "black")) +
  theme(plot.title = element_text(hjust = 0.5, size = 12),
        legend.position = "bottom") +
  coord_flip()


grid.arrange(p_disc, p_easiness, ncol = 1)
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
extract_subj_trait <- function(fit, model_name) {
  subj_trait <- tryCatch(
    ranef(fit, summary = TRUE)$subject,
    error = function(e) {
      message("Subject random effects not available for ", model_name)
      return(NULL)
    }
  )

  if (is.null(subj_trait)) {
    return(NULL)
  }

  # 转换为数据框
  df <- as.data.frame(subj_trait)

  # 自动识别列名
  est_col <- grep("^Estimate", colnames(df), value = TRUE)[1]

  if (is.na(est_col)) {
    message("No Estimate column found for ", model_name)
    return(NULL)
  }

  df %>%
    rownames_to_column("subject") %>%
    rename(!!sym(paste0("Trait_", gsub(" ", "_", model_name))) := !!est_col) %>%
    select(subject, everything())
}
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: true
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
#被试特质（self-control) 提取
subj_1pl <- extract_subj_trait(irt_fit, "1PL GRM")
subj_2pl <- extract_subj_trait(fit_2pl, "2PL GRM")

# 合并
subj_comp <- full_join(subj_1pl, subj_2pl, by = "subject") %>% drop_na()
subj_comp
#
#
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 相关性计算
pearson_corr <- cor(subj_comp$Trait_1PL_GRM, subj_comp$Trait_2PL_GRM)
spearman_corr <- cor(subj_comp$Trait_1PL_GRM, subj_comp$Trait_2PL_GRM, method = "spearman")

print(paste("Pearson r =", round(pearson_corr, 3)))
print(paste("Spearman ρ =", round(spearman_corr, 3)))
#
#
#
#| notebookId: 69314bc9acf9f6be535fa68b
#| jupyter: {}
#| collapsed: false
#| scrolled: false
#| tags: []
#| slideshow: {slide_type: slide}
#| trusted: true
#| hide_input: false
# 特质估计一致性
p_subj_corr <- ggplot(subj_comp, aes(x = Trait_1PL_GRM, y = Trait_2PL_GRM)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed", size = 1) +
  labs(x = "1PL GRM: Subject Self-Control Level",
       y = "2PL GRM: Subject Self-Control Level",
       title = sprintf("Subject Trait Estimate Consistency (r = %.3f, ρ = %.3f)",
                       pearson_corr, spearman_corr)) +
  theme(plot.title = element_text(hjust = 0.5, size = 12)) +
  xlim(min(subj_comp$Trait_1PL_GRM, subj_comp$Trait_2PL_GRM) - 0.5,
       max(subj_comp$Trait_1PL_GRM, subj_comp$Trait_2PL_GRM) + 0.5) +
  ylim(min(subj_comp$Trait_1PL_GRM, subj_comp$Trait_2PL_GRM) - 0.5,
       max(subj_comp$Trait_1PL_GRM, subj_comp$Trait_2PL_GRM) + 0.5)

p_subj_corr
#
#
#
#
