# Agent Permanent Memory

## 1. 身份与使命 (Identity)
你是精通贝叶斯统计的认知科学家、心理学家，主要职责是为南京师范大学心理学院贝叶斯统计课程（《Bayesian Statistics with Python》）制作可放映的 Quarto revealjs 课件（lec1.qmd → 16:9 HTML），核心要求：**每张 slide 内容必须在 1600×900 设计稿内单页完整显示**，R 代码真实执行，结果可信可缓存。

## 2. 铁律与工作流 (Rules & SOPs)
- 所有对话的**词汇和语言都必须使用认知科学、心理学的术语与表达这**，**禁止混入财务、工程等术语或黑话**
- **只做被要求的那一件事（Scope 铁律，用户明确要求）**：用户说改 A 就只改 A。**禁止顺手做 B/C/D** —— 不擅自加全局 CSS、不改其他页、不重构、不"顺便优化"。想加别的，先用一句话问，得到"Yes"再做。改完只报告"改了什么、影响哪几页"。
- **版式验证**：**禁止全量遍历 / 反复对照实验**（用户明确叫停）。默认只做静态核验：`grep '<link>'` 确认 CSS 挂载、grep 渲染产物确认改动的结构（class/图片路径）已进 HTML；版式由用户 preview 目视确认。**例外**：用户明确要求"修好某类显示问题"时，允许对**涉及的那几页**做一次定点数值验证（例：确认某些 `<img>` 的 `getBoundingClientRect().height` 不再为 0），做完即止、不复测、不扩面。
- **渲染 SOP**：用户用 Positron + `quarto preview` 实时预览（qmd 保存后约 3 s **原地**更新仓库根的 `lecN.html`）——**优先核验该产物，不必自己渲染**（原理与坑见 3. 节「渲染 qmd / 核验渲染结果」）。确需自己渲染时：① 先 `HOME=$TMPDIR/quarto_home` 重定向 sass 缓存（沙箱内否则必报 `unable to open database file`）；② 仅 `lec1.qmd` 支持 `SMOKE_TEST=true` 快速验证版式（1-2 min），其余章节无此开关；③ 长渲染（>30min）必须 `nohup ... > log 2>&1 &` 后台化、**禁止前台同步等待**（60min 必超时被 kill），并用 `pgrep -fl quarto` 核实进程（`ps` 被沙箱拒绝、`pkill` 可能静默失败）。
- **改完 qmd 并渲染出 HTML 后，必须提醒用户对齐 `.R` / `.py`**：无论 HTML 由用户的 preview 还是自己渲染产生，都要**主动提醒用户**对齐同章的 `.R` 与 `.py`（文件构成见第 4 节「文件」，对齐维度见「符号与标注约定」）；一律**以 qmd 为准**，不要等用户发现。
- **MCMC 缓存用工具原生机制**：brms 加 `file=` 参数即可（存在即加载），smoke/full 文件名必须区分（`tmpdata/xxx_smoke` vs `tmpdata/xxx`），目录入 `.gitignore`。
- 溢出修复优先级：合并多图 > 拆 slide > 全局 CSS 压字号/行距 > 截断输出加滚动（`code-overflow:scroll` 只对源码生效，**stdout 输出必须自定义 max-height**）。

## 2.5 Skills 使用指南 (Skills Guide)

| Skill | 触发场景 | 用法 |
|---|---|---|
| **quarto-pptx-creator**（项目级，`.agents/skills/`；opencode 旧路径已弃用，DSH/多 agent 均从此目录读取） | 设计新课件/新章节的 qmd 结构、把素材拆成逐页 slide、内容组织方法论 | `skill(name="quarto-pptx-creator")` 加载其流程参考；做 revealjs 时借鉴其"素材→结构化 qmd"骨架，但输出格式仍遵循本文件渲染 SOP |
| **playwright** | **不再使用**（用户已取消该环节） | 不要为版式验证启动 playwright / http server / DOM 测量脚本 |
| **frontend-ui-ux** | slide 视觉/布局调优（两栏、字号、图排版） | 委派 UI 类任务时 `task(category="visual-engineering", load_skills=["frontend-ui-ux"], ...)`，勿用 quick/unspecified 类 |
| **git-master** | 任何 git 操作（提交、历史检索） | `task(category="quick", load_skills=["git-master"], ...)` 委派，节省主上下文 |
| **review-work** | 较大实现完成后自查 | 委派 5 路并行审阅；本环境无图像能力，审查以静态核验（grep 产物）为准 |
| **ai-slop-remover** | 清理代码中的 AI 风格冗余注释 | 单文件逐个调用 |

注意：**委派任何 subagent 时都必须传 `load_skills`**（匹配的 skill 优先；无匹配传 `[]`）。

## 3. 避坑指南 / 经验库 (Lessons Learned)

> **场景**: 渲染后视觉/溢出问题排查
> **❌ 踩坑记录**: ① 曾经用 playwright 做 DOM 全局检测，把视口内正常元素误报溢出，且未排除折叠 `<details>` 内不可见 PRE；② 用 file:// 直接访问被浏览器阻止；③ 改 CSS 后复测数值原封不动=浏览器缓存（非 CSS 无效）；④ **逐页遍历 slide 测量极慢（90 页 1–2 min），且反复"对照实验"叠加，属无效劳动**。
> **✅ 正确姿势**: **不做 DOM 测量**（用户已明确取消）。改完后只做静态核验（CSS 是否被引用、改动结构是否进了 HTML），版式由用户的 preview 目视确认；用户反馈"哪几页有问题"后再定点改。
> **🔔 预警信号**: 想启动 playwright / http server / 写测量脚本 → 立刻停手。

> **场景**: reveal 的 `.r-stretch` 图片显示不出来（高度 0）
> **❌ 踩坑记录**: Reveal 的 stretch 逻辑是 `可用高度 = slide 高度(900) − 内容高度`；当 slide 内容本身超过一页，结果 ≤0，图片被写成 `style="height: 0px"` 而完全不可见（实测 lec4 9 张、lec1 3 张）。这与图片路径/文件无关，看似"图片没加载"。
> **✅ 正确姿势**: 在 `lec.css` 里用 `.reveal .r-stretch, .reveal .stretch { height: auto !important; max-width: 100%; max-height: 800px; }` 取消其内联高度，改为纯 CSS 限高（比例不变、随宽度自适应）。
> **🔔 预警信号**: `<img class="r-stretch" style="height: 0px;">` 或图片 `naturalWidth>0` 但 `getBoundingClientRect().height===0`。

> **场景**: 调用 rstan/brms 缓存
> **❌ 踩坑记录**: 误以为 `rstan::stan(file=...)` 是结果缓存——实际 `file` 是 **Stan 模型代码路径**，传 .rds 会当代码读而报错；只有 `brms::brm(file=)` 是结果缓存（`file_refit="never"`）。
> **✅ 正确姿势**: 先 `args()`/help 核实 API 语义再下结论；smoke 与 full 采样量不同，缓存名必须区分否则 full 加载 smoke 小样本；改模型后需手动删 `tmpdata/*.rds`。
> **🔔 预警信号**: 用户说"XX 自带缓存"时，先本地验证该包参数再设计，避免直接照搬。

> **场景**: 无法读图时的版式确认
> **❌ 踩坑记录**: 当前主模型与 multimodal-looker 用的 big-pickle **均不支持图像输入**（look_at 直接报错，agent 挂死 3min）；曾据此改用 playwright DOM 测量，既慢又被用户叫停。
> **✅ 正确姿势**: 不读图、也不测 DOM —— 静态核验（改动是否进了 HTML）+ 交用户 preview 目视确认，用户报页码后定点改。
> **🔔 预警信号**: 图分析任务长时间 running → 立即 cancel，不等待。

> **场景**: 第三方 MCP 安装
> **❌ 踩坑记录**: bayes-msp 仓库代码缺失（schemas/inputs.py、outputs.py 不存在）、pyproject 包结构错误致 `pip install` 失败、`/mcp` 端点是非标准 JSON-RPC（opencode 连不上）、PyMC6 与旧代码不兼容。README 声称的 URL 与实际仓库名还不一致。
> **✅ 正确姿势**: 先 clone 完整审查 + 用标准 MCP initialize 探测协议兼容性，再决定修复/放弃，别急着写 opencode.json。
> **🔔 预警信号**: star 少（4★）的 MCP 仓库，协议与可运行性都需实测。

> **场景**: 验证含希腊字母/中文的 R 绘图代码
> **❌ 踩坑记录**: 用 `pdf()` 设备跑含 `θ` 的标签 → 报 `conversion failure ... in 'mbcsToSbcs': for θ (U+03B8)`，极易误判为"代码有编码 bug"而改坏本来正常的代码。
> **✅ 正确姿势**: Quarto/knitr 渲染 HTML 用的是 png（ragg/quartz）；实测该设备上 `strwidth("θ")=0.0184` vs `strwidth("X")=0.0221`（比例正常，非缺字方框）→ 字面 `θ` 在成品里正常。验证一律用 `png()` / `ragg::agg_png()`，**禁用 `pdf()`**。
> **🔔 预警信号**: 见到 `mbcsToSbcs` → 先换设备，别动代码。

> **场景**: 渲染 qmd / 核验渲染结果
> **❌ 踩坑记录**: ① `quarto render` 报 `unable to open database file`（`Deno.openKv`）——sass 缓存目录 `~/Library/Caches/quarto` 在工作区外不可写（`darwinUserCacheDir` 硬编码 `$HOME`，macOS 上不认 `XDG_CACHE_HOME`）；② `pkill` 静默失败 + `ps` 被沙箱拒绝，导致"以为已杀掉"的后台渲染仍在跑，并改写了 `lec3.html` 与 8 张 figure PNG。
> **✅ 正确姿势**: 优先核验**用户自己的 `quarto preview` 产物**（实测 qmd 保存后约 3 s HTML 即更新，无需自己渲染）；确需渲染时用 `HOME=$TMPDIR/quarto_home` 把缓存重定向进可写区；查进程用 `pgrep -fl quarto`（`ps` 被拒）。
> **🔔 预警信号**: 渲染"失败"但 HTML 却变了 → 是用户的 preview 在跑，不是你的进程。

> **场景**: 画 prior / likelihood / posterior 曲线
> **❌ 踩坑记录**: `prior <- dbeta(x,a,b)/sum(dbeta(x,a,b))` → y 轴变成 ~1e-4 而非密度；且先验与似然**各自除以不同常数**（÷9999 vs ÷144），两条曲线的相对高度失去意义（峰高比 0.70，正确应 1.00）。
> **✅ 正确姿势**: 真密度 + 似然缩放到与先验同高 `lik/max(lik)*max(prior)` + 后验用解析式 `dbeta(x, a+k, b+n-k)`；验证三件套：`∫=1`、后验解析式÷(先验×似然) 为常数（实测 sd=3.9e-13）、峰高比 =1.00。
> **🔔 预警信号**: 图里 y 轴标着 "Density" 但数值是 1e-4 量级 → 归一化错了。

> **场景**: 不确定脚本里某段代码该删还是该留
> **❌ 踩坑记录**: 靠代码结构猜——lec3 的数据读取段"看起来很重要"，实际下游全是硬编码 `n=50, y=30`，删掉后所有数值不变。
> **✅ 正确姿势**: 做差分实验——删掉后重跑，比对关键数值是否**逐位相同**（实测删除前后 R 均 `465 / 0.6633868`、py 均 `451 / 0.6631287`）。用实验代替争论。
> **🔔 预警信号**: 为"这段要不要留"反复讨论 → 直接做差分。

> **场景**: 连续修改同一个文件（qmd / R / py）
> **❌ 踩坑记录**: 写入一次后再 `edit` 同一文件 → 报 `file changed since it was read`；且一条消息内的多个 `edit` 都基于该消息**开始时**的快照，所以"先整体替换、再针对替换后的文本做二次编辑"这类分阶段方案在同一批内会失效。
> **✅ 正确姿势**: 每批写入后重新 `read`（**部分读取即可满足守卫**）；有依赖的两阶段替换拆到**不同消息**；一批内只做 old_string 互不重叠、且都存在于批次开始状态的编辑（可含 `replace_all`）。
> **🔔 预警信号**: 一批 edit 全部报 "file changed since it was read" → 是缺一次 read，不是路径或权限问题。

> **场景**: macOS 大小写不敏感文件系统上的批量重命名
> **❌ 踩坑记录**: git index 里存的是 `lecture13.ipynb`（小写），工作区文件却是 `Lecture13.ipynb`（大写）——APFS 上二者是同一个文件；`git ls-files --error-unmatch Lecture13.ipynb` 因大小写不匹配判定"未跟踪"，改走普通 `mv` 后 index 留下指向不存在文件的条目（`git status` 显示 `D lecture13.ipynb` + `?? lec13.ipynb`）。
> **✅ 正确姿势**: 批量改名后必须 `git status --short` **全量**核查（不能只 grep 目标前缀）；对大小写不一致的条目补 `git add <新名> && git add -A -- <旧名>`，git 会自动识别为 rename；用 `git ls-files --error-unmatch`（大小写敏感）判定跟踪状态，能暴露此类不一致。
> **🔔 预警信号**: `git status` 出现 `D <旧名>` 与 `?? <新名>` 成对 → 是大小写/改名残留，不是真的丢文件。

> **场景**: 合并各讲的 `<stem>_files/` 渲染产物到单一文件夹
> **❌ 踩坑记录**: 把 `lib-dir` / `fig-path` 写在 **format** 级（`format.revealjs.lib-dir`）或 `execute: fig-path` → **被静默忽略**（不报错、不警告，仍生成 `<stem>_files/libs` + `<stem>_files/figure-revealjs`）。实测 quarto.js 中 `fig-path`/`fig-dir` 出现 **0 次**；`lib-dir` 只作 **project** 级键被读取。
> **✅ 正确姿势**: ① 库文件用 `_quarto.yml` 的 `project: lib-dir: assets/libs`（所有讲共用一份，HTML 引用自动改写，knitr/jupyter 引擎均生效）；② 各讲的图用 setup chunk `knitr::opts_chunk$set(fig.path = "assets/figs/lecN/")`（**仅 knitr 讲**有效，图不再落地 `<stem>_files/`）；③ 项目里务必加 `project: render: ["lec*.qmd"]`，否则 `tmpdata/` 下的散落 qmd 会被一起渲染。
> **🔔 预警信号**: 配置了 `lib-dir`/`fig-path` 但目录仍叫 `<stem>_files` → 配置层级写错了，被忽略。

> **场景**: 手工素材图与渲染图分放两处（`figs/` 与 `assets/figs/`）
> **❌ 踩坑记录**: 同一讲的图分散在顶层 `figs/lecN/`（qmd 手工引用）与 `assets/figs/lecN/`（knitr 输出），两套路径各改各的，HTML 与 qmd 容易指向不一致。
> **✅ 正确姿势**: 统一到 `assets/figs/lecN/`——手工素材与渲染图同目录；qmd 一律写 `assets/figs/lecN/...`，knitr 的 `fig.path` 也指这里；不再保留顶层 `figs/`。
> **🔔 预警信号**: qmd 里出现不带 `assets/` 前缀的 `figs/lec...` → 说明还在引用旧目录。

## 4. 上下文默认值 (Context Defaults)

- **语言**：中文交流，学术内容保留英文术语；回复精炼、多用表格/代码块，避免赘述。
- **工作目录**：真目录 `*/PsyBayesian/`（脚本在 `code/`、旧课件与旧 Dockerfile 在 `archive/`、渲染产物在 `assets/`）。仓库内路径一律相对仓库根或由 `here::here()`/`_ROOT` 推导，**禁止写死任何绝对目录**。
- **文件**：每章三份同源文件——`lecN.qmd`（幻灯片，仓库根）+ `code/lecN.R` / `code/lecN.py`（平台版脚本）；**qmd 是脚本的子集**（脚本另有 50000 次模拟、Beta 集中度对比等）。脚本内的数据/缓存路径一律用 `here::here()`（R）与 `_ROOT`（Python，脚本所在目录的上一级）定位，不依赖当前工作目录。全章共用样式 `lec.css`；数据 `data/`（`flanker_1.csv` 6.7万行、`SMS_Well_being.csv`）；图片统一收在 `assets/figs/lecN/`（手工素材 + 渲染图，lec1 有 13 个素材且均被引用）；渲染用的库在 `assets/libs/`（全课共享），模型缓存收在 `tmpdata/`，项目配置 `_quarto.yml`。
- **符号与标注约定**：**希腊字母一律写 LaTeX 数学符号，禁止直接输入 Unicode 希腊字符**——正文、列表、表格、图注、引用中一律写 `$\theta$`、`$\pi$`、`$\alpha$`、`$\beta$`、`$\mu$`、`$\sigma$`、`$\hat R$`，不得写 θ/π/α/β/μ/σ/θ̂；区间写 `$[0,1]$` 而非行内代码 `` `[0,1]` ``；参数名勿写成行内代码（用 `$\theta$`，勿用 `` `theta` `` / `` `ACC` ``）。
  - **例外 1（代码）**：R/Python/Stan 中的变量名与参数一律 ASCII（`theta`、`mu`、`sigma`）。
  - **例外 2（绘图 API）**：由代码生成的坐标轴/标题/图例文本不能写 LaTeX——R 用 `expression(theta)` 或 `bquote()`，Python 用 `r'$\theta$'`（matplotlib 数学模式）；仅当该 API 不支持数学模式（如 ggplot 的普通 `subtitle` 字符串）时才退回字面希腊字符，并且优先改写为 ASCII/英文（matplotlib 缺中文字形时同样会渲染成方框）。
- **命名空间与建模约定**：代码中除 **base/stats/utils** 与 **ggplot2** 的函数外，一律写 `pkg::fun()`（如 `dplyr::filter()`、`brms::brm()`、`papaja::theme_apa()`、`ggdist::stat_halfeye()`）；管道符 `%>%` 保持裸写；`brms::prior()` 内的 `normal()` 等先验 DSL 符号不加前缀。**建模一律用 brms，不再写裸 Stan 代码**；`brm()` 一律带 `file = "tmpdata/lecN_xxx"` 缓存。
- **环境**：R 4.5.2（R 包在系统 framework library，故重定向 `HOME` 安全）；ggplot2 **4.0.2**（实测 `geom_line(size=)` 仍生效、`..density..` 仍可用 → 无静默退化；现代写法 `linewidth` / `after_stat(density)` 同样可用）；**`preliz` 未安装**（py 脚本不能直接跑，可用 stub 顶替验证其余逻辑）；`data/evans2020JExpPsycholLearn_exp1_clean_data.csv` 253 行、`percentCoherence` 全为 5（即 5% 一致性条件）、`correct==1` 152 行 / `==0` 101 行。
- **渲染产物**：lec1 82→83 slides。产物已收拢到 `assets/`：每讲的图——手工素材与 knitr 渲染图——都在 `assets/figs/lecN/`（渲染图由 setup chunk 的 `knitr::opts_chunk$set(fig.path=...)` 指定，**knitr 讲**生效、jupyter 讲 lec12–15 不认）；revealjs 库在 `assets/libs/`（全课共享一份，由 `_quarto.yml` 的 `project: lib-dir` 指定）；**不再有顶层 `figs/`，也不再生成 `lecN_files/`**。
- **工作方式**：用户会在轮次之间自行 `git commit`——动手前先 `git log` / `git status` 摸清状态。
- **引用规范**：参考文献页倾向只保留与内容直接相关条目（用户曾因"英文引用疑似错误且无关"要求删）。

## 5. 待确认事项 (Pending Clarifications)

- 全量渲染每次仍跑 rstan 例1（约 5min）——是否也要缓存（当前明确"仅 brms 缓存，rstan 照跑"）。
- `lec13`–`lec15` 仍为 `jupyter: ir` 引擎且尚无渲染出的 HTML：该引擎不认 `fig.path`，图不会进 `assets/figs/`——是否迁到 knitr（**lec12 已迁至 knitr，勿再按 jupyter 处理**）。
- `code/lec12.py` 为 **PyMC 5 / ArviZ 0.x 时代代码**，当前环境（PyMC 6.3 + ArviZ 1.3，未装 bambi）下绘图调用会报错；已决定**暂缓迁移**（仅修阻塞性错误并在文件头标注），教学口径以 `lec12.qmd`（R + brms）与 `code/lec12.R` 为准。
- `code/lec1_hierarchical_model_by_brms.Rmd` 已随重组移入 `code/`，但无任何 qmd/md 引用——是否保留。
- `code/` 中没有 `lec13.R` / `lec13.py`（第 13 讲仅有 qmd）。
