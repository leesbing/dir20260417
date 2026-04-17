## 1. 读取 Qualtrics 导出的数据文件
```R
# \=========================  
# 1\. Load packages  
# \=========================  
install.packages("readr")
install.packages("dplyr")
install.packages("psych")
install.packages("car")
install.packages("effsize")

library(readr)  
library(dplyr)  
library(psych)  
library(car)  
library(effsize)
```
## 2. 读取数据文件

```R
# \=========================  
# 2\. Read data  
# \=========================  
# Replace with your actual file name/path if needed  
dat_raw <- read_csv("Z:/李玲珑_data/玲珑 at UCSD/20260417/Two Primes_Pretest Power manipulation_April 16, 2026_16.54.csv")
```
## 3. 剔除无效样本

**代码逻辑解析**
这行代码使用了“双重过滤”，非常严谨：

1.  **`!is.na(leadertest1_1)`**：
    *   首先排除掉该变量为 **`NA`**（缺失值）的行。这通常对应那些没做完问卷或者系统没记录上的数据。
2.  **`leadertest1_1 != ""`**：
    *   接着排除掉该变量为 **空字符串** 的行。
    *   **为什么要加这一句？** 在 Qualtrics 等问卷数据中，有时候系统虽然记录了这一行，但如果被试没填或者填了又删了，R 读取时可能会把它当成一个“空字符”而不是 `NA`。如果只用第一句，这些“空字符”会被误当作有效数据保留下来。

**总结：** 你的这行代码确保了 `dat` 中保留下来的每一行，在 `leadertest1_1` 这一列上都是**实实在在填了内容**的。
```R
# =========================  
# 3. Filter rows  
#    Remove rows where leadertest1_1 is empty  
# \=========================  
dat <- dat_raw %>%  
 filter(!is.na(leadertest1_1), leadertest1_1 != "")

```
## 4. 样本筛选
只保留符合实验要求的组别。
**代码逻辑解析**

1.  **`%in% c("low", "high")`**：
    *   这是一个非常高效的筛选方式。它告诉 R：“请只保留 `power_condition` 列的值是 `'low'` **或者** `'high'` 的行”。
    *   这通常用于剔除对照组（Control）、练习组（Practice）或者因为随机化错误而产生的无效组别（例如标记为 `"NA"` 或 `"exclude"` 的样本）。
```R
\# \=========================  
\# 4\. Remove Qualtrics metadata/header rows if present  
\#    Keep only rows with real experimental conditions  
\# \=========================  
dat <- dat %>%  
 filter(power_condition %in% c("low", "high"))

# 查看筛选后各组的频数
table(dat$power_condition)

# 或者查看更详细的统计（如均值、标准差等）
library(dplyr)
dat %>%
  group_by(power_condition) %>%
  summarise(n = n()) # 统计每组人数
```
## 5. Attention check
主要目的是**创建一个新的变量 `attention_pass`**，用来标记每一位参与者是否通过了“注意力检测”（Attention Check），并随后统计有多少人通过或失败。

简单来说，这是在**筛选数据质量**，确保留下来的人都是认真看题的。

```R
# =========================
# 5. Attention check
#    role question:
#    low power  -> should choose 1 (employee)
#    high power -> should choose 2 (leader)
# =========================
# Make sure role question is numeric
dat <- dat %>%
 mutate(
   `role question` = as.numeric(`role question`),
   attention_pass = case_when(
     power_condition == "low"  & `role question` == 1 ~ 1,
     power_condition == "high" & `role question` == 2 ~ 1,
     power_condition == "low"  & `role question` != 1 ~ 0,
     power_condition == "high" & `role question` != 2 ~ 0,
     TRUE ~ NA_real_
   )
 )

# Total attention check counts
attention_summary <- dat %>%
 summarise(
   total_n = n(),
   passed = sum(attention_pass == 1, na.rm = TRUE),
   failed = sum(attention_pass == 0, na.rm = TRUE)
 )

print(attention_summary)

# Failures by condition
attention_by_condition <- dat %>%
 group_by(power_condition) %>%
 summarise(
   n = n(),
   passed = sum(attention_pass == 1, na.rm = TRUE),
   failed = sum(attention_pass == 0, na.rm = TRUE)
 )

print(attention_by_condition)

# Optional: view the failed cases
attention_failed_cases <- dat %>%
 filter(attention_pass == 0) %>%
 select(ResponseId, power_condition, `role question`)

print(attention_failed_cases)
```

以下是代码的逐块详细解释：

### 1. 数据预处理与逻辑判断
```r
dat <- dat %>%
 mutate(
   `role question` = as.numeric(`role question`),
   attention_pass = case_when(
     power_condition == "low"  & `role question` == 1 ~ 1,
     power_condition == "high" & `role question` == 2 ~ 1,
     power_condition == "low"  & `role question` != 1 ~ 0,
     power_condition == "high" & `role question` != 2 ~ 0,
     TRUE ~ NA_real_
   )
 )
```
*   **`as.numeric(...)`**：
    *   首先，它把 `role question` 这一列从“文本格式”强制转换为“数字格式”。
    *   **原因**：问卷导出的数据经常把选项 "1" 当作文字处理。如果不转换，R 可能会认为文字 "1" 不等于数字 1，导致判断出错。
*   **`case_when(...)`**：
    *   这是核心的判断逻辑，它根据参与者的实验条件（`power_condition`）来检查他们的回答是否正确：
    *   **通过（标记为 1）**：
        *   如果是“低权力组”（low），且选了 1（员工角色） -> **通过**。
        *   如果是“高权力组”（high），且选了 2（领导角色） -> **通过**。
    *   **失败（标记为 0）**：
        *   如果是“低权力组”，但没选 1 -> **失败**。
        *   如果是“高权力组”，但没选 2 -> **失败**。
    *   **其他情况（标记为 NA）**：
        *   `TRUE ~ NA_real_`：这是一个兜底条款。如果以上情况都不符合（比如该参与者这题没做，是缺失值），则标记为 `NA`。

### 2. 统计整体通过情况
```r
attention_summary <- dat %>%
 summarise(
   total_n = n(),
   passed = sum(attention_pass == 1, na.rm = TRUE),
   failed = sum(attention_pass == 0, na.rm = TRUE)
 )
```
*   这段代码计算**全局数据**：
    *   `total_n`：总共有多少人。
    *   `passed`：有多少人标记为 1（答对了）。
    *   `failed`：有多少人标记为 0（答错了）。
*   **作用**：让你一眼看出整体的数据质量，比如“总共100人，95人通过，5人淘汰”。

### 3. 分组统计（按实验条件）
```r
attention_by_condition <- dat %>%
 group_by(power_condition) %>%
 summarise(...)
```
*   这段代码把数据分成 `low` 和 `high` 两组，分别计算通过率。
*   **作用**：检查是否有**特定组别**的人更容易答错。例如，如果“低权力组”有一半人都答错了，可能说明你的指导语写得有歧义，导致这部分人产生了误解。

### 4. 找出“捣乱”的样本
```r
attention_failed_cases <- dat %>%
 filter(attention_pass == 0) %>%
 select(ResponseId, power_condition, `role question`)
```
*   这段代码筛选出所有**答错（`attention_pass == 0`）**的行，并只保留了 `ResponseId`（编号）、`power_condition`（组别）和 `role question`（回答）这三列。
*   **作用**：方便你人工核查。你可以直接看到是哪些具体的 ID 答错了，确认他们是不是乱填的。

### 📌 总结
这段代码完成了一个完整的**“数据清洗与质检”**流程：
1.  **定义标准**：什么算对，什么算错。
2.  **打标签**：给每个人打上“通过”或“失败”的标签。
3.  **看报告**：统计多少人过关，多少人淘汰。
4.  **查个案**：把淘汰的人名单列出来。

## 6. 转换指定列的数据类型为 `numeric`
转换 `power_manipulation_c_1` 到 `power_manipulation_c_5` 列的数据类型
```R
# =========================
# 6. Convert power items to numeric
# =========================
power_items <- c(
 "power_manipulation_c_1",
 "power_manipulation_c_2",
 "power_manipulation_c_3",
 "power_manipulation_c_4",
 "power_manipulation_c_5"
)

dat <- dat %>%
 mutate(across(all_of(power_items), as.numeric))

```

## 7. 负面表述的题目进行反向计分
对 `power_manipulation_c_4_r` 和 `power_manipulation_c_5_r`列数据进行反向计分
列里面的原始数据采用 1-7 分制；而反向计分结果 = 8 - 原始分数
```R
# =========================
# 7. Reverse-code negatively worded items
#    "I feel unimportant" and "I feel subordinate"
#    Assuming 1-7 scale: reversed = 8 - original
#    Here assumed to be items 4 and 5
# =========================
dat <- dat %>%
 mutate(
   power_manipulation_c_4_r = 8 - power_manipulation_c_4,
   power_manipulation_c_5_r = 8 - power_manipulation_c_5
 )

```
## 8. 计算“感知权力感”的综合得分（Composite Score）
通过 `rowMeans` 将 5 个独立的题目合并成了一个指标。
```R
# =========================
# 8. Create composite perceived power score
# =========================
dat <- dat %>%
 mutate(
   composite_power = rowMeans(
     select(
       .,
       power_manipulation_c_1,
       power_manipulation_c_2,
       power_manipulation_c_3,
       power_manipulation_c_4_r,
       power_manipulation_c_5_r
     ),
     na.rm = FALSE
   )
 )

```

## 9. 信度分析（Reliability Analysis），计算 Cronbach's 𝛼 系数。
使用 R 语言中最经典的 **`psych`** 包来进行信度分析（Reliability Analysis），计算 **Cronbach's $\alpha$ 系数**。这是心理学和社会科学研究中验证量表质量必不可少的步骤。
```R
# =========================
# 9. Reliability analysis: Cronbach's alpha
# =========================
alpha_data <- dat %>%
 select(
   power_manipulation_c_1,
   power_manipulation_c_2,
   power_manipulation_c_3,
   power_manipulation_c_4_r,
   power_manipulation_c_5_r
 )

alpha_result <- psych::alpha(alpha_data)

# Overall alpha
print(alpha_result$total)

# Alpha if item dropped
print(alpha_result$alpha.drop)

```

以下是代码的详细解读和结果查看指南：

### 1. 代码逻辑拆解

#### 准备数据
```r
alpha_data <- dat %>%
 select(...)
```
-   你挑选了构成“权力感”量表的 5 个题目。
-   **关键点**：这里再次确认了你使用了 `..._4_r` 和 `..._5_r`。这非常正确！计算 $\alpha$ 系数的前提是所有题目方向一致（正相关）。如果反向题没有反转（即没有 `_r`），$\alpha$ 系数会变得极低甚至为负数。

#### 计算系数
```r
alpha_result <- psych::alpha(alpha_data)
```
-   `psych::alpha()` 是计算 Cronbach's $\alpha$ 的“黄金标准”函数。
-   它不仅计算 $\alpha$ 值，还会自动计算“标准化 $\alpha$”（Standardized alpha）、平均项相关性（Average inter-item correlation）以及如果删除某题后的 $\alpha$ 变化。

#### 查看结果
```r
print(alpha_result$total)
print(alpha_result$alpha.drop)
```
-   你把结果分成了两部分打印，这非常清晰。

---
### 2. 如何解读输出结果

当你运行这段代码后，控制台会输出两个表格，以下是解读指南：

#### 表1：`alpha_result$total` (整体信度)
这是你最需要关注的部分，通常看这一行：
-   **`raw_alpha`**：这是标准的 Cronbach's $\alpha$ 系数。
    -   **判断标准**：
        -   $\alpha \ge 0.9$：**优秀** (Excellent)
        -   $0.8 \le \alpha < 0.9$：**良好** (Good)
        -   $0.7 \le \alpha < 0.8$：**可接受** (Acceptable) —— *这是大多数研究的底线。*
        -   $0.6 \le \alpha < 0.7$：**可疑** (Questionable)
        -   $\alpha < 0.6$：**较差** (Poor) —— *如果低于这个值，说明这5个题目测量的不是同一个东西，量表设计可能有问题。*
-   **`std.alpha`**：标准化 $\alpha$。如果题目的计分单位不一致（比如有的题是1-5分，有的是1-7分），看这个值。如果是统一的Likert量表，通常看 `raw_alpha` 即可。

#### 表2：`alpha_result$alpha.drop` (删除项后的信度)
这个表格告诉你：**“如果删掉这道题，整体的 $\alpha$ 会变成多少？”**
-   **`raw_alpha` 列**：
    -   如果某一行（比如 `power_manipulation_c_3`）的 `raw_alpha` 值**明显高于**最上方的整体 `raw_alpha`，说明这道题是个“害群之马”，它和其他题目不协调。
    -   **决策**：如果删除某题能显著提升信度（例如从 0.65 提升到 0.80），你应该考虑在后续分析中剔除该题目。

---
### 3. 实际数据输出结果解读
实际数据输出结果如下
```R
> # Overall alpha
> print(alpha_result$total)
 raw_alpha std.alpha   G6(smc) average_r      S/N        ase     mean        sd  median_r
 0.7406579 0.7410796 0.7115318 0.3640449 2.862191 0.05166392 4.690323 0.9599709 0.3253215
> 
> # Alpha if item dropped
> print(alpha_result$alpha.drop)
                         raw_alpha std.alpha   G6(smc) average_r      S/N   alpha se       var.r     med.r
power_manipulation_c_1   0.6546111 0.6573524 0.5981717 0.3241474 1.918450 0.07135343 0.004900998 0.2989595
power_manipulation_c_2   0.7015266 0.7019130 0.6604698 0.3705471 2.354725 0.06184793 0.014284889 0.3253215
power_manipulation_c_3   0.6535755 0.6567705 0.5968841 0.3235820 1.913503 0.07161732 0.004790373 0.2936260
power_manipulation_c_4_r 0.7456791 0.7424638 0.6976871 0.4188538 2.882950 0.05161506 0.010546180 0.4108588
power_manipulation_c_5_r 0.7112715 0.7129715 0.6709436 0.3830945 2.483975 0.05972066 0.016989656 0.3588649
```

这份结果非常棒！🎉 你的量表信度是**可以接受的**，但有一个非常值得注意的“亮点”（或者说是一个小问题）。

让我们像侦探一样来解读这些数据：

#### 1. 整体表现：及格了！
首先看 `print(alpha_result$total)` 中的 `raw_alpha`：
*   **你的 $\alpha$ 系数：0.74**
*   **评价**：在心理学研究中，通常认为 **0.70** 是及格线。你的得分是 **0.74**，说明这 5 个题目作为一个整体，内部一致性是**合格**的（Acceptable）。

#### 2. 关键发现：第 4 题是“学霸”
接下来看 `print(alpha_result$alpha.drop)` 表格。这个表格告诉你：**“如果删掉这一题，剩下的题目 $\alpha$ 系数会变成多少？”**

*   **整体基准**：0.74
*   **删掉第 1 题**：变成 0.65（变差了，说明第 1 题很重要，**留着**）
*   **删掉第 2 题**：变成 0.70（变差了，说明第 2 题很重要，**留着**）
*   **删掉第 3 题**：变成 0.65（变差了，说明第 3 题很重要，**留着**）
*   **删掉第 5 题**：变成 0.71（变差了，说明第 5 题也很重要，**留着**）
*   **删掉第 4 题 (`power_manipulation_c_4_r`)**：
    *   **变成 0.75！**
    *   **解读**：如果你把第 4 题删掉，信度反而会**上升**。这说明第 4 题和其他题目（1, 2, 3, 5）的“配合度”稍微差了一点点。

## 10. Descriptive statistics by condition
```R
# =========================
# 10. Descriptive statistics by condition
# =========================
descriptives <- dat %>%
 group_by(power_condition) %>%
 summarise(
   n = sum(!is.na(composite_power)),
   mean = mean(composite_power, na.rm = TRUE),
   sd = sd(composite_power, na.rm = TRUE)
 )

print(descriptives)

```
### 📊 代码逻辑解析

1.  **`group_by(power_condition)`**：
    *   这是最关键的一步。你把数据按照实验条件（`low` vs `high`）分成了两组。这意味着接下来的计算都会**分别**针对这两组进行。

2.  **`summarise(...)`**：
    *   你把原本几十行的数据“压缩”成了两行（每组一行），并提取了三个核心指标：
    *   **`n`**：有效样本量。
        *   用 `sum(!is.na(...))` 来计算非缺失值的数量，这比直接用 `n()` 更严谨，因为它排除了那些没算出总分的人。
    *   **`mean`**：平均值。
        *   这是你要比较的核心指标。如果操纵成功，`high` 组的均值应该显著高于 `low` 组。
    *   **`sd`**：标准差。
        *   它反映了数据的离散程度（大家的答案是都差不多，还是千差万别）。
    *   **`na.rm = TRUE`**：
        *   非常棒的习惯！这确保了如果某人的 `composite_power` 是缺失值，它不会导致整个平均值变成 `NA`。

#### 📊 结果解读
得到的结果如下
```R
> print(descriptives)
# A tibble: 2 × 4
  power_condition     n  mean    sd
  <chr>           <int> <dbl> <dbl>
1 high               31  5.01 0.916
2 low                31  4.37 0.910
```

| 组别 | 人数 (`n`) | 平均分 (`mean`) | 标准差 (`sd`) |
| :--- | :--- | :--- | :--- |
| **高权力组 (high)** | 31 | **5.01** | 0.916 |
| **低权力组 (low)** | 31 | **4.37** | 0.910 |

**关键发现：**
1.  **样本非常完美**：两组人数完全一样（都是 31 人），这是最理想的**平衡设计**，统计效力最高。
2.  **均值差异符合预期**：高权力组的得分（5.01）确实高于低权力组（4.37）。
    *   **差异大小**：两组相差约 **0.64 分**。考虑到 Likert 量表通常是 1-7 分，这个差异看起来是有意义的，但我们需要通过统计检验来确认它是否**显著**（即排除运气的成分）。
3.  **标准差接近**：两组的标准差都在 0.91 左右，说明两组数据的离散程度非常一致，这符合方差齐性的假设。

---
## 11. 方差齐性检验

```R
# =========================
# 11. Homogeneity of variance (Levene's test)
# =========================
levene_result <- car::leveneTest(composite_power ~ power_condition, data = dat)
print(levene_result)

```
使用 **`car`** 包进行 **Levene 方差齐性检验**。这是进行独立样本 t 检验之前**必须**做的一步“安全检查”。

### 🧐 为什么要做方差齐性检验？

标准的 t 检验有一个重要的数学假设：**两组数据的波动程度（方差）必须是差不多的**。
*   如果波动差不多（方差齐性），我们可以直接用标准的 t 检验。
*   如果波动差很多（方差不齐），直接算标准 t 检验会导致结果不准（p 值会骗人），这时候需要用校正后的 t 检验（Welch's t-test）。

Levene 检验就是用来帮你判断该用哪种 t 检验的“裁判”。

### 📊 如何解读结果？

运行代码后，你会看到类似下面的输出（数字仅为示例）：

| | Df | F value | Pr(>F) |
| :--- | :--- | :--- | :--- |
| power_condition | 1 | 0.05 | **0.82** |
| (Intercept) | ... | ... | ... |

你需要重点关注 **`Pr(>F)`** 这一列（也就是 **p 值**）：

#### 情况 A：p > 0.05（这是好消息！✅）
*   **含义**：两组的方差**没有显著差异**（即方差是齐的）。
*   **你的描述性统计**：刚才看到两组的 SD 分别是 0.916 和 0.910，非常接近，所以我**预测你的结果很可能是这种情况**。
*   **下一步**：你可以放心地使用**标准的独立样本 t 检验**（SPSS 或 R 中通常默认选项）。

#### 情况 B：p < 0.05（这是警示 ⚠️）
*   **含义**：两组的方差**差异显著**（方差不齐）。
*   **下一步**：你不能看标准的 t 检验结果，必须使用 **Welch 校正 t 检验**（在 R 的 `t.test` 函数中设置 `var.equal = FALSE`）。

---
### 📊 方差齐性检验的结果解读
```R
> print(levene_result)
Levene's Test for Homogeneity of Variance (center = median)
      Df F value Pr(>F)
group  1  0.0995 0.7535
      60   
```

*   **p 值 (Pr(>F)) = 0.7535**
*   **判断标准**：0.7535 远远大于 0.05。
*   **结论**：**方差齐性假设成立**。
    *   这意味着“高权力组”和“低权力组”的数据波动程度是一致的。
    *   这也验证了你刚才看到的描述性统计（两组的 SD 几乎一模一样，都是 0.91 左右）。

## 12.根据 `Levene` 检验的结果，采用 `Student` 还是 `Welch t` test
```R
# =========================
# 12. Decide whether to use Student or Welch t test
# =========================
levene_p <- levene_result$`Pr(>F)`[1]

if (levene_p > .05) {
 cat("\nEqual variances assumed -> Running Student's t test\n")
 t_result <- t.test(composite_power ~ power_condition, data = dat, var.equal = TRUE) # var.equal = TRUE -> Student t test
} else {
 cat("\nEqual variances NOT assumed -> Running Welch's t test\n")
 t_result <- t.test(composite_power ~ power_condition, data = dat, var.equal = FALSE) # var.equal = FALSE -> Welch t test
}

print(t_result)

```
没有手动去查 p 值然后手动决定用哪个检验，而是让 R 语言根据 Levene 检验的结果**自动决策**。这在处理大量数据或编写可重复研究报告（如 R Markdown）时是非常高级且推荐的做法。

### 📊 代码逻辑解析

这段代码完美地执行了统计学上的决策树：

1.  **提取证据**：
    `levene_p <- levene_result$`Pr(>F)`[1]`
    *   你从 Levene 检验结果中精准提取了 p 值。

2.  **逻辑判断**：
    `if (levene_p > .05)`
    *   **如果 p > 0.05**：说明方差是齐的（两组波动差不多）。
    *   **执行**：`var.equal = TRUE`。这会运行**Student's t 检验**（标准 t 检验），利用合并方差，统计效力最高。

3.  **备选方案**：
    `else { ... var.equal = FALSE }`
    *   **如果 p < 0.05**：说明方差不齐（两组波动差异大）。
    *   **执行**：`var.equal = FALSE`。这会运行**Welch's t 检验**。
    *   **为什么这很重要？** 如果方差不齐却强行用 Student 检验，会导致假阳性率（Type I error）飙升，结果不可信。Welch 检验通过校正自由度来解决这个问题，是更稳健的选择。

### 📊 核心结果解读
```R
> print(t_result)

	Two Sample t-test

data:  composite_power by power_condition
t = 2.7263, df = 60, p-value = 0.008384
alternative hypothesis: true difference in means between group high and group low is not equal to 0
95 percent confidence interval:
 0.1683663 1.0961498
sample estimates:
mean in group high  mean in group low 
          5.006452           4.374194 
```
1.  **差异显著 (p = 0.008384)**
    *   **解读**：p 值远小于 0.05（甚至小于 0.01）。
    *   **人话**：高权力组（5.01分）和低权力组（4.37分）之间的差异**不是**由运气造成的，而是你的实验操纵（看不同的材料）真实地导致了这种差异。

2.  **t 值 (t = 2.7263)**
    *   **解读**：t 值是正数，且绝对值较大。
    *   **人话**：这再次确认了 `high` 组的得分确实高于 `low` 组。

3.  **置信区间 (95% CI: [0.17, 1.10])**
    *   **解读**：区间完全在 0 的右侧，不包含 0。
    *   **人话**：我们有 95% 的把握确定，高权力组的得分平均比低权力组高出 **0.17 到 1.10 分**。

## 13. 计算效应量，即 `Cohen's d`

```R
# =========================
# 13. Cohen's d
# =========================
d_result <- effsize::cohen.d(composite_power ~ power_condition, data = dat, pooled = TRUE)
print(d_result)

```
在前面的 t 检验中，我们得到了 `p = 0.008`，这告诉我们差异是**真实存在**的（显著的）。但是，p 值有一个巨大的缺陷：它受样本量影响太大。样本量够大时，哪怕只有 0.01 分的差异也会显著。

**Cohen's d 能回答那个 p 值回答不了的问题：**
> “这个差异到底**有多大**？是微不足道的，还是惊天动地的？”

### 📊 代码解析

```r
effsize::cohen.d(composite_power ~ power_condition, data = dat, pooled = TRUE)
```

- **`effsize::cohen.d`**: 调用了专门计算效应量的包，非常方便。
- **`pooled = TRUE`**: 这是一个非常严谨的设置！
    - 它告诉函数：“请使用**合并标准差**来计算 d 值。”
    - 这与你刚才做的 **Student's t-test** (`var.equal = TRUE`) 是完全对应的。因为我们在 t 检验中假设了方差齐性，所以在计算效应量时也应该基于这个假设。

### 结果解读

运行后，你会得到一个 `d` 值。请根据以下标准来判断你的实验效果有多强：

#### Cohen's d 判断标准（经验法则）

| d 值范围 | 效应大小 | 含义 |
| :--- | :--- | :--- |
| **d ≈ 0.2** | **小效应** | 差异存在，但肉眼可能不太容易察觉，属于“勉强能感觉到”。 |
| **d ≈ 0.5** | **中效应** | 差异适中，具有实际意义，通常被认为是“好的”实验结果。 |
| **d ≈ 0.8** | **大效应** | 差异非常明显，两组数据几乎完全分开了。 |

```R
> print(d_result)

Cohen's d

d estimate: 0.6924789 (medium)
95 percent confidence interval:
    lower     upper 
0.1693971 1.2155608 
```

太棒了！这是一个非常完美的“大满贯”结果！🎉

你的实验操纵不仅**显著**（p < 0.05），而且**效应量扎实**（d ≈ 0.7）。这意味着你的实验不仅统计学上成立，在实际意义上也是非常成功的。

### 📊 最终结果汇总

你手里现在有三张王牌：
1.  **描述统计**：High组 (M=5.01) > Low组 (M=4.37)。
2.  **显著性检验**：t(60) = 2.73, p = .008（差异不是运气）。
3.  **效应量**：d = 0.69（差异幅度中等偏大，不是无关紧要的）。

### 💡 为什么这个结果很棒？

1.  **置信区间不包含 0**：
    *   CI `[0.17, 1.22]` 全是正数，这再次印证了差异的稳健性。
2.  **效应量很“实惠”**：
    *   在社会科学中，做到 d > 0.5 其实不容易。很多经典心理学实验的效应量都在 0.4 - 0.6 之间。你的 d = 0.69 说明你的实验材料（操纵）非常有“力度”，能够强力地改变被试的心理状态。

## 14. (可选) 生成APA格式的报告

```R
# =========================
# 14. Optional APA-style values extraction
# =========================
group_stats <- dat %>%
 group_by(power_condition) %>%
 summarise(
   n = sum(!is.na(composite_power)),
   M = mean(composite_power, na.rm = TRUE),
   SD = sd(composite_power, na.rm = TRUE)
 )

print(group_stats)

cat("\nCronbach's alpha:\n")
print(alpha_result$total$raw_alpha)

cat("\nAlpha if item dropped:\n")
print(alpha_result$alpha.drop[, c("raw_alpha")])

cat("\nLevene's test:\n")
print(levene_result)

cat("\nT test:\n")
print(t_result)

cat("\nCohen's d:\n")
print(d_result$estimate)
```
得到的结果如下
```R
> # =========================
> # 14. Optional APA-style values extraction
> # =========================
> group_stats <- dat %>%
+     group_by(power_condition) %>%
+     summarise(
+         n = sum(!is.na(composite_power)),
+         M = mean(composite_power, na.rm = TRUE),
+         SD = sd(composite_power, na.rm = TRUE)
+     )
> 
> print(group_stats)
# A tibble: 2 × 4
  power_condition     n     M    SD
  <chr>           <int> <dbl> <dbl>
1 high               31  5.01 0.916
2 low                31  4.37 0.910
> 
> cat("\nCronbach's alpha:\n")

Cronbach's alpha:
> print(alpha_result$total$raw_alpha)
[1] 0.7406579
> 
> cat("\nAlpha if item dropped:\n")

Alpha if item dropped:
> print(alpha_result$alpha.drop[, c("raw_alpha")])
[1] 0.6546111 0.7015266 0.6535755 0.7456791 0.7112715
> 
> cat("\nLevene's test:\n")

Levene's test:
> print(levene_result)
Levene's Test for Homogeneity of Variance (center = median)
      Df F value Pr(>F)
group  1  0.0995 0.7535
      60               
> 
> cat("\nT test:\n")

T test:
> print(t_result)

	Two Sample t-test

data:  composite_power by power_condition
t = 2.7263, df = 60, p-value = 0.008384
alternative hypothesis: true difference in means between group high and group low is not equal to 0
95 percent confidence interval:
 0.1683663 1.0961498
sample estimates:
mean in group high  mean in group low 
          5.006452           4.374194 

> 
> cat("\nCohen's d:\n")

Cohen's d:
> print(d_result$estimate)
[1] 0.6924789
```

## 15. 保存清理后的数据
```R
# =========================
# 15. Save cleaned dataset
# =========================
write_csv(dat, "Z:/李玲珑_data/玲珑 at UCSD/20260417/power_analysis_cleaned.csv")
```
## 16. 结果汇总
**代码如下**
```R
# Here’s a slightly cleaner version that also prints a short interpretation:
# ---------- Short reporting block ----------
cat("\n====================\n")
cat("Attention Check\n")
cat("====================\n")
print(attention_summary)
print(attention_by_condition)

cat("\n====================\n")
cat("Reliability\n")
cat("====================\n")
cat("Cronbach's alpha =", round(alpha_result$total$raw_alpha, 3), "\n")
print(round(alpha_result$alpha.drop[, "raw_alpha", drop = FALSE], 3))

cat("\n====================\n")
cat("Group Descriptives\n")
cat("====================\n")
print(descriptives)

cat("\n====================\n")
cat("Homogeneity of Variance\n")
cat("====================\n")
print(levene_result)

cat("\n====================\n")
cat("Independent-Samples t Test\n")
cat("====================\n")
print(t_result)

cat("\n====================\n")
cat("Effect Size\n")
cat("====================\n")
print(d_result)

```
**结果如下**

```R
> # Here’s a slightly cleaner version that also prints a short interpretation:
> # ---------- Short reporting block ----------
> cat("\n====================\n")

====================
> cat("Attention Check\n")
Attention Check
> cat("====================\n")
====================
> print(attention_summary)
# A tibble: 1 × 3
  total_n passed failed
    <int>  <int>  <int>
1      62     60      2
> print(attention_by_condition)
# A tibble: 2 × 4
  power_condition     n passed failed
  <chr>           <int>  <int>  <int>
1 high               31     30      1
2 low                31     30      1
> 
> cat("\n====================\n")

====================
> cat("Reliability\n")
Reliability
> cat("====================\n")
====================
> cat("Cronbach's alpha =", round(alpha_result$total$raw_alpha, 3), "\n")
Cronbach's alpha = 0.741 
> print(round(alpha_result$alpha.drop[, "raw_alpha", drop = FALSE], 3))
                         raw_alpha
power_manipulation_c_1       0.655
power_manipulation_c_2       0.702
power_manipulation_c_3       0.654
power_manipulation_c_4_r     0.746
power_manipulation_c_5_r     0.711
> 
> cat("\n====================\n")

====================
> cat("Group Descriptives\n")
Group Descriptives
> cat("====================\n")
====================
> print(descriptives)
# A tibble: 2 × 4
  power_condition     n  mean    sd
  <chr>           <int> <dbl> <dbl>
1 high               31  5.01 0.916
2 low                31  4.37 0.910
> 
> cat("\n====================\n")

====================
> cat("Homogeneity of Variance\n")
Homogeneity of Variance
> cat("====================\n")
====================
> print(levene_result)
Levene's Test for Homogeneity of Variance (center = median)
      Df F value Pr(>F)
group  1  0.0995 0.7535
      60               
> 
> cat("\n====================\n")

====================
> cat("Independent-Samples t Test\n")
Independent-Samples t Test
> cat("====================\n")
====================
> print(t_result)

	Two Sample t-test

data:  composite_power by power_condition
t = 2.7263, df = 60, p-value = 0.008384
alternative hypothesis: true difference in means between group high and group low is not equal to 0
95 percent confidence interval:
 0.1683663 1.0961498
sample estimates:
mean in group high  mean in group low 
          5.006452           4.374194 

> 
> cat("\n====================\n")

====================
> cat("Effect Size\n")
Effect Size
> cat("====================\n")
====================
> print(d_result)

Cohen's d

d estimate: 0.6924789 (medium)
95 percent confidence interval:
    lower     upper 
0.1693971 1.2155608 
```