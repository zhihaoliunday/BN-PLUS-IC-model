library(bnlearn)
library(Rgraphviz)
library(raster)
library(caret)
library(mice)
library(rpart)
# 读取数据
city1_raster <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/14yijicity.tif")
Stream2_raster <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/16erjiriver.tif")

Rainfall_raster_00 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/00年数据/降水/zq2000pre.tif")
Rainfall_raster_10 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/10nian1km/10pre.tif")
Rainfall_raster_20 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/06pre.tif")

temperature_raster_00 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/00年数据/温度/tem2000.tif")
temperature_raster_10 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/10nian1km/10tem.tif")
temperature_raster_20 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/07tem.tif")

NDVI_raster_00 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/00年数据/NDVI/zq2000NDVI.tif")
NDVI_raster_10 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/10nian1km/10ndvi.tif")
NDVI_raster_20 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/20NDVI.tif")
dem_raster <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/01DEM.tif")
gdp_raster_10 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/00shuju/00gdp.tif")
gdp_raster_10 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/10nian1km/10gdp.tif")
gdp_raster_20 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/02GDP.tif")

pop_raster_00 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/00年数据/人口/zqpop2000.tif")
pop_raster_10 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/10nian1km/10pop.tif")
pop_raster_20 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/03POP.tif")

slope_raster <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/04PODU.tif")
Highway_raster <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/08gaosu.tif")
Railway_raster <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/09tielu.tif")
NationalRoad_raster <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/10guodao.tif")
ProvincialRoad_raster <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/11shengdao.tif")
TownshipRoad_raster <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/12xiangdao.tif")
land_use_raster_00 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/1KMLUCC/2000lucc.tif")
land_use_raster_10 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/1KMLUCC/lucc2010.tif")
land_use_raster_20 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/1KMLUCC/2020Lucc.tif")

# 将栅格数据转换为点数据并初始化数据框
data_df_10 <- data.frame(x = rasterToPoints(land_use_raster_10)[, 1],
                         y = rasterToPoints(land_use_raster_10)[, 2],
                         land_use = rasterToPoints(land_use_raster_10)[, 3])
data_df_20 <- data.frame(x = rasterToPoints(land_use_raster_20)[, 1],
                         y = rasterToPoints(land_use_raster_20)[, 2],
                         land_use = rasterToPoints(land_use_raster_20)[, 3])
data_df_00 <- data.frame(x = rasterToPoints(land_use_raster_00)[, 1],
                         y = rasterToPoints(land_use_raster_00)[, 2],
                         land_use = rasterToPoints(land_use_raster_00)[, 3])

# 提取其他变量的值到数据框中
data_df_10$city1 <- raster::extract(city1_raster, data_df_10[, 1:2])
data_df_10$Stream2 <- raster::extract(Stream2_raster, data_df_10[, 1:2])
data_df_10$Rainfall <- raster::extract(Rainfall_raster_10, data_df_10[, 1:2])
data_df_10$temperature <- raster::extract(temperature_raster_10, data_df_10[, 1:2])
data_df_10$NDVI <- raster::extract(NDVI_raster_10, data_df_10[, 1:2])
data_df_10$dem <- raster::extract(dem_raster, data_df_10[, 1:2])
data_df_10$gdp <- raster::extract(gdp_raster_10, data_df_10[, 1:2])
data_df_10$pop <- raster::extract(pop_raster_10, data_df_10[, 1:2])
data_df_10$slope <- raster::extract(slope_raster, data_df_10[, 1:2])
data_df_10$Highway <- raster::extract(Highway_raster, data_df_10[, 1:2])
data_df_10$Railway <- raster::extract(Railway_raster, data_df_10[, 1:2])
data_df_10$NationalRoad <- raster::extract(NationalRoad_raster, data_df_10[, 1:2])
data_df_10$ProvincialRoad <- raster::extract(ProvincialRoad_raster, data_df_10[, 1:2])
data_df_10$TownshipRoad <- raster::extract(TownshipRoad_raster, data_df_10[, 1:2])

# 提取其他变量的值到20年数据框中
data_df_20$city1 <- raster::extract(city1_raster, data_df_20[, 1:2])
data_df_20$Stream2 <- raster::extract(Stream2_raster, data_df_20[, 1:2])
data_df_20$Rainfall <- raster::extract(Rainfall_raster_20, data_df_20[, 1:2])
data_df_20$temperature <- raster::extract(temperature_raster_20, data_df_20[, 1:2])
data_df_20$NDVI <- raster::extract(NDVI_raster_20, data_df_20[, 1:2])
data_df_20$dem <- raster::extract(dem_raster, data_df_20[, 1:2])
data_df_20$gdp <- raster::extract(gdp_raster_20, data_df_20[, 1:2])
data_df_20$pop <- raster::extract(pop_raster_20, data_df_20[, 1:2])
data_df_20$slope <- raster::extract(slope_raster, data_df_20[, 1:2])
data_df_20$Highway <- raster::extract(Highway_raster, data_df_20[, 1:2])
data_df_20$Railway <- raster::extract(Railway_raster, data_df_20[, 1:2])
data_df_20$NationalRoad <- raster::extract(NationalRoad_raster, data_df_20[, 1:2])
data_df_20$ProvincialRoad <- raster::extract(ProvincialRoad_raster, data_df_20[, 1:2])
data_df_20$TownshipRoad <- raster::extract(TownshipRoad_raster, data_df_20[, 1:2])

# 提取其他变量的值到00年数据框中
data_df_00$city1 <- raster::extract(city1_raster, data_df_00[, 1:2])
data_df_00$Stream2 <- raster::extract(Stream2_raster, data_df_00[, 1:2])
data_df_00$Rainfall <- raster::extract(Rainfall_raster_00, data_df_00[, 1:2])
data_df_00$temperature <- raster::extract(temperature_raster_00, data_df_00[, 1:2])
data_df_00$NDVI <- raster::extract(NDVI_raster_00, data_df_00[, 1:2])
data_df_00$dem <- raster::extract(dem_raster, data_df_00[, 1:2])
data_df_00$gdp <- raster::extract(gdp_raster_10, data_df_00[, 1:2])
data_df_00$pop <- raster::extract(pop_raster_00, data_df_00[, 1:2])
data_df_00$slope <- raster::extract(slope_raster, data_df_00[, 1:2])
data_df_00$Highway <- raster::extract(Highway_raster, data_df_00[, 1:2])
data_df_00$Railway <- raster::extract(Railway_raster, data_df_00[, 1:2])
data_df_00$NationalRoad <- raster::extract(NationalRoad_raster, data_df_00[, 1:2])
data_df_00$ProvincialRoad <- raster::extract(ProvincialRoad_raster, data_df_00[, 1:2])
data_df_00$TownshipRoad <- raster::extract(TownshipRoad_raster, data_df_00[, 1:2])

# 检查数据框是否有缺失值并用中位数进行插补
for (df_name in c("data_df_10", "data_df_20", "data_df_00")) {
  df <- get(df_name)
  missing_vars <- colnames(df)[colSums(is.na(df)) > 0]
  if (length(missing_vars) > 0) {
    for (var in missing_vars) {
      df[[var]][is.na(df[[var]])] <- median(df[[var]], na.rm = TRUE)
    }
  }
  assign(df_name, df)
}

# 合并数据集
data_df_10$year <- 2010
data_df_00$year <- 2000
data_df_20$year <- 2020
combined_df <- rbind(data_df_10, data_df_00)



# 使用决策树对每个连续变量进行离散化
continuous_vars <- c("NDVI", "gdp", "pop", "Rainfall", "temperature", "dem", 
                     "slope", "Highway", "Railway", "NationalRoad", 
                     "ProvincialRoad", "TownshipRoad", "city1", "Stream2")

for (var in continuous_vars) {
  # 使用paste动态创建公式，将当前变量作为自变量，land_use_cat作为因变量
  formula <- as.formula(paste("land_use ~", var))
  
  # 构建决策树模型
  tree_model <- rpart(formula, data = combined_df, method = "class", control = rpart.control(cp = 0.01))
  
  # 获取决策树中的分割点
  if (!is.null(tree_model$splits)) {
    split_points <- unique(tree_model$splits[, "index"])
    
    # 使用分割点对变量进行离散化
    combined_df[[paste0(var, "_cat")]] <- cut(combined_df[[var]],
                                              breaks = c(-Inf, sort(split_points), Inf),
                                              labels = FALSE,
                                              include.lowest = TRUE)
    
    # 对20年数据集进行相同的离散化
    data_df_20[[paste0(var, "_cat")]] <- cut(data_df_20[[var]],
                                             breaks = c(-Inf, sort(split_points), Inf),
                                             labels = FALSE,
                                             include.lowest = TRUE)
    
    # 对00年数据集进行相同的离散化
    data_df_00[[paste0(var, "_cat")]] <- cut(data_df_00[[var]],
                                             breaks = c(-Inf, sort(split_points), Inf),
                                             labels = FALSE,
                                             include.lowest = TRUE)
  } else {
    # 如果没有分割点，则将所有值分配到单个类别中
    combined_df[[paste0(var, "_cat")]] <- 1
    data_df_20[[paste0(var, "_cat")]] <- 1
    data_df_00[[paste0(var, "_cat")]] <- 1
  }
}

# 定义离散化变量的名称
vars_to_factor <- paste0(continuous_vars, "_cat")


# 检查每个离散化变量的分类水平
single_level_vars <- c()  # 用来存储只有一个 level 的变量
for (var in vars_to_factor) {
  levels_count <- length(unique(combined_df[[var]]))
  cat("Variable:", var, "- Number of levels:", levels_count, "\n")
  if (levels_count == 1) {
    single_level_vars <- c(single_level_vars, var)
  }
}

# 输出只有一个分类水平的变量
cat("Variables with only one level:", single_level_vars, "\n")

# 使用基于分位数的离散化方法对特定变量进行处理
problem_vars <- c("Highway", "Railway", "NationalRoad", "ProvincialRoad", "TownshipRoad", "Stream2")

# 基于分位数的离散化
for (var in problem_vars) {
  if (!all(is.na(combined_df[[var]]))) {
    combined_df[[paste0(var, "_cat")]] <- cut(combined_df[[var]],
                                              breaks = quantile(combined_df[[var]], probs = seq(0, 1, length = 5), na.rm = TRUE),
                                              labels = FALSE,
                                              include.lowest = TRUE)
    # 对 2020年 和 2000年的数据进行相同的离散化
    data_df_20[[paste0(var, "_cat")]] <- cut(data_df_20[[var]],
                                             breaks = quantile(combined_df[[var]], probs = seq(0, 1, length = 5), na.rm = TRUE),
                                             labels = FALSE,
                                             include.lowest = TRUE)
    data_df_00[[paste0(var, "_cat")]] <- cut(data_df_00[[var]],
                                             breaks = quantile(combined_df[[var]], probs = seq(0, 1, length = 5), na.rm = TRUE),
                                             labels = FALSE,
                                             include.lowest = TRUE)
  }
}

# 将所有离散化的变量转换为因子类型
vars_to_factor <- paste0(continuous_vars, "_cat")
combined_df[vars_to_factor] <- lapply(combined_df[vars_to_factor], as.factor)
data_df_20[vars_to_factor] <- lapply(data_df_20[vars_to_factor], as.factor)
data_df_00[vars_to_factor] <- lapply(data_df_00[vars_to_factor], as.factor)
# 训练集的汇总
cat("训练集（combined_df）汇总：\n")
summary(combined_df[, vars_to_factor])

# 2020年数据的汇总
cat("\n2020年数据（data_df_20）汇总：\n")
summary(data_df_20[, vars_to_factor])

# 2000年数据的汇总
cat("\n2000年数据（data_df_00）汇总：\n")
summary(data_df_00[, vars_to_factor])

# 定义贝叶斯网络模型中要使用的变量
model_vars <- c(vars_to_factor, "land_use")
combined_df$land_use <- as.factor(combined_df$land_use)
# 检查转换后的类型
print(sapply(combined_df, class))
# 训练贝叶斯网络
model_vars <- c(vars_to_factor, "land_use")
all(model_vars %in% names(combined_df))  # 应返回 TRUE
# 定义黑名单和白名单
whitelist_edges <- matrix(c(
  "temperature_cat", "NDVI_cat",
  "pop_cat", "land_use",
  "NationalRoad_cat", "land_use",
  "ProvincialRoad_cat", "land_use",
  "city1_cat", "land_use",
  "Stream2_cat", "land_use",
  "Railway_cat", "land_use",
  "slope_cat", "land_use",
  "Rainfall_cat", "NDVI_cat",
  "NDVI_cat", "land_use",
  "gdp_cat", "land_use",
  "Highway_cat", "land_use",
  "TownshipRoad_cat", "land_use"
), ncol = 2, byrow = TRUE, dimnames = list(NULL, c("from", "to")))

blacklist_edges <- matrix(c(
  "NDVI_cat", "slope_cat",
  "NDVI_cat", "Highway_cat",
  "NDVI_cat", "ProvincialRoad_cat",
  "NDVI_cat", "Railway_cat",
  "NDVI_cat", "TownshipRoad_cat",
  "NDVI_cat", "NationalRoad_cat",
  "NDVI_cat", "gdp_cat",
  "NDVI_cat", "Stream2_cat",
  "NDVI_cat", "pop_cat",
  "NDVI_cat", "Rainfall_cat",
  "NDVI_cat", "city1_cat",
  "slope_cat", "city1_cat",
  "slope_cat", "Rainfall_cat",
  "slope_cat", "dem_cat",
  "slope_cat", "NationalRoad_cat",
  "slope_cat", "TownshipRoad_cat",
  "slope_cat", "gdp_cat",
  "slope_cat", "Railway_cat",
  "slope_cat", "Highway_cat",
  "slope_cat", "Stream2_cat",
  "slope_cat", "ProvincialRoad_cat",
  "slope_cat", "temperature_cat",
  "city1_cat", "Railway_cat",
  "city1_cat", "temperature_cat",
  "city1_cat", "slope_cat",
  "city1_cat", "gdp_cat",
  "city1_cat", "NDVI_cat",
  "city1_cat", "Highway_cat",
  "city1_cat", "TownshipRoad_cat",
  "city1_cat", "ProvincialRoad_cat",
  "city1_cat", "Stream2_cat",
  "city1_cat", "Rainfall_cat",
  "city1_cat", "dem_cat",
  "city1_cat", "pop_cat",
  "ProvincialRoad_cat", "TownshipRoad_cat",
  "TownshipRoad_cat", "NationalRoad_cat",
  "ProvincialRoad_cat", "temperature_cat",
  "ProvincialRoad_cat", "Railway_cat",
  "Railway_cat", "ProvincialRoad_cat",
  "ProvincialRoad_cat", "Stream2_cat",
  "TownshipRoad_cat", "ProvincialRoad_cat",
  "temperature_cat", "Railway_cat",
  "TownshipRoad_cat", "Railway_cat",
  "Railway_cat", "Stream2_cat",
  "ProvincialRoad_cat", "NationalRoad_cat",
  "Stream2_cat", "NationalRoad_cat",
  "Stream2_cat", "ProvincialRoad_cat",
  "Stream2_cat", "city1_cat",
  "Stream2_cat", "TownshipRoad_cat",
  "Stream2_cat", "pop_cat",
  "Stream2_cat", "Highway_cat",
  "Stream2_cat", "gdp_cat",
  "Stream2_cat", "NDVI_cat",
  "Stream2_cat", "slope_cat",
  "Stream2_cat", "dem_cat",
  "Stream2_cat", "temperature_cat",
  "Stream2_cat", "Rainfall_cat",
  "TownshipRoad_cat", "Stream2_cat",
  "gdp_cat", "ProvincialRoad_cat",
  "ProvincialRoad_cat", "pop_cat",
  "Highway_cat", "NationalRoad_cat",
  "Highway_cat", "TownshipRoad_cat",
  "Highway_cat", "slope_cat",
  "Highway_cat", "Stream2_cat",
  "Highway_cat", "ProvincialRoad_cat",
  "Highway_cat", "temperature_cat",
  "Highway_cat", "NDVI_cat",
  "Highway_cat", "pop_cat",
  "Highway_cat", "gdp_cat",
  "Highway_cat", "city1_cat",
  "Highway_cat", "Rainfall_cat",
  "Highway_cat", "dem_cat",
  "TownshipRoad_cat", "Highway_cat",
  "TownshipRoad_cat", "Rainfall_cat",
  "TownshipRoad_cat", "dem_cat",
  "TownshipRoad_cat", "gdp_cat",
  "TownshipRoad_cat", "slope_cat",
  "TownshipRoad_cat", "pop_cat",
  "TownshipRoad_cat", "NDVI_cat",
  "Railway_cat", "Highway_cat",
  "Railway_cat", "TownshipRoad_cat",
  "Railway_cat", "temperature_cat",
  "Railway_cat", "gdp_cat",
  "Railway_cat", "pop_cat",
  "Railway_cat", "Rainfall_cat",
  "Railway_cat", "slope_cat",
  "Railway_cat", "dem_cat",
  "Railway_cat", "NDVI_cat",
  "city1_cat", "NationalRoad_cat",
  "Rainfall_cat", "NationalRoad_cat",
  "NationalRoad_cat", "Railway_cat",
  "Railway_cat", "NationalRoad_cat",
  "NationalRoad_cat", "Highway_cat",
  "temperature_cat", "Highway_cat",
  "temperature_cat", "TownshipRoad_cat",
  "temperature_cat", "NationalRoad_cat",
  "temperature_cat", "pop_cat",
  "temperature_cat", "ProvincialRoad_cat",
  "temperature_cat", "Stream2_cat",
  "temperature_cat","land_use",
  "temperature_cat", "city1_cat",
  "temperature_cat", "dem_cat",
  "temperature_cat", "slope_cat",
  "temperature_cat", "gdp_cat",
  "temperature_cat", "Rainfall_cat",
  "TownshipRoad_cat", "temperature_cat",
  "TownshipRoad_cat", "city1_cat",
  "Rainfall_cat", "Railway_cat",
  "Rainfall_cat", "pop_cat",
  "Rainfall_cat", "Highway_cat",
  "Rainfall_cat", "TownshipRoad_cat",
  "Rainfall_cat", "temperature_cat",
  "Rainfall_cat", "ProvincialRoad_cat",
  "Rainfall_cat", "slope_cat",
  "Rainfall_cat", "city1_cat",
  "Rainfall_cat", "Stream2_cat",
  "Rainfall_cat", "dem_cat",
  "Rainfall_cat", "gdp_cat",
  "Highway_cat", "Railway_cat",
  "Stream2_cat", "Railway_cat",
  "pop_cat", "temperature_cat",
  "pop_cat", "ProvincialRoad_cat",
  "pop_cat", "Railway_cat",
  "pop_cat", "Highway_cat",
  "pop_cat", "city1_cat",
  "pop_cat", "NationalRoad_cat",
  "pop_cat", "Rainfall_cat",
  "pop_cat", "Stream2_cat",
  "pop_cat", "slope_cat",
  "pop_cat", "dem_cat",
  "pop_cat", "TownshipRoad_cat",
  "pop_cat", "NDVI_cat",
  "ProvincialRoad_cat", "gdp_cat",
  "ProvincialRoad_cat", "city1_cat",
  "ProvincialRoad_cat", "dem_cat",
  "ProvincialRoad_cat", "Rainfall_cat",
  "ProvincialRoad_cat", "slope_cat",
  "ProvincialRoad_cat", "NDVI_cat",
  "ProvincialRoad_cat", "Highway_cat",
  "Railway_cat", "city1_cat",
  "gdp_cat", "city1_cat",
  "gdp_cat", "Rainfall_cat",
  "gdp_cat", "Highway_cat",
  "gdp_cat", "NationalRoad_cat",
  "gdp_cat", "ProvincialRoad_cat",
  "gdp_cat", "Stream2_cat",
  "gdp_cat", "Rainfall_cat",
  "gdp_cat", "TownshipRoad_cat",
  "gdp_cat", "temperature_cat",
  "gdp_cat", "Railway_cat",
  "gdp_cat", "slope_cat",
  "gdp_cat", "dem_cat",
  "dem_cat", "Highway_cat",
  "dem_cat", "Railway_cat",
  "dem_cat", "NationalRoad_cat",
  "dem_cat", "TownshipRoad_cat",
  "dem_cat", "ProvincialRoad_cat",
  "dem_cat", "city1_cat",
  "dem_cat", "pop_cat",
  "dem_cat", "NDVI_cat",
  "dem_cat", "gdp_cat",
  "dem_cat", "Stream2_cat",
  "NationalRoad_cat", "temperature_cat",
  "NationalRoad_cat", "Rainfall_cat",
  "NationalRoad_cat", "gdp_cat",
  "NationalRoad_cat", "slope_cat",
  "NationalRoad_cat", "dem_cat",
  "NationalRoad_cat", "TownshipRoad_cat",
  "NationalRoad_cat", "ProvincialRoad_cat",
  "NationalRoad_cat", "pop_cat",
  "NationalRoad_cat", "city1_cat",
  "NationalRoad_cat", "NDVI_cat",
  "NationalRoad_cat", "Stream2_cat"
), ncol = 2, byrow = TRUE, dimnames = list(NULL, c("from", "to")))

# 确保所有模型变量都存在于数据框中
all(model_vars %in% names(combined_df))  # 应返回 TRUE

# 使用插补后的数据进行模型训练
bn_structure_hc <- hc(combined_df[, model_vars, drop = FALSE], blacklist = blacklist_edges, whitelist = whitelist_edges)
bn_fit_hc <- bn.fit(bn_structure_hc, combined_df[, model_vars, drop = FALSE], method = "bayes")

# 可视化贝叶斯网络结构
graphviz.plot(bn_structure_hc)

# 检查验证集（data_df_20）中的离散化变量是否为因子
print(sapply(data_df_20[vars_to_factor], class))  # 所有输出应为 'factor'

# 检查训练集和验证集中 NDVI_cat 的因子水平是否一致
print(levels(combined_df$NDVI_cat))
print(levels(data_df_20$NDVI_cat))

# 确保数据中的所有离散化变量与模型中的离散化变量一致
for (var in vars_to_factor) {
  data_df_20[[var]] <- factor(data_df_20[[var]], levels = levels(combined_df[[var]]))
}





# 检查训练集和验证集的列名是否一致
train_columns <- colnames(combined_df)
test_columns <- colnames(data_df_20)

# 查看列名差异
setdiff(train_columns, test_columns)
setdiff(test_columns, train_columns)


# 检查训练集中的目标变量 land_use 是否存在
print("Training set land_use:")
str(combined_df$land_use)

# 检查验证集中是否存在 land_use 列
print("Validation set land_use:")
str(data_df_20$land_use)

# 将验证集中的 land_use 列转换为因子，并使用训练集中相同的因子水平
data_df_20$land_use <- factor(data_df_20$land_use, levels = levels(combined_df$land_use))

# 确认转换后的 land_use 列是否为因子
str(data_df_20$land_use)


# 假设data_df_20中包含预测的土地利用数据
predicted_land_use <- predict(bn_fit_hc, node = "land_use", data = data_df_20)

# 将预测结果添加到data_df_20中
data_df_20$predicted_land_use <- predicted_land_use

# 将预测结果映射回栅格
# 加载原始的2020年土地利用栅格
original_raster_2020 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/1KMLUCC/2020Lucc.tif")

# 创建一个新栅格来存储预测的土地利用，复制原始栅格的结构
predicted_raster <- raster(original_raster_2020)

# 将所有栅格值初始化为NA（确保它是空的）
values(predicted_raster) <- NA





# 获取每个点的栅格单元位置
cells <- cellFromXY(predicted_raster, data_df_20[, c("x", "y")])

# 使用预测的土地利用类别填充对应的栅格单元
values(predicted_raster)[cells] <- as.numeric(as.character(predicted_land_use))

# 保存填充后的栅格数据为TIF文件
writeRaster(predicted_raster, "E:/SCI/shuliangtu/zhuangyijuzhneg/Predicted_LandUse_2020.tif", format="GTiff", overwrite=TRUE)

# 输出完成消息
print("预测栅格已成功保存至 'E:/SCI/shuliangtu/zhuangyijuzhneg/Predicted_LandUse_2020.tif'")
# 加载原始和预测的土地利用栅格数据
original_raster_2020 <- raster("E:/fjqudongyinzi/1kmflqudongyinzi/1KMLUCC/2020Lucc.tif")
predicted_raster <- raster("E:/SCI/shuliangtu/zhuangyijuzhneg/Predicted_LandUse_2020.tif")

# 确保两个栅格的空间分辨率和对齐是一致的
if (!compareRaster(original_raster_2020, predicted_raster)) {
  predicted_raster <- resample(predicted_raster, original_raster_2020, method="ngb")  # 使用最近邻插值方法
}

# 计算预测与实际之间的一致性
confusion_matrix_20 <- table(values(original_raster_2020), values(predicted_raster))

# 计算总体精度
overall_accuracy_20 <- sum(diag(confusion_matrix_20)) / sum(confusion_matrix_20)
print(overall_accuracy_20)






