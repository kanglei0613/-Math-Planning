library(tidyverse)
library(dplyr)
library(caret)
library(grndata)
 
rm(list = ls())
 
## Data
D0 <- gnw2000.data[1:100, ] |> log()
T <- "YGL035C"  
P <- c("YDR040C", "YHR092C")
Z0 <- D0 |>
dplyr::select(all_of(c(T, P))) |> 
mutate(
 L = cut(x      = !!sym(T), 
         breaks = c(-1.5, -0.3, 0), 
         labels = paste0("L", 1:2)
        )
)
Z0$L <- factor(Z0$L, order = TRUE)
 
set.seed(123)
J <- caret::createDataPartition(
 Z0$L, p = 0.5, times = 2)[[1]]    ### 
Z1 <- Z0 |> slice(J)    
Z2 <- Z0 |> slice(-J)   
 
# Predictor datasets
X1 <- Z1 |> dplyr::select(all_of(P))    
X2 <- Z2 |> dplyr::select(all_of(P))  
 
# Traget variable data vectors
c1 <- Z1 |> pull(L)
c2 <- Z2 |> pull(L) 
 
###
 
# Establishing the one-split classification
# tree (stump classifier) using training
# data X1, c1.
 
# Predictor variables include
names(X1)
# YDR040C, YHR092C  
 

1.
Z1 <- Z0 |> slice(J)    
X1 <- Z1 |> dplyr::select(all_of(P))
x1 <- X1$YDR040C  

gini_index <- function(groups, classes) {
  n_instances <- sum(sapply(groups, length))
  
  gini <- 0.0
  for (group in groups) {
    size <- length(group)
    if (size == 0) next
    score <- 0.0
    for (class in classes) {
      p <- sum(group == class) / size
      score <- score + p * p
    }
    gini <- gini + (1 - score) * (size / n_instances)
  }
  return(gini)
}
x_sorted <- sort(unique(x1))
cut_points <- head(x_sorted, -1) + diff(x_sorted) / 2

original_gini <- gini_index(list(c1), levels(c1))

gini_reductions <- sapply(cut_points, function(threshold) {
  group1 <- c1[x1 <= threshold]
  group2 <- c1[x1 > threshold]
  new_gini <- gini_index(list(group1, group2), levels(c1))
  reduction <- original_gini - new_gini
  return(reduction)
})

max_reduction <- max(gini_reductions)
best_cut <- cut_points[which.max(gini_reductions)]

cat("Best cut at:", best_cut, "\n")
cat("Max Gini reduction:", max_reduction, "\n")


2.
x1 <- X1$YHR092C
gini_index <- function(groups, classes) {
  n_instances <- sum(sapply(groups, length))
  
  gini <- 0.0
  for (group in groups) {
    size <- length(group)
    if (size == 0) next
    score <- 0.0
    for (class in classes) {
      p <- sum(group == class) / size
      score <- score + p * p
    }
    gini <- gini + (1 - score) * (size / n_instances)
  }
  return(gini)
}
x_sorted <- sort(unique(x1))
cut_points <- head(x_sorted, -1) + diff(x_sorted) / 2

original_gini <- gini_index(list(c1), levels(c1))

gini_reductions <- sapply(cut_points, function(threshold) {
  group1 <- c1[x1 <= threshold]
  group2 <- c1[x1 > threshold]
  new_gini <- gini_index(list(group1, group2), levels(c1))
  reduction <- original_gini - new_gini
  return(reduction)
})

max_reduction <- max(gini_reductions)
best_cut <- cut_points[which.max(gini_reductions)]

cat("Best cut at:", best_cut, "\n")
cat("Max Gini reduction:", max_reduction, "\n")



3.
x1 <- X1$YDR040C
x_sorted <- sort(unique(x1))
cut_points1 <- head(x_sorted, -1) + diff(x_sorted) / 2

original_gini <- gini_index(list(c1), levels(c1))

gini_reductions1 <- sapply(cut_points1, function(th) {
  g1 <- c1[x1 <= th]
  g2 <- c1[x1 > th]
  original_gini - gini_index(list(g1, g2), levels(c1))
})
x2 <- X1$YHR092C
x_sorted <- sort(unique(x2))
cut_points2 <- head(x_sorted, -1) + diff(x_sorted) / 2

gini_reductions2 <- sapply(cut_points2, function(th) {
  g1 <- c1[x2 <= th]
  g2 <- c1[x2 > th]
  original_gini - gini_index(list(g1, g2), levels(c1))
})

max_reduction2 <- max(gini_reductions2)
best_cut2 <- cut_points2[which.max(gini_reductions2)]

max_reduction1 <- max(gini_reductions1)
best_cut1 <- cut_points1[which.max(gini_reductions1)]
if (max_reduction1 > max_reduction2) {
  cat("Choose YDR040C as the stump split variable.\n")
  cat("Best cut at:", best_cut1, "\n")
  cat("Max Gini reduction:", max_reduction1, "\n")
} else {
  cat("Choose YHR092C as the stump split variable.\n")
  cat("Best cut at:", best_cut2, "\n")
  cat("Max Gini reduction:", max_reduction2, "\n")
}



4.
if (max_reduction1 > max_reduction2) {
  split_variable <- X1$YDR040C
  bp <- best_cut1
  selected_variable <- "YDR040C"
} else {
  split_variable <- X1$YHR092C
  bp <- best_cut2
  selected_variable <- "YHR092C"
}

left_group <- c1[split_variable <= bp]
right_group <- c1[split_variable > bp]

c1.L.mv <- names(which.max(table(left_group)))
c1.R.mv <- names(which.max(table(right_group)))

cat("最佳分裂變數：", selected_variable, "\n")
cat("切點 bp =", bp, "\n")
cat("左子群預測：", c1.L.mv, "\n")
cat("右子群預測：", c1.R.mv, "\n")



5.
stump.c <- function(x, bp, c.left, c.right) {
  pred <- ifelse(x <= bp, c.left, c.right)
  return(factor(pred, levels = c(c.left, c.right)))
}
# 使用你選的變數和切點
# 假設你用的是 YHR092C
x1 <- X1$YHR092C
pc1 <- stump.c(x1, bp, c1.L.mv, c1.R.mv)
# 繪圖：比較真實與預測
plot(x1, as.numeric(c1),
     col = "blue", pch = 16,
     xlab = "x1 (YHR092C)", ylab = "Class",
     main = "Actual vs Predicted (Training)")
points(x1, as.numeric(pc1),
       col = "red", pch = 3)
legend("topright", legend = c("Actual", "Predicted"),
       col = c("blue", "red"), pch = c(16, 3))
abline(v = bp, col = "gray", lty = 2)
cm <- table(True = c1, Predicted = pc1)
print(cm)

accuracy <- sum(diag(cm)) / sum(cm)
cat("✅ 正確率 =", round(accuracy * 100, 2), "%\n")



6.
# 假設你選的是 YHR092C
x2 <- X2$YHR092C
pc2 <- stump.c(x2, bp, c1.L.mv, c1.R.mv)
# 混淆矩陣
cm_test <- table(True = c2, Predicted = pc2)
print(cm_test)

# 測試集正確率
accuracy_test <- sum(diag(cm_test)) / sum(cm_test)
cat("✅ 測試資料分類正確率 =", round(accuracy_test * 100, 2), "%\n")


