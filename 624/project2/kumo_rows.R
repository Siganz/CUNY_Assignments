# Writes kumo_rows.csv: the report's train/test split and its 10 cross validation
# folds, so kumo_tabular.py scores Kumo Tabular on exactly the same rows as the
# caret models. The steps repeat the ones in Project2_PH_Modeling.qmd.
#
# Run from a folder that also holds StudentData.xlsx:  Rscript kumo_rows.R
library(readxl)
library(dplyr)
library(caret)

bev <- read_excel("StudentData.xlsx")
names(bev) <- make.names(names(bev))
bev <- bev %>% filter(!is.na(PH))
bev$Brand.Code[is.na(bev$Brand.Code)] <- "Unknown"

dummies <- dummyVars(~ Brand.Code, data = bev)
x <- as.data.frame(bind_cols(bev %>% select(-PH, -Brand.Code),
                             as.data.frame(predict(dummies, newdata = bev))))
y <- bev$PH

set.seed(624)
idx <- createDataPartition(y, p = 0.8, list = FALSE)

# Every model in the report is fit right after set.seed(624), so they all get the
# same folds. The linear model is the quickest way to get them back out of caret.
set.seed(624)
lm_fit <- train(x[idx, ], y[idx], method = "lm",
                preProc = c("knnImpute", "nzv", "center", "scale"),
                trControl = trainControl(method = "cv", number = 10))

rows <- data.frame(row = seq_along(y), set = "test", fold = 0)
rows$set[idx] <- "train"
for (k in 1:10) rows$fold[idx[lm_fit$control$indexOut[[k]]]] <- k

write.csv(rows, "kumo_rows.csv", row.names = FALSE)
table(rows$set)
table(rows$fold)
