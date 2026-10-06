test <-read.csv("~/Downloads/test.csv")
test <- cbind(df_type=rep("test",nrow(test)),test)
train <- read.csv("~/Downloads/train.csv")
train <- cbind(df_type=rep("train",nrow(train)),train)

library(dplyr)
df_final <- bind_rows(train,test)
write.csv(df_final, "~/Downloads/datos.csv", row.names = FALSE)