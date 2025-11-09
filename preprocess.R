#파일 끌어오기
setwd("./")
df<-read.csv("wildfire_column_del.csv", header=T, fileEncoding = 'euc-kr')

#파일 확인
head(df)

#결측치 제거
options(max.print = 10000000)
df$발생원인_구분[df$발생원인_구분 == ""] <- NA
df$발생원인_기타[df$발생원인_기타 == ""] <- NA

#이상치 확인
boxplot(df$피해면적_합계)

#이상치 제거
out.value <- boxplot.stats(df$피해면적_합계)$out
df$피해면적_합계[df$피해면적_합계 %in% out.value] <- NA

newdf <- df[complete.cases(df),]
boxplot(newdf$피해면적_합계)

write.csv(newdf, "산불발생통계.csv", row.names = FALSE, fileEncoding = 'euc-kr')