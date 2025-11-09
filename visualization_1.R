setwd("./")
df<-read.csv("산불발생통계.csv", header=T, fileEncoding = 'euc-kr')
library(ggplot2)


#1. 지역별 누적 발생 건수
split_area<-split(df, df$발생장소_시도)
area<-data.frame(지역 = names(split_area), 발생건수 = sapply(split_area, nrow))

ggplot(area, aes(x=발생건수, y=지역))+
  geom_bar(stat = "identity",
           width = 0.7,
           fill=rainbow(18)) +
  ggtitle("22'~24' 지역별 산불 발생 건수")


#2. 연도별 발생 건수
split_year<-split(df, df$발생일시_년)

counts_list <- list()           # 나중에 연도별 데이터프레임을 담을 리스트
all_years <- names(split_year)  # e.g. "2020", "2021", "2022" 등의 문자열 벡터

for (y in all_years) {
  sub_df <- split_year[[y]]             # 해당 연도 데이터프레임
  month_counts <- integer(12)           # 1~12월을 인덱스로 갖는 정수 벡터, 초기값 0
  
  # sub_df에 들어있는 행(row)을 하나씩 순회하면서 month 값에 해당하는 인덱스 +1
  for (i in seq_len(nrow(sub_df))) {
    m <- sub_df$발생일시_월[i]                # 예: 1부터 12 사이의 값
    month_counts[m] <- month_counts[m] + 1
  }
  
  
  counts_list[[y]] <- data.frame(             # 현재 연도(y) 결과를 데이터프레임 형태로 변환
    year  = as.integer(y),
    month = 1:12,
    count = month_counts
  )
}


counts_df <- do.call(rbind, counts_list)      #개별 연도별 월별 집계 결과를 하나의 데이터프레임으로 합치기

ggplot(counts_df, aes(x = month, y = count, group = factor(year), color = factor(year))) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 1:12) +
  labs(
    title = "연도별 월별 건수",
    x     = "월 (1~12)",
    y     = "건수",
    color = "연도"
  )

#3. 원인 분석
split_cause <- split(df, df$발생원인_구분)  #기=기타, 쓰=쓰레기 소각, 입=입산자의 귀책(실화), 담=담배
cause<-data.frame(원인 = names(split_cause), 발생건수 = sapply(split_cause, nrow))

rownames(cause) <- cause$원인
cause$원인 <- NULL
new.names <- c("기타", "담뱃불", "소각", "입산자실화")
rownames(cause) <- new.names
cause

cause$label <- with(cause, paste0(rownames(cause), "\n", round(cause$발생건수 / sum(cause$발생건수) * 100), "%"))
ggplot(cause, aes(x = "", y = 발생건수, fill = rownames(cause))) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar(theta = "y") +
  geom_text(aes(label = label), position = position_stack(vjust = 0.5)) + 
  labs(title = "산불 발생 원인", fill = "발생원인") +
  theme_void()