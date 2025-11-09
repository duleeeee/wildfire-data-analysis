# 1) 필요한 패키지 로드
library(dplyr)
library(ggplot2)

# 2) CSV 파일 읽기 (인코딩은 실제 파일 인코딩에 맞게 조정)
df <- read.csv("산불발생통계.csv", fileEncoding = "euc-kr", stringsAsFactors = FALSE)

# 3) 년도별·시도별 피해 면적 합계 계산
df_summary <- df %>%
  group_by(발생장소_시도, 발생일시_년) %>%
  summarise(피해면적_합계 = sum(피해면적_합계, na.rm = TRUE)) %>%
  ungroup()

# 4) “시도별 전체 피해 면적” 계산 후, ntile()로 상위/하위 50% 그룹 나누기
region_totals <- df_summary %>%
  group_by(발생장소_시도) %>%
  summarise(total_피해 = sum(피해면적_합계, na.rm = TRUE)) %>%
  # ntile(..., 2)를 사용해 총 피해 면적을 기준으로 하위 50%(1), 상위 50%(2)로 그룹화
  mutate(group = ntile(total_피해, 2))

# 5) 각 그룹별 지역 목록 추출
top50_regions    <- region_totals %>% filter(group == 2) %>% pull(발생장소_시도)
bottom50_regions <- region_totals %>% filter(group == 1) %>% pull(발생장소_시도)

# 6) df_summary에서 상위/하위 그룹 데이터만 필터링
df_top50    <- df_summary %>% filter(발생장소_시도 %in% top50_regions)
df_bottom50 <- df_summary %>% filter(발생장소_시도 %in% bottom50_regions)

# 7) (1) 상위 50% 지역 막대그래프 그리기
ggplot(df_top50, aes(
  x = 발생장소_시도,
  y = 피해면적_합계,
  fill = factor(발생일시_년)
)) +
  geom_bar(
    stat     = "identity",
    position = position_dodge(width = 0.8),
    width    = 0.7
  ) +
  labs(
    x    = "지역",
    y    = "피해 면적 (합계)",
    fill = "년도"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# 8) (2) 하위 50% 지역 막대그래프 그리기
ggplot(df_bottom50, aes(
  x = 발생장소_시도,
  y = 피해면적_합계,
  fill = factor(발생일시_년)
)) +
  geom_bar(
    stat     = "identity",
    position = position_dodge(width = 0.8),
    width    = 0.7
  ) +
  labs(
    x    = "지역",
    y    = "피해 면적 (합계)",
    fill = "년도"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )