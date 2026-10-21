# ==========================================
# 자동차 업종 일일 분석 보고서 생성
# ==========================================

# 1. 필요한 패키지 설치 및 불러오기
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2", repos = "https://cloud.r-project.org")
}

library(ggplot2)

# 한글 글꼴 설치 (GitHub Actions는 Ubuntu 환경)
system(
  "sudo apt-get update -qq && sudo apt-get install -y fonts-nanum",
  ignore.stdout = TRUE,
  ignore.stderr = TRUE
)

# 한글 글꼴 캐시 갱신
system("fc-cache -f", ignore.stdout = TRUE, ignore.stderr = TRUE)

# 그래프 기본 글꼴 설정
theme_set(
  theme_minimal(
    base_size = 12,
    base_family = "NanumGothic"
  )
)

# 2. 데이터 파일 경로
price_file <- "auto_prices.csv"
indicator_file <- "auto_indicators.csv"

# 3. 보고서 그림 저장 폴더 만들기
dir.create("reports", showWarnings = FALSE)

# 4. CSV 파일 존재 여부 확인
if (!file.exists(price_file)) {
  stop("auto_prices.csv 파일을 찾을 수 없습니다.")
}

if (!file.exists(indicator_file)) {
  stop("auto_indicators.csv 파일을 찾을 수 없습니다.")
}

# 5. CSV 파일 읽기
prices <- read.csv(
  price_file,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

indicators <- read.csv(
  indicator_file,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# 6. 숫자 데이터 정리 함수
to_number <- function(x) {
  x <- gsub(",", "", as.character(x), fixed = TRUE)
  x <- gsub("%", "", x, fixed = TRUE)
  x <- trimws(x)
  x[x %in% c("", "-", "--", "NA", "N/A")] <- NA
  suppressWarnings(as.numeric(x))
}

# 7. 날짜와 종가 데이터 정리
prices$날짜 <- as.character(prices$날짜)
prices$날짜 <- as.Date(prices$날짜)

prices$종가_숫자 <- to_number(prices$종가)

# 종목명이 없거나 비어 있으면 종목코드로 대체
if (!"종목명" %in% names(prices)) {
  prices$종목명 <- prices$종목코드
}

# 8. 최근 날짜의 주가 데이터로 그래프 만들기
valid_prices <- prices[
  !is.na(prices$날짜) & !is.na(prices$종가_숫자),
]

if (nrow(valid_prices) > 0) {

  # 최근 거래일 기준 상위 5개 종목 선택
  latest_date <- max(valid_prices$날짜)

  latest_rows <- valid_prices[
    valid_prices$날짜 == latest_date,
  ]

  latest_rows <- latest_rows[
    order(latest_rows$거래량, decreasing = TRUE),
  ]

  selected_codes <- head(latest_rows$종목코드, 5)

  chart_prices <- valid_prices[
    valid_prices$종목코드 %in% selected_codes,
  ]

  p1 <- ggplot(
    chart_prices,
    aes(
      x = 날짜,
      y = 종가_숫자,
      color = 종목명,
      group = 종목코드
    )
  ) +
    geom_line(linewidth = 0.8) +
    labs(
      title = "자동차 업종 주요 종목 주가 추이",
      subtitle = paste("최근 데이터:", latest_date),
      x = "날짜",
      y = "종가 (원)",
      color = "종목"
    ) +
    theme_minimal(base_size = 12)

  ggsave(
    "reports/price_trend.png",
    plot = p1,
    width = 10,
    height = 6,
    dpi = 150
  )
}


# 8-1. 종목별 주가 수익률 비교 그래프

# 날짜와 종목코드별로 정렬
return_data <- valid_prices[
  order(valid_prices$종목코드, valid_prices$날짜),
]

# 종목별 첫 거래일 종가를 기준으로 수익률 계산
return_data$기준종가 <- ave(
  return_data$종가_숫자,
  return_data$종목코드,
  FUN = function(x) x[1]
)

return_data$수익률 <- (
  return_data$종가_숫자 / return_data$기준종가 - 1
) * 100

# 첫 종가가 0보다 큰 데이터만 사용
return_data <- return_data[
  !is.na(return_data$기준종가) &
    return_data$기준종가 > 0 &
    is.finite(return_data$수익률),
]

if (nrow(return_data) > 0) {

  p_return <- ggplot(
    return_data,
    aes(
      x = 날짜,
      y = 수익률,
      color = 종목명,
      group = 종목코드
    )
  ) +
    geom_line(linewidth = 0.9) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "gray50"
    ) +
    labs(
      title = "자동차 업종 종목별 주가 수익률 비교",
      subtitle = "각 종목의 첫 거래일 종가를 기준으로 계산",
      x = "날짜",
      y = "수익률 (%)",
      color = "종목"
    ) +
    theme_minimal(
      base_size = 12,
      base_family = "NanumGothic"
    )

  ggsave(
    "reports/return_comparison.png",
    plot = p_return,
    width = 10,
    height = 6,
    dpi = 150
  )

  cat("수익률 비교 그래프 생성 완료\n")
}

# 8-2. 자동차 업종 전체 종목 이동평균선 분석

# 최근 3개월의 날짜 범위
latest_date <- max(valid_prices$날짜, na.rm = TRUE)
start_date <- latest_date - 92

# 종목별로 날짜순 정렬
ma_data <- valid_prices[
  order(valid_prices$종목코드, valid_prices$날짜),
]

# 종목별 이동평균선 계산
ma_data$MA5 <- ave(
  ma_data$종가_숫자,
  ma_data$종목코드,
  FUN = function(x) {
    as.numeric(stats::filter(
      x,
      rep(1 / 5, 5),
      sides = 1
    ))
  }
)

ma_data$MA20 <- ave(
  ma_data$종가_숫자,
  ma_data$종목코드,
  FUN = function(x) {
    as.numeric(stats::filter(
      x,
      rep(1 / 20, 20),
      sides = 1
    ))
  }
)

ma_data$MA60 <- ave(
  ma_data$종가_숫자,
  ma_data$종목코드,
  FUN = function(x) {
    as.numeric(stats::filter(
      x,
      rep(1 / 60, 60),
      sides = 1
    ))
  }
)

# 최근 3개월 그래프에 사용할 데이터
ma_recent <- ma_data[
  ma_data$날짜 >= start_date &
    ma_data$날짜 <= latest_date,
]

# 종목별 그래프 생성
stock_codes <- unique(ma_recent$종목코드)

for (code in stock_codes) {

  stock_data <- ma_recent[
    ma_recent$종목코드 == code,
  ]

  if (nrow(stock_data) == 0) next

  stock_name <- stock_data$종목명[1]

  p_ma <- ggplot(stock_data, aes(x = 날짜)) +
    geom_line(
      aes(y = 종가_숫자, color = "종가"),
      linewidth = 0.7
    ) +
    geom_line(
      aes(y = MA5, color = "5일선"),
      linewidth = 0.7
    ) +
    geom_line(
      aes(y = MA20, color = "20일선"),
      linewidth = 0.8
    ) +
    geom_line(
      aes(y = MA60, color = "60일선"),
      linewidth = 0.8
    ) +
    labs(
      title = paste(stock_name, "이동평균선 분석"),
      subtitle = paste(
        format(start_date),
        "~",
        format(latest_date)
      ),
      x = "날짜",
      y = "주가 (원)",
      color = "선 종류"
    ) +
    theme_minimal(
      base_size = 12,
      base_family = "NanumGothic"
    )

  ggsave(
    filename = paste0(
      "reports/ma_",
      code,
      ".png"
    ),
    plot = p_ma,
    width = 10,
    height = 6,
    dpi = 150
  )
}

cat("이동평균선 그래프 생성 완료\n")
cat("분석 종목 수:", length(stock_codes), "\n")

# 9. PER 및 PBR 데이터 정리
if ("PER" %in% names(indicators)) {
  indicators$PER_숫자 <- to_number(indicators$PER)
}

if ("PBR" %in% names(indicators)) {
  indicators$PBR_숫자 <- to_number(indicators$PBR)
}

if (!"종목명" %in% names(indicators)) {
  indicators$종목명 <- indicators$종목코드
}

# 10. PER 그래프 만들기
if ("PER_숫자" %in% names(indicators)) {

  per_data <- indicators[
    !is.na(indicators$PER_숫자) &
      is.finite(indicators$PER_숫자) &
      indicators$PER_숫자 > 0,
  ]

  if (nrow(per_data) > 0) {

    # 종목별 가장 최근 수집 자료만 사용
    if ("수집일" %in% names(per_data)) {
      per_data <- per_data[
        order(per_data$수집일, decreasing = TRUE),
      ]
      per_data <- per_data[
        !duplicated(per_data$종목코드),
      ]
    }

    p2 <- ggplot(
      per_data,
      aes(
        x = reorder(종목명, PER_숫자),
        y = PER_숫자
      )
    ) +
      geom_col() +
      coord_flip() +
      labs(
        title = "자동차 업종 종목별 PER",
        x = "종목",
        y = "PER (배)"
      ) +
      theme_minimal(base_size = 12)

    ggsave(
      "reports/per_comparison.png",
      plot = p2,
      width = 9,
      height = 6,
      dpi = 150
    )
  }
}

# 11. PBR 그래프 만들기
if ("PBR_숫자" %in% names(indicators)) {

  pbr_data <- indicators[
    !is.na(indicators$PBR_숫자) &
      is.finite(indicators$PBR_숫자) &
      indicators$PBR_숫자 > 0,
  ]

  if (nrow(pbr_data) > 0) {

    if ("수집일" %in% names(pbr_data)) {
      pbr_data <- pbr_data[
        order(pbr_data$수집일, decreasing = TRUE),
      ]
      pbr_data <- pbr_data[
        !duplicated(pbr_data$종목코드),
      ]
    }

    p3 <- ggplot(
      pbr_data,
      aes(
        x = reorder(종목명, PBR_숫자),
        y = PBR_숫자
      )
    ) +
      geom_col() +
      coord_flip() +
      labs(
        title = "자동차 업종 종목별 PBR",
        x = "종목",
        y = "PBR (배)"
      ) +
      theme_minimal(base_size = 12)

    ggsave(
      "reports/pbr_comparison.png",
      plot = p3,
      width = 9,
      height = 6,
      dpi = 150
    )
  }
}

# 12. Markdown 보고서 작성
report_lines <- c(
  "# 자동차 업종 일일 분석 보고서",
  "",
  paste0("보고서 생성일: ", Sys.Date()),
  "",
  "## 데이터 현황",
  "",
  paste0("- 주가 데이터 행 수: ", nrow(prices)),
  paste0("- 투자지표 데이터 행 수: ", nrow(indicators)),
  ""
)

if (nrow(valid_prices) > 0) {
  report_lines <- c(
    report_lines,
    paste0("- 주가 데이터 최근 날짜: ", max(valid_prices$날짜)),
    ""
  )
}

if (file.exists("reports/price_trend.png")) {
  report_lines <- c(
    report_lines,
    "## 주요 종목 주가 추이",
    "",
    "![주가 추이](reports/price_trend.png)",
    ""
  )
}

if (file.exists("reports/return_comparison.png")) {
  report_lines <- c(
    report_lines,
    "## 종목별 주가 수익률 비교",
    "",
    "각 종목의 첫 거래일 종가를 기준으로 계산한 누적 수익률이야.",
    "",
    "![수익률 비교](reports/return_comparison.png)",
    ""
  )
}

# 이동평균선 그래프를 보고서에 추가
report_lines <- c(
  report_lines,
  "## 종목별 이동평균선 분석",
  "",
  "최근 3개월의 종가와 5일·20일·60일 이동평균선이야.",
  ""
)

for (code in stock_codes) {

  stock_name <- ma_data$종목명[
    match(code, ma_data$종목코드)
  ]

  image_file <- paste0("reports/ma_", code, ".png")

  if (file.exists(image_file)) {
    report_lines <- c(
      report_lines,
      paste0("### ", stock_name),
      "",
      paste0(
        "![",
        stock_name,
        " 이동평균선](reports/ma_",
        code,
        ".png)"
      ),
      ""
    )
  }
}

if (file.exists("reports/per_comparison.png")) {
  report_lines <- c(
    report_lines,
    "## 종목별 PER 비교",
    "",
    "![PER 비교](reports/per_comparison.png)",
    ""
  )
}

if (file.exists("reports/pbr_comparison.png")) {
  report_lines <- c(
    report_lines,
    "## 종목별 PBR 비교",
    "",
    "![PBR 비교](reports/pbr_comparison.png)",
    ""
  )
}

report_lines <- c(
  report_lines,
  "## 참고 사항",
  "",
  "- 이 보고서는 수집된 데이터를 시각화한 참고 자료야.",
  "- PER과 PBR은 업종, 실적, 성장성 등을 함께 고려해서 해석해야 해.",
  "- 투자 판단 전에는 데이터의 기준일과 정확성을 확인해야 해.",
  ""
)

writeLines(
  report_lines,
  "report.md",
  useBytes = TRUE
)

cat("보고서 생성 완료\n")
cat("Markdown 파일: report.md\n")
cat("그림 저장 폴더: reports/\n")
