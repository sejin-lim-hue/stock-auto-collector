library(httr)
library(jsonlite)

# 저장 폴더와 파일
data_dir <- "." # "." = 현재 작업 폴더
stock_file <- file.path(data_dir, "auto_stocks.csv")
price_file <- file.path(data_dir, "auto_prices.csv")
log_file <- file.path(data_dir, "auto_log.txt")

dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

# 로그 기록 함수
write_log <- function(message) {
  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    message, "\n",
    file = log_file,
    append = TRUE
  )
}

# 종목 목록 확인
if (!file.exists(stock_file)) {
  stop("auto_stocks.csv 파일이 없습니다.")
}

stocks <- read.csv(
  stock_file,
  fileEncoding = "UTF-8",
  colClasses = "character"
)

if (!all(c("종목코드", "종목명") %in% names(stocks))) {
  stop("종목 목록에 종목코드 또는 종목명 열이 없습니다.")
}

# ========================================
# 주가 수집하기
# =========================================
# 기존 주가 데이터 불러오기
if (file.exists(price_file)) {
  old_data <- read.csv(
    price_file,
    fileEncoding = "UTF-8",
    colClasses = "character"
  )
} else {
  old_data <- data.frame()
}

new_list <- list()

# 종목별 일별 주가 수집
for (i in seq_len(nrow(stocks))) {
  
  code <- stocks$종목코드[i]
  name <- stocks$종목명[i]
  
  tryCatch({
    
    url <- paste0(
      "https://api.stock.naver.com/chart/domestic/item/",
      code,
      "?periodType=dayCandle"
    )
    
    res <- GET(
      url,
      user_agent("Mozilla/5.0"),
      timeout(30)
    )
    
    stop_for_status(res)
    
    txt <- content(res, as = "text", encoding = "UTF-8")
    obj <- fromJSON(txt, simplifyDataFrame = TRUE)
    
    prices <- obj$priceInfos
    
    if (is.null(prices) || nrow(prices) == 0) {
      stop("가격 데이터가 없습니다.")
    }
    
    # API 날짜 형식 YYYYMMDD를 YYYY-MM-DD로 변환
    dates <- as.character(prices$localDate)
    dates <- paste0(
      substr(dates, 1, 4), "-",
      substr(dates, 5, 6), "-",
      substr(dates, 7, 8)
    )
    
    dat <- data.frame(
      날짜 = dates,
      종목코드 = code,
      종목명 = name,
      시가 = prices$openPrice,
      고가 = prices$highPrice,
      저가 = prices$lowPrice,
      종가 = prices$closePrice,
      거래량 = prices$accumulatedTradingVolume,
      stringsAsFactors = FALSE
    )
    
    new_list[[length(new_list) + 1]] <- dat
    
    write_log(paste("성공:", code, name, nrow(dat), "행"))
    cat("수집 성공:", code, name, nrow(dat), "행\n")
    
  }, error = function(e) {
    write_log(paste("실패:", code, name, conditionMessage(e)))
    cat("수집 실패:", code, name, conditionMessage(e), "\n")
  })
  
  # 서버에 너무 빠르게 요청하지 않도록 잠시 대기
  Sys.sleep(0.5)
}

# 신규 데이터를 기존 데이터와 결합
if (length(new_list) > 0) {
  
  new_data <- do.call(rbind, new_list)
  
  all_data <- rbind(old_data, new_data)
  
  # 종목코드와 날짜 조합으로 중복 제거
  all_data <- all_data[
    !duplicated(all_data[c("종목코드", "날짜")], fromLast = TRUE),
  ]
  
  # 날짜순 정렬
  all_data <- all_data[
    order(all_data$종목코드, all_data$날짜),
  ]
  
  write.csv(
    all_data,
    price_file,
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  write_log(paste("저장 완료:", nrow(all_data), "행"))
  cat("\n저장 완료:", price_file, "\n")
  cat("전체 데이터 행 수:", nrow(all_data), "\n")
  
} else {
  write_log("이번 실행에서 수집된 데이터가 없습니다.")
  cat("\n새로 수집된 데이터가 없습니다. 로그 파일을 확인하세요.\n")
}

# ==========================================
# 투자지표 수집하기
# ==========================================

indicator_file <- file.path(data_dir, "auto_indicators.csv")

indicator_codes <- c(
  "marketValue", "foreignRate",
  "highPriceOf52Weeks", "lowPriceOf52Weeks",
  "per", "eps", "cnsPer", "cnsEps",
  "pbr", "bps", "dividendYieldRatio",
  "dividend", "accumulatedTradingValue"
)

indicator_names <- c(
  "시가총액", "외국인보유관련비율",
  "52주최고가", "52주최저가",
  "PER", "EPS", "추정PER", "추정EPS",
  "PBR", "BPS", "배당수익률",
  "주당배당금", "거래대금"
)

# 1. 기존 투자지표 파일 불러오기
if (file.exists(indicator_file)) {
  old_indicators <- read.csv(
    indicator_file,
    fileEncoding = "UTF-8",
    colClasses = "character",
    check.names = FALSE,
    na.strings = c("NA", "")
  )
} else {
  old_indicators <- data.frame()
}

# 2. 오늘 수집한 투자지표를 담을 목록
indicator_results <- list()

for (i in seq_len(nrow(stocks))) {

  code <- stocks$종목코드[i]
  name <- stocks$종목명[i]

  result <- tryCatch({

    url <- paste0(
      "https://m.stock.naver.com/api/stock/",
      code, "/integration"
    )

    response <- GET(
      url,
      user_agent("Mozilla/5.0"),
      timeout(30)
    )

    stop_for_status(response)

    body <- content(
      response,
      as = "text",
      encoding = "UTF-8"
    )

    api_data <- fromJSON(body, flatten = TRUE)

    if (is.null(api_data$totalInfos)) {
      stop("투자지표 항목이 응답에 없어.")
    }

    info <- api_data$totalInfos
    values <- setNames(
      as.character(info$value),
      info$code
    )

    row <- data.frame(
      수집일 = format(Sys.Date(), "%Y-%m-%d"),
      종목코드 = code,
      종목명 = name,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )

    for (j in seq_along(indicator_codes)) {
      key <- indicator_codes[j]

      if (key %in% names(values)) {
        row[[indicator_names[j]]] <- unname(values[key])
      } else {
        row[[indicator_names[j]]] <- NA_character_
      }
    }

    cat("투자지표 수집 성공:", code, name, "\n")
    row

  }, error = function(e) {

    cat(
      "투자지표 수집 실패:",
      code, name, "-",
      conditionMessage(e), "\n"
    )

    NULL
  })

  if (!is.null(result)) {
    indicator_results[[length(indicator_results) + 1L]] <- result
  }

  Sys.sleep(0.3)
}

# 3. 신규 데이터와 기존 데이터 합치기
if (length(indicator_results) > 0) {

  new_indicators <- do.call(rbind, indicator_results)

  # 기존 파일이 없으면 빈 데이터로 시작
  all_cols <- union(
    names(old_indicators),
    names(new_indicators)
  )

  # 두 데이터의 열 구성을 동일하게 맞추기
  for (col in setdiff(all_cols, names(old_indicators))) {
    old_indicators[[col]] <- NA_character_
  }

  for (col in setdiff(all_cols, names(new_indicators))) {
    new_indicators[[col]] <- NA_character_
  }

  old_indicators <- old_indicators[, all_cols, drop = FALSE]
  new_indicators <- new_indicators[, all_cols, drop = FALSE]

  # 모든 열을 문자형으로 통일
  old_indicators[] <- lapply(
    old_indicators, as.character
  )

  new_indicators[] <- lapply(
    new_indicators, as.character
  )

  all_indicators <- rbind(
    old_indicators,
    new_indicators
  )

  # 수집일과 종목코드가 같으면 마지막 기록만 유지
  all_indicators <- all_indicators[
    !duplicated(
      all_indicators[c("수집일", "종목코드")],
      fromLast = TRUE
    ),
    ,
    drop = FALSE
  ]

  # 날짜와 종목코드 순으로 정렬
  all_indicators <- all_indicators[
    order(
      all_indicators$수집일,
      all_indicators$종목코드
    ),
    ,
    drop = FALSE
  ]

  # 누적된 전체 데이터 저장
  write.csv(
    all_indicators,
    indicator_file,
    row.names = FALSE,
    fileEncoding = "UTF-8",
    na = ""
  )

  cat(
    "\n투자지표 누적 저장 완료:",
    indicator_file, "\n"
  )

  cat(
    "전체 누적 행 수:",
    nrow(all_indicators), "\n"
  )

  cat(
    "누적 수집일 수:",
    length(unique(all_indicators$수집일)), "\n"
  )

} else {
  stop(
    "이번 실행에서 투자지표를 하나도 수집하지 못했어. ",
    "기존 누적 파일은 변경하지 않았어."
  )
}
