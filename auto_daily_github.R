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

