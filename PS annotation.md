## 내용 
ls /mnt/data/stcok = mnt 파일 안에 있는 data 파일 안에 있는 stock 안에 있는 내용들을 리스트로 보여줘

## 코드 
 find /mnt/data/stock/2026-07-28 -maxdepth 1 -type f -name "*.html" | wc -l
 
find	= 파일 찾기
/mnt/data/stock/2026-07-28	= 검색할 폴더
-maxdepth 1	= 해당 폴더 바로 안쪽만 검색
-type f	= 일반 파일만 검색
-name "*.html"	= HTML 파일만 검색
wc -l	= 검색된 파일 개수 세기
