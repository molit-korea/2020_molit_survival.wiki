# 들어가며

**"Traffic & COVID-19" 우리는 안전한 이동에 대한 확신을 원한다!**

코로나바이러스(COVID-19)로 인한 국내 첫 확진자가 발생한지 어느 새 일곱 달이 지났습니다. 끝날 듯 끝나지 않는 상황에서, 최근에는 집단감염으로 인한 사례가 다수 발생하면서 수도권 방역조치가 강화되기도 하였습니다. (수도권 사회적 거리두기 2.5단계 조치, 8/30(일) 0시부터 적용) 하지만 대중교통 이용에는 특별한 제한이 없기 때문에 접촉 통제가 힘든 대중교통 내의 밀집도에 의한 집단 감염에 대한 불안은 쉽게 잠재워지지 않고 있습니다.

그렇다면 ‘COVID-19 감염을 최소한으로 하면서, 안전하게 이동하려면 어떤 방법이 필요할까? ’라는 질문이 자연스럽게 떠오르는데요, 저희는 ‘교통량이 많은 지역은 코로나 위험 순위가 높을 것이다’라는 가설을 세우고, 교통량 데이터를 기준으로 각 지역의 위험도(PageRank, EigenCentrality)를 파악해 질문에 대한 답을 찾고자 하였습니다. 뿐만 아니라, 분석을 바탕으로 인사이트를 도출하여 국민의 안전한 이동에 조금이라도 도움이 되는 것을 목표로 하였습니다.

그럼 천천히 읽어보시고, 질문과 피드백이 있다면 댓글로 달아주세요. 감사합니다!

## 목차

**0. 라이브러리 및 데이터**

**1. 데이터 전처리 및 통합 데이터 생성**

1.1 PatientInfo
1.2 DD_AREA(지역코드)
1.3 TFBY(교통 수단별 이용자 수)
1.4 DM_AVGTRFCTM_T
1.5 fin_data

**2. EDA를 통한 인사이트 도출**

2.1 PatientInfo
2.2 Case
2.3 교통자료
2.4 fin_data (통합 데이터)

**3. Centrality Measures를 이용한 데이터 분석**

3.1 데이터 전처리 및 PageRank, EigenCentrality 적용
3.2 지도 위에 페이지 랭크 표시하기

**4. 코로나 안전 경로 추천에 대한 제안**

4.1 데이터 전처리
4.2 대중교통을 통한 코로나 안전 경로 추천 제안


***


## 0. 라이브러리 및 데이터

[DS4C팀 COVID-19 데이터]

* PatientInfo.csv
* Case.csv

[교통카드 빅데이터]

* 교통수단별 이용량 (DM_TFBY_USEV_SMY.csv)
* 평균통행시간 (DM_AVGTRFCTM_T.csv)

[외부 데이터]

* subway.csv: https://data.seoul.go.kr/dataList/OA-12252/S/1/datasetView.do
* bus_05.csv: https://data.seoul.go.kr/dataList/OA-12913/S/1/datasetView.do
* population.xlsx: https://kosis.kr/statHtml/statHtml.do?orgId=101&tblId=DT_1IN1503&conn_path=I2

국가통계포털 국내통계 통계목록 > 인구 > 인구총조사 > 인구부문 > 총조사인구(2015년 이후) > 전수부문(등록센서스, 2015년 이후) > 전수기본표 > 연령 및 성별 인구 > 읍면동(2015), 시군구(2016~) 에서 2018년 행정구역별(읍면동) 1레벨, 2레벨 전체선택 후 다운로드


<pre>
<code>
options(warn=-1)
options(verbose=F)
options(echo=F)
options(printcmd=F)
</code>
</pre>

<pre>
<code>
# manuluplate
library(lubridate)
library(dplyr)
library(plotly)
library(gridExtra)
library(lattice)
library(readr)
library(readxl)
library(grid)
library(DataExplorer)

# visualizational
library(reshape2)
library(ggplot2)
library(ggthemes)
library(gghighlight)

# map
library(ggmap)
library(farver)
register_google(key='AIzaSyAXOk-YlnHE2BF4W90WlS8Nn5COIWMizac')

library(ggplot2)
library(ggraph)
library(tidygraph)
library(readr)
library('data.table')
</code>
</pre>


***

## 1. 데이터 로드 및 전처리

: 분석에 사용되는 COVID-19와 교통카드데이터의 데이터셋 중 일부를 쉽게 파악하기위해 전처리를 실시하였습니다.

### 1.1 PatientInfo, Case

* 코로나 확진자 데이터, 감염 경로 데이터


<pre>
<code>
info <- read_csv("PatientInfo_m.csv",col_types = cols())
colnames(info) <- c('patient_id','sex','age','country','SD_NM','SGG_NM','infection_case','infected_by','contact_number','symptom_onset_date','confirmed_date','released_date','deceased_date','state')
table(info$SD_NM[info$SGG_NM==""|is.na(info$SGG_NM)]) # 지역명이 "" 없는 곳 확인
info<-info[info$SGG_NM!=""&!is.na(info$SGG_NM),] # 감안하고 제외시킴
</code>
</pre>

경상남도     광주     대구     부산     인천 
       3       44       42        1        4 



<pre>
<code>
case <- read_csv("Case_m.csv", na = "-",col_types = cols())
colnames(case) <- c('case_id','SD_NM','SGG_NM','group','infection_case','confirmed','lat','lon')

#시도 지명 수정
case$SD_NM <- gsub("광주","광주광역시",case$SD_NM)
case$SD_NM <- gsub("대구","대구광역시",case$SD_NM)
case$SD_NM <- gsub("대전","대전광역시",case$SD_NM)
case$SD_NM <- gsub("서울","서울특별시",case$SD_NM)
case$SD_NM <- gsub("세종","세종특별자치시",case$SD_NM)
case$SD_NM <- gsub("울산","울산광역시",case$SD_NM)
case$SD_NM <- gsub("인천","인천광역시",case$SD_NM)
case$SD_NM <- gsub("제주도","제주특별자치도",case$SD_NM)
case$SD_NM <- gsub("부산","부산광역시",case$SD_NM)

# 시군구 지명 통일
case$SGG_NM <- gsub("가평","가평군",case$SGG_NM)
case$SGG_NM <- gsub("거제","거제시",case$SGG_NM)
case$SGG_NM <- gsub("거창","거창군",case$SGG_NM)
case$SGG_NM <- gsub("고령","고령군",case$SGG_NM)
case$SGG_NM <- gsub("고성","고성군",case$SGG_NM)
case$SGG_NM <- gsub("기타","",case$SGG_NM)

case$SGG_NM <- gsub("괴산","괴산군",case$SGG_NM)
case$SGG_NM <- gsub("^구리.*","구리시",case$SGG_NM)
case$SGG_NM <- gsub("군위","군위군",case$SGG_NM)
case$SGG_NM <- gsub("기장","기장군",case$SGG_NM)
case$SGG_NM <- gsub("남해","남해군",case$SGG_NM)
case$SGG_NM <- gsub("단양","단양군",case$SGG_NM)
case$SGG_NM <- gsub("^달성.*","달성군",case$SGG_NM)
case$SGG_NM <- gsub("동구 구","동구",case$SGG_NM)

case$SGG_NM <- gsub("무안","무안군",case$SGG_NM)
case$SGG_NM <- gsub("미추홀 구","미추홀구",case$SGG_NM)
case$SGG_NM <- gsub("봉화","봉화군",case$SGG_NM)
case$SGG_NM <- gsub("산청","산청군",case$SGG_NM)
case$SGG_NM <- gsub("상곡 동","상곡동",case$SGG_NM) 
case$SGG_NM <- gsub("서천","서천군",case$SGG_NM)

case$SGG_NM <- gsub("성주","성주군",case$SGG_NM)
case$SGG_NM <- gsub("세종","세종시",case$SGG_NM)
case$SGG_NM <- gsub("속초","속초시",case$SGG_NM)
case$SGG_NM <- gsub("^수원.*","수원시",case$SGG_NM)

case$SGG_NM <- gsub("양산","양산시",case$SGG_NM)

case$SGG_NM <- gsub("양평시","양평군",case$SGG_NM)
case$SGG_NM <- gsub("영덕","영덕군",case$SGG_NM)
case$SGG_NM <- gsub("영양","영양군",case$SGG_NM)
case$SGG_NM <- gsub("영월","영월군",case$SGG_NM)
case$SGG_NM <- gsub("예천","예천군",case$SGG_NM) 
case$SGG_NM <- gsub("옥천","옥천군",case$SGG_NM)

case$SGG_NM <- gsub("울주","울주군",case$SGG_NM)
case$SGG_NM <- gsub("의성","의성군",case$SGG_NM)
case$SGG_NM <- gsub("이천동","남구",case$SGG_NM) #대구<=남구<=이천동
case$SGG_NM <- gsub("인제","인제군",case$SGG_NM)
case$SGG_NM <- gsub("장수","장수군",case$SGG_NM)
case$SGG_NM <- gsub("제주도","제주시",case$SGG_NM)
case$SGG_NM <- gsub("증평","증평군",case$SGG_NM)
case$SGG_NM <- gsub("진천","진천군",case$SGG_NM)
case$SGG_NM <- gsub("창녕","창녕군",case$SGG_NM)

case$SGG_NM <- gsub("철원","철원군",case$SGG_NM)
case$SGG_NM <- gsub("청도","청도군",case$SGG_NM)
case$SGG_NM <- gsub("청송","청송군",case$SGG_NM)
case$SGG_NM <- gsub("칠곡","칠곡군",case$SGG_NM)
case$SGG_NM <- gsub("태안","태안군",case$SGG_NM)

case$SGG_NM <- gsub("하만","함안군",case$SGG_NM)
case$SGG_NM <- gsub("^함양.*","함양군",case$SGG_NM)
case$SGG_NM <- gsub("합천","합천군",case$SGG_NM)
case$SGG_NM <- gsub("홍성","홍성군",case$SGG_NM)
case$SGG_NM <- gsub("화순","화순군",case$SGG_NM)
case$SGG_NM <- gsub("횡성","횡성군",case$SGG_NM)
</code>
</pre>


### 1.2 DD_AREA

: 지역 코드 및 이름 관련 데이터

* 지역이름 수정
  : PatientInfo 데이터셋을 살펴본 결과 지명의 오류와 상이한 표기를 발견하여 수정하였습니다.


<pre>
<code>
area_cod <- fread("DD_AREA.dat",sep = "|",fill = T, encoding = "UTF-8")
colnames(area_cod) <- c("AREA_GB","SD_CD","SGG_CD","USE_AREA_CD","SD_NM","SGG_NM","EMD_NM")
area_cod$USE_AREA_CD <-NULL # 사용하지 않는 데이터 미리 제외
area_cod$EMD_NM <- NULL
area_cod$AREA_GB <- NULL
area_code <- area_cod[!duplicated(area_cod),] # (세종특별자치시)중복행 삭제
area_code <- area_code[area_code$SGG_NM!="",] # 지역명이 "" 없는 곳 제외
</code>
</pre>

<pre>
<code>
#지명 통일 시키기 위해 이름 차이  확인
setdiff(info$SD_NM,area_code$SD_NM)
setdiff(area_code$SD_NM,info$SD_NM)

#시도 지명 수정
info$SD_NM <- gsub("광주","광주광역시",info$SD_NM)
info$SD_NM <- gsub("대구","대구광역시",info$SD_NM)
info$SD_NM <- gsub("대전","대전광역시",info$SD_NM)
info$SD_NM <- gsub("서울","서울특별시",info$SD_NM)
info$SD_NM <- gsub("세종","세종특별자치시",info$SD_NM)
info$SD_NM <- gsub("울산","울산광역시",info$SD_NM)
info$SD_NM <- gsub("인천","인천광역시",info$SD_NM)
info$SD_NM <- gsub("제주도","제주특별자치도",info$SD_NM)
info$SD_NM <- gsub("부산","부산광역시",info$SD_NM)
</code>
</pre>


'서울''부산''대구''인천''대전''세종''울산''제주도'
'서울특별시''부산광역시''대구광역시''인천광역시''광주광역시''대전광역시''울산광역시''세종특별자치시''제주특별자치도'

<pre>
<code>
#지명 통일 시키기 위해 이름 차이  확인
sort(setdiff(info$SGG_NM,area_code$SGG_NM))[0:5]
sort(setdiff(area_code$SGG_NM,info$SGG_NM))[0:5]
</code>
</pre>

'가평''거제''거창''고령''고성'
'가평군''강원도''강진군''거제시''거창군'


<pre>
<code>
# 시군구 지명 통일
info$SGG_NM <- gsub("가평","가평군",info$SGG_NM)
info$SGG_NM <- gsub("거제","거제시",info$SGG_NM)
info$SGG_NM <- gsub("거창","거창군",info$SGG_NM)
info$SGG_NM <- gsub("고령","고령군",info$SGG_NM)
info$SGG_NM <- gsub("고성","고성군",info$SGG_NM)
info$SGG_NM <- gsub("기타","",info$SGG_NM)

info$SGG_NM <- gsub("괴산","괴산군",info$SGG_NM)
info$SGG_NM <- gsub("^구리.*","구리시",info$SGG_NM)
info$SGG_NM <- gsub("군위","군위군",info$SGG_NM)
info$SGG_NM <- gsub("기장","기장군",info$SGG_NM)
info$SGG_NM <- gsub("남해","남해군",info$SGG_NM)
info$SGG_NM <- gsub("단양","단양군",info$SGG_NM)
info$SGG_NM <- gsub("^달성.*","달성군",info$SGG_NM)
info$SGG_NM <- gsub("동구 구","동구",info$SGG_NM)

info$SGG_NM <- gsub("무안","무안군",info$SGG_NM)
info$SGG_NM <- gsub("미추홀 구","미추홀구",info$SGG_NM)
info$SGG_NM <- gsub("봉화","봉화군",info$SGG_NM)
info$SGG_NM <- gsub("산청","산청군",info$SGG_NM)
info$SGG_NM <- gsub("상곡 동","상곡동",info$SGG_NM) 
info$SGG_NM <- gsub("서천","서천군",info$SGG_NM)

info$SGG_NM <- gsub("성주","성주군",info$SGG_NM)
info$SGG_NM <- gsub("세종","세종시",info$SGG_NM)
info$SGG_NM <- gsub("속초","속초시",info$SGG_NM)
info$SGG_NM <- gsub("^수원.*","수원시",info$SGG_NM)

info$SGG_NM <- gsub("양산","양산시",info$SGG_NM)

info$SGG_NM <- gsub("양평시","양평군",info$SGG_NM)
info$SGG_NM <- gsub("영덕","영덕군",info$SGG_NM)
info$SGG_NM <- gsub("영양","영양군",info$SGG_NM)
info$SGG_NM <- gsub("영월","영월군",info$SGG_NM)
info$SGG_NM <- gsub("예천","예천군",info$SGG_NM) 
info$SGG_NM <- gsub("옥천","옥천군",info$SGG_NM)

info$SGG_NM <- gsub("울주","울주군",info$SGG_NM)
info$SGG_NM <- gsub("의성","의성군",info$SGG_NM)
info$SGG_NM <- gsub("이천동","남구",info$SGG_NM) #대구<=남구<=이천동
info$SGG_NM <- gsub("인제","인제군",info$SGG_NM)
info$SGG_NM <- gsub("장수","장수군",info$SGG_NM)
info$SGG_NM <- gsub("제주도","제주시",info$SGG_NM)
info$SGG_NM <- gsub("증평","증평군",info$SGG_NM)
info$SGG_NM <- gsub("진천","진천군",info$SGG_NM)
info$SGG_NM <- gsub("창녕","창녕군",info$SGG_NM)

info$SGG_NM <- gsub("철원","철원군",info$SGG_NM)
info$SGG_NM <- gsub("청도","청도군",info$SGG_NM)
info$SGG_NM <- gsub("청송","청송군",info$SGG_NM)
info$SGG_NM <- gsub("칠곡","칠곡군",info$SGG_NM)
info$SGG_NM <- gsub("태안","태안군",info$SGG_NM)

info$SGG_NM <- gsub("하만","함안군",info$SGG_NM)
info$SGG_NM <- gsub("^함양.*","함양군",info$SGG_NM)
info$SGG_NM <- gsub("합천","합천군",info$SGG_NM)
info$SGG_NM <- gsub("홍성","홍성군",info$SGG_NM)
info$SGG_NM <- gsub("화순","화순군",info$SGG_NM)
info$SGG_NM <- gsub("횡성","횡성군",info$SGG_NM)
</code>
</pre>



<pre>
<code>
#info : 날짜, 시도, 시군구별 확진자 수 
info <- info %>% filter(!is.na(confirmed_date)) ##
info_df <- info %>% group_by(confirmed_date,SD_NM,SGG_NM) %>% 
summarise(CONF_N=n(),.groups = 'drop') 
colnames(info_df) <- c('DATE','SD_NM','SGG_NM','CONF_N')

## info_df, area_code 완료
</code>
</pre>

### 1.3 TFBY

* 교통수단 별 대중교통 이용량 테이블
* 마찬가지로 일부 지명의 표기를 바꾸었습니다.


<pre>
<code>
TFBY <- read_csv("TFBY_m.csv",col_types = cols())
TFBY <- TFBY %>% group_by(OPRAT_DATE,SD_NM,SGG_NM,TF_CD)  %>% 
summarise(USE_COUNT=sum(USE_CNT),.groups = 'drop')
TFBY_df <- dcast(TFBY, OPRAT_DATE+SD_NM+SGG_NM~TF_CD) # B vs T
TFBY_df$T <- ifelse(is.na(TFBY_df$T),0,TFBY_df$T) # 0<-NA
colnames(TFBY_df) <- c("DATE","SD_NM","SGG_NM","BUS_CNT","SUBWAY_CNT")
head(TFBY_df)
</code>
</pre>

<pre>
<code>
Using 'USE_COUNT' as value column. Use 'value.var' to override
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105286289-51a9d100-5bf9-11eb-9b89-fd0917e9bece.png)

날짜, 시도, 시군구를 기준으로 버스와 지하철의 일일 이용량에 대한 변수 BUS_CNT, SUBWAY_CNT를 생성하였습니다.

* 지명 수정


<pre>
<code>
TFBY_df$SGG_NM <- gsub("^고양시.*","고양시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^수원시.*","수원시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^안산시.*","안산시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^안양시.*","안양시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^성남시.*","성남시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^용인.*","용인시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^포항시.*","포항시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^전주시.*","전주시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^창원시.*","창원시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^천안시.*","천안시",TFBY_df$SGG_NM)
TFBY_df$SGG_NM <- gsub("^청주시.*","청주시",TFBY_df$SGG_NM)
</code>
</pre>

<pre>
<code>
# 날짜, 시도, 시군구 별 교통 수단별(B,T) 총 이용자 수
TFBY_df <- TFBY_df %>% group_by(DATE,SD_NM,SGG_NM) %>% summarise_all(sum)

# info_df, TRBY_df 병합 : 날짜, 시도, 시군구 별 교통 수단별 총 이용자 수와 확진자 수를 알 수 있다.
df <- merge(info_df, TFBY_df, by=c("DATE","SD_NM","SGG_NM"), all=T) ## ??NA
</code>
</pre>

### 1.4 DM_AVGTRFCTM_T

: 평균 통행시간 데이터, 총 교통량 변수를 사용하기 위해 전처리하였습니다.


<pre>
<code>
AVG <- readRDS("DM_AVGTRFCTM_T.rds")
AVG_df <- AVG %>% select(OPRAT_DATE, SD_CD, SGG_CD, TRFC_CNT) 
AVG_df <- AVG_df[!(AVG_df$SD_CD == 99 & AVG_df$SGG_CD == 99999), ] ##지역코드 99 9999(누락 데이터) 삭제

# 총 교통량 
AVG_df <- AVG_df %>% group_by(OPRAT_DATE, SD_CD, SGG_CD) %>% 
summarise(TRFC_CNT=sum(TRFC_CNT), .groups = 'drop')

# area_code 와 통합 
AVG_dat <- merge(AVG_df, area_code, by=c("SD_CD", "SGG_CD"), all = TRUE)
AVG_dat <- AVG_dat[,-c(1:2)] %>% rename(DATE=OPRAT_DATE)

# 날짜, 지역별 총 교통량 
AVG_dat <- AVG_dat %>% group_by(DATE,SD_NM,SGG_NM) %>% 
summarise(TRFC_CNT=sum(TRFC_CNT), .groups = 'drop')

# 날짜 포맷 통일
df$DATE <- as.Date(df$DATE)
AVG_dat$DATE <-format(as.Date(as.character(AVG_dat$DATE), format = '%Y%m%d'), '%Y-%m-%d')
</code>
</pre>

<pre>
<code>

</code>
</pre>



<pre>
<code>

</code>
</pre>

<pre>
<code>

</code>
</pre>

### 1.5 fin_data

: COVID-19, 교통수단 별 데이터 및 지명 데이터와 통합하여 통합 데이터 fin_data를 완성하였습니다.


<pre>
<code>
fin_data <- merge(df, AVG_dat, by=c("DATE", "SD_NM", "SGG_NM"), all=TRUE)
fin_data <- fin_data[!(fin_data$SD_NM == fin_data$SGG_NM),]

fin_data$month <- month(as.Date(fin_data$DATE))
fin_data$year <- year(as.Date(fin_data$DATE))

fin_data<-fin_data[!is.na(fin_data$DATE),]

fin_data$year <- as.character(fin_data$year)
fin_data$month <- as.character(fin_data$month)

#완성된 데이터 저장
saveRDS(fin_data, "fin_data.rds", refhook = NULL)
</code>
</pre>

<pre>
<code>
fin_data<- readRDS("fin_data.rds",refhook=NULL)
fin_data[!is.na(fin_data$CONF_N)>% tail()

fin_data$date = paste(as.character(as.Date(fin_data$DATE),"%m"),as.character(as.Date(fin_data$DATE),"%d"),sep="-")
fin_data$date <- as.Date(fin_data$date,format="%m-%d") #2019,2020년 그래프를 그릴때 용이하기 위해 2020-mm-dd 형태의 date열을 형성
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105286457-a9483c80-5bf9-11eb-8a82-d02906dcfc2e.png)

일자, 시도 및 시군구를 기준으로 확진자 수, 버스 이용량, 지하철 이용량, 통행 건수에 대한 열을 포함한 데이터인 fin_data를 형성하였습니다. 이 데이터를 바탕으로 탐색적 분석을 하도록 하겠습니다.

## 2. EDA를 통한 인사이트 도출

: 코로나 현황 및 대중교통 이용량에 대한 탐색적 분석을 진행하고, 둘 사이의 관계에 대한 인사이트를 도출하였습니다.

### 2.1 PatientInfo

* 성별 코로나 확진자 수


<pre>
<code>
info <- info[!is.na(info$sex),] 
day <- seq(as.Date("2020-01-20"), as.Date("2020-06-30"), by="14 day") #날짜 인덱스

info_sex <- info %>% group_by(confirmed_date,SD_NM,SGG_NM,sex) %>% summarise(CONF_N=n(),.groups="drop") 
colnames(info_sex)<-c('DATE','SD_NM','SGG_NM','sex','CONF_N')
ggplot(info_sex, aes(x=DATE, y=CONF_N,fill=sex)) + geom_col() + facet_grid(sex~.)+
scale_x_date(breaks=day) +
theme(axis.text.x = element_text(angle=50, vjust=0.5))

</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105286530-d8f74480-5bf9-11eb-8985-e2aa95ea519d.png)

코로나 바이러스로 인한 감염이 시작됬던 초기인 3월에 확진자 수가 가장 많았습니다. 성별에 따른 양상은 비슷하나 그 중 여성이 남성보다 조금더 확진자 수가 많음을 그래프에서 볼 수 있습니다.

* 날짜에 따른 시군구 별 확진자 수 현황


<pre>
<code>
#상단 [그림1]에 대한 코드
info_sgg <- info %>% group_by(confirmed_date,SGG_NM) %>% summarise(CONF_N=n(),.groups="drop") 
colnames(info_sgg)<-c('DATE','SGG_NM','CONF_N')

sgg <- plot_ly(info_sgg, x = ~DATE, y = ~SGG_NM, text = ~CONF_N, type = 'scatter', mode = 'markers',
               marker = list(size = ~CONF_N, opacity = 0.5, color = 'red'))
sgg <- sgg %>% layout(title = '시군구 별 확진자 수 현황', xaxis = list(showgrid = FALSE), yaxis = list(showgrid = FALSE))
#sgg 
</code>
</pre>

* 날짜에 따른 나이대 별 확진자 수 현황

<pre>
<code>
#상단 [그림2]에 대한 코드
info_age <- info %>% group_by(confirmed_date,SD_NM,SGG_NM,age) %>% summarise(CONF_N=n(),.groups="drop") 
colnames(info_age)<-c('DATE','SD_NM','SGG_NM','age','CONF_N')
info_age$age <- factor(info_age$age, levels= c("0s","10s","20s","30s","40s","50s","60s","70s","80s","90s","100s"))

age <- plot_ly(info_age, x = ~age, y = ~DATE, text = ~CONF_N, type = 'scatter', mode = 'markers',
               color = ~age, marker = list(size = ~CONF_N, opacity = 0.8))
age <- age %>% layout(title = '연령대 별 감염 현황',xaxis = list(showgrid = FALSE), yaxis = list(showgrid = FALSE))
#age
</code>
</pre>

### 2.2 Case

: 감염 경로에 관한 데이터인 Case.csv의 EDA를 진행하였습니다.

<pre>
<code>
info_case <- info %>% group_by(infection_case) %>% summarise(n=n(),.groups="drop")
info_case <- info_case[order(info_case$n,decreasing=T),]

info_bigcase <- info %>%  
group_by(infection_case, confirmed_date) %>% 
filter(infection_case=='contact with patient'||
infection_case=='overseas inflow'||
infection_case=='etc'||
infection_case=='Itaewon Clubs'||
infection_case=='Richway'||
infection_case=='Guro-gu Call Center'||
infection_case=='Shincheonji Church' ||
infection_case=='Coupang Logistics Center'||
infection_case=='Yangcheon Table Tennis Club') 

info_case2 <- info_bigcase %>% group_by(confirmed_date, age, infection_case) %>% summarise(n=n(),.groups="drop") 

info_case2 %>% ggplot(aes(confirmed_date,n)) + geom_point(aes(size=n,fill=factor(age),colour=factor(age)),alpha=1/3) +
  scale_size_area() + theme_minimal() + facet_wrap(~infection_case)+ scale_x_date(breaks=day) +
theme(axis.text.x = element_text(angle=50, vjust=0.5)) + labs(x = "", y = "",title="연령별 확진자들의 감염경로가 어떨까")+
theme(plot.title = element_text(hjust=0.5))
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105286656-165bd200-5bfa-11eb-88aa-b273d37f569e.png)

확진자 수가 가장 많은 감염경로를 살펴보고 그에 따른 데이터셋을 생성하여, 언제, 어느 경로로 확진자들이 얼마나 감염되었는지를 그래프로 그려보았습니다.

연령대별 확진자들의 top6 에 대한 감염경로에 표시하였습니다. 확진자 간 접촉이 심각하여 이동에 대한 통제(사회적 거리 두기)가 이루어 질 수 밖에 없을 것 같습니다. 또한, 이슈가 되었던 '쿠팡물류센터' , '구로 콜 센터', '이태원클럽' , '신천지교회' 등 집단 감염 사례가 한 번 발발 될 때마다 큰 영향을 주는 것을 확인 할 수 있었습니다. 최근 '사랑제일교회', 부산 온천' 등 집단 감염에 대한 사례가 계속 이슈가 되는만큼 집단 감염에 대한 높은 위험을 인식할 필요가 있습니다.


<pre>
<code>
info_case_top <- info_bigcase  %>% summarise(n=n())

info_case3 <- info_case_top %>% mutate(cum=cumsum(n))
info_case3 %>% ggplot(aes(confirmed_date, cum, colour=infection_case)) + geom_line(size=1) + theme_minimal() +
theme(plot.title = element_text(hjust=0.5)) + gghighlight() +
ggtitle('어느 case가 감염이 가장 심했을까?') +
scale_x_date(breaks=day) +
theme(axis.text.x = element_text(angle=50, vjust=0.5)) +
labs(x = "", y = "누적 확진자 수")
</code>
</pre>


<pre>
<code>
`summarise()` regrouping output by 'infection_case' (override with `.groups` argument)

label_key: infection_case
</code>
</pre>


![](https://user-images.githubusercontent.com/38639197/105286813-5c189a80-5bfa-11eb-8b80-628718d14ad2.png)

확진자 간 접촉(contact with patient)에 관한 확진 사례가 전체 기간에서 상당수를 차지하였고, 해외유입, 기타, 구로구 콜센터 등이 그 뒤를 이었습니다.

* 집단 감염 사례의 시군구 별 분포

<pre>
<code>
#지도, g상위지역 + nong
map <- get_map(location='south korea', zoom=7, maptype='roadmap', color='bw')
df <- case %>% select(infection_case,confirmed,lon,lat) %>% 
  filter(infection_case=="Shincheonji Church"||infection_case=="Itaewon Clubs"||
           infection_case=="Second Mi-Ju Hospital"||infection_case=="Richway"||
           infection_case=="Guro-gu Call Center"||infection_case=="contact with patient"||
           infection_case=="etc"||infection_case=="overseas inflow")

ggmap(map)+ 
  stat_density_2d(data=df, aes(lon, lat, fill=..level.., alpha=..level..), geom='polygon', size=2, bins=30,message=F)+
  geom_point(data=df, aes(x=lon, y=lat, color=infection_case, size=confirmed))+
  gghighlight()+
  scale_fill_gradient(low='yellow', high='red')+
  labs(title="Group infection size")+
  scale_alpha(range=c(0.02, 0.2), guide=F)</code>
</pre>

<pre>
<code>
Source : https://maps.googleapis.com/maps/api/staticmap?center=south%20korea&zoom=7&size=640x640&scale=2&maptype=roadmap&language=en-EN&key=xxx-YlnHE2BF4W90WlS8Nn5COIWMizac

Source : https://maps.googleapis.com/maps/api/geocode/json?address=south+korea&key=xxx-YlnHE2BF4W90WlS8Nn5COIWMizac

label_key: infection_case

Too many data points, skip labeling
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105286893-80747700-5bfa-11eb-82ab-31b3170a6b8f.png)


group=T of top10 와 group=F of top10 에 대한 지역별 감염 분포를 지도위에 표시해 보았습니다. 대체적으로 서울과 대구, 부산 지역의 확진위험도가 높아 보입니다. '이들 간의 이동이 있었다면 그 이동이 감염 전파에 관계가 있을 것인가'가 주요한 관심사입니다.

  2.3 교통자료 시각화

  * 2019, 2020년 1~5월의 월별 대중 교통 통행건수비교

<pre>
<code>
#한글 깨짐 방지
library(extrafont)
theme_set(theme_gray(base_family='NanumGothic'))

fin_data %>% filter(as.Date("2020-06-01")>DATE)%>% 
group_by(year,month,DATE) %>% summarise(sum=sum(TRFC_CNT),.groups="drop") %>% 
ggplot(aes(x=month, y=sum, color=year))+
  geom_boxplot()+geom_point(alpha=0.2)+
facet_grid(year~.)
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105287020-bade1400-5bfa-11eb-8795-9ab196ad4e1c.png)

<pre>
<code>
data<- fin_data %>% group_by(DATE,SD_NM,SGG_NM, month, year, date) %>% 
  summarise_all(sum,na.rm=T)
data$DATE <- as.Date(data$DATE)

table = data %>% group_by(date, year) %>% summarise(TRFC=sum(TRFC_CNT),.groups="drop")
table$month <- month(table$date) 
table$day <- day(table$date) 

table <- na.omit(table)
table <- table[!table$month==6,]
g = ggplot(table, aes(x=day, y=TRFC, fill=as.factor(year), colour = as.factor(month), alpha = 0.5))+geom_bar(stat="identity")+theme_classic()+facet_wrap(~month)+ggtitle("TRFC for each month - 2019/2020")
g + scale_fill_manual(values = c("2019" = "#E0E0E0", "2020"= "#202020"))
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105287089-d9440f80-5bfa-11eb-8994-b962d44efb91.png)

: 2019년에 비해 2020년 일자별 대중교통 이용량이 절반가량 감소하였습니다. 특히, COVID-19가 급격한 확산세를 보인 2020년 3월의 이용량은 2월에 비해 크게 감소하였습니다.

* 각 년도별 월별 대중교통 통행건수 density

<pre>
<code>
p <- ggplot(data = table,
            mapping = aes(x=TRFC, fill=as.factor(month), colour = as.factor(year)))+theme_classic()+ggtitle("TRFC density for each month - 2019 / 2020")
p + geom_density(alpha = 0.2)+facet_wrap(~year)
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105287467-f8db3800-5bfa-11eb-9ead-c7a496e1c421.png)

2019년과 2020년의 대중교통 통행건수의 밀도를 비교한 결과, 2019년은 우극단에 몰려있고, 2020년은 중앙에 몰려있는것을 확인할 수 있습니다. 월별 밀도 분포는 모양은 비슷하지만 분포의 중심이 교통량이 많은 쪽에서 중앙으로 이동하였습니다. 2020년은 2019년에 비해 상대적으로 통행량이 적은 날이 대부분이었습니다.

### 2.4 fin_data 통합자료 시각화

* 시도별 일일 확진자 발생 순위


<pre>
<code>
df <- fin_data %>% filter(DATE>="2020-01-20") %>% 
select(c(DATE, SD_NM, CONF_N)) %>% group_by(DATE, SD_NM) %>% 
  summarise(n=sum(CONF_N, na.rm=T),.groups="drop") %>% arrange(desc(n)) #%>% filter(n>20)

df$rank <- rank(df$n, ties.method=c('average'))
day <- seq(as.Date("2020-01-20"), as.Date("2020-06-30"), by="14 day") #2주 단위로 label 표시
df$DATE <- as.Date(df$DATE)

ggplot(df, mapping = aes(x = DATE, y = n, fill = SD_NM)) +
  geom_bar(stat='identity', alpha=7/10, position="identity") +
  scale_x_date(breaks=day) +
  labs(x = "DATE", y = "CONF_N") +
  ggtitle("시도별 확진자 수 순위") +ylab("확진자 수 순위")+
  theme(plot.title = element_text(hjust=0.5)) + 
  theme(axis.text.x = element_text(angle=50, vjust=0.5))
</code>
</pre>


![](https://user-images.githubusercontent.com/38639197/105288070-20320500-5bfb-11eb-9309-b238919444d6.png)

: 2020년 2월 중순, 경상북도에서 가장 많은 확진자가 발생하였고 이후 서울, 경기 등에서 꾸준히 높은 순위의 확진자가 발생하였습니다.

* 2020년 1~6월 일자별 확진자 수, 교통량 그래프


<pre>
<code>
day <- fin_data %>%
  group_by(DATE) %>%
  filter(year(DATE)==2020) %>%
  summarize(bus = sum(BUS_CNT, na.rm = T),
            subway = sum(SUBWAY_CNT, na.rm = T),
            traffic = sum(TRFC_CNT, na.rm = T),
            confirmed = sum(CONF_N, na.rm = T),.groups="drop")
#summary(day) #확진자 수와 교통량 단위 확인-> 단위 조정

day <- day %>% mutate(bus= bus/150000,
                      subway = subway/150000,
                      traffic = traffic/150000)

datebreaks <- seq(as.Date("2020-01-01"), as.Date("2020-07-01"), by="14 days")
</code>
</pre>

<pre>
<code>
# 통행건수
g.traffic <- ggplot(data=day, aes(x=DATE))+
  geom_bar(aes(y=confirmed), stat="identity", size=0.5, color="white", fill="#A5DFF9")+
  scale_y_continuous(name="확진자 수 (명)", sec.axis=sec_axis(~., name="통행건수 (백만)"))+
  scale_x_date(breaks=datebreaks, date_labels = "%m/%d")+
  labs(x="날짜")+
  theme_classic()+
  geom_point(data=subset(day, day$DATE<as.Date("2020-06-01")), aes(y=traffic), stat="identity", size=1.5, color="#AAABD3")+
  geom_smooth(data=subset(day, day$DATE<as.Date("2020-06-01")), aes(x=DATE, y=traffic), se=F, color="#5C196B", size=1.5)+
  ggtitle("2020년 일자별 코로나 확진자 수와 통행건수")+
  theme(plot.title = element_text(family = "NanumGothic", hjust=0.5, size=15),
        axis.title = element_text(family = "NanumGothic", size=11))+
  annotate("text", x=as.Date("2020-01-20"), y=20, label="코로나 확진자 수", color="#6AAFE6", family = "NanumGothic", size=7)+
  annotate("text", x=as.Date("2020-06-10"), y=80, label="통행건수", color="#5C196B", family = "NanumGothic", size=7)

</code>
</pre>

<pre>
<code>
# 버스, 지하철
g.bussub <- ggplot(data=day, aes(x=DATE),)+
  geom_bar(aes(y=confirmed), stat="identity", size=0.5, color="white", fill="#A5DFF9")+
  scale_y_continuous(name="확진자 수 (명)", sec.axis=sec_axis(~., name="이용량 (백만)"))+
  scale_x_date(breaks=datebreaks, date_labels = "%m/%d")+
  labs(x="날짜")+
  theme_classic()+
  geom_point(data=subset(day, day$DATE<as.Date("2020-06-01")), aes(y=bus), stat="identity", size=1.5, color="#F1BBBA")+
  geom_point(data=subset(day, day$DATE<as.Date("2020-06-01")), aes(y=subway), stat="identity", size=1.5, color="#CFF09E")+
  geom_smooth(data=subset(day, day$DATE<as.Date("2020-06-01")), aes(x=DATE, y=bus), se=F, color="#E94E77", size=1.5)+
  geom_smooth(data=subset(day, day$DATE<as.Date("2020-06-01")), aes(x=DATE, y=subway), se=F, color="#79BD9A", size=1.5)+
  ggtitle("2020년 일자별 코로나 확진자 수와 버스, 지하철 이용량")+
  theme(plot.title = element_text(family = "NanumGothic", hjust=0.5, size=15),
        axis.title = element_text(family = "NanumGothic", size=11))+
  annotate("text", x=as.Date("2020-01-20"), y=15, label="코로나 확진자 수", color="#6AAFE6", family = "NanumGothic", size=7)+
  annotate("text", x=as.Date("2020-06-10"), y=85, label="버스", color="#E94E77", family = "NanumGothic", size=7)+
  annotate("text", x=as.Date("2020-06-10"), y=60, label="지하철", color="#79BD9A", family = "NanumGothic", size=7)

  
</code>
</pre>

<pre>
<code>
grid.arrange(g.traffic, g.bussub, nrow=2)
</code>
</pre>

<pre>
<code>
`geom_smooth()` using method = 'loess' and formula 'y ~ x'

`geom_smooth()` using method = 'loess' and formula 'y ~ x'

`geom_smooth()` using method = 'loess' and formula 'y ~ x'
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105289541-7f901500-5bfb-11eb-8f3e-95584e427261.png)

통합 데이터를 이용하여 2020년 1~6월 코로나 확진자 수와 교통량을 비교해 보았습니다. 교통량 데이터는 "2020-05-31"까지의 기간을 포함하고 있습니다. 교통량과 버스, 지하철 이용량은 비슷한 추세를 보이며, 모두 확진자 수가 크게 증가한 코로나 확산기에 이용량이 대폭 감소하였으며 이후 코로나 안정기에 접어들면서 다시 이용량이 늘어난 것을 확인할 수 있습니다. 6월에 들어 다시 확진자 수가 많이 증가하였는데, 교통량의 증가 추세가 꺾였을 것으로 예상됩니다.

* 서울, 경기, 인천 지역의 일자별 확진자 수, 교통량 그래프


<pre>
<code>
sido <- fin_data %>%
  group_by(DATE, SD_NM, SGG_NM) %>%
  summarize(confirmed = sum(CONF_N, na.rm=T),
            bus = sum(BUS_CNT, na.rm = T),
            subway = sum(SUBWAY_CNT, na.rm = T),
            traffic = sum(TRFC_CNT, na.rm = T),.groups="drop")
#summary(sido) #단위 조정 
sido <- sido %>% mutate(bus= bus/1000,
                        subway = subway/1000,
                        traffic = traffic/1000) %>%
  filter(DATE>=as.Date("2020-01-01")) %>%
  filter(!identical(SD_NM, SGG_NM))

# 확진자 수 많은 지역 선별
conf3 <- fin_data %>% 
  filter(year== "2020") %>% 
  group_by(SD_NM) %>% 
  summarise(n=sum(CONF_N, na.rm=T),.groups="drop") %>%
  arrange(desc(n)) %>% head(3) # 1~3위: 서울(1312), 경상북도(1251), 경기도(1208) 

sido <- fin_data %>%
  group_by(DATE, SD_NM, SGG_NM) %>%
  filter(year(DATE) == 2020) %>%
  summarize(traffic = sum(TRFC_CNT, na.rm = T),
            confirmed = sum(CONF_N, na.rm = T),.groups="drop")

datebreaks <- seq(as.Date("2020-01-01"), as.Date("2020-07-01"), by="14 days")

</code>
</pre>

<pre>
<code>
# 서울특별시
sido.1 <- sido %>% filter(SD_NM=="서울특별시")

sido.1 <- sido.1 %>% group_by(DATE, SD_NM) %>%
  summarise(conf = sum(confirmed, na.rm = T),
            traf = sum(traffic, na.rm = T),.groups="drop")

sido.1 <- sido.1 %>% mutate(traffic = traf/300000) #단위 조정

g.seoul <- ggplot(data=sido.1, aes(x=DATE))+
  geom_bar(aes(y=conf), stat="identity", size=0.5, color="white", fill="#FDD692")+
  scale_y_continuous(name="확진자 수 (명)", sec.axis=sec_axis(~., name="교통량 (백만)"))+
  scale_x_date(date_labels = "%m/%d")+
  labs(x="날짜")+
  theme_classic()+
  geom_point(data=subset(sido.1, sido.1$DATE<as.Date("2020-06-01")), aes(y=traffic), stat="identity", size=1.5, color="#AAABD3")+
  geom_smooth(data=subset(sido.1, sido.1$DATE<as.Date("2020-06-01")), aes(x=DATE, y=traffic), se=F, color="#5C196B", size=2)+
  annotate("text", x=as.Date("2020-04-15"), y=35, label="서울", color="#5C196B", family = "NanumGothic", size=12)

# 경상북도
sido.2 <- sido %>% filter(SD_NM=="경상북도")

sido.2 <- sido.2 %>% group_by(DATE, SD_NM) %>%
  summarise(conf = sum(confirmed, na.rm = T),
            traf = sum(traffic, na.rm = T),.groups="drop")

sido.2 <- sido.2 %>% mutate(traffic = traf/250)

g.gb <- ggplot(data=sido.2, aes(x=DATE))+
  geom_bar(aes(y=conf), stat="identity", size=0.5, color="white", fill="#FDD692")+
  scale_y_continuous(name="확진자 수 (명)", sec.axis=sec_axis(~., name="교통량 (백만)"))+
  scale_x_date(date_labels = "%m/%d")+
  labs(x="날짜")+
  theme_classic()+
  geom_point(data=subset(sido.1, sido.1$DATE<as.Date("2020-06-01")), aes(y=traffic), stat="identity", size=1.5, color="#AAABD3")+
  geom_smooth(data=subset(sido.1, sido.1$DATE<as.Date("2020-06-01")), aes(x=DATE, y=traffic), se=F, color="#5C196B", size=2)+
  annotate("text", x=as.Date("2020-04-15"), y=90, label="경상북도", color="#5C196B", family = "NanumGothic", size=12)

# 경기도
sido.3 <- sido %>% filter(SD_NM=="경기도")

sido.3 <- sido.3 %>% group_by(DATE, SD_NM) %>%
  summarise(conf = sum(confirmed, na.rm = T),
            traf = sum(traffic, na.rm = T),.groups="drop")

sido.3 <- sido.3 %>% mutate(traffic = traf/100000)

g.gg <- ggplot(data=sido.3, aes(x=DATE))+
  geom_bar(aes(y=conf), stat="identity", size=0.5, color="white", fill="#FDD692")+
  scale_y_continuous(name="확진자 수 (명)", sec.axis=sec_axis(~., name="교통량 (백만)"))+
  scale_x_date(date_labels = "%m/%d")+
  labs(x="날짜")+
  theme_classic()+
  geom_point(data=subset(sido.1, sido.1$DATE<as.Date("2020-06-01")), aes(y=traffic), stat="identity", size=1.5, color="#AAABD3")+
  geom_smooth(data=subset(sido.1, sido.1$DATE<as.Date("2020-06-01")), aes(x=DATE, y=traffic), se=F, color="#5C196B", size=2)+
  annotate("text", x=as.Date("2020-04-15"), y=30, label="경기도", color="#5C196B", family = "NanumGothic", size=12)

</code>
</pre>

<pre>
<code>
grid.arrange(g.seoul, g.gb, g.gg, nrow=3,
             top="누적 확진자 수 상위 세 지역 대상 교통량 비교")
</code>
</pre>

<pre>
<code>
`geom_smooth()` using method = 'loess' and formula 'y ~ x'

`geom_smooth()` using method = 'loess' and formula 'y ~ x'

`geom_smooth()` using method = 'loess' and formula 'y ~ x'
</code>
</pre>


![](https://user-images.githubusercontent.com/38639197/105290325-b6662b00-5bfb-11eb-9e05-5101d1f0b251.png)

통합 데이터를 이용하여 누적 확진자 수 상위 세 지역(서울, 경북, 경기)을 대상으로 코로나 확진자 수와 교통량을 비교해 보았습니다. 세 지역 모두 코로나의 최초 확산기인 3월에 교통량이 줄어들었으며, 코로나 안정기인 4월에 접어들면서 교통량이 다시 증가하기 시작한 것을 확인할 수 있다. 교통량 증감폭은 경기도, 서울, 경상북도 순으로 컸습니다.

* 인구 당 일일 통행건수 비율 비교

<pre>
<code>
#인구 데이터
library(readxl)
population <- read_excel("population.xlsx",sheet="merge")
population <- population[,c(1,2,3,4,5)]
colnames(population) <- c("SD_NM","SGG_NM","TOTAL_POP","MALE_POP","FEMALE_POP")
population<-population[!population$SD_NM=="전국",]
pop=population %>% group_by(SD_NM) %>% summarise(sum_pop=sum(TOTAL_POP),.groups="drop")

#인구 당 코로나 확진자, 대중 교통 이용량 비율 
dat=fin_data %>% filter(as.Date("2020-01-01")<DATE"2020-06-01")) 
dat$CONF_N <- ifelse(is.na(dat$CONF_N),0,dat$CONF_N)
dat<-dat%>% 
group_by(DATE,SD_NM) %>% summarise(trfc_cnt=sum(TRFC_CNT),conf_n=sum(CONF_N),.groups="drop") %>% left_join(pop) %>% 
mutate(ratio_trfc=trfc_cnt/sum_pop,ratio_conf_n=conf_n/sum_pop)
</code>
</pre>

<pre>
<code>
Joining, by = "SD_NM"
</code>
</pre>

<pre>
<code>
a=dat %>% filter(SD_NM %in% c("서울특별시","경기도","경상북도")) %>% 
ggplot(aes(x=DATE,y=ratio_conf_n*1e6,col=SD_NM))+
scale_y_continuous(name="10만명당 발병률")+
ggtitle("코로나 발병률 그래프")+
geom_point(alpha=0.5)+
geom_smooth() +facet_grid(SD_NM~.)+coord_cartesian(y=c(0,5))

b=dat %>% filter(SD_NM %in% c("서울특별시","경기도","경상북도")) %>% 
ggplot(aes(x=DATE,y=ratio_trfc*1e6,col=SD_NM))+geom_point(alpha=0.5)+
scale_y_continuous(name="10만명당 교통량")+
ggtitle("2020 교통량 그래프")+
geom_smooth() +facet_grid(SD_NM~.)

grid.arrange(a,b, nrow=2)
</code>
</pre>

<pre>
<code>
`geom_smooth()` using method = 'loess' and formula 'y ~ x'

`geom_smooth()` using method = 'loess' and formula 'y ~ x'
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105290961-dbf33480-5bfb-11eb-9900-c1b47cd883aa.png)

인구수로 나누었을때, 확진자 수는 경상북도에서 상대적으로 많았고, 교통량의 경우 서울, 경기도에서 상대적으로 많은 것을 확인할 수 있었습니다. 또한, 경기, 서울의 경우 확진자 수가 늘어날때 교통량이 줄어들었다가 확진자 수가 줄어들면서 다시 교통량이 늘어나는 것을 확인할 수 있습니다.


***

**ANALYSIS**

***


## 3. Centrality Measures를 이용한 데이터 분석

**Page Rank란?**

네트워크 분석 중 하나로 Markov Chain과 Gallager LDPC(Low Density Partity Check)에 기반을 두고 있는 순위 알고리즘입니다. 어떤 사이트가 다른 사이트에 참조되었는가를 확인하는 방식으로 원래 노드의 상대점수에 따라 가중치가 결정됩니다.

* 참고: https://lovit.github.io/machine%20learning/2018/04/16/pagerank_and_hits/

**Eigen Centrality란?**

PageRank와 매우 유사하게 Eigen Centrality는 각 노드에있는 링크 수와 해당 연결이 네트워크 전체에있는 링크 수 등을 고려하는 영향의 척도입니다.

* 참고: https://cambridge-intelligence.com/social-network-analysis/

### 3.1 데이터 전처리 및 PageRank, EigenCentrality 적용

* infector(감염을 일으키는 사람)으로부터 infectee(감염자)로의 지역적 이동에 관한 테이블을 형성합니다.



<pre>
<code>
df <- info[info$SGG_NM!="",]
df$infected_by <- as.character(df$infected_by)

knownTransmission <- subset(df, infected_by!="") 
find.infector <- data.frame(infector_id = df$patient_id,
                            infector_confirmed_date = df$confirmed_date,
                            infector_SD_NM=df$SD_NM,
                           infector_SGG_NM=df$SGG_NM)

#df: infected_by(infector의 patient_id)가 있는 데이터
a <- merge(knownTransmission, find.infector, by.x = "infected_by", by.y="infector_id")
b<-a  %>% select(SD_NM,SGG_NM,confirmed_date,infector_SD_NM,infector_SGG_NM,infector_confirmed_date)

df<-b %>% group_by(infector_SD_NM,infector_SGG_NM,SD_NM,SGG_NM) %>% summarise(n = n(),.groups="drop")
df <- df %>% filter(SGG_NM != "NA", infector_SGG_NM != "NA")
df <- df[df$SGG_NM!="",]
df %>% head()
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105292432-35f3fa00-5bfc-11eb-819e-91dac09062c5.png)


<pre>
<code>
a=df %>% group_by(infector_SGG_NM) %>% arrange(desc(n)) %>% head(15)  %>% 
ggplot(aes(x=reorder(infector_SGG_NM,n),y=n)) +
geom_col()+coord_flip()+ggtitle("infector의 시군구")

b=df %>% group_by(SGG_NM) %>% arrange(desc(n)) %>% head(15)  %>% 
ggplot(aes(x=reorder(SGG_NM,n),y=n)) +
geom_col()+coord_flip()+ggtitle("infectee의 시군구")

grid.arrange(a,b,ncol=2)
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105292919-558b2280-5bfc-11eb-8659-640d1d3822c8.png)

* page rank 및 eigen rank 테이블


<pre>
<code>
df1<-df[,c(2,4,5)]
#page_rank
page_rank <- df1 %>% as_tbl_graph() %>%
  mutate(pag=centrality_pagerank(weights=n)) %>%
  as_tibble %>% 
  arrange(desc(pag))

page_plot <-df1 %>% as_tbl_graph() %>%
  activate(nodes) %>% 
  mutate(eigen = centrality_pagerank(),
         group = group_infomap()) %>%
  ggraph(layout='nicely') +
  geom_edge_link(color='gray50', alpha=.2) +
  geom_node_point(aes(color=factor(name), size=eigen)) +
    geom_node_text(aes(label=name), size=3, repel=TRUE) +
    theme_graph() +
    theme(legend.position='none')

#eigenCentrality
eigen_rank <- df1 %>% as_tbl_graph() %>%
  mutate(eigen=centrality_eigen(weights=n)) %>%
  as_tibble %>% 
  arrange(desc(eigen)) 

eigen_plot <- df1 %>% as_tbl_graph() %>%
  activate(nodes) %>% 
  mutate(eigen = centrality_eigen(),
         group = group_infomap()) %>%
  ggraph(layout='nicely') +
  geom_edge_link(color='gray50', alpha=.2) +
  geom_node_point(aes(color=factor(name), size=eigen)) +
    geom_node_text(aes(label=name), size=3, repel=TRUE) +
    theme_graph() +
    theme(legend.position='none')
</code>
</pre>


<pre>
<code>
dat=merge(page_rank,eigen_rank,by="name") 
colnames(df1)=c('SGG_NM','name','n')
dat$pag_rank= rank(dat$pag) #page rank의 순위
dat$eigen_rank= rank(dat$eigen) #eigen centrality의 순위
df1 %>% group_by(name) %>% summarise(sum=sum(n),.groups="drop") %>% 
inner_join(dat,by="name")%>% arrange(desc(sum)) %>% head()
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105293493-7784a500-5bfc-11eb-9b73-f72a4d1b1e56.png)


page rank, eigen centrality의 경우 소수점 이하의 수이므로 직관적인 이해를 위해 이들을 차례로 나열하여 순위를 정하여 pag_rank, eigen_rank로 나타냈습니다. 많은 수의 infectee가 발생한 지역구에서 대체로 page rank, eigen centrality가 높게 나타났습니다. 성남시의 경우 infector로부터 101명의 infectee가 발생하였고, 상당히 높은 page rank와 eigen centrality를 차지하였습니다.

* infector 지역으로부터 infectee 지역으로의 이동에 대한 시각화 rank

![](https://user-images.githubusercontent.com/38639197/105294178-a569e980-5bfc-11eb-9ffa-2b74c875a00d.png)

![](https://user-images.githubusercontent.com/38639197/105294171-a438bc80-5bfc-11eb-8e58-97b051096bbf.png)

* 시도 단위의 전염성 rank 확인

<pre>
<code>
a=df[,c(3,1,5)] %>% as_tbl_graph() %>%
  activate(nodes) %>% 
  mutate(eigen = centrality_eigen(),
         group = group_infomap()) %>%
  ggraph(layout='nicely') +
  geom_edge_link(color='gray50', alpha=.2) +
  geom_node_point(aes(color=factor(name), size=eigen)) +
    geom_node_text(aes(label=name), size=3, repel=TRUE) +
    theme_graph() +
    theme(legend.position='none')+ggtitle("page rank")


b=df[,c(3,1,5)] %>% as_tbl_graph() %>%
  activate(nodes) %>% 
  mutate(eigen = centrality_pagerank(),
         group = group_infomap()) %>%
  ggraph(layout='nicely') +
  geom_edge_link(color='gray50', alpha=.2) +
  geom_node_point(aes(color=factor(name), size=eigen)) +
    geom_node_text(aes(label=name), size=3, repel=TRUE) +
    theme_graph() +
    theme(legend.position='none')+ggtitle("eigen centrality")

grid.arrange(a,b,ncol=2)

d<-df[,c(3,1,5)] %>% as_tbl_graph() %>%
  activate(nodes)%>% 
  mutate(eigen = centrality_eigen(),
         group = group_infomap())

dm <- d[1:15,]
areaName <-c('경기','충남','경남','부산','경북','울산','대구','대전','세종','서울','전남','인천','전북','제주','충북')
colnames(dm) <-areaName
rownames(dm) <-areaName

#as.matrix(dm) #이미지 저장 후 하이라이트 표시
library("IRdisplay")
display_png(file="matrix.png",width=450)
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105295199-e661fe00-5bfc-11eb-9c56-09297a07c0ef.png)

![](https://user-images.githubusercontent.com/38639197/105295222-e6fa9480-5bfc-11eb-8b14-cdf486cf5f3f.png)


같은 작업을 시, 군, 구 단위로 하여 진행하였습니다 각 노드는 시군구, 링크는 둘 사이의 전염성의 세기를 나타냅니다. 인천과 경기도, 서울과 경기도 사이의 연결성이 강한 것으로 보입니다. 또한 eigen centrality의 경우 연결된 노드 수가 더 중요하기 때문에 대전의 상대적 크기가 크게 나타나지만 page rank에서는 연결받은 노드의 상대적 가치 또한 고려되기 때문에 그리 중요하게 평가받지 못하였습니다. 실제로 행렬을 통해 확인해 보면 infectee(to)의 발생 도시를 기준으로 대전은 경기, 충남, 대전, 대구, 서울 등 총 다섯 도시에 연결되어 있는데 자기 자신인 대전을 제외하면 감염자 수가 1~4 사이의 수로 매우 적은 것을 확인할 수 있습니다.



### 3.2 지도 위에 페이지 랭크 표시하기

* 시군구의 COVID-19 감염 위험 rank


<pre>
<code>
library(ggiraphExtra)
library(tibble)
library(ggplot2)
library(stringi)
library(kormaps2014)
colnames(page_rank)<-c("SGG_NM","pag")
</code>
</pre>

<pre>
<code>
library(mapproj)
page_rank<-page_rank[page_rank$pag>0,]
area<-kormap2[,c("sigungu_cd","sigungu_nm","long","lat")]
colnames(area)<- c("SGG_CD","SGG_NM","long","lat")
data22<-merge(page_rank,area,by="SGG_NM",all="True")
data22$pag <- ifelse(is.na(data22$pag),0.00000000000000001,data22$pag)

theme_set(theme_gray(base_family="NanumGothic"))

ggplot(data22,aes(map_id=SGG_CD,fill=pag,tool_tip=SGG_NM))+
        geom_map(map=kormap2,colour="black",size=0.1)+
        expand_limits(x=data22$long,y=data22$lat)+
        scale_fill_gradientn(colours=c('white','orange','red'))+
        ggtitle("페이지 랭크 분포")+
        coord_map()
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105296643-40fb5a00-5bfd-11eb-86cf-fdacd3fd2138.png)


***

## 4. 코로나 안전 경로 추천에 대한 제안

### 4.1 데이터 전처리

* 월별 지하철 이용량에 대한 전처리


<pre>
<code>
subway <-read_csv("subway.csv",col_types = cols())
# 용산구청 인근에서는 110B국민대 버스 녹사평역 정류장과 6호선 녹사평역 정류장 탑승이 가능하다  
subway = subway[subway$사용월 == 202005, ]
subway = subway[subway$호선명 == "6호선", ]
subway = subway[subway$지하철역 == "녹사평(용산구청)", ]

subway = subway[,-52] #집계 시간열 제외
</code>
</pre>

<pre>
<code>
#4시 승차,4시 하차열을 합산하여 4시 승하차 인원열로 수정
subway$"04" = sum(subway[,4], subway[,5])
subway$"05" = sum(subway[,6], subway[,7])
subway$"06" = sum(subway[,8], subway[,9])
subway$"07" = sum(subway[,10], subway[,11])
subway$"08" = sum(subway[,12], subway[,13])
subway$"09" = sum(subway[,14], subway[,15])
subway$"10" = sum(subway[,16], subway[,17])
subway$"11" = sum(subway[,18], subway[,19])
subway$"12" = sum(subway[,20], subway[,21])
subway$"13" = sum(subway[,22], subway[,23])
subway$"14" = sum(subway[,24], subway[,25])
subway$"15" = sum(subway[,26], subway[,27])
subway$"16" = sum(subway[,28], subway[,29])
subway$"17" = sum(subway[,30], subway[,31])
subway$"18" = sum(subway[,32], subway[,33])
subway$"19" = sum(subway[,34], subway[,35])
subway$"20" = sum(subway[,36], subway[,37])
subway$"21" = sum(subway[,38], subway[,39])
subway$"22" = sum(subway[,40], subway[,41])
subway$"23" = sum(subway[,42], subway[,43])
subway$"24" = sum(subway[,44], subway[,45])
subway$"00" = sum(subway[,46], subway[,47])
subway$"01" = sum(subway[,48], subway[,49])
subway$"02" = sum(subway[,50], subway[,51])
subway$"03" = sum(subway[,52], subway[,53])
</code>
</pre>

<pre>
<code>
subway_t <- subway[,-c(3:51)]
sub <- t(subway_t)
sub <- sub[-c(1,2,3),]
sub <- as.data.frame(sub)
sub$time <- rownames(sub)
colnames(sub)<-c("pop", "time")
sub$pop <- as.numeric(as.character(sub$pop))
max_time = sub[sub$pop==max(sub$pop),]$time
</code>
</pre>

<pre>
<code>
sub1 <- sub  %>%
  mutate(max_pop = ifelse(pop==max(pop), "1", "0"))
graph1<-ggplot(sub1, aes( x = time, y = pop, fill = max_pop ) ) +
    geom_bar( stat = "identity" ) +
    scale_fill_manual( values = c("1"="#4C5083", "0"="#AFB2DA"), guide = FALSE ) + theme(axis.title=element_text(size=15), face='bold')+
ggtitle("Hourly traffic at Noksapyeong Station of Subway Line 6") + theme_classic() 
</code>
</pre>

* 월별 버스 이용량에 대한 전처리


<pre>
<code>
# 서울 버스 노선 데이터 로드 
bus <-read_csv("bus_05.csv",col_types = cols())
bus = bus[bus$역명 == "녹사평역", ]
</code>
</pre>

<pre>
<code>
bus$"00" = sum(bus[,7], bus[,8])
bus$"01" = sum(bus[,9], bus[,10])
bus$"02" = sum(bus[,11], bus[,12])
bus$"03" = sum(bus[,13], bus[,14])
bus$"04" = sum(bus[,15], bus[,16])
bus$"05" = sum(bus[,17], bus[,18])
bus$"06" = sum(bus[,19], bus[,20])
bus$"07" = sum(bus[,21], bus[,22])
bus$"08" = sum(bus[,23], bus[,24])
bus$"09" = sum(bus[,25], bus[,26])
bus$"10" = sum(bus[,27], bus[,28])
bus$"11" = sum(bus[,29], bus[,30])
bus$"12" = sum(bus[,31], bus[,32])
bus$"13" = sum(bus[,33], bus[,34])
bus$"14" = sum(bus[,35], bus[,36])
bus$"15" = sum(bus[,37], bus[,38])
bus$"16" = sum(bus[,39], bus[,40])
bus$"17" = sum(bus[,41], bus[,42])
bus$"18" = sum(bus[,43], bus[,44])
bus$"19" = sum(bus[,45], bus[,46])
bus$"20" = sum(bus[,47], bus[,48])
bus$"21" = sum(bus[,49], bus[,50])
bus$"22" = sum(bus[,51], bus[,52])
bus$"23" = sum(bus[,53], bus[,54])
</code>
</pre>

<pre>
<code>
bus <- bus[,-c(7:55)]

bus_a = bus[bus$노선번호 == "110A", ]
bus_a <- t(bus_a)
bus_a <- bus_a[-c(1:6),]
bus_a <- as.data.frame(bus_a)
bus_a$time <- rownames(bus_a)
colnames(bus_a) <- c("pop", "time")
bus_a$pop <- as.numeric(as.character(bus_a$pop))

bus_a1 <- bus_a %>%
  mutate(max_pop = ifelse(pop == max(pop), "1", "0"))
graph2<-ggplot(bus_a1, aes( x = time, y = pop, fill = max_pop ) ) +
    geom_bar( stat = "identity" ) +
    scale_fill_manual( values = c("1"="#CD5C5C", "0"="#DAAFAF"), guide = FALSE ) + theme(axis.title=element_text(size=15), face='bold') + ggtitle("Hourly traffic at Noksapyeong Station of Bus 110A") + theme_classic() 
</code>
</pre>

### 4.2 대중교통을 통한 코로나 안전 경로 추천 제안


<pre>
<code>
library(IRdisplay)
display_png(file="그림2 (2).PNG")
display_png(file="그림1 (2).png")
</code>
</pre>

![](https://user-images.githubusercontent.com/38639197/105298256-a2bbc400-5bfd-11eb-978d-e1a401e4d121.png)

![](https://user-images.githubusercontent.com/38639197/105298236-a18a9700-5bfd-11eb-977a-fcbe8d7fa606.png)


***

본 저작물의 저작권은 Apache License v2.0을 따릅니다
