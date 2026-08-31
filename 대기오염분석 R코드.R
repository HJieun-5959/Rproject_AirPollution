# 1
setwd('C:/Rworks')
files<-c('ds.2015.csv','ds.2016.csv','ds.2017.csv','ds.2018.csv','ds.2019.csv')
ds<-NULL
for(f in files){
  tmp<-read.csv(f,header=T)
  ds<-rbind(ds,tmp)
  print(f)
}

# 2
str(ds)
head(ds)   # 관측 장소
unique(ds$loc)   #측정 기간

#열별 결측값 확인
for (i in 3:8){
  cat(names(ds)[i],sum(is.na(ds[,i]))/nrow(ds),'\n')
}
ds <- ds[,-8]   # PM25 열 제거
ds <- ds[complete.cases(ds),]   # 결측값 포함 행 제거

# 3
mdate <- as.character(ds$mdate)
head(mdate)
ds$year <- as.numeric(substr(mdate,1,4))
ds$month <- as.numeric(substr(mdate,5,6))
ds$hour <- as.numeric(substr(mdate,9,10))
ds$locname <- NA
ds$locname[ds$loc==111123]<-'서울'
ds$locname[ds$loc==336111]<-'목포'
ds$locname[ds$loc==632132]<-'강릉'

head(ds)

# 4
boxplot(PM10~locname,data=ds,main='미세먼지 농도 분포')
boxplot(PM10~locname,data=ds,main='미세먼지 농도 분포',ylim=c(1,100))

# 5
library(ggplot2)

tmp.year <- aggregate(ds[,7],by=list(year=ds$year,loc=ds$locname),FUN='mean')
tmp.year$loc=as.factor(tmp.year$loc)
head(tmp.year)

ggplot(tmp.year,aes(x=year,y=x,color=loc,group=loc))+geom_line()+
  geom_point(size=6,shape=19,alpha=0.5)+
  ggtitle('연도별 PM10 농도 변화')+
  ylab('농도')

# 6
tmp.month<-aggregate(ds[,7],by=list(month=ds$month,loc=ds$locname),FUN='mean')
tmp.month$loc=as.factor(tmp.month$loc)
head(tmp.month)

ggplot(tmp.month,aes(x=month,y=x,color=loc,group=loc))+
  geom_line()+
  geom_point(size=3,shape=19,alpha=0.5)+
  ggtitle('연도별 PM10 농도 변화')+
  ylab('농도')

# 7
tmp.hour<-aggregate(ds[,7],by=list(hour=ds$hour,loc=ds$locname),FUN='mean')
tmp.hour$loc=as.factor(tmp.hour$loc)
head(tmp.hour)

ggplot(tmp.hour,aes(x=hour,y=x,color=loc,group=loc))+
  geom_line()+
  geom_point(size=3,shape=19,alpha=0.5)+
  ggtitle('연도별 PM10 농도 변화')+
  ylab('농도')

# 8
set.seed(1234)
plot(ds[sample(nrow(ds),5000),3:7],lower.panel=NULL)
cor(ds[,3:7])

# 9
tmp.yml<-aggregate(ds[,7],by=list(year=ds$year,month=ds$month,loc=ds$locname),FUN='mean')

# 가장 미세먼지가 많았던 달
idx<-which(tmp.yml$x==max(tmp.yml$x))
tmp.yml[idx,]

# 가장 미세먼지가 적었던 달
idx<-which(tmp.yml$x==min(tmp.yml$x))
tmp.yml[idx,]

# 도시별 미세먼지 농도 차이

# 도시별 평균 PM10 농도 계산
tmp.city <- aggregate(ds$PM10,
                      by = list(City = ds$locname),
                      FUN = mean)

tmp.city

# 대기오염 정도 비교
ggplot(tmp.city, aes(x = City, y = x, fill = City)) +
  geom_col() +
  labs(title = "도시별 평균 PM10 농도",
       x = "도시",
       y = "평균 PM10")

# 도시별 PM10 평균
tmp.city <- aggregate(ds$PM10,
                      by=list(city=ds$locname),
                      FUN=mean)

library(ggplot2)

ggplot(tmp.city,
       aes(x=reorder(city,x), y=x, fill=city))+
  geom_col(width=0.6)+
  geom_text(aes(label=round(x,1)), vjust=-0.5)+
  labs(title="도시별 평균 PM10 농도",
       x="도시",
       y="평균 PM10")+
  theme_minimal()+
  theme(legend.position="none")

# 계절별 PM10 평균 비교
ds$season <- NA
ds$season[ds$month %in% c(3,4,5)] <- "봄"
ds$season[ds$month %in% c(6,7,8)] <- "여름"
ds$season[ds$month %in% c(9,10,11)] <- "가을"
ds$season[ds$month %in% c(12,1,2)] <- "겨울"

tmp.season <- aggregate(ds$PM10,
                        by=list(season=ds$season,
                                city=ds$locname),
                        FUN=mean)

ggplot(tmp.season,
       aes(x=season,y=x,
           fill=city))+
  geom_col(position="dodge")+
  labs(title="계절별 도시 평균 PM10",
       x="계절",
       y="평균 PM10")

# PM10 농도별 히트맵
tmp.heat <- aggregate(ds$PM10,
                      by=list(month=ds$month,
                              city=ds$locname),
                      FUN=mean)

ggplot(tmp.heat,
       aes(x=month,
           y=city,
           fill=x))+
  geom_tile(color="white")+
  scale_fill_gradient(low="lightyellow",
                      high="red")+
  labs(title="월별 도시 평균 PM10",
       x="월",
       y="도시",
       fill="PM10")









