library(stringr)

#données temperature ici https://crudata.uea.ac.uk/cru/data/hrg/timm/grid/CRU_TS_2_1.html
file=file("~/Bureau/cru_ts_2_10.1901-2002.tmp",open="r")
#3 1st lines are skipped
readLines(file,n=3)
resolution=readLines(file,1)

deb=str_locate_all(resolution,"=")[[1]][,1]
mid=str_locate_all(resolution,",")[[1]][,1]
end=str_locate_all(resolution,"\\]")[[1]][,1]
lonmin=as.numeric(substr(resolution,deb[1]+1,mid[1]-1))
lonmax=as.numeric(substr(resolution,mid[1]+1,end[1]-1))
nlon=as.numeric(substr(resolution,deb[3]+1,mid[4]-1))
lon=seq(lonmin,
        lonmax,
        length.out=nlon)
latmin=as.numeric(substr(resolution,deb[2]+1,mid[2]-1))
latmax=as.numeric(substr(resolution,mid[2]+1,end[2]-1))
nlat=as.numeric(substr(resolution,mid[4]+1,end[3]-1))
lat=seq(latmin,
        latmax,
        length.out=nlat)
temp=matrix(NA,length(lat),length(lon))
dimnames(temp)=list((lat),(lon))

details=readLines(file,1)
deb=str_locate_all(details,"=")[[1]][,1]
mid=str_locate_all(details,"-")[[1]][,1]
end=str_locate_all(details,"\\]")[[1]][,1]

years=seq(as.numeric(substr(details,deb[2]+1,mid[1]-1)),
          as.numeric(substr(details,mid[1]+1,end[2]-1)),
          1)
multi_val=as.numeric(substr(details,deb[3]+1,end[3]-1))
missing_val=as.numeric(substr(details,deb[4]+1,end[4]-1))

line=readLines(file,1)
while(length(line)>0){
  print(line)
  deb=str_locate_all(line,"=")[[1]][,1]
  mid=str_locate_all(line,",")[[1]][,1]
  end=nchar(line)
  j=as.numeric(substr(line,deb+1,mid-1))
  i=as.numeric(substr(line,mid+1,end))
  table=readLines(file,length(years))
  table<-str_extract_all(table, boundary("word"), simplify = TRUE)
  storage.mode(table) <- "numeric"
  table[which(table==missing_val)]<-NA
  table <- table*multi_val
  temp[i,j] <- mean(rowSums(table * (table >13)),na.rm=TRUE)
    
  line=readLines(file,1)
  
}
close(file)

save(temp,file="temp.rdata")
library(raster)
x <- raster(ncol=nlon, nrow=nlat, xmn=lonmin, xmx=lonmax, ymn=latmin, ymx=latmax)
res(x)
## [1] 55.55556 55.55556
# set the coordinate reference system (CRS) (define the projection)
projection(x) <- "+init=epsg:4326"
temp<-temp[rev(seq_len(nrow(temp))),]
x<-setValues(x,temp)
plot(x)

#now we crop to SW Europe
ymin=36.235236;xmin=-10.685727
ymax=51.685263;xmax= 8.960747
europe_cru=crop(x,extent(xmin,xmax,ymin,ymax))
plot(europe_cru)



#####now we download rn data
library(RPostgres)
library(sf)
library(dplyr)
con_sudoang = dbConnect(Postgres(),dbname="sudoang_atlas",user="hilaire",host="localhost")
rn=st_read(con_sudoang,query="select idsegment,st_transform(st_centroid(geom),4326) geom, distanceseam/(distanceseam+distancesourcem) relatived from dbeel_rivers.rn join dbeel_rivers.rna using (idsegment)")
rn=rn%>%filter(!st_is_empty(.))
rn$temp13=extract(europe_cru,rn)


#param Daverat et al.
lg=70

global_model=list(
  intercept=4.5215606,
  alpha_temp=0.0056942,
  alpha_sex=c(f=0,m=-0.1660791,u=-0.556907),
  alpha_depth=c(inf=0,sup=0.0409277),
  alpha_hty=c(f=0,m=0.050839),
  alpha_rd=-0.2641504,
  alpha_age=c(0,
        -0.1909239,
        -0.2638326,
        -0.4604791,
        -0.5524782,
        -0.590622,
        -0.6618712,
        -0.7791524,
        -0.8373239,
        -0.8313118,
        -0.8968473,
        -0.9369006,
        -1.0367159,
        -1.0981445,
        -1.1272327,
        -1.1301553,
        -1.1252112,
        -1.2355196,
        -1.2649469,
        -1.2780214,
        -1.3304789,
        -1.3547388,
        -1.445201,
        -1.3774239,
        -1.3779581,
        -1.5759406,
        -1.4389961,
        -1.6000603,
        -1.6860092,
        -1.6578861))

female_model=
  list(
    intercept=4.2299082,
    alpha_temp=0.0075774,
    alpha_sex=c(f=0,m=0,u=0),
    alpha_depth=c(inf=0,sup=0.0623457),
    alpha_hty=c(f=0,m=0.050839),
    alpha_rd=-0.2506349,
    alpha_age=c(0,
                0.0085457,
                -0.2138235,
                -0.2466496,
                -0.3139456,
                -0.3107241,
                -0.3601976,
                -0.4850743,
                -0.5257343,
                -0.5395996,
                -0.6070969,
                -0.5936834,
                -0.7401664,
                -0.7178715,
                -0.7407471,
                -0.805923,
                -0.8735977,
                -0.963033,
                -0.9821666,
                -0.9999416,
                -1.0115581,
                -1.0138082,
                -1.1791134,
                -1.1466849,
                -1.1704645,
                -1.3892404,
                -1.0317021,
                -1.2708234,
                -1.2233153,
                -1.2788197
    ))

find_age=function(l,temp,rd,sex="m",hty="f",d="sup"){
  if (any(is.na(c(l,temp,rd,sex,hty,d)))) return(NA)
  mod<-switch(sex,"f"=female_model,global_model)
  predictor=mod$intercept+
    mod$alpha_sex[sex]+
    mod$alpha_hty[hty]+
    rd*mod$alpha_rd+
    mod$alpha_depth[d]+
    mod$alpha_age+
    mod$alpha_temp*temp
  prediction=lg+exp(predictor)*seq_len(30)
  if(all(prediction<l)) return(30)
  return(min(which(prediction>l)))
}

ages <- mapply(function(te,red) c(find_age(225,te,red,"m","f","sup"),
                         find_age(375,te,red,"m","f","sup"),
                         find_age(525,te,red,"f","f","sup"),
                         find_age(675,te,red,"f","f","sup"),
                         find_age(825,te,red,"f","f","sup")),
               rn$temp13,rn$relatived)
rn= rn %>% bind_cols(as.data.frame(t(ages))) %>%
  rename("age150300"=V1,
         "age300450"=V2,
         "age450600"=V3,
         "age600750"=V4,
         "age750"=V5)

r2=dbGetQuery(con_sudoang,"select idsegment,seaidsegment,nyellow,
pyellow150300,
pyellow300450,
pyellow450600,
pyellow600750,
pyellow750,
psilver150300,
psilver300450,
psilver450600,
psilver600750,
psilver750 from dbeel_rivers.rn join dbeel_rivers.rne using(idsegment)")

rn =rn %>%
  left_join(r2)%>%
  mutate(age_moyen=(pyellow150300*psilver150300*age150300+pyellow300450*psilver300450*age300450+
                      pyellow450600*psilver450600*age450600+pyellow600750*psilver600750*age600750+
                      pyellow750*psilver750*age750)/
           (pyellow150300*psilver150300+pyellow300450*psilver300450+
              pyellow450600*psilver450600+pyellow600750*psilver600750+
              pyellow750*psilver750))
ggplot(rn)+geom_sf(aes(col=age_moyen),cex=.5,pch=".")+scale_colour_viridis_c()

