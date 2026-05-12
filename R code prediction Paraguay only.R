setwd("/Volumes/Online Course/forestrasters/")

setwd("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/")

library(raster)

forest2000<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/forest2000_paraguay.tif")
forest2019<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/forest2019_paraguay.tif")
Sc.loss<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/SC_loss_paraguay.tif")
Sc.gain<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/SC_gain_paraguay.tif")
gain_2060<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/gain_2060.paraguay.tif")
forest2000_2060<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/forest2000_2060.paraguay.tif")
loss_2060<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/loss_2060.paraguay.tif")


library(sf)
Sc.PA<-read.csv("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/SC_presenceabsence.csv",head=TRUE)
Sc.PA<-Sc.PA[,-4]
Sc.PA$lat[which(Sc.PA$lat>-40)]<-(-55.66667)
names(Sc.PA)[1:2]<-c("lat","lon")

Sc.forest2019.2k<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/forest2019_paraguay.tif")

Sc.PA.sf<-st_as_sf(Sc.PA, coords = c("lon", "lat"), crs = crs(Sc.forest2019.2k))

Sc.PA.poly.sf<-st_buffer(Sc.PA.sf,dist=.009525,endCapStyle="SQUARE")

Sc.presence<-Sc.PA.poly.sf[Sc.PA.poly.sf$presence==1,]
Sc.absence<-Sc.PA.poly.sf[Sc.PA.poly.sf$presence==0,]


forest2000.present<-extract(forest2000_2060,Sc.presence)
forest2019_2060<-mask(forest2000_2060,gain_2060,maskvalue=1,updatevalue=100)

bad <- reclassify(loss_2060, rbind(c(0, 0, 0), c(1, 19, 1)))

library(rnaturalearth)

paraguay<-ne_countries(scale="large",country="paraguay")
paraguay.sf<-st_as_sfc(paraguay)

bad <- reclassify(loss_2060, rbind(c(0, 0, 0), c(1, 19, 1)))

forest2019_2060<-mask(forest2019_2060,bad,maskvalue=1,updatevalue=0)
forest2019.present<-extract( Sc.forest2019.2k,Sc.presence)
forest2019.meancover<-unlist(lapply(forest2019.present,function(x) mean(x,na.rm=TRUE)))
present2019<-unlist(forest2019.present)
present2019<-present2019[-which(is.na(present2019)==TRUE)]
hist(present2019)
forest2000.present<-extract(forest2000_2060,Sc.presence)
present2000<-unlist(forest2000.present)
present2000<-present2000[-which(is.na(present2000)==TRUE)]
hist(present2000)

forest2019.absent<-extract(Sc.forest2019.2k,Sc.absence)
forest2019.meancover.absent<-unlist(lapply(forest2019.absent,function(x) mean(x,na.rm=TRUE)))

forest2001<-mask(forest2000,loss_2060,maskvalue=1,updatevalue=0)

absent2019<-unlist(forest2019.absent)
absent2019<-absent2019[-which(is.na(absent2019)==TRUE)]
hist(absent2019)

absent2000<-unlist(forest2000.absent)
absent2000<-absent2000[-which(is.na(absent2019)==TRUE)]
hist(absent2000)

cover.PA<-data.frame(presence=c(rep(1,length(forest2019.meancover)),rep(0,length(forest2019.meancover.absent))),cover=c(forest2019.meancover,forest2019.meancover.absent))
cover.glm<-glm(presence~cover,data=cover.PA,binomial)

library(effects)
plot(allEffects(cover.glm),type="response")

cover.PA.30<-data.frame(presence=c(rep(1,length(present2019)),rep(0,length(absent2019))),cover=c(present2019,absent2019))

cover.glm.30<-glm(presence~cover,data=cover.PA.30,binomial)

plot(allEffects(cover.glm.30),type="response")

Sc.pres.pt<-Sc.PA.sf[Sc.PA.sf$presence==1,]
Sc.abs.pt<-Sc.PA.sf[Sc.PA.sf$presence==0,]

forest2019.absent.sp<-extract(Sc.forest2019.2k,Sc.abs.pt,cellnumbers=TRUE)

hist(forest2019.absent.sp[,2])

forest2019.present.sp<-extract(Sc.forest2019.2k,Sc.pres.pt,cellnumbers=TRUE)
hist(forest2019.present.sp[,2])

forest2019.cover<-forest2019.present.sp[,2][duplicated(forest2019.present.sp[,1])==FALSE]
forest2019.cover.absent<-forest2019.absent.sp[,2][duplicated(forest2019.absent.sp[,1])==FALSE]


cover.PA<-data.frame(presence=c(rep(1,length(forest2019.cover)),rep(0,length(forest2019.cover.absent))),cover=c(forest2019.cover,forest2019.cover.absent))

cover.glm<-glm(presence~cover,data=cover.PA,binomial)
library(effects)

plot(allEffects(cover.glm),type="response")

predict(cover.glm,data.frame(cover=c(33,40,47,56,70)),type="response")

names(forest2019.absent)<-seq(1,length(forest2019.absent),1)
absent2019<-data.frame(ID = rep(names(forest2019.absent), sapply(forest2019.absent, length)), Obs = unlist(forest2019.absent))

absent2019$presence<-0
names(forest2019.present)<-seq(length(forest2019.absent)+1,length(forest2019.absent)+length(forest2019.present),1)

present2019<-data.frame(ID = rep(names(forest2019.present), sapply(forest2019.present, length)), Obs = unlist(forest2019.present))
present2019$presence<-1
cover.PA.mem<-rbind(present2019,absent2019)
library(lme4)
cover.mem.2k<-glmer(presence~Obs+(1|ID),data=cover.PA.mem,binomial)
plot(allEffects(cover.mem.2k),type="response")

library(raster)

forest2000<-raster("/Volumes/Online Course/forestrasters/forest2000_paraguay.tif")

forest2000.50 <- reclassify(forest2000, rbind(c(0, 33, 0), c(33, 100, 1)))
forest2000.60 <- reclassify(forest2000, rbind(c(0, 40, 0), c(40, 100, 1)))
forest2000.70 <- reclassify(forest2000, rbind(c(0, 47, 0), c(47, 100, 1)))
forest2000.80 <- reclassify(forest2000, rbind(c(0, 56, 0), c(56, 100, 1)))
forest2000.90 <- reclassify(forest2000, rbind(c(0, 70, 0), c(70, 100, 1)))

cellStats(forest2000.50,sum)*4
cellStats(forest2000.60,sum)*4
cellStats(forest2000.70,sum)*4
cellStats(forest2000.80,sum)*4
cellStats(forest2000.90,sum)*4

install.packages("landscapemetrics")
library("landscapemetrics")

patch2000.90<-calculate_lsm(forest2000.90,level = c("landscape"))

habitats<-c(33,40,47,56,70)

fragmentation<-data.frame(year=rep(seq(0,19,1),each=5),habitat=rep(c(33,40,47,56,70),20),np=NA,mean_area=NA,sd_area=NA,cohesion=NA,contag=NA,contig_mean=NA,NN_mean=NA,NN_sd=NA)
for (i in 1:5) {
  fragmentation$np[fragmentation$year==0&fragmentation$habitat==habitats[i]]<-lsm_l_np(reclassify(forest2000, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
  fragmentation$mean_area[fragmentation$year==0&fragmentation$habitat==habitats[i]]<-lsm_l_area_mn(reclassify(forest2000, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
  fragmentation$sd_area[fragmentation$year==0&fragmentation$habitat==habitats[i]]<-lsm_l_area_sd(reclassify(forest2000, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
  fragmentation$cohesion[fragmentation$year==0&fragmentation$habitat==habitats[i]]<-lsm_l_cohesion(reclassify(forest2000, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
  fragmentation$contag[fragmentation$year==0&fragmentation$habitat==habitats[i]]<-lsm_l_contag(reclassify(forest2000, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
  fragmentation$contig_mean[fragmentation$year==0&fragmentation$habitat==habitats[i]]<-lsm_l_contig_mn(reclassify(forest2000, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
  fragmentation$NN_mean[fragmentation$year==0&fragmentation$habitat==habitats[i]]<-lsm_l_enn_mn(reclassify(forest2000, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
  fragmentation$NN_sd[fragmentation$year==0&fragmentation$habitat==habitats[i]]<-lsm_l_enn_sd(reclassify(forest2000, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
  
}

Sc.loss<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/SC_loss_paraguay.tif")
Sc.forest2000<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/Sc.forest2000.paraguay.tif")
Sc.gain<-raster("C:/Users/David/OneDrive - Danmarks Tekniske Universitet/Rebecca Smith thesis/habitatloss/SC_gain_paraguay.tif")

for (j in 1:19) {
  
  Sc.forest.temp<-mask(Sc.forest2000,Sc.gain,maskvalue=1,updatevalue=100)
  if (j<19) {
    bad <- reclassify(Sc.loss, rbind(c(0, 0, 0), c(1, j, 1),c(j+1,19,0)))
    Sc.foresttemp<-mask(Sc.forest2000,bad,maskvalue=1,updatevalue=0)
    Sc.foresttemp.2k<-aggregate(Sc.foresttemp,fact=67)
    for (i in 1:5) {
      fragmentation$np[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_np(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$mean_area[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_area_mn(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$sd_area[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_area_sd(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$cohesion[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_cohesion(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$contag[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_contag(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$contig_mean[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_contig_mn(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$NN_mean[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_enn_mn(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$NN_sd[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_enn_sd(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
    }
    
  } else {
    bad <- reclassify(Sc.loss, rbind(c(0, 18, 0), c(19, 19, 1)))
    Sc.foresttemp<-mask(Sc.forest2000,bad,maskvalue=1,updatevalue=0)
    Sc.foresttemp.2k<-aggregate(Sc.foresttemp,fact=67)
    for (i in 1:5) {
      fragmentation$np[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_np(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$mean_area[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_area_mn(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$sd_area[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_area_sd(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$cohesion[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_cohesion(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$contag[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_contag(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$contig_mean[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_contig_mn(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$NN_mean[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_enn_mn(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
      fragmentation$NN_sd[fragmentation$year==j&fragmentation$habitat==habitats[i]]<-lsm_l_enn_sd(reclassify(Sc.foresttemp.2k, rbind(c(0, habitats[i], 0), c(habitats[i], 100, 1))))$value
    }
    
    
  }
  
  print(j)
  flush.console()
  
}


library(ggplot2)
ggplot(fragmentation, aes(x=year+2000,y=np,group=habitat,colour=factor(habitat)))+
  geom_line()



