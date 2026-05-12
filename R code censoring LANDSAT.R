



### R code to investigate Landsat 8 passes for temporal heterogeneity

landsat.files<-list.files("C:/Users/David/Google Drive/capuchin phd Rebecca/landsatrdata")

NG.files<-landsat.files[grepl("NG",landsat.files)]
LB.files<-landsat.files[grepl("LB",landsat.files)]

load(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/landsatrdata/",LB.files[1]))

##the acquisition date is the first date in the file name and the file writing date is the second date in the file name

LB.landsat.metadata<-data.frame(date=rep(0,length(LB.files)),region="LB",filename=LB.files[1],stringsAsFactors=FALSE)


for (i in 1:length(LB.files)) {
  
  LB.landsat.metadata$date[i]=strsplit(LB.files[i],"_")[[1]][4]
  LB.landsat.metadata$region[i]="LB"
  LB.landsat.metadata$filename[i]=LB.files[i]
}
LB.landsat.metadata$realdate<-as.Date(LB.landsat.metadata$date,format="%Y%m%d")

load(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/landsatrdata/",LB.files[1]))

##we need to go back to metadata files to filter out cloudy images


LBlandsat <- landsat_search(min_date = "2016-01-01", max_date = "2017-12-31", path_master = 225, row_master = 76)

#NG: path =224, row=78
espa_creds("dlusseau", "Sapa25#jus_Cay")

## we are just going to grab the data from Google directly
links<-LBlandsat$download_links.google

link.metadata.LB<-links[[1]][14]
for (i in 2:length(links)) {
  
  link.metadata.LB<-c(link.metadata.LB,links[[i]][14])
  
}

LB.landsat.metadata$cloud<-0
for (i in 1:length(link.metadata.LB)) {
  teta1<-readLines((link.metadata.LB[i]))
  numbers<-regmatches(teta1[grep('CLOUD_COVER',teta1)[2]], gregexpr("[[:digit:]]+", teta1[grep('CLOUD_COVER',teta1)[2]]))
  if (length(numbers[[1]]==2)) {
    LB.landsat.metadata$cloud[match(strsplit(link.metadata.LB[i],"_")[[1]][10],LB.landsat.metadata$date)]<-as.numeric(paste0(numbers[[1]][1],".",numbers[[1]][2]))
  } else {
    LB.landsat.metadata$cloud[match(strsplit(link.metadata.LB[i],"_")[[1]][10],LB.landsat.metadata$date)]<-as.numeric(paste0(numbers[[1]][1]))
  }
  
}

LB.files.clear<-LB.files[LB.landsat.metadata$cloud<10]

###for some reason LB.files.clear[1] has really high cloud cover when the metadata suggests it does not
load(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/landsatrdata/",LB.files.clear[2]))
ndvi.stack<-ndvi
evi.stack<-evi
tct.green.stack<-tct[["greenness"]]
tct.bright.stack<-tct[["brightness"]]
tct.wet.stack<-tct[["wetness"]]

for (i in 3:length(LB.files.clear)) {
  load(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/landsatrdata/",LB.files.clear[i]))
  
  ndvi.stack<-stack(ndvi.stack,ndvi)
  evi.stack<-stack(evi.stack,evi)
  tct.green.stack<-stack(tct.green.stack,tct[["greenness"]])
  tct.bright.stack<-stack(tct.bright.stack,tct[["brightness"]])
  tct.wet.stack<-stack(tct.wet.stack,tct[["wetness"]])
}

mean.ndvi<-calc(ndvi.stack,fun=mean)
sd.ndvi<-calc(ndvi.stack,fun=sd)
cv.ndvi<-sd.ndvi/mean.ndvi


mean.evi<-calc(evi.stack,fun=mean)
sd.evi<-calc(evi.stack,fun=sd)
cv.evi<-sd.evi/mean.evi

mean.green.tct<-calc(tct.green.stack,fun=mean)
sd.green.tct<-calc(tct.green.stack,fun=sd)

mean.wet.tct<-calc(tct.wet.stack,fun=mean)
sd.wet.tct<-calc(tct.wet.stack,fun=sd)



#####repeat for hot v cold season

LB.landsat.metadata$month<-as.numeric(format(LB.landsat.metadata$realdate,"%m"))
LB.landsat.metadata$season<-"hot"
LB.landsat.metadata$season[LB.landsat.metadata$month>3 &LB.landsat.metadata$month<10]<-"cold"


LB.files.clear.hot<-LB.files[LB.landsat.metadata$cloud<10&LB.landsat.metadata$season=="hot"]  #recall the first one is not working
LB.files.clear.cold<-LB.files[LB.landsat.metadata$cloud<10&LB.landsat.metadata$season=="cold"]

####hot stack


###for some reason LB.files.clear[1] has really high cloud cover when the metadata suggests it does not
load(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/landsatrdata/",LB.files.clear.hot[2]))
ndvi.stack.hot<-ndvi
evi.stack.hot<-evi
tct.green.stack.hot<-tct[["greenness"]]
tct.bright.stack.hot<-tct[["brightness"]]
tct.wet.stack.hot<-tct[["wetness"]]

for (i in 3:length(LB.files.clear.hot)) {
  load(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/landsatrdata/",LB.files.clear[i]))
  
  ndvi.stack.hot<-stack(ndvi.stack.hot,ndvi)
  evi.stack.hot<-stack(evi.stack.hot,evi)
  tct.green.stack.hot<-stack(tct.green.stack.hot,tct[["greenness"]])
  tct.bright.stack.hot<-stack(tct.bright.stack.hot,tct[["brightness"]])
  tct.wet.stack.hot<-stack(tct.wet.stack.hot,tct[["wetness"]])
}
#######################################


####cold stack

###for some reason LB.files.clear[1] has really high cloud cover when the metadata suggests it does not
load(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/landsatrdata/",LB.files.clear.cold[1]))
ndvi.stack.cold<-ndvi
evi.stack.cold<-evi
tct.green.stack.cold<-tct[["greenness"]]
tct.bright.stack.cold<-tct[["brightness"]]
tct.wet.stack.cold<-tct[["wetness"]]

for (i in 2:length(LB.files.clear.cold)) {
  load(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/landsatrdata/",LB.files.clear[i]))
  
  ndvi.stack.cold<-stack(ndvi.stack.cold,ndvi)
  evi.stack.cold<-stack(evi.stack.cold,evi)
  tct.green.stack.cold<-stack(tct.green.stack.cold,tct[["greenness"]])
  tct.bright.stack.cold<-stack(tct.bright.stack.cold,tct[["brightness"]])
  tct.wet.stack.cold<-stack(tct.wet.stack.cold,tct[["wetness"]])
}
#######################################



mean.ndvi.hot<-calc(ndvi.stack.hot,fun=mean)
sd.ndvi.hot<-calc(ndvi.stack.hot,fun=sd)

mean.green.tct.hot<-calc(tct.green.stack.hot,fun=mean)
sd.green.tct.hot<-calc(tct.green.stack.hot,fun=sd)

mean.wet.tct.hot<-calc(tct.wet.stack.hot,fun=mean)
sd.wet.tct.hot<-calc(tct.wet.stack.hot,fun=sd)

mean.bright.tct.hot<-calc(tct.bright.stack.hot,fun=mean)
sd.bright.tct.hot<-calc(tct.bright.stack.hot,fun=sd)


mean.ndvi.cold<-calc(ndvi.stack.cold,fun=mean)
sd.ndvi.cold<-calc(ndvi.stack.cold,fun=sd)

mean.green.tct.cold<-calc(tct.green.stack.cold,fun=mean)
sd.green.tct.cold<-calc(tct.green.stack.cold,fun=sd)

mean.wet.tct.cold<-calc(tct.wet.stack.cold,fun=mean)
sd.wet.tct.cold<-calc(tct.wet.stack.cold,fun=sd)

mean.bright.tct.cold<-calc(tct.bright.stack.cold,fun=mean)
sd.bright.tct.cold<-calc(tct.bright.stack.cold,fun=sd)

par(mfrow=c(1,2))
plot(mean.ndvi.hot)
plot(mean.ndvi.cold)

windows()
par(mfrow=c(1,2))
plot(sd.ndvi.hot)
plot(sd.ndvi.cold)



par(mfrow=c(1,2))
plot(mean.green.tct.hot)
plot(mean.green.tct.cold)

windows()
par(mfrow=c(1,2))
plot(sd.green.tct.hot)
plot(sd.green.tct.cold)



par(mfrow=c(1,2))
plot(mean.bright.tct.hot)
plot(mean.bright.tct.cold)

windows()
par(mfrow=c(1,2))
plot(sd.bright.tct.hot)
plot(sd.bright.tct.cold)

objects<-ls()

save(list= ls(all.names = TRUE),file="C:/Users/David/Google Drive/capuchin phd Rebecca/species distribution/LBhabitatrasters.Rdata")                                             










image <- stack(band1, band2, band3, band4, band5, band6, band7,band8, band9, band10, band11)
plotRGB(image, r = 4, g = 3, b = 2, axes = TRUE,stretch = "lin", main = "True Color Composite") #true color

plotRGB(image, r = 5, g = 4, b = 3, axes = TRUE, stretch = "lin", main = "False Color Composite") #good for veg












