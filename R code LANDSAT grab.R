################################################################################
#############################################################################
#### clean function loop to retrieve data from Landsat crop it to the study areas and calculate
###vegetation indices and finally save all of that as Rdata files



#let's try to get Landsat data for the sites
#devtools::install_github("atlanhq/rLandsat")
library(rLandsat)

#install.packages("landsat")
library(landsat)

library(raster)
library(tidyverse)
library(sf)
library(rpart)
library(rpart.plot)
library(rasterVis)
library(mapedit)
library(mapview)
library(caret)
library(forcats)

library(metR)
library(RStoolbox)

################################################################################
NGfixes<-read.csv("C:/Users/David/Google Drive/capuchin phd Rebecca/behaviour chapter/NGsp.csv",header=T)
NGsp<-st_as_sf(NGfixes, coords = c("lon", "lat"))
st_crs(NGsp)<-"+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"


LBfixes<-read.csv("C:/Users/David/Google Drive/capuchin phd Rebecca/behaviour chapter/LBsp.csv",header=T)
LBsp<-st_as_sf(LBfixes, coords = c("lon", "lat"))
LBsp<-LBsp[,-1]
st_crs(LBsp)<-"+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"



################################################################################
################################################################################
################################################################################
################################################################################
################################################################################

###LB first
################################################################################

LBlandsat <- landsat_search(min_date = "2016-01-01", max_date = "2017-12-31", path_master = 225, row_master = 76)

#NG: path =224, row=75
espa_creds("dlusseau", "Sapa25#jus_Cay")

## we are just going to grab the data from Google directly
links<-LBlandsat$download_links.google

###careful this is going to be large
################################################################################

for (i in 1:length(links)) {
  dir.create(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/species distribution/landsat/LB/",LBlandsat$product_id[i]))
  
  for (j in 1:length(links[[i]])) {
    httr::GET(links[[i]][j],httr::write_disk(path=paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/species distribution/landsat/LB/",LBlandsat$product_id[i],"/",basename(links[[i]][j]))))
  }
  
  bands<-list.files(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/species distribution/landsat/LB/",LBlandsat$product_id[i]),full.names=TRUE)
  band1 <- raster(bands[grepl("B1.TIF",bands)])
  band2 <- raster(bands[grepl("B2.TIF",bands)])
  band3 <- raster(bands[grepl("B3.TIF",bands)])
  band4 <- raster(bands[grepl("B4.TIF",bands)])
  band5 <- raster(bands[grepl("B5.TIF",bands)])
  band6 <- raster(bands[grepl("B6.TIF",bands)])
  band7 <- raster(bands[grepl("B7.TIF",bands)])
  band8 <- raster(bands[grepl("B8.TIF",bands)])
  band9 <- raster(bands[grepl("B9.TIF",bands)])
  band10 <- raster(bands[grepl("B10.TIF",bands)])
  band11 <- raster(bands[grepl("B11.TIF",bands)])
  
  
  pointstri<-st_transform(LBsp,crs=crs(band1))
  
  
  #buffering a bit around the point by 1km
  LBmask<-extent(pointstri)
  LBmask[1]<-LBmask[1]-500
  LBmask[2]<-LBmask[2]+500
  LBmask[3]<-LBmask[3]-500
  LBmask[4]<-LBmask[4]+500
  
  band1<-crop(band1,LBmask)
  band2<-crop(band2,LBmask)
  band3<-crop(band3,LBmask)
  band4<-crop(band4,LBmask)
  band5<-crop(band5,LBmask)
  band6<-crop(band6,LBmask)
  band7<-crop(band7,LBmask)
  band8<-crop(band8,LBmask)
  band9<-crop(band9,LBmask)
  band10<-crop(band10,LBmask)
  band11<-crop(band11,LBmask)
  
  #extent(band8)<-alignExtent(extent(band8),band1)
  band8<-resample(band8,band1)
  
  image <- stack(band1, band2, band3, band4, band5, band6, band7,band8, band9, band10, band11)
  
  ndvi <- (image[[5]] - image[[4]])/(image[[5]] + image[[4]])
  evi<-2.5*((image[[5]] - image[[4]])/(image[[5]] + 6*image[[4]]  -7.5*image[[2]]+1 ) )
  tct<- tasseledCap(image[[c(2,3,4,5,6,7	)]],"Landsat8OLI")
  save(band1,band2,band3,band4,band5,band6,band7,band8,band9,band10,band11,ndvi,evi,tct,file=paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/species distribution/landsat/LB/",LBlandsat$product_id[i],"/",LBlandsat$product_id[i],"LBcensoredindices.Rdata"))
  
}


################################################################################
################################################################################
################################################################################
################################################################################
################################################################################

###NG first
################################################################################

NGlandsat <- landsat_search(min_date = "2017-05-01", max_date = "2020-04-01", path_master = 224, row_master = 75)

#NG: path =224, row=75
espa_creds("dlusseau", "Sapa25#jus_Cay")

## we are just going to grab the data from Google directly
links<-NGlandsat$download_links.google

###careful this is going to be large
################################################################################

for (i in 1:length(links)) {
  dir.create(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/species distribution/landsat/NG/",NGlandsat$product_id[i]))
  
  for (j in 1:length(links[[i]])) {
    httr::GET(links[[i]][j],httr::write_disk(path=paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/species distribution/landsat/NG/",NGlandsat$product_id[i],"/",basename(links[[i]][j]))))
  }
  
  bands<-list.files(paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/species distribution/landsat/NG/",NGlandsat$product_id[i]),full.names=TRUE)
  band1 <- raster(bands[grepl("B1.TIF",bands)])
  band2 <- raster(bands[grepl("B2.TIF",bands)])
  band3 <- raster(bands[grepl("B3.TIF",bands)])
  band4 <- raster(bands[grepl("B4.TIF",bands)])
  band5 <- raster(bands[grepl("B5.TIF",bands)])
  band6 <- raster(bands[grepl("B6.TIF",bands)])
  band7 <- raster(bands[grepl("B7.TIF",bands)])
  band8 <- raster(bands[grepl("B8.TIF",bands)])
  band9 <- raster(bands[grepl("B9.TIF",bands)])
  band10 <- raster(bands[grepl("B10.TIF",bands)])
  band11 <- raster(bands[grepl("B11.TIF",bands)])
  
  
  
  pointstri<-st_transform(NGsp,crs=crs(band1))
  
  
  #buffering a bit around the point by 1km
  NGmask<-extent(pointstri)
  NGmask[1]<-NGmask[1]-500
  NGmask[2]<-NGmask[2]+500
  NGmask[3]<-NGmask[3]-500
  NGmask[4]<-NGmask[4]+500
  
  band1<-crop(band1,NGmask)
  band2<-crop(band2,NGmask)
  band3<-crop(band3,NGmask)
  band4<-crop(band4,NGmask)
  band5<-crop(band5,NGmask)
  band6<-crop(band6,NGmask)
  band7<-crop(band7,NGmask)
  band8<-crop(band8,NGmask)
  band9<-crop(band9,NGmask)
  band10<-crop(band10,NGmask)
  band11<-crop(band11,NGmask)
  
  #extent(band8)<-alignExtent(extent(band8),band1)
  band8<-resample(band8,band1)
  
  image <- stack(band1, band2, band3, band4, band5, band6, band7,band8, band9, band10, band11)
  
  ndvi <- (image[[5]] - image[[4]])/(image[[5]] + image[[4]])
  evi<-2.5*((image[[5]] - image[[4]])/(image[[5]] + 6*image[[4]]  -7.5*image[[2]]+1 ) )
  tct<- tasseledCap(image[[c(2,3,4,5,6,7	)]],"Landsat8OLI")
  save(band1,band2,band3,band4,band5,band6,band7,band8,band9,band10,band11,ndvi,evi,tct,file=paste0("C:/Users/David/Google Drive/capuchin phd Rebecca/species distribution/landsat/NG/",NGlandsat$product_id[i],"/",NGlandsat$product_id[i],"NGcensoredindices.Rdata"))
  
}






# tutorial https://urbanspatial.github.io/classifying_satellite_imagery_in_R/
