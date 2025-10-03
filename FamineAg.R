#This file brings in the ag and crop modeling data for the famine model
LIB='/cluster/tufts/hpc/tools/R/4.0.0'
.libPaths(c("",LIB))
require(raster)

#Open the file with the calorie conversions
require(readxl)
calconvert <- read_excel("/cluster/tufts/coughlanlab/ecough02/Famine/CropCalConverstions.xlsx")
head(calconvert)
names(calconvert)<-c("Crop","Cals","Source","Crop2","codename","Shortname")
require(dplyr)
calonly<-calconvert%>%
  select(Shortname,Cals)
calonly
calonly<-tibble(calonly)

#Open the file with the calorie conversions for these hist data
require(readxl)
histcalconvert <- read_excel("/cluster/tufts/coughlanlab/ecough02/Famine/ActualsCropCalConverstions.xlsx")
head(histcalconvert)
names(histcalconvert)
require(dplyr)
histcalonly<-histcalconvert%>%
  select(Shortname,Calconvert)
histcalonly








#################################################
#Open a crop file at country level
cropfile<-read.csv("/cluster/tufts/coughlanlab/ecough02/Famine/AgFilesNational/ban_ENSEMBLE_rcp4p5_2020sHr_ctr.csv")
cropfile<-as.data.frame(cropfile)

#Use file with Hr: High inputs, rainfed, no 0 means has CO2 fertilization
# Select EXC =5 and AEZ = 35 for total areas
# Use LC=1 for cropland
cropfilter<-cropfile %>%
  filter(EXC==5) %>%
  filter(AEZ==35)%>%
  filter(LC==11)

#Make a left join with the calories for each crop
cropyields<-cropfilter%>%
  select(ADM0,CRP,P_VS...mS) #select country name, crop name, and total production
head(cropyields)
names(cropyields)<-c("ISO","Shortname","Production")
calsproduced<-left_join(cropyields,calonly,by="Shortname")
#Yield is in kg dry weight per hectare
#Calories are per 100 grams
#So the conversion is to multiply them together then *10
calsproduced$totalcal<-calsproduced$Production*calsproduced$Cals*10
head(calsproduced)

#Map that for fun - calories produced from Bananas
library(rworldmap)
bananamap <- joinCountryData2Map(calsproduced, joinCode = "ISO3",
                                    nameJoinColumn = "ISO")
#Now map it
mapCountryData(bananamap, nameColumnToPlot="totalcal", catMethod = "pretty",
               missingCountryCol = gray(.8),mapTitle="Banana calories produced")


#So that was an example, here is how to do it for all the files at once
head(calonly) #use this for the names
head(cropfile) #This is banana (the first one), so add others after

########### Yield Gap #################
#Calculate the yield gap - percent of attainable production
names(worldadmindataframe)[1]<-"ISO"
head(worldadmindataframe)

#This code will download names and shapefiles of all of the admin1 regions
#using ISO codes
#So that we can extract population or other variables by the shapefiles

#This is the new package to get geodata from
require(geodata)
#test<-gadm(country=c("AFG","USA"),level=1, path=tempdir())
#$test$NAME_1
#test$COUNTRY
#So if we give it a list of countries, it will extract all admin1 like this
#And each instance is a shapefile
#plot(test[1])

#Let's open the population data as a raster file
popraster<-raster("/cluster/tufts/coughlanlab/ecough02/Famine/Population/SSP2_1km/ssp2_total_2020.nc4")
#raster::plot(popraster)

#Is there a fast way to extract the sum per district?
#This is a superfast extractor using spatial data
require(exactextractr)
require(sf)
#Note that we have to use st_as_sf to turn our shapefile into the right format
#Washington DC
#exact_extract(popraster, st_as_sf(test[43]), 'sum')
#California
#exact_extract(popraster, st_as_sf(test[39]), 'sum')
#Checks out for a few US states - matches stats published online

#Let's use country codes from our Ag data
allcountrycodes<-country_calsproduced_rcp4_2020$ISO
allcountrycodes

#Now get the shapefiles for all countries
worldadminshapes<-gadm(country=allcountrycodes[2:length(allcountrycodes)],level=0, 
                       path="/cluster/tufts/coughlanlab/ecough02/Famine/Geodata")
worldadminshapes[1]
plot(worldadminshapes[1])
# plot(worldadminshapes[which(worldadminshapes$NAME_1=="Massachusetts")])
# worldadminshapes$COUNTRY
length(worldadminshapes)

#And apply the population extract to each item in that list
worldadmindataframe<-as.data.frame(worldadminshapes)
head(worldadmindataframe)
#Use sapply - extract population per country
worldadmindataframe$pop<-
  sapply(c(1:length(worldadminshapes)),FUN=function(x){
    exact_extract(popraster,st_as_sf(worldadminshapes[x]),'sum')})
head(worldadmindataframe)


#Yield gap
#I'd like to use the same methods to take an aggregate yield gap
#and make a summary by country, so then I can multiply by the potential yields
require(raster)
worldyieldgap<-raster("/cluster/tufts/coughlanlab/ecough02/Famine/gap_2010_H_cl.tif")
plot(worldyieldgap)
cellStats(worldyieldgap,max)
cellStats(worldyieldgap,unique)
#So these 7 levels correspond to ranges in the file here:
#https://openknowledge.fao.org/server/api/core/bitstreams/6b7b9b4a-dbac-4af4-a2cb-26aff33a30e5/content
#Figure 9-4
gaplevels<-c(5.1,17.5,32.5,47.5,62.5,77.5,90)
#Replace the original index with the gaplevels which are percents
for (i in c(1:7)){
  worldyieldgap[worldyieldgap==i]<-gaplevels[i]
}

#Use sapply - extract yieldgap per country
worldadmindataframe$yieldgap<-
  sapply(c(1:length(worldadminshapes)),FUN=function(x){
    exact_extract(worldyieldgap,st_as_sf(worldadminshapes[x]),'mean')})
head(worldadmindataframe)
hist(worldadmindataframe$yieldgap)


############Convert Cals################
#Make a function for this
openconvertcals<-function(filetype){
  #Open the first file
  firstname<-calonly$Shortname[1]
  cropfile<-read.csv(paste("/cluster/tufts/coughlanlab/ecough02/Famine/AgFilesNational/",firstname,filetype,sep=""))
  
  #Then open all the rest and append them
  for (i in calonly$Shortname[2:length(calonly$Shortname)]) { #start after ban
    cropfile<-rbind(cropfile,
                    read.csv(paste("/cluster/tufts/coughlanlab/ecough02/Famine/AgFilesNational/",i,filetype,sep="")))
  }
  
  #Use file with Hr: High inputs, rainfed, no 0 means has CO2 fertilization
  # Select EXC =5 and AEZ = 35 for total areas
  # Use LC=1 for cropland
  cropfilter<-cropfile %>%
    filter(EXC==5) %>%
    filter(AEZ==35)%>%
    filter(LC==1) #cropland
  
  #Make a left join with the calories for each crop
  cropyields<-cropfilter%>%
    select(ADM0,CRP,P_VS...mS) #select country name, crop name, and total production
  #head(cropyields)
  names(cropyields)<-c("ISO","Shortname","Production")
  
  #Now factor in the yield gap
  cropyieldsgap<-left_join(cropyields,worldadmindataframe,by="ISO")
  #head(cropyieldsgap)
  cropyieldsgap$AdjProduction<-cropyieldsgap$Production*
    as.numeric(cropyieldsgap$yieldgap)/100 #mutiply by yield gap divide 100 bc percent
  calsproduced<-left_join(cropyieldsgap,calonly,by="Shortname")
  #head(calsproduced)
  
  #Production is in 1000 tons dry matter, so that is 1,000,000kg
  #Calories are per 100 grams, which is 0.1 kg
  #So the conversion is to multiply them together then *10,000,000
  #Check this makes sense against published stats
  calsproduced$totalcal<-calsproduced$AdjProduction*calsproduced$Cals*10000000
  return(calsproduced)
}

#Apply the function using rcp4p5 and 2020
calsproduced_rcp4_2020<-openconvertcals("_ENSEMBLE_rcp4p5_2020sHr_ctr.csv")
calsproduced_rcp4_2050<-openconvertcals("_ENSEMBLE_rcp4p5_2050sHr_ctr.csv")
calsproduced_rcp4_2080<-openconvertcals("_ENSEMBLE_rcp4p5_2080sHr_ctr.csv")
calsproduced_rcp8_2020<-openconvertcals("_ENSEMBLE_rcp4p5_2020sHr_ctr.csv")
calsproduced_rcp8_2050<-openconvertcals("_ENSEMBLE_rcp4p5_2050sHr_ctr.csv")
calsproduced_rcp8_2080<-openconvertcals("_ENSEMBLE_rcp4p5_2080sHr_ctr.csv")

#filetype<-"_ENSEMBLE_rcp4p5_2020sHr_ctr.csv"

#Now, sum this by country - total calories by country
head(calsproduced_rcp4_2020)
dim(calsproduced_rcp4_2020)
country_calsproduced_rcp4_2020<-calsproduced_rcp4_2020%>%
  group_by(ISO)%>%
  summarize(totalcal=sum(totalcal))
head(country_calsproduced_rcp4_2020)

#Take a look at one country
calsproduced_rcp4_2020 %>%
  filter(ISO=="ZMB")
calsproduced_rcp4_2020 %>%
  filter(ISO=="USA")
calsproduced_rcp4_2020 %>%
  filter(ISO=="CAN")
worldadmindataframe%>%
  filter(ISO=="CAN")

#Map this one - total calories produced by country
totalcalmap <- joinCountryData2Map(country_calsproduced_rcp4_2020, joinCode = "ISO3",
                                 nameJoinColumn = "ISO")
#Now map it
mapCountryData(totalcalmap, nameColumnToPlot="totalcal", catMethod = "pretty",
               missingCountryCol = gray(.8),mapTitle="Total calories produced")

# #Make a different kind of graph
# require(ggplot2)
# ggplot(country_calsproduced_rcp4_2020,aes(ISO,totalcal))+
#   geom_bar(stat="identity")
# #not very good


#Now need to divide by population
#get this variable from the CountryPop.R File

require(dplyr)
country_calsproduced_rcp4_2020<-
  left_join(country_calsproduced_rcp4_2020,
            worldadmindataframe,by="ISO")
head(country_calsproduced_rcp4_2020)

#Total:
head(country_calsproduced_rcp4_2020)
sum(country_calsproduced_rcp4_2020$totalcal, na.rm=T)/
  sum(country_calsproduced_rcp4_2020$pop,na.rm=T)/365
#Check against stats online

#Calculate calories per capita 
country_calsproduced_rcp4_2020$calpercapita<-
  country_calsproduced_rcp4_2020$totalcal/
  country_calsproduced_rcp4_2020$pop
#Divide by number of days per year
country_calsproduced_rcp4_2020$calpercapita<-
  country_calsproduced_rcp4_2020$calpercapita/365
# #And by 2/3, because one-third of calories are lost on route to table?
country_calsproduced_rcp4_2020$calpercapita<-
  country_calsproduced_rcp4_2020$calpercapita*2/3
hist(country_calsproduced_rcp4_2020$calpercapita)


###############################
#Play around with some categorical divisions to see what happens

#Which countries produce more than 2500 calories/person?
producers<-country_calsproduced_rcp4_2020 %>%
  filter(calpercapita>2500)
producers

imports<-country_calsproduced_rcp4_2020 %>%
  filter(calpercapita<2500)
imports

#Countries with little food production, where climate change
#unlikely to affect probability of famine
nonclim<-country_calsproduced_rcp4_2020 %>%
  filter(calpercapita<500)
nonclim

ggplot(nonclim,aes(pop,calpercapita))+
  geom_point()

#Map this one - total calories produced by nonclim countries
totalcal.nonclim <- joinCountryData2Map(nonclim, joinCode = "ISO3",
                                   nameJoinColumn = "ISO")
#Now map it
mapCountryData(totalcal.nonclim, nameColumnToPlot="calpercapita", catMethod = "pretty",
               missingCountryCol = gray(.8),mapTitle="Total calories produced")


#Make a categorization of countries
country_calsproduced_rcp4_2020<-country_calsproduced_rcp4_2020 %>%
  mutate(faminecategory = cut(calpercapita, breaks = c(0,10000,40000,Inf),
                          include.lowest=TRUE))
head(country_calsproduced_rcp4_2020)


#Map these three categories
totalcal <- joinCountryData2Map(country_calsproduced_rcp4_2020, 
                                        joinCode = "ISO3",
                                        nameJoinColumn = "ISO")

#Now map it
mapCountryData(totalcal, nameColumnToPlot="faminecategory", 
               catMethod = "categorical",
               missingCountryCol = gray(.8),
               mapTitle="Relevance of Ag for Famine",,
               addLegend='FALSE')
mapParams<-mapCountryData(totalcal, nameColumnToPlot="faminecategory", 
               catMethod = "categorical",
               missingCountryCol = gray(.8),
               mapTitle="Relevance of Ag for Famine",,
               addLegend='FALSE')
mapParams$legendText <- c('Low calorie production','Relevant','High calorie production')
do.call(addMapLegendBoxes, c(mapParams))


###################################
#First, historical calorie production
head(histcropsprod)
names(histcropsprod)[1]<-"ISO"

#Check out by country
#They look good - in the general ballpark of these numbers: https://ipad.fas.usda.gov/countrysummary/Default.aspx?id=CG
histcropsprod %>%
  filter(ISO=="USA")
histcropsprod %>%
  filter(ISO=="COD")

#Turn production into calories
histcalsproduced<-left_join(histcropsprod,histcalonly,by="Shortname")
head(histcalsproduced)
#muliply
histcalsproduced$totalcal<-histcalsproduced$Histprod*
  histcalsproduced$Calconvert*10000000
hist(histcalsproduced$totalcal)

country_histcal<-histcalsproduced %>%
  group_by(ISO)%>%
  summarize(totalcal=sum(totalcal))
head(country_histcal)

#Now add population and calculate per capita
head(worldadmindataframe)
country_histcal<-left_join(country_histcal,worldadmindataframe,by="ISO")
head(country_histcal)
country_histcal$calpercapita<-country_histcal$totalcal/
  country_histcal$pop/365

#Let's map some categories
#Make a categorization of countries
country_histcal<-country_histcal %>%
  mutate(faminecategory = cut(calpercapita, breaks = c(0,500,5000,Inf),
                              include.lowest=TRUE))
head(country_histcal)


#Map these three categories
histtotalcal <- joinCountryData2Map(country_histcal, 
                                joinCode = "ISO3",
                                nameJoinColumn = "ISO")

#Now map it
mapCountryData(histtotalcal, nameColumnToPlot="faminecategory", 
               catMethod = "categorical",#"pretty",
               missingCountryCol = gray(.8),
               mapTitle="Relevance of Ag for Famine",,
               addLegend='FALSE')
mapParams<-mapCountryData(histtotalcal, nameColumnToPlot="faminecategory", 
                          catMethod = "categorical",
                          missingCountryCol = gray(.8),
                          mapTitle="Relevance of Ag for Famine",,
                          addLegend='FALSE')
mapParams$legendText <- c('Low calorie production','Relevant','High calorie production')
do.call(addMapLegendBoxes, c(mapParams))



#############################
#COUntry level still
#Now let's look at change over time with climate change
#This is change in potential yield in models
country_calsproduced_rcp8_2020<-calsproduced_rcp8_2020%>%
  group_by(ISO)%>%
  summarize(totalcal=sum(totalcal))
head(country_calsproduced_rcp8_2020)

country_calsproduced_rcp8_2080<-calsproduced_rcp8_2080%>%
  group_by(ISO)%>%
  summarize(totalcal=sum(totalcal))
head(country_calsproduced_rcp8_2080)

#Look into Saudia Arabia
sau2020<-calsproduced_rcp8_2020 %>%
  filter(ISO=="SAU")
sau2080<-calsproduced_rcp8_2080 %>%
  filter(ISO=="SAU")
sau2020$diff<-sau2020$totalcal-sau2080$totalcal
ggplot(sau2020,aes(Shortname,diff))+
  geom_bar(stat="identity")

#Combine these two
countrycomparetime<-left_join(country_calsproduced_rcp8_2020,
                              country_calsproduced_rcp8_2080,
                              by="ISO",
                              suffix = c("2020","2080"))
head(countrycomparetime)
countrycomparetime$diff<-(countrycomparetime$totalcal2020-
  countrycomparetime$totalcal2080)/countrycomparetime$totalcal2020
hist(countrycomparetime$diff)

#Now map it
#Map these three categories
countrycomparetime_map <- joinCountryData2Map(countrycomparetime, 
                                    joinCode = "ISO3",
                                    nameJoinColumn = "ISO")
mapCountryData(countrycomparetime_map, nameColumnToPlot="diff", 
               catMethod = "pretty",
               missingCountryCol = gray(.8),
               colourPalette=c('red','white','blue'),
               mapTitle="Percent change in potential calorie production 2020-2080")
               #addLegend='FALSE')
mapParams<-mapCountryData(histtotalcal, nameColumnToPlot="faminecategory", 
                          catMethod = "categorical",
                          missingCountryCol = gray(.8),
                          mapTitle="Relevance of Ag for Famine",,
                          addLegend='FALSE')
mapParams$legendText <- c('Low calorie production','Relevant','High calorie production')
do.call(addMapLegendBoxes, c(mapParams))


########################################
#Ok well we actually probably want to do this at gridbox level
#So we need to download the gridbox data
#then multiply by calories produced
#Then get percent change over time
#Compare that to historical calories produced

#Start with the list of cropcalconversions that work for actuals
#These are lines 117-125 in the countrypop3.R file...
histcalonly

#For each of these crops, open three files
#One is historical yield
#One is attainable yield with historical climate data
#One is attainable yield with future climate data
allhistproductionmaps<-sapply(histcalonly$Shortname,function(x){
  cropmap<-raster(paste("/cluster/tufts/coughlanlab/ecough02/Famine/AgFilesHist/",
               x,"_2010_prd.tif",sep=""))
  return(cropmap)
})
length(allhistproductionmaps)
#rename the dataset
names(allhistproductionmaps)<-histcalonly$Shortname
#Look at Banana
histcalonly$Shortname
plot(allhistproductionmaps[[1]])
plot(allhistproductionmaps[["whe"]])
length(allhistproductionmaps)
cellStats(allhistproductionmaps[["whe"]],sum,na.rm=T)


#This didn't work because can't compare CRUTS32 to specific model
# #Now open the model data for the period to 2010
# #Info: Average attainable yield of current cropland for the time period 1981-2010 for Banana under rainfed all phases  conditions and high input level and with
# #CO2 fertilization using climate data source CRUTS32 based on Historical
# calonly
# allmodel2010productionmaps<-sapply(calonly$Shortname,function(x){
#   cropmap<-raster(paste("/cluster/tufts/coughlanlab/ecough02/Famine/AgFilesAttainable/2010/",
#                         "ycHa_",x,".tif",sep=""))
#   return(cropmap)
# })
# length(allmodel2010productionmaps)
# #rename the dataset
# names(allmodel2010productionmaps)<-calonly$Shortname
# #Look at Banana
# calonly$Shortname
# plot(allmodel2010productionmaps[[1]])
# plot(allmodel2010productionmaps[["whe"]])
# #don't worry that the units are different, because we're going to
# #apply a percent change to the historical data


#OK, now do the calculations for each climate model to make an ensemble later
climmodelpercents<-function(modelname){
  #So this is earliest run: 2011-2040
  #Average attainable yield of current cropland for the time period 2011-2040 for Banana under rainfed conditions and high input level and with CO2 fertilization using climate data source GFDL-ESM2M based on RCP8.5
  calonly
  allmodel2011productionmaps<-sapply(calonly$Shortname,function(x){
    cropmap<-raster(paste("/cluster/tufts/coughlanlab/ecough02/Famine/AgFilesAttainable/2011/",
                          modelname,"/ycHr_",x,".tif",sep=""))
    return(cropmap)
  })
  #length(allmodel2011productionmaps)
  
  # #rename the dataset
  names(allmodel2011productionmaps)<-calonly$Shortname
  #Look at Banana
  # calonly$Shortname
  # plot(allmodel2011productionmaps[[1]])
  # plot(allmodel2011productionmaps[["whe"]])
  #don't worry that the units are different, because we're going to
  #apply a percent change to the historical data
  
  
  #Repeat this for the future climate scenario
  allmodel2041productionmaps<-sapply(calonly$Shortname,function(x){
    cropmap<-raster(paste("/cluster/tufts/coughlanlab/ecough02/Famine/AgFilesAttainable/2041/",
                          modelname,"/ycHr_",x,".tif",sep=""))
    return(cropmap)
  })
  # histcalonly$Shortname
  # length(allmodel2041productionmaps)
  #rename the dataset
  names(allmodel2041productionmaps)<-calonly$Shortname
  #Look at Banana
  # calonly$Shortname
  # plot(allmodel2041productionmaps[[1]])
  # plot(allmodel2041productionmaps[["whe"]])
  #don't worry that the units are different, because we're going to
  #apply a percent change to the historical data
  
  
  #Now calculate the percent change in attainable yield
  attainpercent<-function(crop){
    percentchange<-((allmodel2041productionmaps[[crop]]-
                       allmodel2011productionmaps[[crop]])/
                      allmodel2011productionmaps[[crop]])
    #The problem is that some places have new production in 2041
    #That did not produce that crop in 2011 - uffff
    #Let's assume for now no migration of crops to new regions
    #So we set those areas to NA
    #These are the areas that return Inf from the above equation
    #So let's set anything above 1000 to NA using clamp
    percentchange<-clamp(percentchange,lower=-Inf,upper=1000,
                         useValues=F)
    return(percentchange)
  }
  
  #Apply this per crop
  cropchangeattainpercent<-sapply(names(allmodel2011productionmaps),
                                  attainpercent)
  # length(cropchangeattainpercent)
  # plot(cropchangeattainpercent[["mze"]])
  # hist(cropchangeattainpercent[["mze"]])
  # cellStats(cropchangeattainpercent[["mze"]],max,na.rm=T) #infinity - problem
  
  #Make a version in which the crops from model match 
  #crops from actual hist yield
  #which requires averaging some categories
  #originally I summed crops then did percent change
  #but this caused some discrepancies (< -100%) relative to actuals
  #so I changed the order to be more methodical
  
  convertmodelmapstohistcrops<-function(allmodelYEARproductionmaps){
    #Start by creating a holder
    holder<-allhistproductionmaps
    
    #Now replace each item one by one
    #starting with the one-to-one replacements
    for (i in c("ban",
                "brl",
                "grd",
                "mze",
                "olp",
                "olv",
                "rcw",
                "rsd",
                "sfl",
                "soy",
                "srg",
                "sub",
                "suc")){
      holder[[i]]<-allmodelYEARproductionmaps[[i]]
    }
    # plot(holder[["ban"]])
    # plot(holder[["whe"]])
    
    #Now for the others
    #Millet = foxtail + pearl
    holder[["mlt"]]<-
      calc(stack(allmodelYEARproductionmaps[["fml"]],
                 allmodelYEARproductionmaps[["pml"]]),mean,na.rm=T)
    #plot(convertmodel2010productionmaps[["mlt"]])
    #Other cereals
    holder[["oce"]]<-
      calc(stack(allmodelYEARproductionmaps[["oat"]],
                 allmodelYEARproductionmaps[["rcd"]],
                 allmodelYEARproductionmaps[["rye"]],
                 allmodelYEARproductionmaps[["grm"]],
                 allmodelYEARproductionmaps[["pea"]],
                 allmodelYEARproductionmaps[["phb"]],
                 allmodelYEARproductionmaps[["pig"]],
                 allmodelYEARproductionmaps[["chk"]]),mean,na.rm=T)
    #plot(convertmodel2010productionmaps[["oce"]])
    #Potato = white + sweet
    holder[["rt1"]]<-
      calc(stack(allmodelYEARproductionmaps[["spo"]],
                 allmodelYEARproductionmaps[["wpo"]]),mean,na.rm=T)
    #plot(convertmodel2010productionmaps[["rt1"]])
    #Yams and other roots = yams + onions
    holder[["rt3"]]<-
      calc(stack(allmodelYEARproductionmaps[["yam"]],
                 allmodelYEARproductionmaps[["oni"]]),mean,na.rm=T)
    #plot(convertmodel2010productionmaps[["rt3"]])
    #Wheat=wheat + buckwheat
    holder[["whe"]]<-
      calc(stack(allmodelYEARproductionmaps[["whe"]],
                 allmodelYEARproductionmaps[["bck"]]),mean,na.rm=T)
    #plot(convertmodel2010productionmaps[["whe"]])
    
    #And cassava randomly has a different name
    holder[["rt2"]]<-allmodelYEARproductionmaps[["csv"]]
    return(holder)
  }
  
  #Apply this to the attain percent
  convertmodelattainpercent<-convertmodelmapstohistcrops(
    cropchangeattainpercent)
  return(convertmodelattainpercent)
}

attainpercentGFDL<-climmodelpercents("GFDL")
attainpercentHadGEM2<-climmodelpercents("HadGEM2")
attainpercentIPSL<-climmodelpercents("IPSL")
attainpercentMIROC<-climmodelpercents("MIROC")
attainpercentNorESM<-climmodelpercents("NorESM")

#Combine all the attainable percents
attainpercentall<-list(attainpercentGFDL,
                        attainpercentHadGEM2,
                        attainpercentIPSL,
                        attainpercentMIROC,
                        attainpercentNorESM)
length(attainpercentall)
modelnames<-c("GFDL-ESM2M","HadGEM2-ES","IPSL-CM5A-LR","MIROC-ESM-CHEM","NorESM1-M")
names(attainpercentall)<-modelnames

length(attainpercentGFDL)
plot(attainpercentGFDL[["whe"]],zlim=c(-1,1))
plot(attainpercentHadGEM2[["whe"]],zlim=c(-1,1))
plot(attainpercentIPSL[["whe"]],zlim=c(-1,1))
plot(attainpercentMIROC[["whe"]],zlim=c(-1,1))
plot(attainpercentNorESM[["whe"]],zlim=c(-1,1))
plot(attainpercentGFDL[["whe"]]-attainpercentHadGEM2[["whe"]],zlim=c(-1,1))


#What is the maximum change in attain percent per gridbox?
maxattainpercentall<-lapply(attainpercentall,function(x){
  calc(stack(x),max,na.rm=T)
})
plot(maxattainpercentall[[1]])

#What about an ensemble mean value?
maxattainpercentENS<-calc(stack(maxattainpercentall),mean,na.rm=T)

#Now, truncate all those variables so they are within -1 and 1
#so anything higher than 100% increase gets truncated to 100%
maxattainpercentall_trunc<-lapply(maxattainpercentall,function(x){
  clamp(x,lower=-1,upper=1,useValues=T)
})
maxattainpercentENS_trunc<-clamp(maxattainpercentENS,lower=-1,upper=1,useValues=T)


# #Make figure plot with all models and ensemble mean
# par(mfrow=c(2,3))
# plot(maxattainpercentENS_trunc*100,zlim=c(-100,100),
#      col=brewer.pal(n = 11, name = "RdBu"),axes=FALSE, 
#      box=FALSE,main="a) Ensemble mean")
# maps::map("world",add=T,col="grey")
# for (i in c(1:5)){
#   plot(maxattainpercentall_trunc[[i]]*100,zlim=c(-100,100),
#        col=brewer.pal(n = 11, name = "RdBu"),axes=FALSE, 
#        box=FALSE,main=modelnames[i])
#   maps::map("world",add=T,col="grey")
# }


#Try combining them all into one raster stack
comboholder<-append(maxattainpercentENS_trunc,
           maxattainpercentall_trunc)
names(comboholder)[1]<-"Ensemble mean"
#Now stack them
maxattainstackplot<-stack(comboholder)
#And plot the stack
plot(maxattainstackplot*100,zlim=c(-100,100),
     col=brewer.pal(n = 11, name = "RdBu"),axes=FALSE, 
     box=FALSE)
maps::map("world",add=T,col="grey")

#Try a new package for this
#Note that this failes when ggplot is loaded
detach("package:ggplot2", unload = TRUE)

require(rasterVis)
library(sp)
library(maps)
library(maptools)
## Create a SpatialLines object
countries <- map("world", plot=FALSE) 
countries <- map2SpatialLines(countries, proj4string = CRS("+proj=longlat"))

#Figure plot with countries!
myPal <- RColorBrewer::brewer.pal('RdBu', n=11)
myTheme <- rasterTheme(region = myPal)
my.at<-seq(from=-100,to=100,length.out=12)
levelplot(maxattainstackplot*100,
          at = my.at,col.regions = myPal)+
          #par.settings = myTheme)+ 
  latticeExtra::layer(sp.lines(countries,col="grey",lwd=0.5))

#NOTE: Anything greater than 100 is marked as 100, for ease of plotting
#and also for realism of outliers...



#Paper figure: two hopeful plots
par(mar = c(0.1, 0.1, 0.1, 0.1), mfrow = c(2,1))
#First, the yieldgap
#Get the data from countrypop3.R file
plot(worldyieldgap,
     col=brewer.pal(n = 9, name = "BuPu"),axes=FALSE, box=FALSE)
maps::map("world",add=T,col="grey")

plot(maxattainstackplot[[1]]*100,zlim=c(-100,100),
     col=brewer.pal(n = 11, name = "RdBu"),axes=FALSE, 
     box=FALSE)
maps::map("world",add=T,col="grey")



#Now, we apply the calorie conversion to the crops produced historically
plot(allhistproductionmaps[[1]])
head(histcalonly)
multiplybycalconvert<-function(crop,dataset){
  caloriemap<-dataset[[crop]]*
    histcalonly$Calconvert[which(histcalonly$Shortname==crop)]*
    #Conversion factor to kcal divided by days in year
    10000000/365
}
#Apply the function to each crop
allhistcalories<-sapply(names(allhistproductionmaps),
                        multiplybycalconvert,allhistproductionmaps)
plot(allhistcalories[["mze"]])


#Start totalling the calories
#Historical total calorie production
histtotalcals<-calc(stack(allhistcalories),sum,na.rm=T)
plot(histtotalcals)
#Does this make sense? Divide total calories by world population
cellStats(histtotalcals,sum,na.rm=T)/6970000000
#production of approx 4800 calories per person in 2010
#That checks out, even maybe a little small
maps::map("world",add=T)


#Apply the percent change to the crops
#Repeat for each model
#What used to be convertmodelattainpercent is now
#a list of each of 5 models called attainpercentall
length(attainpercentall)
length(attainpercentall[[1]])

futureproduction<-
  #Lapply for each model
  lapply(c(1:5),function(modelnum){
    #sapply for each crop
    sapply(names(allhistproductionmaps),
           function(x){
             #Historical production plus the percent change
             allhistproductionmaps[[x]]+
               (allhistproductionmaps[[x]]* #change
                  attainpercentall[[modelnum]][[x]])
           })
  })

length(futureproduction)
length(futureproduction[[1]])
plot(allhistproductionmaps[["mze"]])
cellStats(allhistproductionmaps[["mze"]],max,na.rm=T)
cellStats(allhistproductionmaps[["mze"]],min,na.rm=T)
plot(futureproduction[[1]][["mze"]])
# cellStats(futureproduction[["mze"]],max,na.rm=T)
# cellStats(futureproduction[["mze"]],min,na.rm=T)
# cellStats(convertmodelattainpercent[["mze"]],max,na.rm=T)
# cellStats(convertmodelattainpercent[["mze"]],min,na.rm=T)

#And convert future production into calories
allfutcalories<-
  #Lapply for each model
  lapply(c(1:5),function(modelnum){
    #sapply for each crop
    sapply(names(futureproduction[[modelnum]]),
           multiplybycalconvert,futureproduction[[modelnum]])
  })
plot(allfutcalories[[1]][["mze"]])

#Make a total across all crops
futtotalcals<-calc(stack(allfutcalories),sum,na.rm=T)
plot(futtotalcals)
maps::map("world",add=T)

#What is the difference?
difftotalcals<-futtotalcals-histtotalcals
plot(difftotalcals)
plot(difftotalcals,zlim=(c(-200000000,200000000)),
     col=brewer.pal(n = 11, name = "RdBu"))

plot(difftotalcals,zlim=(c(0.0000001,200000000)),
     col=brewer.pal(n = 5, name = "Greens"))
maps::map("world",add=T)
plot(difftotalcals,zlim=(c(-200000000,-0.0000001)),
     col=rev(brewer.pal(n = 5, name = "Reds")))
maps::map("world",add=T)

#Hard to transform the results into logs because some are neg
#Create a plot of pos or neg
plot(difftotalcals/abs(difftotalcals),zlim=c(-1,1),
     col=brewer.pal(n = 3, name = "RdBu"))
#Save that as increase/decrease variable
increasedecrease<-difftotalcals/abs(difftotalcals)
#Create a natural log of the dataset then multiply by the -1 or 1
#to retain the direction of the change
lndifftotalcals<-log(abs(difftotalcals))*increasedecrease

#Figure plot
#Plot the natural log of the differnece in calories
par(mfrow=c(1,1))
plot(lndifftotalcals, #zlim=(c(-200000000,200000000))
     col=brewer.pal(n = 11, name = "RdBu"),axes=FALSE, box=FALSE)
maps::map("world",add=T,col="grey")

require(RColorBrewer)
display.brewer.all(n = NULL, type = "all", select = NULL,
                   colorblindFriendly = T)


#Now, need to divide by population

#Let's open the population data as a raster file
popraster2030SSP5<-raster("/cluster/tufts/coughlanlab/ecough02/Famine/Population/SSP5_1km/ssp5_total_2030.nc4")
popraster2060SSP5<-raster("/cluster/tufts/coughlanlab/ecough02/Famine/Population/SSP5_1km/ssp5_total_2060.nc4")
raster::plot(popraster2060SSP5)
dim(popraster2060SSP5)


#What are the dimensions?
dim(histtotalcals)
dim(popraster)[1]/dim(histtotalcals)[1]
dim(popraster)[2]/dim(histtotalcals)[2]
#First, we need to make the population data much coarser
#Note the original data is people per 1km
#This doesn't work
#testaggregate<-resample(popraster,histtotalcals,method='bilinear')
#Therefore let's try to aggregate then remap
require(raster)
popaggregate2030SSP5<-raster::aggregate(popraster2030SSP5,fact=c(10,7.74537),fun=sum)
popaggregate2060SSP5<-raster::aggregate(popraster2060SSP5,fact=c(10,7.74537),fun=sum)
dim(popaggregate2030SSP5)
dim(popaggregate2060SSP5)
plot(popaggregate2030SSP5)

#Now need to regrid to other size
popaggregate2030SSP5_regrid<-resample(popaggregate2030SSP5,histtotalcals,
                              method="bilinear")
popaggregate2060SSP5_regrid<-resample(popaggregate2060SSP5,histtotalcals,
                                      method="bilinear")
dim(popaggregate_regrid)
plot(popaggregate_regrid)
plot(histtotalcals)

#Can we calculate per capita?
histcalspercapitamap<-histtotalcals/popaggregate2030SSP5_regrid
plot(histcalspercapitamap)
#These boxes are so small - 10km resolution approximately
#Which is perhaps too small for a hold
#so let's create an aggregated version
histtotalcals_aggregate<-raster::aggregate(histtotalcals,
                                           fact=2,fun=sum)
popaggregate_again<-raster::aggregate(popaggregate2030SSP5_regrid,
                                           fact=2,fun=sum)
histcalspercapitamap_agg<-histtotalcals_aggregate/popaggregate_again
plot(histcalspercapitamap_agg>2500)
#Double check sum of total cals produced per capita
cellStats(histtotalcals_aggregate,sum,na.rm=T)/6970000000

#What about future cals per capita?
futtotalcals_aggregate<-raster::aggregate(futtotalcals,
                                           fact=2,fun=sum)
#NEED TO CHANGE POPULATION PROJECTIONS
futcalspercapitamap_agg<-futtotalcals_aggregate/popaggregate_again
plot(futcalspercapitamap_agg>2500)

#Create categorical map result
#Whether or not historical cals per capita were enough
histenough<-histcalspercapitamap_agg>2500
futenough<-futcalspercapitamap_agg>2500
#Let's make futenough double to be able ot distinguish it
futenough<-futenough*2
hist(futenough)
#Now make a sum: 0 is neither, 1 is histenough, 2 is futenough,
#and 3 is both
categoricalchanges<-histenough+futenough
plot(categoricalchanges,col=c("white","brown","blue","purple"))
RColorBrewer::brewer.pal(12, "Paired")
hist(categoricalchanges)


#Figure plot
plot(categoricalchanges,col=c("#FFFF99","#B15928",
                              "#1F78B4","#33A02C"),
     axes=FALSE, box=FALSE,legend=FALSE)
maps::map("world",add=T,col="grey")
legend("bottom", legend=c("Insufficient","Historical","Future","Both"),
       fill=c("#FFFF99","#B15928",
              "#1F78B4","#33A02C"),horiz = TRUE)

dim(categoricalchanges)

#Now make a map of calories per capita
histcalpercapita<-as.matrix(histtotalcals)/
  as.matrix(popaggregate_regrid)
dim(histcalpercapita)
hist(histcalpercapita[which(histcalpercapita<3000)])
futcalspercapita<-as.matrix(futtotalcals)/
  as.matrix(popaggregate_regrid)
caloriespercapita.dataframe<-as.data.frame(cbind(
  as.vector(histcalpercapita),as.vector(futcalspercapita)))
head(caloriespercapita.dataframe)
names(caloriespercapita.dataframe)<-c("Hist","Fut")
require(tidyr)
caloriespercapita.dataframe<-pivot_longer(
  caloriespercapita.dataframe,names_to = "Time",cols=c(Hist,Fut)
)
head(caloriespercapita.dataframe)
caloriespercapita.dataframe$LogValue<-
  log(caloriespercapita.dataframe$value)
require(ggplot)
ggplot(caloriespercapita.dataframe, aes(LogValue,fill=Time)) + 
  geom_density(alpha = 0.2)



hist(futcalspercapita[which(futcalspercapita<6000)],
     xlab="Calories produced per capita",
     main="Histogram of gridbox-level results",
     col=rgb(1,0,0,1/4))
hist(histcalpercapita[which(histcalpercapita<6000)],
     xlab="Calories produced per capita",
     main="Histogram of gridbox-level results",
     col=rgb(0,0,1,1/4),add=T)

image(histcalpercapita)
plot(histcalpercapita,zlim=c(0,200000))

