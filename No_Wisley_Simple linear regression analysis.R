###Simple linear regression analysis to show the relationship between plant N
###uptake and N availability measures and physiochemical properties without
###RHS Wisley soils. This is further analysis from initial regression analysis.

#This workflow can be conducted in the same environment as previous linear
#regression analysis and numerical labels are distinct

# Load libraries
library(readxl)

#load in your Data to the environment
NW_Data <- read_excel("Data_location_on_your_device")
#New data label for 'No Wisley' (NW_)
View(NW_Data) 

##PLEASE NOTE: Each variable was assigned a numerical label (in no particular 
#order) to keep model summaries and coefficients separated

##Abbreviations used in this workflow and (numerical labels)
#PlantN<- Plant N uptake
#PRS<_ Plant Root Simulators (20)
#FLF_N<- nitrogen content of free and lightly occluded light fraction of 
#organic matter (21)
#texture<- soil texture (clay and silt combined content) (22)
#sand<- soil texture (sand content (23))


##Plant Root Simulator (PRS (20))
# Fit the linear regression model
model20<- lm(log10(plantN) ~log10(PRS) , data = NW_Data)
#view model summary to record results
summary(model20)

##nitrogen content of free and lightly occluded light fraction of 
##organic matter (FLF_N (21))
# Fit the linear regression model
model21<- lm(log10(plantN) ~log10(FLF_N) , data = NW_Data)
#view model summary to record results
summary(model21)

##soil texture (sand and clay content) (texture (22))
# Fit the linear regression model
model22<- lm(log10(plantN) ~log10(texture) , data = NW_Data)
#view model summary to record results
summary(model22)

##soil texture (sand content (23))
# Fit the linear regression model
model23<- lm(log10(plantN) ~log10(sand) , data = NW_Data)
#view model summary to record results
summary(model23)
