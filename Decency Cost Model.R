library(dplyr)

setwd("D:/Total Spending Need Analysis")

decency_data_frame <- read.csv("decency_data_frame.csv")%>%
  mutate(total_reapirs=repairs_and_maintenance+mrr_capex)%>%
  mutate(fy_index_2015_prices=fy_index_value/decency_data_frame$fy_index_value[3])%>%
  mutate(real_total_repairs=total_reapirs/fy_index_2015_prices)%>%
  filter(!Year%in%c("2020-21","2021-22","2022-23","2023-24"))
 #filter(la_owned_dwellings<30000)

# Remove commas and convert to numeric
decency_data_frame$la_owned_dwellings <- as.numeric(gsub(",", "", decency_data_frame$la_owned_dwellings))

library(ggplot2)

ggplot(decency_data_frame, aes(x = la_owned_dwellings, y = real_total_repairs)) +
  geom_line()

# Make sure LA and Year are factors
decency_data_frame$local_authority   <- factor(decency_data_frame$local_authority)
decency_data_frame$Year <- factor(decency_data_frame$Year)

decency_cost_model<-lm(real_total_repairs~local_authority:la_owned_dwellings+change_in_non_decency,data=decency_data_frame)

summary(decency_cost_model)




setwd("D:/Total Spending Need Analysis")

fitting_data_set<-read.csv("decency_data_frame.csv")

fitting_data_set$la_owned_dwellings <- as.numeric(gsub(",", "", fitting_data_set$la_owned_dwellings))


fitting_data_set<-fitting_data_set%>%
  filter(Year=="2023-24")%>%
  select(local_authority,local_authority_code,la_owned_dwellings)%>%
  mutate(change_in_non_decency=0)%>%
  filter(!local_authority%in%c("Camden", "Leeds", "North Northamptonshire", "North Yorkshire", "Somerset", "Southwark", "West Northamptonshire", "Westmorland and Furness"))
  

predictions2 <- predict(decency_cost_model, newdata = fitting_data_set)


BCIS_Indices<-BCIS_Indices%>%
  mutate(fy_index_2015_prices=fy_index_value/BCIS_Indices$fy_index_value[4])

ro_data1<-ro_data1%>%
  filter(year=="2023-24")

results<-cbind(fitting_data_set,predictions2)%>%
  mutate(predicted_cost_per_dwelling=predictions2/la_owned_dwellings)%>%
  mutate(predicted_exp_nominal=predictions2*BCIS_Indices$fy_index_2015_prices[12])#%>%
 # left_join(ro_data1,by=join_by(local_authority_code==ons_code))

write.csv(results,"results.csv")

