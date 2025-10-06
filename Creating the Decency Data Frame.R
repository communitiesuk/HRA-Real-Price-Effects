library(readxl)


setwd("D:/HRA-OTT/Downloads")

cpi_data<-read.csv("cpi_ons.csv")
cor_data <- read.csv("cor_open_data.csv")
lahs_data <- read.csv("lahs_open_data.csv")
ro_data <- read.csv("ro_open_data.csv")

BCIS_Indices <- read_excel("D:/Total Spending Need Analysis/BCIS Indices.xlsx", 
                           skip = 6)%>%
  clean_names()%>%
  select(date,fy_index_value)%>%
  mutate(date=as.character(date))%>%
  mutate(financial_year=case_when(date=="2012-05-01"~"2012-13",
                        date=="2013-05-01"~"2013-14",
                        date=="2014-05-01"~"2014-15",
                        date=="2015-05-01"~"2015-16",
                        date=="2016-05-01"~"2016-17",
                        date=="2017-05-01"~"2017-18",
                        date=="2018-05-01"~"2018-19",
                        date=="2019-05-01"~"2019-20",
                        date=="2020-05-01"~"2020-21",
                        date=="2021-05-01"~"2021-22",
                        date=="2022-05-01"~"2022-23",
                        date=="2023-05-01"~"2023-24",
                        date=="2024-05-01"~"2024-25"))%>%
  filter(is.na(fy_index_value)!=1)
  

lahs_data<-lahs_data%>%
  select(Year,local_authority_code,la_owned_dwellings=a2ia,f13a,f13c)


HRA_LAs <- read_excel("D:/HRA-OTT/Inputs/HRA-LAs.xlsx")%>%
  clean_names()%>%
  mutate(has_hra=TRUE)

lahs_data<-lahs_data%>%
  left_join(HRA_LAs,by=join_by(local_authority_code==area_code))%>%
  filter(has_hra==TRUE)%>%
  filter(Year%in%c("2012-13","2013-14","2014-15","2015-16","2016-17","2017-18","2018-19","2019-20","2020-21","2021-22","2022-23","2023-24"))%>%
  select(-has_hra)%>%
  mutate(f13a=as.numeric((f13a)))%>%
  mutate(f13c=as.numeric((f13c)))%>%
  mutate(change_in_non_decency=f13a-f13c)

ons_ecode_lookup <- ro_data %>%
  distinct(ONS_code, LA_LGF_code,.keep_all = TRUE)%>%
  select(ons_code=ONS_code, LA_LGF_code)


ro_data1<-ro_data%>%
  select(year_ending,ons_code=ONS_code, repairs_and_maintenance=RO4_hraexprepair_net_tot_cst,RO4_hrainctot_net_tot_cst)%>%
  rename_with(~ sub("_net_tot_cst$", "", .x))%>%
  mutate(year=case_when(year_ending=="202403"~"2023-24",
                        year_ending=="202303"~"2022-23",
                        year_ending=="202203"~"2021-22",
                        year_ending=="202103"~"2020-21",
                        year_ending=="202003"~"2019-20",
                        year_ending=="201903"~"2018-19",
                        year_ending=="201803"~"2017-18",
  ))%>%
  left_join(HRA_LAs,by=join_by(ons_code==area_code))%>%
  filter(has_hra==TRUE)%>%
  select(!c(year_ending,has_hra,local_authority))
  
ro_data<-ro_data1%>%
  select(-RO4_hrainctot)



setwd("D:/HRA-OTT")

RO4_17_18 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="RO4 17-18",skip=4)%>%
  clean_names()%>%
  select(ons_code,repairs_and_maintenance)%>%
  mutate(year="2017-18")

RO4_16_17 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="RO4 16-17",skip=6)%>%
  clean_names()%>%
  select(ons_code,repairs_and_maintenance)%>%
  mutate(year="2016-17")

RO4_15_16 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="RO4 15-16",skip=6)%>%
  clean_names()%>%
  select(ons_code,repairs_and_maintenance)%>%
  mutate(year="2015-16")

RO4_14_15 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="RO4 14-15",skip=5)%>%
  clean_names()%>%
  select(ons_code=2,repairs_and_maintenance=repairs_and_maintenance_133)%>%
  mutate(year="2014-15")%>%
  slice(-1,-2,-3)

RO4_13_14 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="RO4 13-14",skip=5)%>%
  clean_names()%>%
  select(LA_LGF_code=1,repairs_and_maintenance=repairs_and_maintenance_132)%>%
  mutate(year="2013-14")%>%
  slice(-1,-2,-3)%>%
  left_join(ons_ecode_lookup)%>%
  select(-LA_LGF_code)


RO4_12_13 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="RO4 12-13",skip=5)%>%
  clean_names()%>%
  select(LA_LGF_code=1,repairs_and_maintenance=repairs_and_maintenance_129)%>%
  mutate(year="2012-13")%>%
  slice(-1,-2,-3)%>%
  left_join(ons_ecode_lookup)%>%
  select(-LA_LGF_code)


ro_mega<-rbind(ro_data,RO4_17_18)
ro_mega<-rbind(ro_mega,RO4_16_17)
ro_mega<-rbind(ro_mega,RO4_15_16)
ro_mega<-rbind(ro_mega,RO4_14_15)
ro_mega<-rbind(ro_mega,RO4_13_14)
ro_mega<-rbind(ro_mega,RO4_12_13)


MRR_17_18 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="MRR 17-18",skip=3)%>%
  clean_names()%>%
  select(ons_code,mrr_capex=debits_mrr_used_to_finance_capital_expenditure)%>%
  mutate(year="2017-18")%>%
  mutate(mrr_capex=as.numeric(mrr_capex))


MRR_16_17 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="MRR 16-17",skip=5)%>%
  clean_names()%>%
  select(ons_code,mrr_capex=debits_capital_expenditure_financed_by_the_mrr_equal_to_cor4_column_1_line_27)%>%
  mutate(year="2016-17")%>%
  mutate(mrr_capex=as.numeric(mrr_capex))

MRR_15_16 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="MRR 15-16",skip=1)%>%
  clean_names()%>%
  select(ons_code,mrr_capex=debits_capital_expenditure_financed_by_the_mrr_equal_to_cor4_column_1_line_24)%>%
  mutate(year="2015-16")%>%
  mutate(mrr_capex=as.numeric(mrr_capex))



MRR_14_15 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="MRR 14-15",skip=2)%>%
  clean_names()%>%
  select(LA_LGF_code=ecode,mrr_capex=debits_capital_expenditure_financed_by_the_mrr_equal_to_cor4_column_1_line_24)%>%
  mutate(year="2014-15")%>%
  left_join(ons_ecode_lookup)%>%
  select(-LA_LGF_code)%>%
  mutate(mrr_capex=as.numeric(mrr_capex))


MRR_13_14 <- read_excel("Inputs/Collated_RO_COR_LAHS.xlsx", sheet="MRR 13-14",skip=8)%>%
  clean_names()%>%
  select(LA_LGF_code=ecode,mrr_capex=debits_capital_expenditure_financed_by_the_mrr_equal_to_cor4_column_1_line_24)%>%
  mutate(year="2013-14")%>%
  left_join(ons_ecode_lookup)%>%
  select(-LA_LGF_code)%>%
  mutate(mrr_capex=as.numeric(mrr_capex))





cor_data<-cor_data%>%
  select(PeriodCode, ONS_Code,LA_LGF_Code, MRR_mrrdbtfin_amt)%>%
  mutate(year=case_when(PeriodCode=="202403"~"2023-24",
                        PeriodCode=="202303"~"2022-23",
                        PeriodCode=="202203"~"2021-22",
                        PeriodCode=="202103"~"2020-21",
                        PeriodCode=="202003"~"2019-20",
                        PeriodCode=="201903"~"2018-19",
                        PeriodCode=="201803"~"2017-18"))%>%
  select(!c(PeriodCode,LA_LGF_Code))%>%
  rename(mrr_capex=MRR_mrrdbtfin_amt,ons_code=ONS_Code)


cor_mega<-rbind(cor_data,MRR_17_18)
cor_mega<-rbind(cor_mega,MRR_16_17)
cor_mega<-rbind(cor_mega,MRR_15_16)
cor_mega<-rbind(cor_mega,MRR_14_15)
cor_mega<-rbind(cor_mega,MRR_13_14)


decency_data_frame<-left_join(lahs_data,ro_mega,by=join_by(local_authority_code==ons_code, Year==year))%>%
  left_join(cor_mega,by=join_by(local_authority_code==ons_code, Year==year))%>%
  filter(!Year%in%c("2012-13"))%>%
  left_join(select(BCIS_Indices,financial_year,fy_index_value),by=join_by(Year==financial_year))
  



setwd("D:/Total Spending Need Analysis")
write.csv(decency_data_frame,"decency_data_frame.csv")

