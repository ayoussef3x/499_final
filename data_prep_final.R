
library(tidyverse)


#===============================================================================
#                               Datasets
#===============================================================================
raw_mort <- read_csv("Morticd10_part5.csv",col_types=cols_only(
  Country=col_integer(),Admin1=col_character(),SubDiv=col_character(),
  Year=col_integer(),Sex=col_integer(),Cause=col_character(),List=col_character(),
  Deaths1=col_double()))

raw_pop <- read_csv("pop.csv")

country_codes<-read_csv("country_codes")

usability_table<-read_csv("WHO Mortality Database - Data quality - 24th November 2026 17_12.csv"
                          ,skip=3)%>%
  rename(illdefined_pct=`Percentage of ill-defined or non-specific causes to total deaths`,
         iso3=`Country Code`,
         name=`Country Name`)%>%
  mutate(name=replace_values(name,"T?rkiye"~"Turkey","Czechia"~"Czech Republic",
                             "United Kingdom of Great Britain and Northern Ireland"~
                               "United Kingdom"))%>%
  mutate(Tier=case_when(Usability>=80~"High",
                        Usability>=60~"Medium",
                        Usability<60~"Low",
                        TRUE~"Unrated"))

un_pop<-read_excel("WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_COMPACT.xlsx",sheet=1,skip=16,guess_max=25000,
                   na = c("", "..."))%>%
  rename(iso3=`ISO3 Alpha-code`,pop_male=`Male Population, as of 1 July (thousands)`
         ,pop_female=`Female Population, as of 1 July (thousands)`,name=`Region, subregion, country or area *`)%>%
  mutate(name=replace_values(name,"Türkiye"~"Turkey","Czechia"~"Czech Republic","China, Hong Kong SAR"~"Hong Kong SAR",
                             "Libya"~"Libyan Arab Jamahiriya","Réunion"~"Reunion",
                             "Saint Vincent and the Grenadines"~"Saint Vincent and Grenadines",
                             "United States Virgin Islands"~"Virgin Islands (USA)",
                             "Micronesia (Fed. States of)"~"Micronesia (Federated States of)"))

raw_swiid<-read_csv("swiid9_92_summary.csv")%>%
  mutate(country=replace_values(country,"Korea"~"Republic of Korea",
                                "Moldova" ~ "Republic of Moldova","United States"~
                                  "United States of America"))

raw_gini<-read_csv("API_SI.POV.GINI_DS2_en_csv_v2_1424.csv",skip=4)

raw_alc<-read_csv("data.csv")
gap_alc<-read_csv("data (1).csv")%>%
  rename(Year=Period,iso3=SpatialDimValueCode,alc_value=FactValueNumeric,Sex=Dim1)

#===============================================================================
#         Population (WHO, with UN WPP filling missing country-years)
#===============================================================================

pop_clean<-raw_pop%>%
  mutate(pop_source="WHO")%>%
  filter(Sex%in%c(1,2),
         Year%in%(2017:2019),
         is.na(Admin1),
         is.na(SubDiv))%>%
  select(Country,Year,Sex,Pop1,pop_source)

long_unpop<-un_pop%>%
  pivot_longer(
    cols = c(pop_male,pop_female),
    names_to="Sex",
    values_to="Pop1")

filtered_unpop<-long_unpop%>%
  filter(Type=="Country/Area",between(Year,2017,2019))%>%
  mutate(Pop1=Pop1*1000,
         Sex=case_when(
           Sex=="pop_male" ~ 1,
           Sex=="pop_female" ~ 2
         ))%>%
  select(name,iso3,Year,Sex,Pop1)

unpop_df<-left_join(filtered_unpop,country_codes,join_by(name))%>%
  select(Country=country,Year,Sex,Pop1)%>%
  filter(!is.na(Country),Country!=4308)

unpop_uk<-pop_clean%>%
  filter(Country==4308)

unpop_bind<-bind_rows(unpop_df,unpop_uk)

pop_diff<-anti_join(unpop_bind,pop_clean,join_by(Country,Year,Sex))%>%
  mutate(pop_source="UN WPP 2024")

pop_combined<-bind_rows(pop_diff,pop_clean)

pop_df<-pop_combined%>%
  group_by(Country,Year)%>%
  summarise(n_sex=n_distinct(Sex),.groups="drop")%>%
  filter(n_sex==2)

pop_years<-pop_df%>%
  group_by(Country)%>%
  summarise(n_years=n(),.groups="drop")

#===============================================================================
#                                  Mortality
#===============================================================================

mort_reported<-raw_mort%>%
  filter(is.na(Admin1),is.na(SubDiv),Year%in%(2017:2019),Sex%in%c(1,2),
         Cause%in%c("AAA","1000"))%>%
  select(Country,Year,Sex,List,deaths_all=Deaths1)

mort_df<-mort_reported%>%
  group_by(Country,Year)%>%
  summarise(n_rows=n(),n_sex=n_distinct(Sex),.groups="drop")%>%
  filter(n_sex==2)

mort_years<-mort_df%>%
  group_by(Country)%>%
  summarise(n_years=n(),.groups="drop")

mort_suicide<-raw_mort%>%
  filter(is.na(Admin1),is.na(SubDiv),Year%in%(2017:2019),Sex%in%c(1,2),
         (List=="101" & Cause=="1101")|(List%in%c("103","104")
                                        &str_detect(Cause,"^(X6|X7|X8[0-4])")))%>%
  group_by(Country,Year,Sex)%>%
  summarise(suicides=sum(Deaths1,na.rm=TRUE),.groups="drop")

#======================================================================================
#  Country selection (years in both sources, 2+ years, population of 1 million or more)
#======================================================================================

cy_both<-inner_join(pop_df,mort_df,by=c("Country","Year"))%>%
  select(Country,Year)

keep_countries<-cy_both%>%
  group_by(Country)%>%
  summarise(n_years=n())%>%
  filter(n_years>=2)

cy_keep<-semi_join(cy_both,keep_countries,by="Country")

pop_keep<-semi_join(pop_combined,keep_countries,by="Country")

pop_total<-pop_keep%>%
  group_by(Country,Year)%>%
  summarise(total_pop=sum(Pop1,na.rm=TRUE),.groups="drop")%>%
  group_by(Country)%>%
  summarise(pop_mean=mean(total_pop,na.rm=TRUE),.groups="drop")%>%
  arrange(pop_mean)

keep_size<-pop_total%>%
  filter(pop_mean>=1000000)

cy_final<-semi_join(cy_keep,keep_size,by="Country")

#===============================================================================
#                                    Rates
#===============================================================================

analysis_base<-semi_join(mort_reported,cy_final,by=join_by("Country","Year"))

analysis_df<-left_join(analysis_base,mort_suicide,by=join_by("Country","Year","Sex"))

analysis_filled<-analysis_df%>%
  mutate(suicides=replace_na(suicides,0))

analysis_rates<-left_join(analysis_filled,pop_combined,by=join_by(Country,Year,Sex))%>%
  mutate(rate=suicides/Pop1*100000)

pooled_ar<-analysis_rates%>%
  group_by(Country,Sex)%>%
  summarise(total_suicides=sum(suicides,na.rm = TRUE),
            total_pop=sum(Pop1,na.rm=TRUE),.groups="drop")%>%
  mutate(rate=total_suicides/total_pop*100000)

country_df<-pooled_ar%>%
  select(Country,rate,Sex)%>%
  pivot_wider(names_from = Sex,values_from = rate)%>%
  rename(male_rate=`1`,female_rate=`2`)%>%
  mutate(ratio=male_rate/female_rate,
         log_ratio=log(ratio))

#===============================================================================
#                     Names, quality tiers and flags
#===============================================================================

country_named<-left_join(country_df,country_codes,by=join_by(Country==country))

post_soc_list<-c("Poland","Mongolia","Hungary",
                 "Romania","Lithuania","Georgia",
                 "Armenia",
                 "Kyrgyzstan","Kazakhstan",
                 "Uzbekistan","Tajikistan",
                 "Serbia","Slovenia",
                 "Bosnia and Herzegovina",
                 "Czech Republic","Slovakia",
                 "Latvia","Republic of Moldova",
                 "Croatia","Estonia","Russian Federation","North Macedonia",
                 "Bulgaria","Belarus","Ukraine","Albania","Azerbaijan",
                 "Turkmenistan","Montenegro")

country_unique<-country_named%>%
  filter(!Country%in%c(4310,4320,4330))

country_use<-left_join(country_unique,usability_table,by="name")%>%
  mutate(post_socialist= name %in% post_soc_list,Tier=replace_na(Tier,"Unrated"))

f_count<-pooled_ar%>%
  filter(Sex==2)%>%
  select(Country, female_suicides=total_suicides)

f_country<-left_join(country_use,f_count, by="Country")%>%
  mutate(low_female_count=female_suicides<20,
         who_adhoc=name %in% c("Guatemala","Uzbekistan","Kyrgyzstan","Suriname","Kuwait"))%>%
  filter(low_female_count | who_adhoc)%>%
  select(name, Tier, female_suicides, low_female_count, who_adhoc,ratio)

main_df<-country_use%>%
  filter(Tier %in% c("Medium","High"))

#===============================================================================
#         Gini (SWIID, 2017-2019 mean; latest 2014-2016 value if none)
#===============================================================================

filtered_swiid<-raw_swiid%>%
  filter(between(year,2017,2019))%>%
  group_by(country)%>%
  summarise( gini     = mean(gini_disp),
             gini_se  = mean(gini_disp_se),
             gini_years  = n(),
             .groups  = "drop" )

case_swiid<-anti_join(raw_swiid,filtered_swiid,join_by(country))%>%
  filter(between(year,2014,2016))%>%
  group_by(country)%>%
  slice_max(year)%>%
  summarise( gini     = mean(gini_disp),
             gini_se  = mean(gini_disp_se),
             gini_years  = n(),
             .groups  = "drop" )

swiid_bind<-bind_rows(case_swiid,filtered_swiid)

swiid_df<-left_join(main_df,swiid_bind,by=join_by(name==country))

#===============================================================================
#       Divorce (UN Demographic Yearbook 2021, Table 25; 2017-2019 mean)
#===============================================================================

dv_un <- tribble(
  ~name,                 ~rate_2017, ~rate_2018, ~rate_2019,
    "Armenia",                  1.3,        1.3,        1.3,
    "Australia",                2.0,        2.0,        1.9,
    "Austria",                  1.8,        1.8,        1.8,
    "Belgium",                  2.0,        2.0,        2.0,
    "Bosnia and Herzegovina",   0.9,        0.9,        0.8,
    "Canada",                   1.7,        1.7,        1.5,
    "Chile",                    3.2,        3.3,        3.2,
    "Costa Rica",               2.6,        2.2,        2.8,
    "Guatemala",                0.4,        0.4,        0.5,
    "Croatia",                  1.5,        1.5,        1.5,
    "Cuba",                     2.9,        2.7,        2.9,
    "Czech Republic",           2.4,        2.3,        2.3,
    "Denmark",                  2.6,        2.6,        1.8,
    "Estonia",                  2.5,        2.4,        2.1,
    "Finland",                  2.4,        2.4,        2.4,
    "Georgia",                  2.7,        2.8,        3.0,
    "Germany",                  1.9,        1.8,        1.8,
    "Greece",                   1.8,        NA,         NA,
    "Hungary",                  1.9,        1.7,        1.8,
    "Ireland",                  0.7,        NA,         0.7,
    "Israel",                   1.7,        1.8,        1.8,
    "Italy",                    1.5,        1.5,        1.4,
    "Jamaica",                  1.1,        1.2,        NA,
    "Japan",                    1.7,        1.6,        1.6,
    "Jordan",                   2.1,        2.0,        1.8,
    "Kazakhstan",               3.0,        3.0,        3.2,
    "Kuwait",                   1.8,        1.9,        1.8,
    "Kyrgyzstan",               1.5,        1.7,        1.7,
    "Latvia",                   3.1,        3.1,        3.1,
    "Lithuania",                3.0,        3.1,        3.1,
    "Mauritius",                1.6,        1.9,        1.7,
    "Mexico",                   1.2,        1.2,        1.3,
    "Mongolia",                 1.3,        1.3,        1.3,
    "Netherlands",              1.9,        1.8,        1.7,
    "New Zealand",              1.7,        1.5,        1.7,
    "Panama",                   1.1,        1.1,        1.1, 
    "Poland",                   1.7,        1.7,        1.7,
    "Portugal",                 2.1,        2.0,        2.0,
    "Republic of Korea",        2.1,        2.1,        2.2,
    "Republic of Moldova",      3.4,        4.0,        4.0,
    "Romania",                  1.6,        1.6,        1.6,
    "Serbia",                   1.3,        1.4,        1.6,
    "Singapore",                1.8,        1.8,        1.8,
    "Slovakia",                 1.8,        1.8,        1.7,
    "Slovenia",                 1.2,        1.1,        1.2,
    "Spain",                    2.1,        2.0,        1.9,
    "Sweden",                   2.4,        2.5,        2.5,
    "Switzerland",              1.9,        1.9,        2.0,
    "Tajikistan",               1.1,        1.2,        1.4,
    "Turkey",                   1.6,        1.8,        1.9,
    "Uzbekistan",               1.0,        1.0,        0.9,
    "United Kingdom",           1.7,        1.5,        1.8,
    "United States of America", 2.4,        2.4,        2.3,
    "Uruguay",                  0.9,        0.9,        0.9)%>%
  mutate(dvrate_source = if_else(name %in% c("United Kingdom", "Chile"),"OWID", "UNY"))
  
long_dvun<-dv_un%>%
  pivot_longer(
    cols=rate_2017:rate_2019,
    names_to="Year",
    values_to="dvrate",
    names_prefix = "rate_",
    names_transform = list(Year = as.numeric))

filtered_dvun<-long_dvun%>%
  filter(!is.na(dvrate))%>%
  group_by(name,dvrate_source)%>%
  summarise(divorce_rate = mean(dvrate),divorce_years = n(), .groups = "drop")

dv_owid <- tribble(
  ~name,            ~divorce_rate, ~divorce_years, ~dvrate_source,
  "France",         1.9,           1,              "OWID",
  "Colombia",       0.5,           3,              "OWID")

count_rate<-tribble(
  ~name,        ~count_2017,~count_2018,~count_2019,
  "Brazil",       295108,     306376,       NA,
  "Thailand",     121617,     127265,     128514,
  "South Africa", 25390,      25284,      23710,
  "Ecuador",      28771,      25670,      26667,
  "Nicaragua",     8305,      7769,       8920)



long_count<-count_rate%>%
  pivot_longer(
    cols = count_2017:count_2019,
    names_to = "Year",
    values_to="Count",
    names_prefix = "count_",
    names_transform = list(Year = as.numeric))

count_format<-left_join(long_count,country_codes,join_by(name))%>%
  rename(Country=country)

filtered_pop<-pop_combined%>%
  group_by(Country,Year)%>%
  summarise(Population = sum(Pop1),.groups="drop")

count_df<-left_join(count_format,filtered_pop, by=join_by(Country,Year))%>%
  mutate(rate = Count / Population * 1000)%>%
  filter(!is.na(rate))%>%
  group_by(Country,name)%>%
  summarise(divorce_rate = mean(rate), divorce_years = n(),.groups="drop")%>%
  mutate(dvrate_source="UNY (computed)")%>%
  select(name, dvrate_source, divorce_rate, divorce_years)

dvrate_df<-bind_rows(filtered_dvun,dv_owid,count_df)

model_df<-left_join(swiid_df,dvrate_df, by=join_by(name))%>%
  mutate(,dv_complete=case_when(
    name %in% c("Mauritius","Nicaragua","Brazil","Ecuador") ~ "U",
    name %in% c("Brazil","South Africa","Thailand") ~ "Not Stated",
    dvrate_source=="OWID" ~ "OECD",
    TRUE ~ "C"))



#===============================================================================
#                                 Alcohol Use
#===============================================================================
filtered_alc<-gap_alc%>%
  filter(between(Year,2017,2019),Sex!="Both sexes")%>%
  group_by(Location,Sex,iso3)%>%
  summarise(meanalc_rate=mean(alc_value ),.groups="drop")

Serbia_fb<-anti_join(gap_alc,filtered_alc,join_by(iso3))%>%
  filter(Year %in% 2014:2016,Sex!="Both sexes")%>%
  group_by(Location,iso3,Sex)%>%
  slice_max(Year)%>%
  summarise(meanalc_rate=mean(alc_value ),.groups="drop")

alc_bind<-bind_rows(filtered_alc,Serbia_fb)


wide_alc<-alc_bind%>%
  pivot_wider(
    names_from = Sex,
    values_from=meanalc_rate
  )%>%
  mutate(alc_gap=Male-Female)

updtmodel_df<-left_join(model_df,wide_alc,join_by(iso3))%>%
  select(-Location)

saveRDS(updtmodel_df, "updtmodel_df.rds")

#===============================================================================
#                                   Checks
#===============================================================================

pop_sub <-raw_pop%>%
  filter(is.na(SubDiv))

reg_sub <-raw_pop%>%
  filter(!is.na(Admin1))
table(reg_sub$Country)

pop_ck <-pop_sub%>%
  filter(Country%in%c(2070,2350,3150))%>%
  count(Country,Admin1)

uk_check<-pop_clean%>%
  filter(Country %in% c(4308, 4310, 4320, 4330), Year == 2018, Sex == 1)

table_check<-anti_join(country_named,usability_table,by="name")

pool_check<-pooled_ar%>%
  group_by(Sex)%>%
  summarise(min_col=min(rate),median_col=median(rate),max_col=max(rate),.groups="drop")

ammort_check<-mort_df%>%
  filter(str_starts(as.character(Country), "2"))

ampop_check<-pop_df%>%
  filter(str_starts(as.character(Country), "2"))

amcyboth_check<-cy_both%>%
  filter(str_starts(as.character(Country), "2"))

mort_codes<-left_join(mort_df,country_codes,join_by(Country==country))%>%
  distinct(Country,name)

amjoin_check<-anti_join(mort_codes,filtered_unpop,by="name")

figures_check<-inner_join(unpop_bind,pop_clean,by=join_by(Country,Year,Sex),
                          suffix=c("_un","_who"))%>%
  mutate(difference=(Pop1_un-Pop1_who)/Pop1_who*100)

figures_named<-left_join(figures_check,country_codes,join_by(Country==country))%>%
  group_by(Country,name)%>%
  summarise(max_diff = max(abs(difference)), .groups = "drop") %>%
  arrange(desc(max_diff))

newswiid_check<-anti_join(model_df,swiid_bind,by = join_by(name == country)) 

alc_check<-anti_join(model_df,filtered_alc,join_by(iso3))

panama_check<-raw_mort%>%
  filter(Country==2350,is.na(Admin1),is.na(SubDiv),Year %in% 2017:2019,Sex %in%c(1,2),
         str_detect(Cause,"^(Y1|Y2|Y3[0-4])"))%>%
  group_by(Sex)%>%
  summarise(sum(Deaths1))
panama_td<-pooled_ar%>%
  filter(Country==2350)

