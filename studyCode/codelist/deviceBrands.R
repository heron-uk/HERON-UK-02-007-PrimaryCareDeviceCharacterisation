##### IUD ####
#Import IUD brand & model
summarise_cohort_code_iud <- read_csv("codelist/extras/brand_codes_iud.csv")
cohort_code_iud <- summarise_cohort_code_iud[c(3:8)]
#Clean names
cohort_code_iud$`Source concept name` <-
  gsub("[)]| intrauterine| contraceptive| device","",cohort_code_iud$`Source concept name`)
cohort_code_iud$`Standard concept name` <-
  gsub(" intrauterine| contraceptive| device","",cohort_code_iud$`Standard concept name`)
cohort_code_iud$`Source concept name` <-
  gsub("[(]","_",cohort_code_iud$`Source concept name`)
#Add duration of IUD
cohort_code_iud <- cohort_code_iud |>
  tidyr::separate(col=`Source concept name`,sep="_", remove=FALSE, into=c("Source concept name","brand")) |>
  select(c(`Standard concept ID`,`Standard concept name`,`Source concept name`,brand)) |> arrange(brand) |>
  mutate(duration=c(rep("5 years",5),"10 years",rep("5 years",3), "10 years","Unknown",
                       rep("3 years",2),rep("5 years",2),"10 years",rep("5 years",9),"10 years")) |>
  rename("concept_ID"=1,"Standard_concept_name"=2,"Source_concept_name"=3)

#Step 3
#Step 3a: duration
##Step 3a.1 - 5 years
iud_5years <- list("5years"= c((cohort_code_iud |> filter(duration=="5 years") )$concept_ID)) |> newCodelist()
##Step 3a.2 - 10 years
iud_10years <- list("10years"= c((cohort_code_iud |> filter(duration=="10 years") )$concept_ID)) |> newCodelist()
#Step 3b: brand
##Step 3b.1 - Bayer Plc
iud_BayerPlc <- list("BayerPlc"=c((cohort_code_iud |> filter(brand=="Bayer Plc") )$concept_ID)) |> newCodelist()
##Step 3b.2 - Durbin Plc
iud_DurbinPlc <- list("DurbinPlc"=c((cohort_code_iud |> filter(brand=="Durbin Plc") )$concept_ID)) |>
  newCodelist()
##Step 3b.3 - Family Planning Sales Ltd
iud_FamilyPlanningSalesLtd <- list("FamilyPlanningSalesLtd"=c(
  (cohort_code_iud |> filter(brand=="Family Planning Sales Ltd") )$concept_ID)) |> newCodelist()
##Step 3b.4 - Farla Medical Ltd
iud_FarlaMedicalLtd <- list("FarlaMedicalLtd"=c(
  (cohort_code_iud |> filter(brand=="Farla Medical Ltd") )$concept_ID)) |> newCodelist()
##Step 3b.5 - Janssen-Cilag Ltd
iud_JanssenCilagLtd <- list("JanssenCilagLtd"=c(
  (cohort_code_iud |> filter(brand=="Janssen-Cilag Ltd") )$concept_ID)) |> newCodelist()
##Step 3b.6 - Organon Laboratories Ltd
iud_OrganonLaboratoriesLtd <- list("OrganonLaboratoriesLtd"=c(
  (cohort_code_iud |> filter(brand=="Organon Laboratories Ltd") )$concept_ID)) |> newCodelist()
##Step 3b.7 - R.F. Medical Supplies Ltd
iud_RFMedicalSuppliesLtd <- list("RFMedicalSuppliesLtd"=c(
  (cohort_code_iud |> filter(brand=="R.F. Medical Supplies Ltd") )$concept_ID)) |> newCodelist()
##Step 3b.8 - Schering Health Care Ltd
iud_ScheringHealthCareLtd <- list("ScheringHealthCareLtd"=c(
  (cohort_code_iud |> filter(brand=="Schering Health Care Ltd") )$concept_ID)) |> newCodelist()
##Step 3b.9 - Williams Medical Supplies Ltd
iud_WilliamsMedicalSuppliesLtd <- list("WilliamsMedicalSuppliesLtd"=c(
  (cohort_code_iud |> filter(brand=="Williams Medical Supplies Ltd") )$concept_ID)) |>
  newCodelist()
##Step 3b.9 - OCON Medical Ltd
iud_OCONMedicalLtd <- list("OCONMedicalLtd"=c(
  (cohort_code_iud |> filter(brand=="OCON Medical Ltd") )$concept_ID)) |> newCodelist()

iud_cl <- omopgenerics::bind(
  iud_10years,
  iud_5years,
  iud_BayerPlc,
  iud_DurbinPlc,
  iud_FamilyPlanningSalesLtd,
  iud_FarlaMedicalLtd,
  iud_JanssenCilagLtd,
  iud_OCONMedicalLtd,
  iud_OrganonLaboratoriesLtd,
  iud_RFMedicalSuppliesLtd,
  iud_ScheringHealthCareLtd,
  iud_WilliamsMedicalSuppliesLtd
)

any_iud <- unionCodelists(iud_cl,
                          newCodelistName = "iud")

exportCodelist(iud_cl,
               "codelist/iud",
               type = "csv")

exportCodelist(any_iud,
               "codelist/iud",
               type = "csv")

#
#### CGM ####

#Step 1
summarise_cohort_code_cgm <- read_csv("codelist/extras/brand_codes_cgm.csv")
cohort_code_cgm <- summarise_cohort_code_cgm[c(4,3,5)] |> rename(concept_ID=1,concept_name=2)
cohort_code_cgm$concept_name <- gsub(" Sensor","",cohort_code_cgm$concept_name)
cohort_code_cgm <- cohort_code_cgm |>
  mutate(brand = ifelse(stringr::str_detect(concept_name, "Dexcom")==TRUE,"Dexcom",
                    ifelse(stringr::str_detect(concept_name, "FreeStyle Libre")==TRUE,"FreeStyle Libre","NA") )) |>
  select(concept_ID, concept_name,brand)


#Step 3
cgm_codes_all <- { list(
  cgm_dexcom_g6 = c(891070, 882115, 888630), # Dexcom G6 Sensor
  cgm_dexcom_g7 = c(885453, 889729, 891653), # Dexcom G7 Sensor
  cgm_dexcom_one = c(36964253, 36924428, 36944703), # Dexcom One Sensor
  cgm_dexcom_one_plus = c(886971, 885073), # Dexcom One+
  cgm_freestyle_libre_2_plus = c(888893, 896954, 35402057), # FreeStyle Libre 2 Plus Sensor
  cgm_freestyle_libre_2 = c(35889967, 35891819), # FreeStyle Libre 2 Sensor
  cgm_freestyle_libre_3_plus = c(837419, 879292), # FreeStyle Libre 3 Plus Sensor
  cgm_freestyle_libre_3 = c(880079, 897543), # FreeStyle Libre 3 Sensor
  cgm_freestyle_libre_plus = c(40677414, 42524374, 40675740), #FreeStyle Libre Sensor
  cgm_a8_touchcare_nano = c(886918, 891479), #A8 TouchCare Nano Sensor
  cgm_caresens_air= c(893573, 897329) # CareSens Air Sensor
) |>
  newCodelist() }
cgm_model_codes <- { list(
  cgm_dexcom = c(891070, 882115, 888630,885453, 889729, 891653, 36964253, 36924428, 36944703,886971, 885073),
  cgm_freestyle_libre = c(888893, 896954, 35402057,35889967, 35891819,837419, 879292,880079, 897543,40677414,
                          42524374, 40675740),
  cgm_a8_touchcare_nano = c(886918, 891479),
  cgm_caresens_air= c(893573, 897329) ) |>
  newCodelist() }
cgm_dexcom_codes <- list(  cgm_dexcom = cgm_model_codes$cgm_dexcom ) |> newCodelist()
cgm_freestyle_libre <- list(  cgm_freestyle_libre = cgm_model_codes$cgm_freestyle_libre ) |> newCodelist()

cgm_cl <- omopgenerics::bind(
  cgm_codes_all,
  cgm_model_codes,
  cgm_dexcom_codes,
  cgm_freestyle_libre
)

exportCodelist(cgm_cl,
               path = "codelist/cgm",
               type = "csv")

cgm_any <- unionCodelists(cgm_cl,
                          newCodelistName = "cgm")
exportCodelist(cgm_any,
               path = "codelist/cgm",
               type = "csv")
#
#### Dressings ####

#Step 1
summarise_cohort_code_dressings <- unique(read_csv("codelist/extras/brand_codes_dressings.csv"))
cohort_code_dress <- summarise_cohort_code_dressings[c(2,4,3,5)]|>
  rename(concept_ID=2,concept_name=3,type=1) |>
  filter(!type=="antimicrobial_dressing")

cohort_code_dress$`Source concept name` <-
  gsub("[)]","",cohort_code_dress$`Source concept name`)
cohort_code_dress$`Source concept name` <-
  gsub("[(]","_",cohort_code_dress$`Source concept name`)
cohort_code_dress <- cohort_code_dress |>
  tidyr::separate(col=`Source concept name`,sep="_", remove=TRUE, into=c("Source","brand")) |>
  select(!c("Source")) |>
  mutate(brand=ifelse(stringr::str_detect(brand, " x | X |mm hole|fenestrated")==TRUE, NA,brand)) |>
  arrange(type,brand,concept_name) |>
  mutate(brand = case_when(
    is.na(brand) ~ "Unknown/Unpsecified",
    TRUE ~ brand
  ))

unique(cohort_code_dress$brand)


dress_BSN <- list("BSN"=c((cohort_code_dress |> filter(brand=="BSN medical Ltd") )$concept_ID)) |> newCodelist()
dress_unknown <-  list("unknown"=c((cohort_code_dress |> filter(brand=="Unknown/Unpsecified") )$concept_ID)) |> newCodelist()
dress_advancis <-  list("advancis"=c((cohort_code_dress |> filter(brand=="Advancis Medical") )$concept_ID)) |> newCodelist()
dress_derma <- list("derma_sciences"=c((cohort_code_dress |> filter(brand=="Derma Sciences Europe, Ltd") )$concept_ID)) |> newCodelist()
dress_hr <- list("hr_healthcare"=c((cohort_code_dress |> filter(brand=="H & R Healthcare Ltd") )$concept_ID)) |> newCodelist()
dress_insight <- list("insight"=c((cohort_code_dress |> filter(brand=="Insight Medical Products Ltd") )$concept_ID)) |> newCodelist()
dress_manuka <- list("manuka"=c((cohort_code_dress |> filter(brand=="Manuka Medical Ltd") )$concept_ID)) |> newCodelist()
dress_medicare <- list("medicare"=c((cohort_code_dress |> filter(brand=="Medicareplus International Ltd") )$concept_ID)) |> newCodelist()
dress_oswell <- list("oswell"=c((cohort_code_dress |> filter(brand=="Oswell Penda Pharmaceutical Ltd") )$concept_ID)) |> newCodelist()
dress_sanomed <- list("sanomed"=c((cohort_code_dress |> filter(brand=="SanoMed Manufacturing BV") )$concept_ID)) |> newCodelist()
dress_cd_medical <- list("cd_medical"=c((cohort_code_dress |> filter(brand=="C D Medical Ltd") )$concept_ID)) |> newCodelist()
dress_ssl <- list("ssl"=c((cohort_code_dress |> filter(brand=="SSL International Plc") )$concept_ID)) |> newCodelist()
dress_systa <- list("systagenix"=c((cohort_code_dress |> filter(brand=="Systagenix Wound Management Ltd"))$concept_ID)) |> newCodelist()
dress_advan <- list("advanced"=c((cohort_code_dress |> filter(brand=="Advanced Medical Solutions Ltd"))$concept_ID)) |> newCodelist()
dress_lohmann <- list("lohmann_rauscher"=c((cohort_code_dress |> filter(brand=="Lohmann & Rauscher"))$concept_ID)) |> newCodelist()
dress_3m <- list("3m_health"=c((cohort_code_dress |> filter(brand=="3M Health Care Ltd"))$concept_ID)) |> newCodelist()
dress_aspen <- list("aspen"=c((cohort_code_dress |> filter(brand=="Aspen Medical Europe Ltd"))$concept_ID)) |> newCodelist()
dress_braun <- list("b_braun"=c((cohort_code_dress |> filter(brand=="B.Braun Medical Ltd"))$concept_ID)) |> newCodelist()
dress_colo <- list("coloplast"=c((cohort_code_dress |> filter(brand=="Coloplast Ltd"))$concept_ID)) |> newCodelist()
dress_conva <- list("convatec"=c((cohort_code_dress |> filter(brand=="ConvaTec Ltd"))$concept_ID)) |> newCodelist()
dress_craw <- list("crawford"=c((cohort_code_dress |> filter(brand=="Crawford Healthcare Ltd"))$concept_ID)) |> newCodelist()
dress_moln <- list("molnlycke"=c((cohort_code_dress |> filter(brand=="Molnlycke Health Care Ltd"))$concept_ID)) |> newCodelist()
dress_paul <- list("paul_hartmann"=c((cohort_code_dress |> filter(brand=="Paul Hartmann Ltd"))$concept_ID)) |> newCodelist()
dress_smith <- list("smith_nephew"=c((cohort_code_dress |> filter(brand=="Smith & Nephew Healthcare Ltd"))$concept_ID)) |> newCodelist()
dress_urgo <- list("urgo"=c((cohort_code_dress |> filter(brand=="Urgo Ltd"))$concept_ID)) |> newCodelist()

dress_cl <- omopgenerics::bind(
dress_3m,
dress_advan,
dress_advancis,
dress_aspen,
dress_braun,
dress_BSN,
dress_cd_medical,
dress_colo,
dress_conva,
dress_craw,
dress_derma,
dress_hr,
dress_insight,
dress_lohmann,
dress_manuka,
dress_medicare,
dress_moln,
dress_oswell,
dress_paul,
dress_sanomed,
dress_smith,
dress_ssl,
dress_systa,
dress_unknown,
dress_urgo
)

exportCodelist(dress_cl,
               path = "codelist/dressings",
               type = "csv")
