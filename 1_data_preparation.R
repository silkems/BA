#### Libraries ####
library(tidyverse)
library(lubridate)

########################################################

#### Retreving data ####

#### Indlæs data 
setwd("/Users/silkeseland/Documents/Dataanlyse/Bachelor/Data")
uncleaned <- read.csv2("Data_TDCNET_FIBER3.csv", fileEncoding = "UTF-8")

str(uncleaned)

########################################################

#### Data prepperation ####

#### Helper: gør "NULL"/"NA"/"" -> NA 
to_na <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("NULL", "NA", "")] <- NA
  x
}

#### Target variabel - cancelled 
cleaned <- uncleaned %>%
  filter(!is.na(ordrest), ordrest != 1) %>%
  mutate(
    Cancelled = case_when(
      ordrest == 3 ~ 1L,
      ordrest %in% c(2, 4) ~ 0L,
      TRUE ~ NA_integer_
    )
  ) %>%
  filter(!is.na(Cancelled))

#### 1) SP -> behold kun store SP'er (>=3000 ordrer) 
large_sp <- cleaned %>%
  count(SP) %>%
  filter(n >= 3000) %>%
  pull(SP)

cleaned <- cleaned %>%
  mutate(
    SP_grouped = if_else(SP %in% large_sp, SP, "Other"),
    SP_grouped = factor(SP_grouped)
  )


#### 2) Dato parsing + sæson 
cleaned <- cleaned %>%
  mutate(
    bi_orddato = as.Date(parse_date_time(to_na(bi_orddato), orders = c("dmy", "ymd"))),
    
    Season = case_when(
      month(bi_orddato) %in% c(12, 1, 2)  ~ "Winter",
      month(bi_orddato) %in% c(3, 4, 5)   ~ "Spring",
      month(bi_orddato) %in% c(6, 7, 8)   ~ "Summer",
      month(bi_orddato) %in% c(9, 10, 11) ~ "Autumn"
    ),
    
    Season = factor(Season)
  ) %>%
  mutate(
    Season = if ("Spring" %in% levels(Season)) relevel(Season, ref = "Spring") else Season
  )

#### 3) LeadTime
cleaned <- cleaned %>%
  mutate(
    bi_lovetdato_parsed = ymd_hms(str_remove(to_na(bi_lovetdato), "\\..*$"), quiet = TRUE),
    LeadTime = as.numeric(as.Date(bi_lovetdato_parsed) - bi_orddato),
    LeadTime = if_else(LeadTime < 0 | LeadTime > 365, NA_real_, LeadTime)
  )

#### 4) Ombookninger (kun TDCNet NA->0) 
cleaned <- cleaned %>%
  mutate(
    NOmbookning_KundeInit_Ialt = as.numeric(to_na(NOmbookning_KundeInit_Ialt)),
    NOmbookning_TDCNetInit_Ialt = as.numeric(to_na(NOmbookning_TDCNetInit_Ialt)),
    NOmbookning_TDCNetInit_Ialt = replace_na(NOmbookning_TDCNetInit_Ialt, 0),
  )

#### 5) Installationskode (udtrækker første ciffer 0–5 som numerisk variabel)
cleaned <- cleaned %>%
  mutate(
    InstallCode_num = as.numeric(str_extract(to_na(Fttx_Installationskode), "[0-5]"))
  )

#### 6) GDS/GIG 
cleaned <- cleaned %>%
  mutate(
    GDS_GIG = factor(to_na(GDS_GIG)),
    GDS_GIG = if ("GDS" %in% levels(GDS_GIG)) relevel(GDS_GIG, ref = "GDS") else GDS_GIG
  )

#### 7) KAP (faktorvariabel med referencekategori; NA bevares) 
cleaned <- cleaned %>%
  mutate(
    KAP = factor(to_na(KAP)),
    KAP = if ("KAP allready established" %in% levels(KAP)) {
      relevel(KAP, ref = "KAP allready established")
    } else KAP
  )

#### 8) HasCADY 
cleaned <- cleaned %>%
  mutate(
    HasCADY = if_else(CadyProduction == "Order with at least 1 CADY task", 1L, 0L)
  )

#### 9) SnarestOrdre 
cleaned <- cleaned %>%
  mutate(
    SnarestOrdre_flag = if_else(SnarestOrdre == "Hurtigst mulig levering", 1L, 0L)
  )

#### 10) PrivatVejFilter 
cleaned <- cleaned %>%
  mutate(
    PrivatVejFilter = to_na(PrivatVejFilter),
    PrivatVejFilter = if_else(is.na(PrivatVejFilter), "Unknown", PrivatVejFilter),
    PrivatVejFilter = factor(PrivatVejFilter)
  ) %>%
  mutate(
    PrivatVejFilter = droplevels(PrivatVejFilter),
    PrivatVejFilter = if ("Offentlig vej" %in% levels(PrivatVejFilter)) relevel(PrivatVejFilter, ref = "Offentlig vej") else PrivatVejFilter
  )

#### 11) HasFPP 
cleaned <- cleaned %>%
  mutate(
    HasFPP = as.integer(HasFPP)
  ) 

#### 12) Digging_needed (NA -> Unknown)
cleaned <- cleaned %>%
  mutate(
    Digging_needed = to_na(Digging_needed),
    Digging_needed = case_when(
      Digging_needed == "Yes" ~ "Yes",
      Digging_needed == "No" ~ "No",
      TRUE ~ "Unknown"
    ),
    Digging_needed = factor(Digging_needed)
  )

#### 13) Technician_needed (NA -> Unknown)
cleaned <- cleaned %>%
  mutate(
    Technician_needed = to_na(Technician_needed),
    Technician_needed = case_when(
      Technician_needed == "Yes" ~ "Yes",
      Technician_needed == "No" ~ "No",
      TRUE ~ "Unknown"
    ),
    Technician_needed = factor(Technician_needed)
  )

#### 14) DIY_Description (NA -> Ukendt) 
cleaned <- cleaned %>%
  mutate(
    DIY_Description = to_na(DIY_Description),
    DIY_Description = if_else(is.na(DIY_Description), "Ukendt", DIY_Description),
    DIY_Description = factor(DIY_Description)
  ) %>%
  mutate(
    DIY_Description = if ("Activation only" %in% levels(DIY_Description)) {
      relevel(DIY_Description, ref = "Activation only")
    } else DIY_Description
  )

#### 15) OrderedThrough (NA -> Unknown) 
cleaned <- cleaned %>%
  mutate(
    OrderedThrough = to_na(OrderedThrough),
    
    OrderedThrough = case_when(
      is.na(OrderedThrough) ~ "Unknown",
      str_detect(OrderedThrough, "TDCNet") ~ "TDCNet",
      str_detect(OrderedThrough, "Nuuday") ~ "Nuuday",
      TRUE ~ "Other"
    ),
    
    OrderedThrough = factor(OrderedThrough),
    OrderedThrough = if ("TDCNet" %in% levels(OrderedThrough)) relevel(OrderedThrough, ref = "TDCNet") else OrderedThrough
  )

#### 16) Boligtype 
cleaned <- cleaned %>%
  mutate(
    Boligtype_Tekst = to_na(Boligtype_Tekst),
    Boligtype = case_when(
      is.na(Boligtype_Tekst) ~ "Ukendt",
      Boligtype_Tekst == "Egentlig beboelseslejlighed (boligenhed med eget køkken)" ~ "Bolig",
      Boligtype_Tekst == "Sommer-/fritidsbolig" ~ "Sommerhus",
      Boligtype_Tekst == "Blandet erhverv og bolig med eget køkken" ~ "Blandet bolig/erhverv",
      Boligtype_Tekst == "Andet  (bl.a. institutioner og erhverv)" ~ "Institution/erhverv",
      Boligtype_Tekst %in% c(
        "Enkeltværelse (boligenhed med fast kogeinstallation, fælles køkken eller intet køkken).",
        "Fællesbolig eller fælleshusholdning"
      ) ~ "Særlige boligformer",
      TRUE ~ "Ukendt"
    ),
    Boligtype = factor(Boligtype),
    Boligtype = if ("Bolig" %in% levels(Boligtype)) relevel(Boligtype, ref = "Bolig") else Boligtype
  )

#### 17) Udlejningsforhold 
cleaned <- cleaned %>%
  mutate(
    Udlejningsforhold_Tekst = to_na(Udlejningsforhold_Tekst),
    Udlejningsforhold = case_when(
      is.na(Udlejningsforhold_Tekst) ~ "Ukendt",
      Udlejningsforhold_Tekst == "Benyttet af ejeren" ~ "Ejer",
      Udlejningsforhold_Tekst == "Udlejet" ~ "Udlejet",
      Udlejningsforhold_Tekst == "Ikke benyttet" ~ "Tom",
      TRUE ~ "Ukendt"
    ),
    Udlejningsforhold = factor(Udlejningsforhold),
    Udlejningsforhold = if ("Ejer" %in% levels(Udlejningsforhold)) relevel(Udlejningsforhold, ref = "Ejer") else Udlejningsforhold
  )

#### 18) Fiber_RGU_Tot_group 
cleaned <- cleaned %>%
  mutate(
    Fiber_RGU_Tot_OnKVHX = as.numeric(to_na(Fiber_RGU_Tot_OnKVHX)),
    Fiber_RGU_Tot_group = case_when(
      is.na(Fiber_RGU_Tot_OnKVHX) ~ "Unknown",
      Fiber_RGU_Tot_OnKVHX == 0 ~ "0",
      Fiber_RGU_Tot_OnKVHX == 1 ~ "1",
      Fiber_RGU_Tot_OnKVHX >= 2 ~ "2+"
    ),
    Fiber_RGU_Tot_group = factor(Fiber_RGU_Tot_group),
    Fiber_RGU_Tot_group = if ("0" %in% levels(Fiber_RGU_Tot_group)) relevel(Fiber_RGU_Tot_group, ref = "0") else Fiber_RGU_Tot_group
  )

#### 19) CustomerSegment (NA -> Unknown) 
cleaned <- cleaned %>%
  mutate(
    O_Customer_Segment = to_na(O_Customer_Segment),
    CustomerSegment = case_when(
      O_Customer_Segment %in% c(
        "No Association Private",
        "Owner Association Private",
        "Owner Association Cooperative"
      ) ~ "Private",
      O_Customer_Segment %in% c(
        "Housing Association Private",
        "House Association Public"
      ) ~ "Housing Association",
      O_Customer_Segment %in% c(
        "Other Rental",
        "State Rental"
      ) ~ "Rental",
      O_Customer_Segment %in% c(
        "Other Non Rental",
        "State Non Rental"
      ) ~ "Non Residential",
      TRUE ~ "Unknown"
    ),
    CustomerSegment = factor(CustomerSegment),
    CustomerSegment = if ("Private" %in% levels(CustomerSegment)) relevel(CustomerSegment, ref = "Private") else CustomerSegment
  )

#### Flyt features ned til sidst 
cleaned <- cleaned %>%
  relocate(any_of(c(
    "Cancelled",
    "SP_grouped",
    "Season",
    "LeadTime",
    "NOmbookning_KundeInit_Ialt",
    "NOmbookning_TDCNetInit_Ialt",
    "InstallCode_num",
    "GDS_GIG",
    "KAP",
    "HasCADY",
    "SnarestOrdre_flag",
    "PrivatVejFilter",
    "HasFPP",
    "Digging_needed",
    "Technician_needed",
    "DIY_Description",
    "OrderedThrough",
    "Boligtype",
    "Udlejningsforhold",
    "Fiber_RGU_Tot_group",
    "CustomerSegment"
  )), .after = last_col())


#### Drop råt + leakage 
cleaned_model_base <- cleaned %>%
  dplyr::select(-any_of(c(
    "ordrest",
    "Technology",
    "SP",
    "O_BI_ProductGroup",
    "O_BI_FTTx_Type",
    "bi_udfdato",
    "bi_fakdato",
    "bi_lukdato",
    "bi_anndato",
    "bi_orddato",
    "bi_lovetdato",
    "bi_lovetdato_parsed",
    "OfferedDeliveryTime_CD",
    "OfferedDeliveryTime_WD",
    "DeliveryTime",
    "DageMellemOrdredatoOgFørsteOrdrebekræftigelse",
    "IngenOrdrebekræftelseEndnu",
    "NOmbookning_PostOrdreBek_Samlet",
    "TDCinitierede_ombooketOrdre",
    "NOmbookning_KundeInit_Ialt2",
    "TypeOfOrder",
    "Fttx_Installationskode",
    "ABF_Kategori",
    "Inst_state_variant",
    "InstallationsKodeOgKategoriOgInstState",
    "TDC_KVHX",
    "OrderProcess",
    "CadyProduction",
    "SnarestOrdre",
    "InDong",
    "CxCockpit_Fulfillment_KPI",
    "HasSpeedProduct",
    "MaxDownstream",
    "MaxUpstream",
    "N_ProductLines",
    "Earliest_delivery_date",
    "DIY_Recommend",
    "Campaign_code",
    "NumberOfSik",
    "Latest_Competitor_Fiber",
    "Latest_Competitor_Fiber_Provider",
    "Boligtype_Tekst",
    "Boligtype_Kode",
    "Udlejningsforhold_Tekst",
    "Udlejningsforhold_Kode",
    "TDCFiber_AvailOnKvhx",
    "Fiber_RGU_OnKVHX",
    "Fiber_RGU_Tot_OnKVHX",
    "O_Customer_Segment",
    "NoOfActiveTechnologyFiberOnKvhx",
    "NoOfActiveAccessFttXOnKvhx",
    "NoOfActiveAccessOnKvhx",
    "Street_name",
    "House_number",
    "Floor",
    "Suite",
    "PostalCode",
    "Postal_code",
    "District",
    "regioncode",
    "regionname",
    "O_BI_ProductSubGroup",
    "RGU_OnKVHX",
    "EndDate",
    "NOmbookning_Samlet"
  )))

#### Drop resterende NA (complete-case) 
before_n <- nrow(cleaned_model_base)
cleaned_model_base <- cleaned_model_base %>% drop_na()
after_n <- nrow(cleaned_model_base)

#### kopi med ordrenr til visualisering
cleaned_with_id <- cleaned_model_base %>%
  dplyr::select(
    Ordrenr,
    Cancelled,
    LeadTime,
    Technician_needed,
    Digging_needed,
    OrderedThrough,
    GDS_GIG,
    SnarestOrdre_flag,
    InstallCode_num,
    NOmbookning_KundeInit_Ialt,
    NOmbookning_TDCNetInit_Ialt
  )

#### fjern ordrenr fra cleaned 
cleaned <- cleaned_model_base %>%
  dplyr::select(-Ordrenr)

stopifnot(all(colSums(is.na(cleaned)) == 0))
stopifnot(all(colSums(is.na(cleaned_with_id)) == 0))

