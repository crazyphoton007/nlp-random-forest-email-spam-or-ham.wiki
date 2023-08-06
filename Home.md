library(aws.s3)
library(data.table)
library(bigrquery)
options(scipen = 999)


### big query connection
big_query_service_account <- Sys.getenv("google_big_query_service_account")

bq_auth(path = RCurl::base64Decode(big_query_service_account),
        use_oob = F)

con <- DBI::dbConnect(
  bigquery(),
  #project = "product360-datasets",
  project ="bcs-breeding-datasets",
  #billing = "product360-datasets",
  billing = "bcs-breeding-datasets",
  bigint = "character"
)

# query to get complete entry list without product name
# 2022 NA corn P4 and CM plot data
get.plot.data.query <- "SELECT distinct
    ts.crop_name crop,
 
-- TESTSETS COLUMNS
 ts.trial_year,
 ts.season test_set_season,
ts.trial_type,
ts.midas_test_set_id as test_set_id,
ts.program as program_ref_id,
ts.pipeline_function,
ts.set_name as test_set_name,
ts.experiment_stage_ref_id,
ts.experiment_type_name,
ts.harvest_type,
ts.average_relative_maturity set_rm,
# -- ENTRIES COLUMNS
 ent.midas_test_set_entry_id test_set_entry_id, 
 ent.entry_num as ENTRY_NUMBER,
 # -- REPETITIONS COLUMNS
 rep.repetition_number as REP_repetitionNumber,
 rep.is_rejected as REP_isRejected,
 rep.is_abandoned as REP_isAbandoned,
 rep.is_relinquished as REP_isRelinquished,
 rep.relinquishment_date as REP_relinquishmentDate,
 rep.is_mapped as REP_isMapped,
 rep.track_intent_description,
 
# -- FIELDS COLUMNS
 
 field.year  as FIELD_year,
 field.midas_field_id,
 field.name as FIELD_name,
 field.planting_date as planting_date ,
 field.harvest_date as harvest_date,
 field.is_irrigated,
 field.previous_crop,
 field.tillage_method,
field.breeding_location.reference_id location_ref_id,
 field.breeding_location.name as location_name,
 field.breeding_location.geopolitical_location.geoadmL0 as Country,
 field.breeding_location.geopolitical_location.geoadmL1 as State,
 field.breeding_location.geopolitical_location.geoadmL2 as County,
 field.breeding_location.geopolitical_location.geoadmL3 as FIELD_Location,
 field.breeding_location.geopoint.latitude as field_latitude,
 field.breeding_location.geopoint.longitude as field_longitude,
 # -- PLOTS COLUMNS
 plot.plot_id,
 plot.plot_number as PLT_plotNumber,
 --plt.trial_type as PLT_trialType,
 plot.is_plot_deactivated as PLT_isPlotDeactivated,
 plot.deactivated_reason as PLT_deactivatedReason,
 # -- PLOTOBS COLUMNS
 obs.observation_ref_cd as OBS_observationRefCd,
 obs.num_value as OBS_numValue,
 obs.midas_uom_id,
 obs.observation_repetition as OBS_observationRepetition,
 obs.is_deactivated as OBS_isDeactivated,
 obs.is_dsr_deactivated as OBS_isDsrDeactivated,

 
 
--GERMPLASM COLUMNS
 germ.legacy_attributes.germplasm_id as GERMPLASM_ID,
 germ.legacy_attributes.pedigree as pedigree_name
from `product360-datasets.performance.TestSetsV1` ts
    inner join `product360-datasets.performance.RepetitionsV1` rep
        on ts.midas_test_set_id = rep.midas_test_set_id
    inner join `product360-datasets.performance.FieldsV1` field
        on rep.midas_field_id = field.midas_field_id
    inner join `product360-datasets.performance.PlotsV1` plot
        on plot.midas_repetition_id = rep.midas_repetition_id
    inner join `product360-datasets.performance.EntriesV1` ent
        on ent.midas_test_set_entry_id = plot.midas_entry_id
    inner join `product360-datasets.pipeline.InventoriesV1` inv
        on inv.legacy_attributes.inventory_id = plot.midas_inventory_id
    inner join `product360-datasets.pipeline.GermplasmV1` germ
        on germ.legacy_attributes.genetic_material_id = inv.legacy_attributes.genetic_material_id
    inner join product360-datasets.performance.PlotObservationsV1 as obs
        on obs.midas_plot_id = plot.midas_plot_id

where
    # ts.trial_year = 2022
      ts.trial_year = 2023
    
and ts.crop_name ='Corn'
and ts.trial_type = 'Yield Trials'
and ts.pipeline_function = 'Breeding'
        and ts.experiment_type_name = 'Research'
        and ts.experiment_stage_ref_id in ('P4', 'CM')
and ts.harvest_type ='Grain'
and field.breeding_location.geopolitical_location.geoadmL0 in ('United States of America', 'Canada')
and obs.observation_ref_cd in ('YLD_BE', 'MST_BE')"
#and ts.set_name = 'NCB_1NF001' "

get.plot.data <- DBI::dbGetQuery(con, get.plot.data.query)
#write.csv(get.plot.data, 'NA_Corn_P4_CM_Plot_Yield_2022_CSW.csv', row.names =FALSE)
write.csv(get.plot.data, 'NA_Corn_P4_CM_Plot_Yield_2023_CSW.csv', row.names =FALSE)
###########################################################################################################
# get product segment and location rmetc info
loc.query <- "SELECT distinct crop, experiment_pipeline_function, experiment_type, planting_year, field_id, L0_name country, L1_name State, L2_name County,
    planting_date, harvest_date, previous_crop, tillage_method, is_irrigated, yield_be_mean, yield_level, harvest_population,
    ew, product_segment, location_rm, actual_rm, td_ecw, relative_planting_date 
 FROM `location360-datasets.environmental_data_cube.global_banding_criteria` 
where planting_year in (2021, 2022)
and experiment_pipeline_function in ('Breeding', 'Technology Development')
and experiment_type in ('Research', 'Technology Development')
and l0_name in ('United States of America', 'Canada')
and crop in ('Corn', 'Soybeans')
and business_region = 'NA'"
loc.df <- DBI::dbGetQuery(con, loc.query)
write.csv(loc.df,"na_corn_soy_loc_rm_segment_2021_2022_BigQuery.csv",row.names= FALSE)

s3write_using(loc.df, FUN = write.csv, bucket = "bay-breeding-np-nadit-635590664227",
              object = "projects/nabd/commercial_report/corn/inputfiles/commercial_2022/na_corn_soy_loc_rm_segment_2021_2022_BigQuery.csv",
              row.names= FALSE)
#######################################################################################################
plot.df <- fread("NA_Corn_P4_CM_Plot_Yield_2022_CSW.csv")
#uom.conv <- fread("Metric_To_English_UOM_Coversions_MIDAS.csv")

#uom.conv.corn.soy <- unique(uom.conv[CROP %in% c('Corn', 'Soybeans'), list(CROP, METRIC_UOM_ID, ENG_UOM_ID, METRIC_UOM, ENGLISH_UOM, CONVERSION_FACTOR)])
# CROP, METRIC_UOM_ID, ENG_UOM_ID, METRIC_UOM, ENGLISH_UOM, CONVERSION_FACTOR
# Soybeans	135331840	1385745154048	Kilograms/Hectare	Bushels(60#)/Acre	0.01486965203
# Soybeans	169934848	1385745154048	Quintals/Hectare	Bushels(60#)/Acre	1.48700535611
# Corn	169934848	169869312	Quintals/Hectare	Bushels(56#)/Acre	1.59322002440
# Corn	675349228093441	675347884539905	Quintals/Hectare/Moisture Percent	Bushels(56#)/Acre/Moisture Percent	1.59322002440


# get lot data by pedigree
plot.df1 <- unique(plot.df[REP_isMapped == 'TRUE' 
                           & REP_isRejected == 'FALSE' 
                           & REP_isAbandoned == 'FALSE' 
                           & PLT_isPlotDeactivated == 'FALSE'
                           & OBS_isDeactivated == 'FALSE'
                           & OBS_isDsrDeactivated == 'FALSE'
                           & pedigree_name != 'FILLER'
                           & crop == 'Corn'
                           & experiment_type_name == "Research" 
                           & experiment_stage_ref_id %in% c('P4', 'CM')
                           & OBS_observationRefCd %in% c('YLD_BE', 'MST_BE'),
                           list(crop, trial_year, test_set_id, experiment_type_name, experiment_stage_ref_id, program_ref_id, test_set_name,
                                ENTRY_NUMBER, REP_repetitionNumber, track_intent_description, midas_field_id, FIELD_name, 
                                Country, State, County, FIELD_Location, field_latitude, field_longitude,
                                plot_id, OBS_observationRefCd, OBS_numValue, midas_uom_id, pedigree_name)
                           ])


plot.df1[, Eng_numValue := ifelse(crop =='Corn' & midas_uom_id == 169934848, OBS_numValue*1.59322002440,
                                  ifelse(crop =='Soybeans' & midas_uom_id == 169934848, OBS_numValue*1.48700535611, OBS_numValue))]

plot.df1 <- plot.df1[substr(track_intent_description, 1, 8) %in% c("BR-YH-ST", "BR-YH-NR", 'BR-YH-SP', 'BR-YH-SY', 'BR-YH-MS') | track_intent_description == ""]

# calculate mean yield by set and field and pedigree
yld.data <- plot.df1[, ENTRY_MEAN := mean(Eng_numValue, na.rm = TRUE), by = c('test_set_id', 'midas_field_id', 'pedigree_name', 'OBS_observationRefCd')]
setnames(yld.data, c('pedigree_name', 'experiment_type_name', 'trial_year', 'field_latitude', 'field_longitude', 'Country', 'State', 'County', 'FIELD_name', 'FIELD_Location', 'OBS_observationRefCd'), 
         c('PEDIGREE_NAME', 'EXPER_TYPE_NAME', 'PLANTING_YEAR', 'FIELD_LATITUDE', 'FIELD_LONGITUDE', 'COUNTRY', 'STATE', 'COUNTY', 'FIELD_NAME', 'FIELD_LOC', 'OBSRVTN_REF_CD'))

colnames(yld.data) <- toupper(colnames(yld.data))

# write.csv(results,"na_all_crops_r_p1_cm_entry_mean_2020.csv",row.names= FALSE)
s3write_using(yld.data, FUN = write.csv, bucket = "bay-breeding-np-nadit-635590664227",
              # object = "projects/nabd/commercial_report/entry_mean_data/na_corn_r_p4_cm_plot_mean_2022.csv",
              object = "projects/nabd/commercial_report/entry_mean_data/na_corn_r_p4_cm_plot_mean_2023.csv",
              
              row.names= FALSE)



**********************************


head(get.plot.data)
# A tibble: 0 x 49
# … with 49 variables: crop <chr>, trial_year <chr>, test_set_season <chr>,
#   trial_type <chr>, test_set_id <chr>, program_ref_id <chr>,
#   pipeline_function <chr>, test_set_name <chr>,
#   experiment_stage_ref_id <chr>, experiment_type_name <chr>,
#   harvest_type <chr>, set_rm <dbl>, test_set_entry_id <chr>,
#   ENTRY_NUMBER <chr>, REP_repetitionNumber <chr>, REP_isRejected <lgl>,
#   REP_isAbandoned <lgl>, REP_isRelinquished <lgl>,
#   REP_relinquishmentDate <dttm>, REP_isMapped <lgl>,
#   track_intent_description <chr>, FIELD_year <chr>, midas_field_id <chr>,
#   FIELD_name <chr>, planting_date <chr>, harvest_date <chr>,
#   is_irrigated <lgl>, previous_crop <chr>, tillage_method <chr>,
#   location_ref_id <chr>, location_name <chr>, Country <chr>, State <chr>,
#   County <chr>, FIELD_Location <chr>, field_latitude <dbl>,
#   field_longitude <dbl>, plot_id <chr>, PLT_plotNumber <chr>,
#   PLT_isPlotDeactivated <lgl>, PLT_deactivatedReason <chr>,
#   OBS_observationRefCd <chr>, OBS_numValue <dbl>, midas_uom_id <chr>,
#   OBS_observationRepetition <chr>, OBS_isDeactivated <lgl>,
#   OBS_isDsrDeactivated <lgl>, GERMPLASM_ID <chr>, pedigree_name <chr>
