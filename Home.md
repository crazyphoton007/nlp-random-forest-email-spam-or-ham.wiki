missing_in_trait_dt <- trait_dt[!interaction(trait_dt$crop, trait_dt$questioncode) %in% interaction(entry_dt_trait_0$crops, entry_dt_trait_0$questioncode), ]
unique(missing_in_trait_dt[c("crop", "questioncode")])



missing_in_unit_dt <- unit_dt[!interaction(unit_dt$crop, unit_dt$region, unit_dt$uomcode) %in% interaction(entry_dt_trait_0$crops, entry_dt_trait_0$region, entry_dt_trait_0$uomcode), ]
unique(missing_in_unit_dt[c("crop", "region", "uomcode")])
