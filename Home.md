merge(entry_dt_trait_0, trait_dt, by.x=c("crops","questioncode"), by.y=c("crop","questioncode"))


merge(..., unit_dt, by.x=c("region","crops","uomcode"), by.y=c("region","crop","unit_old"))


setkey(unit_dt, region)
setkey(entry_dt_trait_0, region)

missing_in_unit_dt <- unit_dt[!entry_dt_trait_0]
print(unique(missing_in_unit_dt[, .(crop, region)]))

missing_in_entry_dt_trait_0 <- entry_dt_trait_0[!unit_dt]
print(unique(missing_in_entry_dt_trait_0[, .(crops, region)]))
