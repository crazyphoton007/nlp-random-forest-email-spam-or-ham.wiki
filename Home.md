setkey(unit_dt, region)
setkey(entry_dt_trait_0, region)

missing_in_unit_dt <- unit_dt[!entry_dt_trait_0]
print(unique(missing_in_unit_dt[, .(crop, region)]))

missing_in_entry_dt_trait_0 <- entry_dt_trait_0[!unit_dt]
print(unique(missing_in_entry_dt_trait_0[, .(crops, region)]))
