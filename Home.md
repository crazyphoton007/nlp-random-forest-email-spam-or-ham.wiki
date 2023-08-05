common_cols <- intersect(names(unit_dt), names(entry_dt_trait_0))
print(common_cols)


setkey(unit_dt, crop, region, unit_new)
setkey(entry_dt_trait_0, crops, region, unit_new)

missing_in_unit_dt <- unit_dt[!entry_dt_trait_0]
unique(missing_in_unit_dt[, .(crop, region, unit_new)])
