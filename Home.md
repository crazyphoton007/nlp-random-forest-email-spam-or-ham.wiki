setkey(trait_dt, crop, questioncode)
setkey(entry_dt_trait_0, crops, questioncode)

missing_in_trait_dt <- trait_dt[!entry_dt_trait_0, nomatch=0L]
unique(missing_in_trait_dt[, .(crop, questioncode)])


setkey(unit_dt, crop, region, uomcode)
setkey(entry_dt_trait_0, crops, region, uomcode)

missing_in_unit_dt <- unit_dt[!entry_dt_trait_0, nomatch=0L]
unique(missing_in_unit_dt[, .(crop, region, uomcode)])
