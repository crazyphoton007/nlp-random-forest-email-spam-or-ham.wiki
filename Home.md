first_merge <- merge(entry_dt_trait_0, trait_dt, by.x=c("crops","questioncode"), by.y=c("crop","questioncode"))

soybeans_uomcodes <- unique(first_merge[first_merge$crops == 'Soybeans',]$uomcode)
corn_uomcodes <- unique(first_merge[first_merge$crops == 'Corn',]$uomcode)

****************
soybeans_match <- unique(unit_dt[unit_dt$unit_old %in% soybeans_uomcodes,]$unit_old)
corn_match <- unique(unit_dt[unit_dt$unit_old %in% corn_uomcodes,]$unit_old)

if(length(soybeans_match) == 0 || length(corn_match) == 0) {
    missing_data <- data.frame(
        region = "NA",  # replace with appropriate region or a vector of regions if multiple
        crop = c(rep("Soybeans", length(soybeans_uomcodes)), rep("Corn", length(corn_uomcodes))),
        unit_old = c(soybeans_uomcodes, corn_uomcodes)
        # Add any other necessary columns here and fill with appropriate values.
    )

    unit_dt <- rbind(unit_dt, missing_data)
}


*************
second_merge <- merge(first_merge, unit_dt, by.x=c("region","crops","uomcode"), by.y=c("region","crop","unit_old"))
second_merge[,value:=round(value*adjustment,2)]
entry_dt_trait_1 <- second_merge
