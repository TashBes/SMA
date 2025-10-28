####################################################################################
##
## Script name: sma ecosystem overlap
##
## Purpose of script: get the percentage overlap of ecosystems with sma's
##
## Author: Natasha Besseling
##
## Date Created: 2024-12-11
##
##
## Notes:
##   
##
#####################################################################################
### packages & functions

require(tidyverse)
require(sf)
library(createDB)

#####################################################################################
### Settings
year <- "2023"
sma_fl <- "^SMA.shp$"


#####################################################################################
##import data

### SMA's

sma <- st_read(dir("data", sma_fl, full.names = T, recursive = T)) %>% 
  mutate(sma_area_km2 = units::drop_units(units::set_units(st_area(geometry), "km^2")))



## MEM
##connect to database
con <- sql_con("mem_dwh")

mem <- st_read(dsn = con,
               query = paste("SELECT 
               dim_ecosystem.ecosystem_type,
               ecosystem_functional_type_getl3,
               eco_extent_km2,
               threat_status,
               protection_level,
               dim_poly.geometry,
               iucn_fg_getl3

               FROM join_tbl
               LEFT JOIN dim_ecosystem
               ON  join_tbl.fk_ecosystem_id = dim_ecosystem.pk_ecosystem_id

               LEFT JOIN dim_poly
               ON  dim_poly.pk_poly_id = join_tbl.fk_poly_id

               LEFT JOIN dim_release
               ON  dim_release.pk_release_id = join_tbl.fk_release_id

               LEFT JOIN dim_realm
               ON  dim_realm.pk_realm_id = join_tbl.fk_realm_id

               LEFT JOIN dim_efg
               ON  dim_efg.pk_efg_id = join_tbl.fk_efg_id

               LEFT JOIN dim_protection_level
               ON  dim_protection_level.pk_protection_level_id = join_tbl.fk_protection_level_id

               LEFT JOIN dim_threat_status
               ON  dim_threat_status.pk_threat_status_id = join_tbl.fk_threat_status_id

               LEFT JOIN dim_habitat
               ON  dim_habitat.pk_habitat_id = join_tbl.fk_habitat_id

               LEFT JOIN dim_poly_colour
               ON  dim_poly_colour.pk_poly_colour_id = join_tbl.fk_poly_colour_id

               LEFT JOIN dim_iucn_fg
               ON  dim_iucn_fg.pk_iucn_fg_id = join_tbl.fk_iucn_fg_id

               WHERE dim_release.release_year =", paste(year),
                             "AND dim_ecosystem.ecosystem_type != 'unknown'
               AND cross_realm_code != 'Estuary_Coast_None' ")) ##removes estuaries

DBI::dbDisconnect(con)

mem <- mem %>%
  group_by(ecosystem_type, ecosystem_functional_type_getl3,
           protection_level, threat_status,
           iucn_fg_getl3, eco_extent_km2) %>% #
  summarise(geometry = st_union(geometry)) %>%
  st_cast(to = "MULTIPOLYGON") %>% 
  st_transform(crs = st_crs(sma))


################################################################################
##which sma's fall into which ecosystems

ggplot()+
  geom_sf(data = mem)+
  geom_sf(data = sma)

  
## calculate the area of each ecosystem in the sma's
sma_eco <- st_intersection(sma, mem) 

sma_eco_perc <- sma_eco %>% 
  mutate(eco_sma_overlap_km2 = units::drop_units(units::set_units(st_area(geometry), "km^2"))) %>% 
  mutate(eco_overlap_km2_div_area_of_sma = (eco_sma_overlap_km2/sma_area_km2)*100)%>% 
  mutate(eco_overlap_km2_div_area_of_eco = (eco_sma_overlap_km2/eco_extent_km2)*100) %>% 
  st_drop_geometry() %>% 
  select(Name, ecosystem_type, ecosystem_functional_type_getl3, protection_level, 
         threat_status, sma_area_km2, eco_extent_km2, eco_sma_overlap_km2, 
         eco_overlap_km2_div_area_of_sma, eco_overlap_km2_div_area_of_eco ) %>% 
  arrange(Name)
  


write.csv(sma_eco_perc, "outputs/sma_eco_overlap.csv")





#####################################################################################

