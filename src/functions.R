


assign_non_farmed_species_biomass <- function(this_df){
  
  this_surplus_production_group <- this_df %>% filter(is.na(avg_tonnes_per_farm))
  
  if(nrow(this_surplus_production_group>0)){
    
    this_surplus_production <- this_surplus_production_group %>% .$lost_catch_totals
    
    this_max_value <- this_df %>% filter(!is.na(avg_tonnes_per_farm)) %>% .$lost_catch_totals %>% max()
    
    this_max_group <- this_df %>% filter(lost_catch_totals == this_max_value) %>% .$species_group
    
    this_new_df <- this_df %>% 
      mutate(adj_production = case_when(species_group == this_max_group ~ lost_catch_totals+this_surplus_production,
                                        species_group %in% this_surplus_production_group$species_group ~ 0,
                                        TRUE ~ lost_catch_totals))
    
    
    return(this_new_df %>% pull(adj_production))
    
    
  } else {
    
    return(this_df %>% pull(lost_catch_totals))
  }
  
}
  



  
  
  

  

  




