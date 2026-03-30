

### This script focuses on disaggregated labour and income analysis


##
est_multiplier_type_effects_disagg <- function(InputData,  InputAllList,
                                               InputZMatList, InputRowVar,
                                               ModelType, ConstrVariable,
                                               CommodityToIncluded, InputOutputEffect,
                                               InputGDPEffect, InputIncomeEffect){
  
  
  multiplier_mat <- est_multiplier_effects(InputData, InputAllList,
                                           InputZMatList, InputRowVar,
                                           ModelType, ConstrVariable,
                                           CommodityToIncluded, InputOutputEffect,
                                           InputGDPEffect, InputIncomeEffect)
  
  
  dataVal <- as.data.frame(multiplier_mat) %>%
    tibble::rownames_to_column(var = "variables") %>%
    dplyr::as_tibble()
  
  
}



est_mult_effects_disagg <- function(InputData, InputAllList, InputZMatList, InputRowVar, CommodityToIncluded, InputOutputEffect, InputGDPEffect, InputIncomeEffect){
  
  constr_lst <- c('UnConstrained', 'Constrained')
  
  data_merge <- NULL
  
  for (constr in constr_lst){
    
    if(constr == 'UnConstrained'){
      
      print('UnConstrained')
      
      df_mult_mat_constr <- est_multiplier_type_effects_disagg(InputData, InputAllList, InputZMatList,
                                                        InputRowVar, constr,
                                                        'None',
                                                        CommodityToIncluded, InputOutputEffect,
                                                        InputGDPEffect, InputIncomeEffect)
      
      data_merge <- dplyr::bind_rows(data_merge,
                                     df_mult_mat_constr %>%
                                       dplyr::mutate(constr_variable = 'None',
                                                     constr_type = constr)
      )
      
      
    } else if(constr == 'Constrained'){
      
      print('Constrained')
      
      for (commodity in CommodityToIncluded){
        
        df_mult_mat_constr <- est_multiplier_type_effects_disagg(InputData, InputAllList, InputZMatList,
                                                          InputRowVar, constr,
                                                          commodity,
                                                          CommodityToIncluded, InputOutputEffect,
                                                          InputGDPEffect, InputIncomeEffect)
        
        data_merge <- dplyr::bind_rows(data_merge,
                                       df_mult_mat_constr %>%
                                         dplyr::mutate(constr_variable = commodity,
                                                       constr_type = constr)
        )
        
      }
      
    }
    
  }
  
  return(data_merge)
  
}


df_mult_effects_const_disagg <- est_mult_effects_disagg(df_sam, all_lst, zmat_lst, row_var, com_lst, act_lst, fac_lst, hhd_lst)

df_mult_effects_const_disagg



df_multiplier_unconstr_income <- df_mult_effects_const_disagg %>% 
  dplyr::filter(constr_type == 'UnConstrained',
                variables   %in% c(hhd_lst)) %>% #, hhd_lst
  dplyr::select(-constr_variable, -constr_type) %>% 
  dplyr::select(all_of(c('variables', com_lst))) %>% 
  tibble::column_to_rownames(var = "variables") %>%
  as.matrix() %>% 
  round(digits = 3) %>% 
  t() %>% 
  as.data.frame() %>% 
  tibble::rownames_to_column(var = "variables")  %>% 
  dplyr::left_join(df_multiplier_unconstr %>% 
                     dplyr::select(Commodity, variables, GDP) %>% 
                     dplyr::distinct(),
                   by = c('variables')) %>% 
  dplyr::select(variables, Commodity, GDP, all_of(hhd_lst)) %>% 
  dplyr::arrange(-GDP)

df_multiplier_unconstr_income



df_multiplier_unconstr_labour <- df_mult_effects_const_disagg %>% 
  dplyr::filter(constr_type == 'UnConstrained',
                variables   %in% c(fac_lst)) %>% #, hhd_lst
  dplyr::select(-constr_variable, -constr_type) %>% 
  dplyr::select(all_of(c('variables', com_lst))) %>% 
  tibble::column_to_rownames(var = "variables") %>%
  as.matrix() %>% 
  round(digits = 3) %>% 
  t() %>% 
  as.data.frame() %>% 
  tibble::rownames_to_column(var = "variables")  %>% 
  dplyr::left_join(df_multiplier_unconstr %>% 
                     dplyr::select(Commodity, variables, GDP) %>% 
                     dplyr::distinct(),
                   by = c('variables')) %>% 
  dplyr::select(variables, Commodity, GDP, flab_n, flab_p, flab_s) %>% 
  dplyr::arrange(-GDP)

df_multiplier_unconstr_labour




