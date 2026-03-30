
# This script is for running the SAM Multiplier Model

## --- Load packages --- ##
options(tidyverse.quiet = TRUE)
library(tidyverse)


# ## Read the model code into this script ##
source("./src/sam_code/implementation_of_sam_multiplier_models.R")


## -- Get the modified 2019 Social Accounting Matrix data -- ##
file_location_of_modified_sam_2019 <- "./data/output/zam_2019_modified_sams_aggr.xlsx"

readxl::excel_sheets(path = file_location_of_modified_sam_2019)

extract_sam_data <- function(InputFile, InputSheet){
  
  dataVal <- readxl::read_excel(InputFile, # excel sheet with the modified SAM
                                sheet = InputSheet, # an excel sheet in the modified SAM file
                                col_names = TRUE) %>%
    dplyr::select(!all_of(c('a_nucl', 'c_nucl', 'a_gdst', 'c_gdst'))) %>% 
    dplyr::filter(!variables %in% c('a_nucl', 'c_nucl', 'a_gdst', 'c_gdst')) %>% 
    replace(is.na(.), 0)
  
}

df_sam <- extract_sam_data(file_location_of_modified_sam_2019,
                           "CCG Energy Focused")
df_sam

colnames(df_sam)

## -- Key variables that need to defined -- ##

row_var <- c("variables")
com_lst <- colnames(df_sam)[stringr::str_starts(colnames(df_sam), "c_")] # a list of all the commodities in the SAM
act_lst <- colnames(df_sam)[stringr::str_starts(colnames(df_sam), "a_")] # a list of all the activities in the SAM
trc_lst <- c("trc")
hhd_lst <- colnames(df_sam)[stringr::str_starts(colnames(df_sam), "hhd")] # a list of all the activities in the SAM
exogenous_all_lst <- c("trc",  "ent", "gov", "s_i", "row", "dstk") # a list of all the exogenous variables in the SAM
exo_lst <- c("gov", "s_i", "row", "dstk") # a list of all the exogenous variables in the SAM
fac_lst <- c("flab_n", "flab_p", "flab_s", "flnd", "fcap") # a list of all the factors
taxes_dir_lst <- c("d_tax") # a list of all the taxes in the SAM
taxes_indir_lst <- c("e_tax", "m_tax", "s_tax") # a list of all the taxes in the SAM
taxes_lst <- c(taxes_dir_lst, taxes_indir_lst) # a list of all the taxes in the SAM
gdp_lst <- c(fac_lst, taxes_indir_lst) # a list of all the factors and taxes in the SAM
income_lst <- colnames(df_sam)[stringr::str_starts(colnames(df_sam), "hh")] # a list of all the household categories in the SAM

fdem_lst <- c(hhd_lst, exo_lst)
fdem_lst

ent_lst <- c("ent")
ent_lst

zmat_lst <- c(row_var, act_lst, com_lst, trc_lst, fac_lst, ent_lst, hhd_lst)
zmat_lst

pm_mat_lst <- c(row_var, act_lst, com_lst, trc_lst)
pm_mat_lst

all_lst <- c(zmat_lst, exo_lst)
all_lst


## Estimate the GDP using the SAM
df_gdp <- est_gdp(df_sam, com_lst, act_lst, fac_lst, 
                  taxes_indir_lst, income_lst, 'gov', 
                  c('s_i', 'dstk'), 'row')
df_gdp


## -- Get General Matrices -- ##


#######

est_mult_effects <- function(InputData, InputAllList, InputZMatList, InputRowVar, CommodityToIncluded, InputOutputEffect, InputGDPEffect, InputIncomeEffect){
  
  constr_lst <- c('UnConstrained', 'Constrained')
  
  data_merge <- NULL
  
  for (constr in constr_lst){
    
    if(constr == 'UnConstrained'){
      
      print('UnConstrained')
      
      df_mult_mat_constr <- est_multiplier_type_effects(InputData, InputAllList, InputZMatList,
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
        
        df_mult_mat_constr <- est_multiplier_type_effects(InputData, InputAllList, InputZMatList,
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
  
  return(data_merge %>% 
           dplyr::arrange(multiplier_type))
  
}


df_mult_effects_const<- est_mult_effects(df_sam, all_lst, zmat_lst, row_var, com_lst, act_lst, fac_lst, hhd_lst)

df_mult_effects_const


## Model comparisons loop
est_mult_effects_model_comparions_loop <- function(InputData, 
                                                   InputAllList,
                                                   InputZMatList, 
                                                   InputExoList,
                                                   InputRowVar,
                                                   ModelType,
                                                   ShockType,
                                                   ExoToIncluded,
                                                   ShockValue,
                                                   CommodityToIncluded,
                                                   InputOutputEffect,
                                                   InputGDPEffect, 
                                                   InputIncomeEffect,
                                                   
                                                   InputActList
                                                   ){
  
  data_merge <- NULL
  
  for(act in InputActList){
    
    for(com in CommodityToIncluded){
      
      df_multiplier <- est_multiplier_effects_model_comparions(InputData, 
                                                               InputAllList,
                                                               InputZMatList, 
                                                               InputExoList,
                                                               InputRowVar, 
                                                               ModelType,
                                                               act,
                                                               ShockType,
                                                               com, 
                                                               ExoToIncluded,
                                                               ShockValue, 
                                                               CommodityToIncluded,
                                                               InputOutputEffect,
                                                               InputGDPEffect, 
                                                               InputIncomeEffect)
      
      data_merge <- dplyr::bind_rows(data_merge,
                                     df_multiplier %>%
                                       dplyr::mutate(constr_variable = act,
                                                     shock_variable = com,
                                                     shock = ShockValue,
                                                     shock_type = ShockType
                                       )
      )
      
      
    }
    
  }
  
  return(data_merge)
  
}


df_mult_comp_loop_abs <- est_mult_effects_model_comparions_loop(df_sam,
                                                                all_lst,
                                                                zmat_lst,
                                                                exo_lst,
                                                                row_var,
                                                                'Constrained',
                                                                'Absolute',
                                                                c('ROW'),
                                                                1,
                                                                com_lst,
                                                                act_lst,
                                                                fac_lst,
                                                                hhd_lst,
                                                                act_lst)

df_mult_comp_loop_abs




####### Plots #######

## get comparisons data
sam_variables_files <- "./data/input/sam/sam_comparisons.xlsx"

df_sam_variables <- readxl::read_excel(sam_variables_files, #paste0(data_file_path, sam_variables_files),
                                       sheet = "combined", col_names = TRUE)

df_sam_variables


df_mapping_var <- df_sam_variables %>% 
  dplyr::filter(!is.na(ccg_var_vDec23)) %>% 
  dplyr::select(var_recode = aggregare_ccg_sam, general_name) %>% 
  
  dplyr::mutate(category_name = stringr::str_replace(var_recode, 'a\\_', ""),
                category_name = stringr::str_replace(category_name, 'c\\_', ""),
                category_name = stringr::str_to_title(category_name)
                )

df_mapping_var


df_comparsions <- df_mult_comp_loop_abs %>% 
  dplyr::filter(variables %in% c('GDP', 'Income', 'Output', 'total demand'),
                shock_type == "Absolute") %>% 
  dplyr::mutate(delta_perc = delta_diff/unconstr_delta)

df_comparsions

df_comparsions2 <- df_mult_effects_const %>% 
  dplyr::filter(multiplier_type   %in% c('GDP', 'Income', 'Output', 'total demand'))

df_comparsions2

unique(df_comparsions$constr_variable )


###

plt_gdp <- df_comparsions %>%
  dplyr::select(variables, unconstr_delta, shock_variable) %>% 
  dplyr::arrange(unconstr_delta) %>%
  # dplyr::distinct() %>% 
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(description = category_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('shock_variable' = 'var_recode')) %>% 
  dplyr::distinct() %>% 
  dplyr::filter(variables %in% c('GDP')) %>%
  ggplot2::ggplot() +
  geom_col(aes(x = forcats::fct_reorder(description, unconstr_delta),
               y = unconstr_delta)) + 
  labs(x = "Commodities", y = 'Multiplier') +
  ggtitle("GDP",
          subtitle = " ") +
  coord_flip()

plt_gdp



plt_income <- df_comparsions %>%
  dplyr::select(variables, unconstr_delta, shock_variable) %>% 
  dplyr::arrange(unconstr_delta) %>%
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(description = category_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('shock_variable' = 'var_recode')) %>% 
  dplyr::distinct() %>% 
  
  
  dplyr::filter(variables %in% c('Income')) %>%
  ggplot2::ggplot() +
  geom_col(aes(x = forcats::fct_reorder(description, unconstr_delta),
               y = unconstr_delta)) + 
  labs(x = "Commodities", y = 'Multiplier') +
  ggtitle("Household Income",
          subtitle = " ") +
  coord_flip()

plt_income



plt_output <- df_comparsions %>%
  dplyr::select(variables, unconstr_delta, shock_variable) %>% 
  dplyr::arrange(unconstr_delta) %>% 
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(description = category_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('shock_variable' = 'var_recode')) %>% 
  dplyr::distinct() %>% 
  dplyr::filter(variables %in% c('Output')) %>%
  # # dplyr::full_join(df_sam_variable_names,
  # #                  by = c('commodity' = 'variable_code')) %>% 
  
  ggplot2::ggplot() +
  geom_col(aes(x = forcats::fct_reorder(description, unconstr_delta),
               y = unconstr_delta)) + 
  labs(x = "Commodities", y = 'Multiplier') +
  ggtitle("Output",
          subtitle = " ") +
  coord_flip()

plt_output



plt_tot_demand <- df_comparsions %>%
  dplyr::select(variables, unconstr_delta, shock_variable) %>% 
  dplyr::arrange(unconstr_delta) %>%
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(description = category_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('shock_variable' = 'var_recode')) %>% 
  dplyr::distinct() %>% 
  dplyr::filter(variables %in% c('total demand')) %>%
  ggplot2::ggplot() +
  geom_col(aes(x = forcats::fct_reorder(description, unconstr_delta),
               y = unconstr_delta)) + 
  labs(x = "Commodities", y = 'Multiplier') +
  ggtitle("Total Demand",
          subtitle = " ") +
  coord_flip()

plt_tot_demand




### Importance of a constraint

plt_constr_gdp <- df_comparsions %>%
  dplyr::select(variables, delta_perc, constr_variable, shock_variable) %>% 
  dplyr::arrange(delta_perc) %>%
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(description = category_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('constr_variable' = 'var_recode')) %>% 
  dplyr::distinct() %>% 
  dplyr::filter(variables %in% c('GDP')) %>%
  dplyr::arrange(constr_variable ) %>% 
  
  dplyr::group_by(variables, constr_variable, description) %>%
  dplyr::summarise(mean_values = mean(delta_perc, na.rm = TRUE),
                   sd_values = sd(delta_perc, na.rm = TRUE),
                   .groups = "drop") %>% 
  
  ggplot2::ggplot(aes(forcats::fct_reorder(description, -mean_values),
                      y = mean_values,
                      ymin = mean_values - sd_values,
                      ymax = mean_values + sd_values)) +
  geom_point(size = 1.5) +
  labs(x = "Activities", y = 'Impact of Supply Constraint of an Activity') +
  ggtitle("GDP",
          subtitle = " ") +
  coord_flip()

plt_constr_gdp




plt_constr_income <- df_comparsions %>%
  dplyr::select(variables, delta_perc, constr_variable, shock_variable) %>% 
  dplyr::arrange(delta_perc) %>%
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(description = category_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('constr_variable' = 'var_recode')) %>% 
  dplyr::distinct() %>% 
  dplyr::filter(variables %in% c('Income')) %>%
  
  
  dplyr::group_by(variables, constr_variable, description) %>%
  dplyr::summarise(mean_values = mean(delta_perc, na.rm = TRUE),
                   sd_values = sd(delta_perc, na.rm = TRUE),
                   .groups = "drop") %>% 
  
  ggplot2::ggplot(aes(forcats::fct_reorder(description, -mean_values),
                      y = mean_values,
                      ymin = mean_values - sd_values,
                      ymax = mean_values + sd_values)) +
  geom_point(size = 1.5) +
  labs(x = "Activities", y = 'Impact of Supply Constraint of an Activity') +
  ggtitle("Household Income",
          subtitle = " ") +
  coord_flip()

plt_constr_income




plt_constr_output <- df_comparsions %>%
  dplyr::select(variables, delta_perc, constr_variable, shock_variable) %>% 
  dplyr::arrange(delta_perc) %>%
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(description = category_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('constr_variable' = 'var_recode')) %>% 
  dplyr::distinct() %>% 
  dplyr::filter(variables %in% c('Output')) %>%
  
  
  dplyr::group_by(variables, constr_variable, description) %>%
  dplyr::summarise(mean_values = mean(delta_perc, na.rm = TRUE),
                   sd_values = sd(delta_perc, na.rm = TRUE),
                   .groups = "drop") %>% 
  
  ggplot2::ggplot(aes(forcats::fct_reorder(description, -mean_values),
                      y = mean_values,
                      ymin = mean_values - sd_values,
                      ymax = mean_values + sd_values)) +
  geom_point(size = 1.5) +
  labs(x = "Activities", y = 'Impact of Supply Constraint of an Activity') +
  ggtitle("Output",
          subtitle = " ") +
  coord_flip()

plt_constr_output


plt_constr_tot_demand <- df_comparsions %>%
  dplyr::select(variables, delta_perc, constr_variable, shock_variable) %>% 
  dplyr::arrange(delta_perc) %>%
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(description = category_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('constr_variable' = 'var_recode')) %>% 
  dplyr::distinct() %>% 
  dplyr::filter(variables %in% c('total demand')) %>%
  
  
  dplyr::group_by(variables, constr_variable, description) %>%
  dplyr::summarise(mean_values = mean(delta_perc, na.rm = TRUE),
                   sd_values = sd(delta_perc, na.rm = TRUE),
                   .groups = "drop") %>% 
  
  ggplot2::ggplot(aes(forcats::fct_reorder(description, -mean_values),
                      y = mean_values,
                      ymin = mean_values - sd_values,
                      ymax = mean_values + sd_values)) +
  geom_point(size = 1.5) +
  labs(x = "Activities", y = 'Impact of Supply Constraint of an Activity') +
  ggtitle("Total Demand",
          subtitle = " ") +
  coord_flip()

plt_constr_tot_demand



###


df_multiplier_unconstr <- df_mult_effects_const %>% 
  dplyr::filter(constr_type == 'UnConstrained',
                multiplier_type   %in% c('GDP', 'Income', 'Output')) %>% 
  dplyr::select(-constr_variable, -constr_type) %>% 
  tibble::column_to_rownames(var = "multiplier_type") %>%
  as.matrix() %>% 
  round(digits = 3) %>% 
  t() %>% 
  as.data.frame() %>% 
  tibble::rownames_to_column(var = "variables") %>% 
  dplyr::select(c('variables', 'GDP', 'Output', 'Income')) %>% 
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(Commodity = general_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('variables' = 'var_recode')) %>% 
  dplyr::select(c('variables', 'Commodity', 'GDP', 'Output', 'Income')) %>% 
  dplyr::arrange(-Income)


df_multiplier_unconstr



df_multiplier_constr_act <- df_comparsions %>%
  dplyr::group_by(multiplier = variables, constr_variable) %>%
  dplyr::summarise(mean_values = mean(delta_perc, na.rm = TRUE),
                   sd_values = sd(delta_perc, na.rm = TRUE),
                   .groups = "drop") %>% 
  dplyr::mutate(mean_values = round(mean_values, digits = 3),
                sd_values = round(sd_values, digits = 3)) %>%
  dplyr::left_join(df_mapping_var %>% 
                     dplyr::select(Commodity = general_name, var_recode) %>% 
                     dplyr::distinct(),
                   by = c('constr_variable' = 'var_recode')) %>% 
  dplyr::select(multiplier, constr_variable, Commodity, mean_values, sd_values) %>%
  dplyr::arrange(multiplier, mean_values)


df_multiplier_constr_act



#### ---- End of Script ---- ####
