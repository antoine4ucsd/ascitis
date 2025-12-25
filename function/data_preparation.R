#Clear existing data and graphics
# rm(list=ls())
# graphics.off()
#Load Hmisc library
library(Hmisc)
library(here)

hex_to_rgba <- function(hex, alpha = 1) {
        rgb <- col2rgb(hex) / 255
        sprintf("rgba(%d,%d,%d,%.2f)", rgb[1]*255, rgb[2]*255, rgb[3]*255, alpha)
}
coerce_to_reference_class <- function(df_target, df_reference) {
        common_vars <- intersect(names(df_target), names(df_reference))
        
        for (var in common_vars) {
                ref_class <- class(df_reference[[var]])[1]
                
                if (!inherits(df_target[[var]], ref_class)) {
                        df_target[[var]] <- switch(ref_class,
                                                   "character" = as.character(df_target[[var]]),
                                                   "factor"    = as.factor(df_target[[var]]),
                                                   "numeric"   = as.numeric(df_target[[var]]),
                                                   "integer"   = as.integer(df_target[[var]]),
                                                   "logical"   = as.logical(df_target[[var]]),
                                                   df_target[[var]]  # fallback if unrecognized
                        )
                }
        }
        
        return(df_target)
}

# hm_data=read_xlsx(here("/Users/antoinechaillon/Dropbox/_who/_ascite/_codes/data/heavymetal/NCDC SOKOTO RESULT 2025.xlsx"),sheet = "SOKOTO BLOOD CLEANED")
# hm_refs=read_xlsx(here("/Users/antoinechaillon/Dropbox/_who/_ascite/_codes/data/heavymetal/NCDC SOKOTO RESULT 2025.xlsx"),sheet = "REFERENCE VALUES")
# hm_refs <- hm_refs|>janitor::clean_names()|>
#         dplyr::mutate(name=tolower(heavymetals))
# saveRDS(hm_refs,here("data","hm_refs.RDS"))
# 
# head(hm_data)
# hm_data_cleaned<- hm_data|>janitor::clean_names()|>
#         dplyr::mutate(across(-c(s_n,sample_id),as.numeric))|>
#   mutate(
#     redcapID = str_replace(sample_id, "^C0", "CO"),
#     redcapID = str_trim(redcapID, side = "both")
#   )
# saveRDS(hm_data_cleaned,here("data","hm_data.RDS"))


# alkaloid_df<- read_xlsx("/Users/antoinechaillon/Dropbox/_who/_ascite/_codes/data/alkaloid.nodup.xlsx",sheet = "alkaloid.nodup")
# alkaloid_data <- alkaloid_df[,1:5] |>
#   mutate(
#     redcapID = str_replace(redcapID, "^C0", "CO"),
#     redcapID = str_trim(redcapID, side = "both")
#   )|>
#         dplyr::filter(!is.na(redcapID))|>
#         dplyr::rename(alkaloid_level=value)|>
#         dplyr::rename(lab_type=type)
# saveRDS(alkaloid_data,here("data","alkaloid_data.RDS"))



data_postprocessing <- function(cases_in, controls_in){
        
        data_redcap <- cases_in
        
        data_control <- controls_in
        # Extract variable labels as a named list
        value_labels <- lapply(data_redcap, function(x) {
                if (inherits(x, "labelled")) attr(x, "labels") else NULL
        })
        var_labels <- sapply(data_redcap, function(x) attr(x, "label"))
        # Remove 'labelled' class from both
        data_redcap_clean <- data_redcap %>%
                mutate(cohort = "cases")%>%
                unlabel()
        
        data_control_clean <- data_control %>%
                unlabel() %>%
                mutate(cohort = "controls")
        
        data_control_clean <- coerce_to_reference_class(data_control_clean, data_redcap_clean)
        # Step 3: Safe combine
        data_cc <- bind_rows(data_control_clean, data_redcap_clean)
        
        # Step 5: Reapply value labels
        for (var in names(value_labels)) {
                if (!is.null(value_labels[[var]]) && var %in% names(data_cc)) {
                        data_cc[[var]] <- labelled(data_cc[[var]], labels = value_labels[[var]])
                }
        }
        
        # Step 6: Reapply variable labels
        for (var in names(var_labels)) {
                if (!is.null(var_labels[[var]]) && var %in% names(data_cc)) {
                        attr(data_cc[[var]], "label") <- var_labels[[var]]
                }
        }
        
        data_cc<- data_cc |>
                dplyr::mutate(
                        redcapID = str_replace(pid, "^C0", "CO"),
                        redcapID = str_trim(redcapID, side = "both"))|>
                dplyr::relocate(redcapID,.after = pid)|>
                dplyr::relocate(cohort,.after = pid)|>
                dplyr::left_join(alkaloid_data,by="redcapID")|>
                dplyr::relocate(lab_id,.after=redcapID)|>
                dplyr::relocate(lab_type,.after=redcapID)|>
                dplyr::relocate(alkaloid_level,.after=redcapID)|>
                dplyr::relocate(confidence,.after=redcapID)|>
                dplyr::mutate(alkaloid_level=case_when(record_id=="4833-297"~NA,
                                                       .default =alkaloid_level ))
        data_cc
}

process_hm<- function(data_in,hm_in){
        data_cc_hm<- data_in|>dplyr::select(record_id,redcapID,pid,cohort)|>distinct()|>
                dplyr::left_join(hm_in,by="redcapID")|>
                dplyr::filter(!is.na(sample_id))
        data_cc_hm
        
}


import_redcap_data <- function(token_list, uri){
        # init empty data frame
        data_out <- data.frame()
        
        # get datasets for each language, convert to character due to format issues,
        # combine and get type at the end
        for(i in 1:length(token_list)){
                # get tokens and langauge
                token <- token_list[i]
                lang  <- names(token_list[i])
                
                # get data
                data_tmp <- redcap_read_oneshot(
                        redcap_uri = uri, 
                        token = token,
                        export_data_access_groups = TRUE,
                        guess_type = FALSE,
                        export_checkbox_label = FALSE
                )$data |>
                        mutate(language = lang)
                
                # append
                data_out <- data_out |> bind_rows(data_tmp)
        }
        
        # get data type
        data_out <- data_out |> type_convert()
        
        return(data_out)
}


process_controls <- function(data_in) {
        # Read data
        data <- data_in #read.csv(csv_path, stringsAsFactors = FALSE)
        #Setting Labels
        
        label(data$record_id) = "Record ID"
        label(data$redcap_data_access_group) = "Data Access Group"
        label(data$c_latitude) = "Latitude:"
        label(data$c_longitude) = "Longitude:"
        label(data$c_hosp_id) = "Health facility ID"
        label(data$c_hosp_name) = "Health facility name"
        label(data$c_ad_country) = "Country"
        label(data$c_ad_state) = "State"
        label(data$c_ad_lga_so) = "Local Government Area"
        label(data$c_ad_lga_za) = "Local Government Area"
        label(data$c_pid) = "Participant ID"
        label(data$c_case_id) = "Case ID"
        label(data$c_pid_mr) = "Participant ID recorded on the patients medical record"
        label(data$c_pid_lab) = "Participant ID recorded on the patients lab records/tests"
        label(data$c_date_hosp_admit) = "Date of admission/arrival at facility"
        label(data$c_consent) = "Informed consent obtained from the parents of patients OR assent from children over the age of 12 years"
        label(data$c_sex) = "Sex"
        label(data$c_age) = "Age"
        label(data$c_race) = "Race"
        label(data$c_weight) = "Weight"
        label(data$c_muac) = "MUAC (Mid-upper arm circumference)"
        label(data$c_sx_fever) = "Fever"
        label(data$c_sx_sweat) = "Sweating or chills (day or night)"
        label(data$c_sx_gi_tract) = "Any problem of gastrointestinal tract"
        label(data$c_sx_abdo_distention) = "Abdominal distention"
        label(data$c_sx_abdo_distention_d) = ".. duration"
        label(data$c_sx_vomit) = "Vomiting"
        label(data$c_sx_vomit_blood) = "...with blood"
        label(data$c_sx_diarrhoea) = "Diarrhoea"
        label(data$c_sx_blood_stool) = "Blood in stool"
        label(data$c_sx_pale_stool) = "Pale stool"
        label(data$c_sx_abdo_pain) = "Abdominal pain"
        label(data$c_sx_anorexia) = "Loss of appetite"
        label(data$c_sx_ex_salivation) = "Excessive salivation"
        label(data$c_sx_brain) = "Any neurological problems"
        label(data$c_sx_alt_consciousness) = "Altered level of consciousness"
        label(data$c_sx_seizures) = "Seizures"
        label(data$c_sx_numbness) = "Numbness"
        label(data$c_sx_tingling) = "Tingling of extremities"
        label(data$c_sx_musculoskeletal) = "Any muscle or bone problem"
        label(data$c_sx_msk_cramps) = "Muscle cramps"
        label(data$c_sx_fatigue) = "Fatigue or malaise"
        label(data$c_sx_myalgia) = "Muscle pain or aching"
        label(data$c_sx_chest) = "Any chest problem"
        label(data$c_sx_cough) = "Cough"
        label(data$c_sx_cough_sputum) = "...with sputum"
        label(data$c_sx_cough_blood) = "...with blood"
        label(data$c_sx_dyspnoea) = "Breathlessness"
        label(data$c_sx_acute_wheeze) = "Wheeze"
        label(data$c_sx_ent) = "Any ear, nose or throat problem"
        label(data$c_sx_oral_pain) = "Pain in mouth"
        label(data$c_sx_sore_throat) = "Sore throat"
        label(data$c_sx_rhinorrhea) = "Runny nose"
        label(data$c_sx_swallow) = "Swallowing problem"
        label(data$c_sx_dysphagia) = "Difficult swallow"
        label(data$c_sx_odynophagia) = "Painful swallow"
        label(data$c_sx_eye) = "Any eye problem"
        label(data$c_sx_ocular_pain) = "Pain or redness in the eye"
        label(data$c_ch_hx_premature) = "Born prematurely (< 37 weeks gestation)"
        label(data$c_ch_hx_lbw) = "Born at low birth weight (< 2.5 kg)"
        label(data$c_dx_cong_anom) = "Congenital anomaly"
        label(data$c_dx_ch_cong_anom_spec) = "please specify:"
        label(data$c_dx_heart) = "Chronic heart disease"
        label(data$c_dx_lung) = "Chronic lung disease"
        label(data$c_dx_neuro) = "Chronic neurologic condition"
        label(data$c_dx_liver) = "Chronic liver disease"
        label(data$c_dx_kidney) = "Chronic kidney disease"
        label(data$c_dx_diabetes) = "Diabetes"
        label(data$c_dx_hemato) = "Hematological Disorders"
        label(data$c_dx_hemato_sickle_cell) = "Sickle cell disease"
        label(data$c_dx_hemato_thalassaemia) = "Thalassaemia"
        label(data$c_dx_hemato_g6p_def) = "G6P deficiency"
        label(data$c_dx_hemato_gald) = "Haemochromatosis (GALD) - neonatal"
        label(data$c_dx_hiv) = "HIV"
        label(data$c_dx_hiv_art) = "...prescribed ART"
        label(data$c_dx_tb) = "Tuberculosis (active)"
        label(data$c_dx_tb_site) = ".. site "
        label(data$c_dx_cancer) = "Cancer"
        label(data$c_dx_cancer_chemo) = "Cancer treated with chemotherapy"
        label(data$c_dx_cancer_chemo_current) = "Cancer with chemotherapy ongoing"
        label(data$c_dx_cancer_radio) = "Cancer treated with radiotherapy"
        label(data$c_dx_immune) = "Other immunosuppressive condition"
        label(data$c_ch_vac_hepa) = "Hepatitis A vaccine"
        label(data$c_ch_vac_hepb) = "Hepatitis B vaccine"
        label(data$c_vac_rotavirus) = "Rotavirus"
        label(data$c_vac_ipv) = "IPV"
        label(data$c_vac_mmr) = "Mumps and Rubella (MMR)"
        label(data$c_vac_bcg) = "BCG"
        label(data$c_vac_yellow_fever) = "Yellow fever"
        label(data$c_paracetamol) = "Paracetamol/acetaminophen"
        label(data$c_paracetamol_dose) = "Dose"
        label(data$c_paracetamol_unit) = "Unit"
        label(data$c_paracetamol_frequency) = "Frequency"
        label(data$c_paracetamol_units) = "Route"
        label(data$c_paracetamol_duration) = "Total duration"
        label(data$c_allergy_med) = "Allergy medicine"
        label(data$c_allergy_med_dose) = "Dose"
        label(data$c_allergy_med_unit) = "Unit"
        label(data$c_allergy_med_frequency) = "Frequency"
        label(data$c_allergy_med_units) = "Route"
        label(data$c_allergy_med_duration) = "Total duration"
        label(data$c_aspirin) = "Aspirin"
        label(data$c_aspirin_dose) = "Dose"
        label(data$c_aspirin_unit) = "Unit"
        label(data$c_aspirin_frequency) = "Frequency"
        label(data$c_aspirin_units) = "Route"
        label(data$c_aspirin_duration) = "Total duration"
        label(data$c_cough_med) = "Cough Medicine"
        label(data$c_cough_med_dose) = "Dose"
        label(data$c_cough_med_unit) = "Unit"
        label(data$c_cough_med_frequency) = "Frequency"
        label(data$c_cough_med_units) = "Route"
        label(data$c_cough_med_duration) = "Total duration"
        label(data$c_ibuprofen) = "Ibuprofen"
        label(data$c_ibuprofen_dose) = "Dose"
        label(data$c_ibuprofen_unit) = "Unit"
        label(data$c_ibuprofen_frequency) = "Frequency"
        label(data$c_ibuprofen_units) = "Route"
        label(data$c_ibuprofen_duration) = "Total duration"
        label(data$c_hx_abx) = "Antibiotics"
        label(data$c_hx_abx_typ) = "Type:"
        label(data$c_hx_abx_tx_typ) = "Type of therapy:"
        label(data$c_hx_abx_dose) = "Dose"
        label(data$c_hx_abx_unit) = "Unit"
        label(data$c_hx_abx_frequency) = "Frequency"
        label(data$c_hx_abx_units) = "Route"
        label(data$c_hx_abx_duration) = "Total duration"
        label(data$c_herbal_med) = "Herbal medicine/naturopathic/homeopathic medicine"
        label(data$c_herbal_med_dose) = "Dose"
        label(data$c_herbal_med_unit) = "Unit"
        label(data$c_herbal_med_frequency) = "Frequency"
        label(data$c_herbal_med_units) = "Route"
        label(data$c_herbal_med_duration) = "Total duration"
        label(data$c_other_med) = "Other medications"
        label(data$c_other_med_s) = "specify"
        label(data$c_exp_water_so) = "What is the main source of drinking water?"
        label(data$c_exp_water_so_1) = "Please specify:"
        label(data$c_exp_water_so_2) = "Please specify:"
        label(data$c_exp_water_so_3) = "Please specify:"
        label(data$c_exp_water) = "Any problem or exposure to different water prior to symptom onset"
        label(data$c_exp_soil_sand) = "Does the patient frequently handle or come in contact with soil or sand?"
        label(data$c_exp_personal_prod) = "Did the patient or household member start using any new personal care products (e.g. soaps, lotions) prior to symptom onset?"
        label(data$c_exp_smoke_house) = "Does anyone smoke cigarettes or tobacco inside the building where you sleep (do not include yourself)?"
        label(data$c_exp_smoke_work) = "Does anyone smoke cigarettes or tobacco inside any building where you work or spend other time?"
        label(data$c_exp_household_n) = "What is the number of houses inhabitants "
        label(data$c_exp_rooms_n) = "What is the number of rooms used for sleeping"
        label(data$c_exp_floor_material) = "House flooring construction material "
        label(data$c_exp_cook_typ) = "Please specify the cookstove type"
        label(data$c_exp_cook_fuel_typ) = "What is the main type of fuel or energy source does it use?"
        label(data$c_occ_head_household) = "Occupation of the head of household"
        label(data$c_ed_head_household) = "Highest level of education completed by the head of household"
        label(data$c_toilet_access) = "Access to a latrine or toilet"
        label(data$c_toilet_access_typ) = "Type of latrine or toilet"
        label(data$c_health_beh) = "Health seeking behaviour"
        label(data$c_exp_household_ill) = "Any new illnesses or infections in household members or other close contacts prior to symptom onset"
        label(data$c_exp_school) = "Attendance to in-person school or day care prior to symptom onset"
        label(data$c_exp_school_outbreak) = "Any outbreaks reported by school or day care prior to symptom onset"
        label(data$c_exp_travel) = "Any national or overseas trip prior to symptom onset"
        label(data$c_exp_travel_illness) = "During the trip, did the child get sick?"
        label(data$c_exp_anims_w) = "Any contact with wild animals at the time of the illness"
        label(data$c_exp_anim_s) = "Any contact with stray animals"
        label(data$c_exp_anim_bite) = "Any animal bite/scracth prior to symptoms onset"
        label(data$c_exp_anim_pet) = "Do you keep any animals as pets or domestic animals"
        label(data$c_exp_anim_pet_typ) = "What type of animals do you keep as pets/domestic animals "
        label(data$c_bread) = "Any type of bread"
        label(data$c_oatmeal) = "Oatmeal"
        label(data$c_wheat_germ) = "Wheat germ"
        label(data$c_couscous) = "Couscous"
        label(data$c_pasta) = "Any pasta (on average)"
        label(data$c_groundnut_flour) = "Groundnut flour"
        label(data$c_rice_any) = "Rice (any)"
        label(data$c_sugar) = "Sugar"
        label(data$c_honey) = "Honey"
        label(data$c_veg_oil) = "Vegetable oil (any type, including margarine)"
        label(data$c_nuts) = "Any Nuts (including groundnuts)"
        label(data$c_beans_chickp_lentils) = "Beans, chickpeas or lentils"
        label(data$c_veg_exclude_potatoes) = "Any vegetables (excluding potatoes)"
        label(data$c_leafy_veg) = "Green leafy vegetables (e.g. lettuce, spinach, cassava leaves)"
        label(data$c_maize_corn) = "Maize (corn)"
        label(data$c_potatoes_any) = "Potatoes (any forms)"
        label(data$c_sweet_potato) = "Sweet potato"
        label(data$c_fruits_any) = "Fresh fruits (any)"
        label(data$c_black_tea) = "Black tea"
        label(data$c_herbal_infus) = "Other herbal infusions"
        label(data$c_red_meat_domestic) = "Any red meat from domestic animals (e.g. beef, veal, lamb, pork)"
        label(data$c_red_meat_game) = "Any red meat from game animal"
        label(data$c_poultry) = "Any poultry"
        label(data$c_fish_seafood) = "Any fish or seafood (fresh, tinned, smoked, etc)"
        label(data$c_eggs) = "Eggs (any, on average)"
        label(data$c_milk_liquid_cow_goat) = "Milk as liquid (from cow or goat)"
        label(data$c_milk_powder) = "Milk powder"
        label(data$c_milk_products) = "Other milk products (e.g. cheese, butter, cream)"
        label(data$c_soya) = "Soya"
        label(data$module_1_complete) = "Complete?"
        label(data$c_arsenic) = "Arsenic"
        label(data$c_arsenic_spc) = "..specify"
        label(data$c_arsenic_source) = "Source"
        label(data$c_arsenic_units) = "Unit"
        label(data$c_arsenic_ppm) = "Arsenic"
        label(data$c_arsenic_micl) = "Arsenic"
        label(data$c_res_arsenic) = "Arsenic"
        label(data$c_boron) = "Boron"
        label(data$c_boron_source) = "Source"
        label(data$c_boron_units) = "Unit"
        label(data$c_boron_ppm) = "Boron"
        label(data$c_boron_micl) = "Boron"
        label(data$c_res_boron) = "Boron"
        label(data$c_cadmium) = "Cadmium"
        label(data$c_cadmium_source) = "Source"
        label(data$c_cadmium_units) = "Unit"
        label(data$c_cadmium_ppm) = "Cadmium"
        label(data$c_cadmium_micl) = "Cadmium"
        label(data$c_res_cadmium) = "Cadmium"
        label(data$c_chromium) = "Chromium"
        label(data$c_chromium_source) = "Source"
        label(data$c_chromium_units) = "Unit"
        label(data$c_chromium_ppm) = "Chromium"
        label(data$c_chromium_micl) = "Chromium"
        label(data$c_res_chromium) = "Chromium"
        label(data$c_cobalt) = "Cobalt"
        label(data$c_cobalt_source) = "Source"
        label(data$c_cobalt_units) = "Unit"
        label(data$c_cobalt_ppm) = "Cobalt"
        label(data$c_cobalt_micl) = "Cobalt"
        label(data$c_res_cobalt) = "Cobalt"
        label(data$c_copper) = "Copper"
        label(data$c_copper_source) = "Source"
        label(data$c_copper_units) = "Unit"
        label(data$c_copper_ppm) = "Copper"
        label(data$c_copper_micl) = "Copper"
        label(data$c_res_copper) = "Copper"
        label(data$c_lead) = "Lead"
        label(data$c_lead_source) = "Source"
        label(data$c_lead_units) = "Unit"
        label(data$c_lead_ppm) = "Lead"
        label(data$c_lead_micl) = "Lead"
        label(data$c_res_lead) = "Lead"
        label(data$c_manganese) = "Manganese"
        label(data$c_manganese_source) = "Source"
        label(data$c_manganese_units) = "Unit"
        label(data$c_manganese_ppm) = "Manganese"
        label(data$c_manganese_micl) = "Manganese"
        label(data$c_res_manganese) = "Manganese"
        label(data$c_mercury) = "Mercury"
        label(data$c_mercury_source) = "Source"
        label(data$c_mercury_units) = "Unit"
        label(data$c_mercury_ppm) = "Mercury"
        label(data$c_mercury_micl) = "Mercury"
        label(data$c_res_mercury) = "Mercury"
        label(data$c_nickel) = "Nickel"
        label(data$c_nickel_source) = "Source"
        label(data$c_nickel_units) = "Unit"
        label(data$c_nickel_ppm) = "Nickel"
        label(data$c_nickel_micl) = "Nickel"
        label(data$c_res_nickel) = "Nickel"
        label(data$c_zinc) = "Zinc"
        label(data$c_zinc_source) = "Source"
        label(data$c_zinc_units) = "Unit"
        label(data$c_zinc_ppm) = "Zinc"
        label(data$c_zinc_micl) = "Zinc"
        label(data$c_res_zinc) = "Zinc"
        label(data$module_2_complete) = "Complete?"
        #Setting Units
        
        
        #Setting Factors(will create new variable for factors)
        mapping_redcap_data_access_group = c(
                "sokoto" = "Sokoto",
                "zamfara" = "Zamfara"
        )
        data$redcap_data_access_group.factor = factor(data$redcap_data_access_group, levels = names(mapping_redcap_data_access_group), labels = mapping_redcap_data_access_group)
        
        mapping_c_ad_country = c(
                "1" = "Nigeria"
        )
        data$c_ad_country.factor = factor(data$c_ad_country, levels = names(mapping_c_ad_country), labels = mapping_c_ad_country)
        
        mapping_c_ad_state = c(
                "1" = "Abia",
                "2" = "Adamawa",
                "3" = "Akwa Ibom",
                "4" = "Anambra",
                "5" = "Bauchi",
                "6" = "Bayelsa",
                "7" = "Benue",
                "8" = "Borno",
                "9" = "Cross River",
                "10" = "Delta",
                "11" = "Ebonyi",
                "12" = "Edo",
                "13" = "Ekiti",
                "14" = "Enugu",
                "15" = "Gombe",
                "16" = "Imo",
                "17" = "Jigawa",
                "18" = "Kaduna",
                "19" = "Kano",
                "20" = "Katsina",
                "21" = "Kebbi",
                "22" = "Kogi",
                "23" = "Kwara",
                "24" = "Lagos",
                "25" = "Nasarawa",
                "26" = "Niger",
                "27" = "Ogun",
                "28" = "Ondo",
                "29" = "Osun",
                "30" = "Oyo",
                "31" = "Plateau",
                "32" = "Rivers",
                "33" = "Sokoto",
                "34" = "Taraba",
                "35" = "Yobe",
                "36" = "Zamfara"
        )
        data$c_ad_state.factor = factor(data$c_ad_state, levels = names(mapping_c_ad_state), labels = mapping_c_ad_state)
        
        mapping_c_ad_lga_so = c(
                "1" = "Binji",
                "2" = "Bodinga",
                "3" = "Dange Shuni",
                "4" = "Gada",
                "5" = "Goronyo",
                "6" = "Gudu",
                "7" = "Gwadabawa",
                "8" = "Illela",
                "9" = "Isa",
                "10" = "Kebbe",
                "11" = "Kware",
                "12" = "Rabah",
                "13" = "Sabon Birni",
                "14" = "Shagari",
                "15" = "Silame",
                "16" = "Sokoto North",
                "17" = "Sokoto South",
                "18" = "Tambuwal",
                "19" = "Tangaza",
                "20" = "Tureta",
                "21" = "Wamako",
                "22" = "Wurno",
                "23" = "Yabo"
        )
        data$c_ad_lga_so.factor = factor(data$c_ad_lga_so, levels = names(mapping_c_ad_lga_so), labels = mapping_c_ad_lga_so)
        
        mapping_c_ad_lga_za = c(
                "1" = "Anka",
                "2" = "Bakura",
                "3" = "Birnin Magaji/Kiyaw",
                "4" = "Bukkuyum",
                "5" = "Bungudu",
                "6" = "Chafe (Tsafe)",
                "7" = "Gummi",
                "8" = "Gusau",
                "9" = "Kaura Namoda",
                "10" = "Maradun",
                "11" = "Maru",
                "12" = "Shinkafi",
                "13" = "Talata Mafara",
                "14" = "Zurmi"
        )
        data$c_ad_lga_za.factor = factor(data$c_ad_lga_za, levels = names(mapping_c_ad_lga_za), labels = mapping_c_ad_lga_za)
        
        mapping_c_pid_mr = c(
                "1" = "Yes",
                "0" = "No"
        )
        data$c_pid_mr.factor = factor(data$c_pid_mr, levels = names(mapping_c_pid_mr), labels = mapping_c_pid_mr)
        
        mapping_c_pid_lab = c(
                "1" = "Yes",
                "0" = "No"
        )
        data$c_pid_lab.factor = factor(data$c_pid_lab, levels = names(mapping_c_pid_lab), labels = mapping_c_pid_lab)
        
        mapping_c_consent = c(
                "1" = "Yes",
                "0" = "No"
        )
        data$c_consent.factor = factor(data$c_consent, levels = names(mapping_c_consent), labels = mapping_c_consent)
        
        mapping_c_sex = c(
                "1" = "Male",
                "2" = "Female",
                "3" = "Intersex",
                "98" = "Unknown"
        )
        data$c_sex.factor = factor(data$c_sex, levels = names(mapping_c_sex), labels = mapping_c_sex)
        
        mapping_c_age = c(
                "1" = "0-6 days",
                "2" = "7-27 days",
                "3" = "28-182 days",
                "4" = "183-364 days",
                "5" = "1-4 years",
                "6" = "5-9 years",
                "7" = "10-14 years",
                "8" = "15-19 years",
                "9" = "20-24 years",
                "10" = "25-29 years",
                "11" = "30-34 years",
                "12" = "35-39 years",
                "13" = "40-44 years",
                "14" = "45-49 years",
                "15" = "50-54 years",
                "16" = "55-59 years",
                "17" = "60-64 years",
                "18" = "65-69 years",
                "19" = "70-74 years",
                "20" = "75-79 years",
                "21" = "80-84 years",
                "22" = "85-89 years",
                "23" = "90-94 years",
                "24" = "95-99 years",
                "25" = "100+ years",
                "98" = "Unknown"
        )
        data$c_age.factor = factor(data$c_age, levels = names(mapping_c_age), labels = mapping_c_age)
        
        mapping_c_race = c(
                "1" = "African/Black",
                "2" = "Arab",
                "3" = "Asian",
                "4" = "Hispanic/Latino",
                "5" = "Mixed Race",
                "6" = "White",
                "98" = "Unknown",
                "99" = "Other"
        )
        data$c_race.factor = factor(data$c_race, levels = names(mapping_c_race), labels = mapping_c_race)
        
        mapping_c_sx_fever = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_fever.factor = factor(data$c_sx_fever, levels = names(mapping_c_sx_fever), labels = mapping_c_sx_fever)
        
        mapping_c_sx_sweat = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_sweat.factor = factor(data$c_sx_sweat, levels = names(mapping_c_sx_sweat), labels = mapping_c_sx_sweat)
        
        mapping_c_sx_gi_tract = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_gi_tract.factor = factor(data$c_sx_gi_tract, levels = names(mapping_c_sx_gi_tract), labels = mapping_c_sx_gi_tract)
        
        mapping_c_sx_abdo_distention = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_abdo_distention.factor = factor(data$c_sx_abdo_distention, levels = names(mapping_c_sx_abdo_distention), labels = mapping_c_sx_abdo_distention)
        
        mapping_c_sx_vomit = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_vomit.factor = factor(data$c_sx_vomit, levels = names(mapping_c_sx_vomit), labels = mapping_c_sx_vomit)
        
        mapping_c_sx_vomit_blood = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_vomit_blood.factor = factor(data$c_sx_vomit_blood, levels = names(mapping_c_sx_vomit_blood), labels = mapping_c_sx_vomit_blood)
        
        mapping_c_sx_diarrhoea = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_diarrhoea.factor = factor(data$c_sx_diarrhoea, levels = names(mapping_c_sx_diarrhoea), labels = mapping_c_sx_diarrhoea)
        
        mapping_c_sx_blood_stool = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_blood_stool.factor = factor(data$c_sx_blood_stool, levels = names(mapping_c_sx_blood_stool), labels = mapping_c_sx_blood_stool)
        
        mapping_c_sx_pale_stool = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_pale_stool.factor = factor(data$c_sx_pale_stool, levels = names(mapping_c_sx_pale_stool), labels = mapping_c_sx_pale_stool)
        
        mapping_c_sx_abdo_pain = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_abdo_pain.factor = factor(data$c_sx_abdo_pain, levels = names(mapping_c_sx_abdo_pain), labels = mapping_c_sx_abdo_pain)
        
        mapping_c_sx_anorexia = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_anorexia.factor = factor(data$c_sx_anorexia, levels = names(mapping_c_sx_anorexia), labels = mapping_c_sx_anorexia)
        
        mapping_c_sx_ex_salivation = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_ex_salivation.factor = factor(data$c_sx_ex_salivation, levels = names(mapping_c_sx_ex_salivation), labels = mapping_c_sx_ex_salivation)
        
        mapping_c_sx_brain = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_brain.factor = factor(data$c_sx_brain, levels = names(mapping_c_sx_brain), labels = mapping_c_sx_brain)
        
        mapping_c_sx_alt_consciousness = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_alt_consciousness.factor = factor(data$c_sx_alt_consciousness, levels = names(mapping_c_sx_alt_consciousness), labels = mapping_c_sx_alt_consciousness)
        
        mapping_c_sx_seizures = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_seizures.factor = factor(data$c_sx_seizures, levels = names(mapping_c_sx_seizures), labels = mapping_c_sx_seizures)
        
        mapping_c_sx_numbness = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_numbness.factor = factor(data$c_sx_numbness, levels = names(mapping_c_sx_numbness), labels = mapping_c_sx_numbness)
        
        mapping_c_sx_tingling = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_tingling.factor = factor(data$c_sx_tingling, levels = names(mapping_c_sx_tingling), labels = mapping_c_sx_tingling)
        
        mapping_c_sx_musculoskeletal = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_musculoskeletal.factor = factor(data$c_sx_musculoskeletal, levels = names(mapping_c_sx_musculoskeletal), labels = mapping_c_sx_musculoskeletal)
        
        mapping_c_sx_msk_cramps = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_msk_cramps.factor = factor(data$c_sx_msk_cramps, levels = names(mapping_c_sx_msk_cramps), labels = mapping_c_sx_msk_cramps)
        
        mapping_c_sx_fatigue = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_fatigue.factor = factor(data$c_sx_fatigue, levels = names(mapping_c_sx_fatigue), labels = mapping_c_sx_fatigue)
        
        mapping_c_sx_myalgia = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_myalgia.factor = factor(data$c_sx_myalgia, levels = names(mapping_c_sx_myalgia), labels = mapping_c_sx_myalgia)
        
        mapping_c_sx_chest = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_chest.factor = factor(data$c_sx_chest, levels = names(mapping_c_sx_chest), labels = mapping_c_sx_chest)
        
        mapping_c_sx_cough = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_cough.factor = factor(data$c_sx_cough, levels = names(mapping_c_sx_cough), labels = mapping_c_sx_cough)
        
        mapping_c_sx_cough_sputum = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_cough_sputum.factor = factor(data$c_sx_cough_sputum, levels = names(mapping_c_sx_cough_sputum), labels = mapping_c_sx_cough_sputum)
        
        mapping_c_sx_cough_blood = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_cough_blood.factor = factor(data$c_sx_cough_blood, levels = names(mapping_c_sx_cough_blood), labels = mapping_c_sx_cough_blood)
        
        mapping_c_sx_dyspnoea = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_dyspnoea.factor = factor(data$c_sx_dyspnoea, levels = names(mapping_c_sx_dyspnoea), labels = mapping_c_sx_dyspnoea)
        
        mapping_c_sx_acute_wheeze = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_acute_wheeze.factor = factor(data$c_sx_acute_wheeze, levels = names(mapping_c_sx_acute_wheeze), labels = mapping_c_sx_acute_wheeze)
        
        mapping_c_sx_ent = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_ent.factor = factor(data$c_sx_ent, levels = names(mapping_c_sx_ent), labels = mapping_c_sx_ent)
        
        mapping_c_sx_oral_pain = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_oral_pain.factor = factor(data$c_sx_oral_pain, levels = names(mapping_c_sx_oral_pain), labels = mapping_c_sx_oral_pain)
        
        mapping_c_sx_sore_throat = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_sore_throat.factor = factor(data$c_sx_sore_throat, levels = names(mapping_c_sx_sore_throat), labels = mapping_c_sx_sore_throat)
        
        mapping_c_sx_rhinorrhea = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_rhinorrhea.factor = factor(data$c_sx_rhinorrhea, levels = names(mapping_c_sx_rhinorrhea), labels = mapping_c_sx_rhinorrhea)
        
        mapping_c_sx_swallow = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_swallow.factor = factor(data$c_sx_swallow, levels = names(mapping_c_sx_swallow), labels = mapping_c_sx_swallow)
        
        mapping_c_sx_dysphagia = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_dysphagia.factor = factor(data$c_sx_dysphagia, levels = names(mapping_c_sx_dysphagia), labels = mapping_c_sx_dysphagia)
        
        mapping_c_sx_odynophagia = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_odynophagia.factor = factor(data$c_sx_odynophagia, levels = names(mapping_c_sx_odynophagia), labels = mapping_c_sx_odynophagia)
        
        mapping_c_sx_eye = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_eye.factor = factor(data$c_sx_eye, levels = names(mapping_c_sx_eye), labels = mapping_c_sx_eye)
        
        mapping_c_sx_ocular_pain = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_sx_ocular_pain.factor = factor(data$c_sx_ocular_pain, levels = names(mapping_c_sx_ocular_pain), labels = mapping_c_sx_ocular_pain)
        
        mapping_c_ch_hx_premature = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_ch_hx_premature.factor = factor(data$c_ch_hx_premature, levels = names(mapping_c_ch_hx_premature), labels = mapping_c_ch_hx_premature)
        
        mapping_c_ch_hx_lbw = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_ch_hx_lbw.factor = factor(data$c_ch_hx_lbw, levels = names(mapping_c_ch_hx_lbw), labels = mapping_c_ch_hx_lbw)
        
        mapping_c_dx_cong_anom = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_cong_anom.factor = factor(data$c_dx_cong_anom, levels = names(mapping_c_dx_cong_anom), labels = mapping_c_dx_cong_anom)
        
        mapping_c_dx_ch_cong_anom_spec = c(
                "1" = "CNS (anencephaly, microcephaly, spina bifida, encephalocele, hydrocephalus, holoproscencephaly)",
                "2" = "Complex congenital heart disease (e.g., transposition or totally anomalous pulmonary venous connection, Tetralogy of Fallot)",
                "3" = "Extremely complex heart disease (e.g., functionally univentricular heart, hypoplastic left heart syndrome)",
                "4" = "Eye-Ear (Anophthalmia/ microphthalmia, Cataracts, anotia, microtia)",
                "5" = "Genitourinary (Hypospadias, Hermaphroditism, Phimosis, hypospadias, renal agenesis)",
                "6" = "GI (Gastroschisis, omphalocele, Diaphragmatic hernia, Atresia: choanal, esophageal, intestinal, biliary, rectal)",
                "7" = "Mild congenital heart disease (e.g., ventricular septal defect without an associated genetic syndrome)",
                "8" = "MSK (club foot, Limb deficiency, Reduction deformity upper limbs, Reduction deformity upper limbs, hip dysplasia)",
                "9" = "Oro-facial (cleft palate, cleft lip)",
                "10" = "Multiple",
                "99" = "Other",
                "98" = "Unknown"
        )
        data$c_dx_ch_cong_anom_spec.factor = factor(data$c_dx_ch_cong_anom_spec, levels = names(mapping_c_dx_ch_cong_anom_spec), labels = mapping_c_dx_ch_cong_anom_spec)
        
        mapping_c_dx_heart = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_heart.factor = factor(data$c_dx_heart, levels = names(mapping_c_dx_heart), labels = mapping_c_dx_heart)
        
        mapping_c_dx_lung = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_lung.factor = factor(data$c_dx_lung, levels = names(mapping_c_dx_lung), labels = mapping_c_dx_lung)
        
        mapping_c_dx_neuro = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_neuro.factor = factor(data$c_dx_neuro, levels = names(mapping_c_dx_neuro), labels = mapping_c_dx_neuro)
        
        mapping_c_dx_liver = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_liver.factor = factor(data$c_dx_liver, levels = names(mapping_c_dx_liver), labels = mapping_c_dx_liver)
        
        mapping_c_dx_kidney = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_kidney.factor = factor(data$c_dx_kidney, levels = names(mapping_c_dx_kidney), labels = mapping_c_dx_kidney)
        
        mapping_c_dx_diabetes = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_diabetes.factor = factor(data$c_dx_diabetes, levels = names(mapping_c_dx_diabetes), labels = mapping_c_dx_diabetes)
        
        mapping_c_dx_hemato = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_hemato.factor = factor(data$c_dx_hemato, levels = names(mapping_c_dx_hemato), labels = mapping_c_dx_hemato)
        
        mapping_c_dx_hemato_sickle_cell = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_hemato_sickle_cell.factor = factor(data$c_dx_hemato_sickle_cell, levels = names(mapping_c_dx_hemato_sickle_cell), labels = mapping_c_dx_hemato_sickle_cell)
        
        mapping_c_dx_hemato_thalassaemia = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_hemato_thalassaemia.factor = factor(data$c_dx_hemato_thalassaemia, levels = names(mapping_c_dx_hemato_thalassaemia), labels = mapping_c_dx_hemato_thalassaemia)
        
        mapping_c_dx_hemato_g6p_def = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_hemato_g6p_def.factor = factor(data$c_dx_hemato_g6p_def, levels = names(mapping_c_dx_hemato_g6p_def), labels = mapping_c_dx_hemato_g6p_def)
        
        mapping_c_dx_hemato_gald = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_hemato_gald.factor = factor(data$c_dx_hemato_gald, levels = names(mapping_c_dx_hemato_gald), labels = mapping_c_dx_hemato_gald)
        
        mapping_c_dx_hiv = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_hiv.factor = factor(data$c_dx_hiv, levels = names(mapping_c_dx_hiv), labels = mapping_c_dx_hiv)
        
        mapping_c_dx_hiv_art = c(
                "1" = "Yes",
                "0" = "No"
        )
        data$c_dx_hiv_art.factor = factor(data$c_dx_hiv_art, levels = names(mapping_c_dx_hiv_art), labels = mapping_c_dx_hiv_art)
        
        mapping_c_dx_tb = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_tb.factor = factor(data$c_dx_tb, levels = names(mapping_c_dx_tb), labels = mapping_c_dx_tb)
        
        mapping_c_dx_tb_site = c(
                "1" = "Pulmonary TB",
                "2" = "Gastrointestinal TB",
                "3" = "Genitourinary TB",
                "4" = "Laryngeal TB",
                "5" = "Meningitis TB",
                "6" = "Ocular TB",
                "7" = "Peritoneal TB",
                "8" = "Skeletal TB",
                "98" = "Unknown"
        )
        data$c_dx_tb_site.factor = factor(data$c_dx_tb_site, levels = names(mapping_c_dx_tb_site), labels = mapping_c_dx_tb_site)
        
        mapping_c_dx_cancer = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_cancer.factor = factor(data$c_dx_cancer, levels = names(mapping_c_dx_cancer), labels = mapping_c_dx_cancer)
        
        mapping_c_dx_cancer_chemo = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_cancer_chemo.factor = factor(data$c_dx_cancer_chemo, levels = names(mapping_c_dx_cancer_chemo), labels = mapping_c_dx_cancer_chemo)
        
        mapping_c_dx_cancer_chemo_current = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_cancer_chemo_current.factor = factor(data$c_dx_cancer_chemo_current, levels = names(mapping_c_dx_cancer_chemo_current), labels = mapping_c_dx_cancer_chemo_current)
        
        mapping_c_dx_cancer_radio = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_cancer_radio.factor = factor(data$c_dx_cancer_radio, levels = names(mapping_c_dx_cancer_radio), labels = mapping_c_dx_cancer_radio)
        
        mapping_c_dx_immune = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_dx_immune.factor = factor(data$c_dx_immune, levels = names(mapping_c_dx_immune), labels = mapping_c_dx_immune)
        
        mapping_c_ch_vac_hepa = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_ch_vac_hepa.factor = factor(data$c_ch_vac_hepa, levels = names(mapping_c_ch_vac_hepa), labels = mapping_c_ch_vac_hepa)
        
        mapping_c_ch_vac_hepb = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_ch_vac_hepb.factor = factor(data$c_ch_vac_hepb, levels = names(mapping_c_ch_vac_hepb), labels = mapping_c_ch_vac_hepb)
        
        mapping_c_vac_rotavirus = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_vac_rotavirus.factor = factor(data$c_vac_rotavirus, levels = names(mapping_c_vac_rotavirus), labels = mapping_c_vac_rotavirus)
        
        mapping_c_vac_ipv = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_vac_ipv.factor = factor(data$c_vac_ipv, levels = names(mapping_c_vac_ipv), labels = mapping_c_vac_ipv)
        
        mapping_c_vac_mmr = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_vac_mmr.factor = factor(data$c_vac_mmr, levels = names(mapping_c_vac_mmr), labels = mapping_c_vac_mmr)
        
        mapping_c_vac_bcg = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_vac_bcg.factor = factor(data$c_vac_bcg, levels = names(mapping_c_vac_bcg), labels = mapping_c_vac_bcg)
        
        mapping_c_vac_yellow_fever = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_vac_yellow_fever.factor = factor(data$c_vac_yellow_fever, levels = names(mapping_c_vac_yellow_fever), labels = mapping_c_vac_yellow_fever)
        
        mapping_c_paracetamol = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_paracetamol.factor = factor(data$c_paracetamol, levels = names(mapping_c_paracetamol), labels = mapping_c_paracetamol)
        
        mapping_c_paracetamol_units = c(
                "1" = "Oral",
                "2" = "Sublingual",
                "3" = "Buccal",
                "4" = "Rectal",
                "5" = "Topical",
                "6" = "Transdermal",
                "7" = "Inhalation",
                "8" = "Intramuscular (IM)",
                "9" = "Subcutaneous (SC or SQ)",
                "10" = "Intravenous (IV)",
                "11" = "Intradermal (ID)",
                "12" = "Intranasal",
                "13" = "Ophthalmic",
                "14" = "Otic",
                "98" = "Unknown"
        )
        data$c_paracetamol_units.factor = factor(data$c_paracetamol_units, levels = names(mapping_c_paracetamol_units), labels = mapping_c_paracetamol_units)
        
        mapping_c_allergy_med = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_allergy_med.factor = factor(data$c_allergy_med, levels = names(mapping_c_allergy_med), labels = mapping_c_allergy_med)
        
        mapping_c_allergy_med_units = c(
                "1" = "Oral",
                "2" = "Sublingual",
                "3" = "Buccal",
                "4" = "Rectal",
                "5" = "Topical",
                "6" = "Transdermal",
                "7" = "Inhalation",
                "8" = "Intramuscular (IM)",
                "9" = "Subcutaneous (SC or SQ)",
                "10" = "Intravenous (IV)",
                "11" = "Intradermal (ID)",
                "12" = "Intranasal",
                "13" = "Ophthalmic",
                "14" = "Otic",
                "98" = "Unknown"
        )
        data$c_allergy_med_units.factor = factor(data$c_allergy_med_units, levels = names(mapping_c_allergy_med_units), labels = mapping_c_allergy_med_units)
        
        mapping_c_aspirin = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_aspirin.factor = factor(data$c_aspirin, levels = names(mapping_c_aspirin), labels = mapping_c_aspirin)
        
        mapping_c_aspirin_units = c(
                "1" = "Oral",
                "2" = "Sublingual",
                "3" = "Buccal",
                "4" = "Rectal",
                "5" = "Topical",
                "6" = "Transdermal",
                "7" = "Inhalation",
                "8" = "Intramuscular (IM)",
                "9" = "Subcutaneous (SC or SQ)",
                "10" = "Intravenous (IV)",
                "11" = "Intradermal (ID)",
                "12" = "Intranasal",
                "13" = "Ophthalmic",
                "14" = "Otic",
                "98" = "Unknown"
        )
        data$c_aspirin_units.factor = factor(data$c_aspirin_units, levels = names(mapping_c_aspirin_units), labels = mapping_c_aspirin_units)
        
        mapping_c_cough_med = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_cough_med.factor = factor(data$c_cough_med, levels = names(mapping_c_cough_med), labels = mapping_c_cough_med)
        
        mapping_c_cough_med_units = c(
                "1" = "Oral",
                "2" = "Sublingual",
                "3" = "Buccal",
                "4" = "Rectal",
                "5" = "Topical",
                "6" = "Transdermal",
                "7" = "Inhalation",
                "8" = "Intramuscular (IM)",
                "9" = "Subcutaneous (SC or SQ)",
                "10" = "Intravenous (IV)",
                "11" = "Intradermal (ID)",
                "12" = "Intranasal",
                "13" = "Ophthalmic",
                "14" = "Otic",
                "98" = "Unknown"
        )
        data$c_cough_med_units.factor = factor(data$c_cough_med_units, levels = names(mapping_c_cough_med_units), labels = mapping_c_cough_med_units)
        
        mapping_c_ibuprofen = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_ibuprofen.factor = factor(data$c_ibuprofen, levels = names(mapping_c_ibuprofen), labels = mapping_c_ibuprofen)
        
        mapping_c_ibuprofen_units = c(
                "1" = "Oral",
                "2" = "Sublingual",
                "3" = "Buccal",
                "4" = "Rectal",
                "5" = "Topical",
                "6" = "Transdermal",
                "7" = "Inhalation",
                "8" = "Intramuscular (IM)",
                "9" = "Subcutaneous (SC or SQ)",
                "10" = "Intravenous (IV)",
                "11" = "Intradermal (ID)",
                "12" = "Intranasal",
                "13" = "Ophthalmic",
                "14" = "Otic",
                "98" = "Unknown"
        )
        data$c_ibuprofen_units.factor = factor(data$c_ibuprofen_units, levels = names(mapping_c_ibuprofen_units), labels = mapping_c_ibuprofen_units)
        
        mapping_c_hx_abx = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_hx_abx.factor = factor(data$c_hx_abx, levels = names(mapping_c_hx_abx), labels = mapping_c_hx_abx)
        
        mapping_c_hx_abx_typ = c(
                "1" = "PEN (Penicillins)",
                "2" = "CEP (Cephalosporins)",
                "3" = "MAC (Macrolides)",
                "4" = "TET (Tetracyclines)",
                "5" = "FLQ (Fluoroquinolones)",
                "6" = "AMG (Aminoglycosides)",
                "7" = "SUL (Sulfonamides)",
                "8" = "GLY (Glycopeptides)",
                "9" = "CARB (Carbapenems)",
                "10" = "MONO (Monobactams)",
                "11" = "LINC (Lincosamides)",
                "12" = "OXA (Oxazolidinones)",
                "13" = "NITRO (Nitrofurans)",
                "14" = "POLY (Polymyxins)"
        )
        data$c_hx_abx_typ.factor = factor(data$c_hx_abx_typ, levels = names(mapping_c_hx_abx_typ), labels = mapping_c_hx_abx_typ)
        
        mapping_c_hx_abx_tx_typ = c(
                "1" = "Empiric",
                "2" = "Empiric and Targeted",
                "3" = "Targeted",
                "98" = "Unknown"
        )
        data$c_hx_abx_tx_typ.factor = factor(data$c_hx_abx_tx_typ, levels = names(mapping_c_hx_abx_tx_typ), labels = mapping_c_hx_abx_tx_typ)
        
        mapping_c_hx_abx_units = c(
                "1" = "Oral",
                "2" = "Sublingual",
                "3" = "Buccal",
                "4" = "Rectal",
                "5" = "Topical",
                "6" = "Transdermal",
                "7" = "Inhalation",
                "8" = "Intramuscular (IM)",
                "9" = "Subcutaneous (SC or SQ)",
                "10" = "Intravenous (IV)",
                "11" = "Intradermal (ID)",
                "12" = "Intranasal",
                "13" = "Ophthalmic",
                "14" = "Otic",
                "98" = "Unknown"
        )
        data$c_hx_abx_units.factor = factor(data$c_hx_abx_units, levels = names(mapping_c_hx_abx_units), labels = mapping_c_hx_abx_units)
        
        mapping_c_herbal_med = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_herbal_med.factor = factor(data$c_herbal_med, levels = names(mapping_c_herbal_med), labels = mapping_c_herbal_med)
        
        mapping_c_herbal_med_units = c(
                "1" = "Oral",
                "2" = "Sublingual",
                "3" = "Buccal",
                "4" = "Rectal",
                "5" = "Topical",
                "6" = "Transdermal",
                "7" = "Inhalation",
                "8" = "Intramuscular (IM)",
                "9" = "Subcutaneous (SC or SQ)",
                "10" = "Intravenous (IV)",
                "11" = "Intradermal (ID)",
                "12" = "Intranasal",
                "13" = "Ophthalmic",
                "14" = "Otic",
                "98" = "Unknown"
        )
        data$c_herbal_med_units.factor = factor(data$c_herbal_med_units, levels = names(mapping_c_herbal_med_units), labels = mapping_c_herbal_med_units)
        
        mapping_c_other_med = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_other_med.factor = factor(data$c_other_med, levels = names(mapping_c_other_med), labels = mapping_c_other_med)
        
        mapping_c_exp_water_so = c(
                "1" = "Piped water",
                "2" = "Dug well",
                "3" = "Water from spring",
                "4" = "Rainwater",
                "5" = "Tanker truck",
                "6" = "Cart with small tank",
                "7" = "Surface water (river/dam/lake/pond/stream/canal/irrigation channel)",
                "99" = "Other"
        )
        data$c_exp_water_so.factor = factor(data$c_exp_water_so, levels = names(mapping_c_exp_water_so), labels = mapping_c_exp_water_so)
        
        mapping_c_exp_water_so_1 = c(
                "1" = "Piped into dwelling",
                "2" = "Piped to yard/plot",
                "3" = "Piped to neighbor",
                "4" = "Public tap/standpipe",
                "5" = "Tube well or borehole"
        )
        data$c_exp_water_so_1.factor = factor(data$c_exp_water_so_1, levels = names(mapping_c_exp_water_so_1), labels = mapping_c_exp_water_so_1)
        
        mapping_c_exp_water_so_2 = c(
                "1" = "Protected well",
                "2" = "Unprotected well"
        )
        data$c_exp_water_so_2.factor = factor(data$c_exp_water_so_2, levels = names(mapping_c_exp_water_so_2), labels = mapping_c_exp_water_so_2)
        
        mapping_c_exp_water_so_3 = c(
                "1" = "Protected spring",
                "2" = "Unprotected spring"
        )
        data$c_exp_water_so_3.factor = factor(data$c_exp_water_so_3, levels = names(mapping_c_exp_water_so_3), labels = mapping_c_exp_water_so_3)
        
        mapping_c_exp_water = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_water.factor = factor(data$c_exp_water, levels = names(mapping_c_exp_water), labels = mapping_c_exp_water)
        
        mapping_c_exp_soil_sand = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_soil_sand.factor = factor(data$c_exp_soil_sand, levels = names(mapping_c_exp_soil_sand), labels = mapping_c_exp_soil_sand)
        
        mapping_c_exp_personal_prod = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_personal_prod.factor = factor(data$c_exp_personal_prod, levels = names(mapping_c_exp_personal_prod), labels = mapping_c_exp_personal_prod)
        
        mapping_c_exp_smoke_house = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_smoke_house.factor = factor(data$c_exp_smoke_house, levels = names(mapping_c_exp_smoke_house), labels = mapping_c_exp_smoke_house)
        
        mapping_c_exp_smoke_work = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_smoke_work.factor = factor(data$c_exp_smoke_work, levels = names(mapping_c_exp_smoke_work), labels = mapping_c_exp_smoke_work)
        
        mapping_c_exp_rooms_n = c(
                "1" = "1 room",
                "2" = "2 rooms",
                "3" = "≥ 3 rooms",
                "98" = "Unknown"
        )
        data$c_exp_rooms_n.factor = factor(data$c_exp_rooms_n, levels = names(mapping_c_exp_rooms_n), labels = mapping_c_exp_rooms_n)
        
        mapping_c_exp_floor_material = c(
                "1" = "Dirt",
                "2" = "Concrete",
                "99" = "Others",
                "98" = "Unknown"
        )
        data$c_exp_floor_material.factor = factor(data$c_exp_floor_material, levels = names(mapping_c_exp_floor_material), labels = mapping_c_exp_floor_material)
        
        mapping_c_exp_cook_typ = c(
                "1" = "Electric cooker",
                "2" = "Solar cooker",
                "3" = "Gas cooker",
                "4" = "Liquid fuel cooker",
                "5" = "Solid fuel cooker",
                "6" = "Three stone stove / open fire",
                "99" = "Other",
                "98" = "Unknown"
        )
        data$c_exp_cook_typ.factor = factor(data$c_exp_cook_typ, levels = names(mapping_c_exp_cook_typ), labels = mapping_c_exp_cook_typ)
        
        mapping_c_exp_cook_fuel_typ = c(
                "1" = "Electric",
                "2" = "Solar",
                "3" = "Gas",
                "4" = "Liquid",
                "5" = "Solid",
                "6" = "Fire",
                "99" = "Other",
                "98" = "Unknown"
        )
        data$c_exp_cook_fuel_typ.factor = factor(data$c_exp_cook_fuel_typ, levels = names(mapping_c_exp_cook_fuel_typ), labels = mapping_c_exp_cook_fuel_typ)
        
        mapping_c_occ_head_household = c(
                "1" = "Health Care Worker",
                "2" = "Traditional Leader",
                "3" = "Religious Leader",
                "4" = "Student",
                "5" = "Farmer",
                "6" = "Mining",
                "7" = "Trader/Business",
                "8" = "Artisan",
                "9" = "Civil Servant",
                "10" = "Housewife",
                "11" = "Transporter/Driver",
                "12" = "Chemist",
                "13" = "Hunter",
                "14" = "Spiritual Healer",
                "15" = "Caregiver",
                "16" = "Health Worker",
                "99" = "Others",
                "98" = "Unknown"
        )
        data$c_occ_head_household.factor = factor(data$c_occ_head_household, levels = names(mapping_c_occ_head_household), labels = mapping_c_occ_head_household)
        
        mapping_c_ed_head_household = c(
                "1" = "No Education",
                "2" = "Primary",
                "3" = "Secondary",
                "4" = "Tertiary",
                "98" = "Unknown"
        )
        data$c_ed_head_household.factor = factor(data$c_ed_head_household, levels = names(mapping_c_ed_head_household), labels = mapping_c_ed_head_household)
        
        mapping_c_toilet_access = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_toilet_access.factor = factor(data$c_toilet_access, levels = names(mapping_c_toilet_access), labels = mapping_c_toilet_access)
        
        mapping_c_toilet_access_typ = c(
                "1" = "Pit Latrine",
                "2" = "Flush Toilet",
                "3" = "Open Defecation",
                "99" = "Other",
                "98" = "Unknown"
        )
        data$c_toilet_access_typ.factor = factor(data$c_toilet_access_typ, levels = names(mapping_c_toilet_access_typ), labels = mapping_c_toilet_access_typ)
        
        mapping_c_health_beh = c(
                "1" = "Clinic",
                "2" = "Traditional Healer",
                "3" = "Pharmacy",
                "99" = "Other",
                "98" = "Unknown"
        )
        data$c_health_beh.factor = factor(data$c_health_beh, levels = names(mapping_c_health_beh), labels = mapping_c_health_beh)
        
        mapping_c_exp_household_ill = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_household_ill.factor = factor(data$c_exp_household_ill, levels = names(mapping_c_exp_household_ill), labels = mapping_c_exp_household_ill)
        
        mapping_c_exp_school = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_school.factor = factor(data$c_exp_school, levels = names(mapping_c_exp_school), labels = mapping_c_exp_school)
        
        mapping_c_exp_school_outbreak = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_school_outbreak.factor = factor(data$c_exp_school_outbreak, levels = names(mapping_c_exp_school_outbreak), labels = mapping_c_exp_school_outbreak)
        
        mapping_c_exp_travel = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_travel.factor = factor(data$c_exp_travel, levels = names(mapping_c_exp_travel), labels = mapping_c_exp_travel)
        
        mapping_c_exp_travel_illness = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_travel_illness.factor = factor(data$c_exp_travel_illness, levels = names(mapping_c_exp_travel_illness), labels = mapping_c_exp_travel_illness)
        
        mapping_c_exp_anims_w = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_anims_w.factor = factor(data$c_exp_anims_w, levels = names(mapping_c_exp_anims_w), labels = mapping_c_exp_anims_w)
        
        mapping_c_exp_anim_s = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_anim_s.factor = factor(data$c_exp_anim_s, levels = names(mapping_c_exp_anim_s), labels = mapping_c_exp_anim_s)
        
        mapping_c_exp_anim_bite = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_anim_bite.factor = factor(data$c_exp_anim_bite, levels = names(mapping_c_exp_anim_bite), labels = mapping_c_exp_anim_bite)
        
        mapping_c_exp_anim_pet = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_exp_anim_pet.factor = factor(data$c_exp_anim_pet, levels = names(mapping_c_exp_anim_pet), labels = mapping_c_exp_anim_pet)
        
        mapping_c_exp_anim_pet_typ = c(
                "1" = "Milk cows or bulls",
                "2" = "Other cattle",
                "3" = "Horses, donkeys, or mules",
                "4" = "Goats",
                "5" = "Sheep",
                "6" = "Chickens or other poultry",
                "7" = "Pigs",
                "8" = "Camels",
                "9" = "Dogs or Cats",
                "99" = "Others"
        )
        data$c_exp_anim_pet_typ.factor = factor(data$c_exp_anim_pet_typ, levels = names(mapping_c_exp_anim_pet_typ), labels = mapping_c_exp_anim_pet_typ)
        
        mapping_c_bread = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_bread.factor = factor(data$c_bread, levels = names(mapping_c_bread), labels = mapping_c_bread)
        
        mapping_c_oatmeal = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_oatmeal.factor = factor(data$c_oatmeal, levels = names(mapping_c_oatmeal), labels = mapping_c_oatmeal)
        
        mapping_c_wheat_germ = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_wheat_germ.factor = factor(data$c_wheat_germ, levels = names(mapping_c_wheat_germ), labels = mapping_c_wheat_germ)
        
        mapping_c_couscous = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_couscous.factor = factor(data$c_couscous, levels = names(mapping_c_couscous), labels = mapping_c_couscous)
        
        mapping_c_pasta = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_pasta.factor = factor(data$c_pasta, levels = names(mapping_c_pasta), labels = mapping_c_pasta)
        
        mapping_c_groundnut_flour = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_groundnut_flour.factor = factor(data$c_groundnut_flour, levels = names(mapping_c_groundnut_flour), labels = mapping_c_groundnut_flour)
        
        mapping_c_rice_any = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_rice_any.factor = factor(data$c_rice_any, levels = names(mapping_c_rice_any), labels = mapping_c_rice_any)
        
        mapping_c_sugar = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_sugar.factor = factor(data$c_sugar, levels = names(mapping_c_sugar), labels = mapping_c_sugar)
        
        mapping_c_honey = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_honey.factor = factor(data$c_honey, levels = names(mapping_c_honey), labels = mapping_c_honey)
        
        mapping_c_veg_oil = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_veg_oil.factor = factor(data$c_veg_oil, levels = names(mapping_c_veg_oil), labels = mapping_c_veg_oil)
        
        mapping_c_nuts = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_nuts.factor = factor(data$c_nuts, levels = names(mapping_c_nuts), labels = mapping_c_nuts)
        
        mapping_c_beans_chickp_lentils = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_beans_chickp_lentils.factor = factor(data$c_beans_chickp_lentils, levels = names(mapping_c_beans_chickp_lentils), labels = mapping_c_beans_chickp_lentils)
        
        mapping_c_veg_exclude_potatoes = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_veg_exclude_potatoes.factor = factor(data$c_veg_exclude_potatoes, levels = names(mapping_c_veg_exclude_potatoes), labels = mapping_c_veg_exclude_potatoes)
        
        mapping_c_leafy_veg = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_leafy_veg.factor = factor(data$c_leafy_veg, levels = names(mapping_c_leafy_veg), labels = mapping_c_leafy_veg)
        
        mapping_c_maize_corn = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_maize_corn.factor = factor(data$c_maize_corn, levels = names(mapping_c_maize_corn), labels = mapping_c_maize_corn)
        
        mapping_c_potatoes_any = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_potatoes_any.factor = factor(data$c_potatoes_any, levels = names(mapping_c_potatoes_any), labels = mapping_c_potatoes_any)
        
        mapping_c_sweet_potato = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_sweet_potato.factor = factor(data$c_sweet_potato, levels = names(mapping_c_sweet_potato), labels = mapping_c_sweet_potato)
        
        mapping_c_fruits_any = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_fruits_any.factor = factor(data$c_fruits_any, levels = names(mapping_c_fruits_any), labels = mapping_c_fruits_any)
        
        mapping_c_black_tea = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_black_tea.factor = factor(data$c_black_tea, levels = names(mapping_c_black_tea), labels = mapping_c_black_tea)
        
        mapping_c_herbal_infus = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_herbal_infus.factor = factor(data$c_herbal_infus, levels = names(mapping_c_herbal_infus), labels = mapping_c_herbal_infus)
        
        mapping_c_red_meat_domestic = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_red_meat_domestic.factor = factor(data$c_red_meat_domestic, levels = names(mapping_c_red_meat_domestic), labels = mapping_c_red_meat_domestic)
        
        mapping_c_red_meat_game = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_red_meat_game.factor = factor(data$c_red_meat_game, levels = names(mapping_c_red_meat_game), labels = mapping_c_red_meat_game)
        
        mapping_c_poultry = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_poultry.factor = factor(data$c_poultry, levels = names(mapping_c_poultry), labels = mapping_c_poultry)
        
        mapping_c_fish_seafood = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_fish_seafood.factor = factor(data$c_fish_seafood, levels = names(mapping_c_fish_seafood), labels = mapping_c_fish_seafood)
        
        mapping_c_eggs = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_eggs.factor = factor(data$c_eggs, levels = names(mapping_c_eggs), labels = mapping_c_eggs)
        
        mapping_c_milk_liquid_cow_goat = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_milk_liquid_cow_goat.factor = factor(data$c_milk_liquid_cow_goat, levels = names(mapping_c_milk_liquid_cow_goat), labels = mapping_c_milk_liquid_cow_goat)
        
        mapping_c_milk_powder = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_milk_powder.factor = factor(data$c_milk_powder, levels = names(mapping_c_milk_powder), labels = mapping_c_milk_powder)
        
        mapping_c_milk_products = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_milk_products.factor = factor(data$c_milk_products, levels = names(mapping_c_milk_products), labels = mapping_c_milk_products)
        
        mapping_c_soya = c(
                "0" = "Rarely/Never",
                "1" = "1-3 times a month",
                "2" = "Once a week",
                "3" = "2-4 week",
                "4" = "5-6 week",
                "5" = "Once a day",
                "6" = "2-3 day",
                "7" = "4+ day"
        )
        data$c_soya.factor = factor(data$c_soya, levels = names(mapping_c_soya), labels = mapping_c_soya)
        
        mapping_module_1_complete = c(
                "0" = "Incomplete",
                "1" = "Unverified",
                "2" = "Complete"
        )
        data$module_1_complete.factor = factor(data$module_1_complete, levels = names(mapping_module_1_complete), labels = mapping_module_1_complete)
        
        mapping_c_arsenic = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_arsenic.factor = factor(data$c_arsenic, levels = names(mapping_c_arsenic), labels = mapping_c_arsenic)
        
        mapping_c_arsenic_spc = c(
                "1" = "Total",
                "2" = "Inorganic"
        )
        data$c_arsenic_spc.factor = factor(data$c_arsenic_spc, levels = names(mapping_c_arsenic_spc), labels = mapping_c_arsenic_spc)
        
        mapping_c_arsenic_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_arsenic_source.factor = factor(data$c_arsenic_source, levels = names(mapping_c_arsenic_source), labels = mapping_c_arsenic_source)
        
        mapping_c_arsenic_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_arsenic_units.factor = factor(data$c_arsenic_units, levels = names(mapping_c_arsenic_units), labels = mapping_c_arsenic_units)
        
        mapping_c_boron = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_boron.factor = factor(data$c_boron, levels = names(mapping_c_boron), labels = mapping_c_boron)
        
        mapping_c_boron_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_boron_source.factor = factor(data$c_boron_source, levels = names(mapping_c_boron_source), labels = mapping_c_boron_source)
        
        mapping_c_boron_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_boron_units.factor = factor(data$c_boron_units, levels = names(mapping_c_boron_units), labels = mapping_c_boron_units)
        
        mapping_c_cadmium = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_cadmium.factor = factor(data$c_cadmium, levels = names(mapping_c_cadmium), labels = mapping_c_cadmium)
        
        mapping_c_cadmium_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_cadmium_source.factor = factor(data$c_cadmium_source, levels = names(mapping_c_cadmium_source), labels = mapping_c_cadmium_source)
        
        mapping_c_cadmium_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_cadmium_units.factor = factor(data$c_cadmium_units, levels = names(mapping_c_cadmium_units), labels = mapping_c_cadmium_units)
        
        mapping_c_chromium = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_chromium.factor = factor(data$c_chromium, levels = names(mapping_c_chromium), labels = mapping_c_chromium)
        
        mapping_c_chromium_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_chromium_source.factor = factor(data$c_chromium_source, levels = names(mapping_c_chromium_source), labels = mapping_c_chromium_source)
        
        mapping_c_chromium_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_chromium_units.factor = factor(data$c_chromium_units, levels = names(mapping_c_chromium_units), labels = mapping_c_chromium_units)
        
        mapping_c_cobalt = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_cobalt.factor = factor(data$c_cobalt, levels = names(mapping_c_cobalt), labels = mapping_c_cobalt)
        
        mapping_c_cobalt_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_cobalt_source.factor = factor(data$c_cobalt_source, levels = names(mapping_c_cobalt_source), labels = mapping_c_cobalt_source)
        
        mapping_c_cobalt_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_cobalt_units.factor = factor(data$c_cobalt_units, levels = names(mapping_c_cobalt_units), labels = mapping_c_cobalt_units)
        
        mapping_c_copper = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_copper.factor = factor(data$c_copper, levels = names(mapping_c_copper), labels = mapping_c_copper)
        
        mapping_c_copper_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_copper_source.factor = factor(data$c_copper_source, levels = names(mapping_c_copper_source), labels = mapping_c_copper_source)
        
        mapping_c_copper_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_copper_units.factor = factor(data$c_copper_units, levels = names(mapping_c_copper_units), labels = mapping_c_copper_units)
        
        mapping_c_lead = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_lead.factor = factor(data$c_lead, levels = names(mapping_c_lead), labels = mapping_c_lead)
        
        mapping_c_lead_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_lead_source.factor = factor(data$c_lead_source, levels = names(mapping_c_lead_source), labels = mapping_c_lead_source)
        
        mapping_c_lead_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_lead_units.factor = factor(data$c_lead_units, levels = names(mapping_c_lead_units), labels = mapping_c_lead_units)
        
        mapping_c_manganese = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_manganese.factor = factor(data$c_manganese, levels = names(mapping_c_manganese), labels = mapping_c_manganese)
        
        mapping_c_manganese_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_manganese_source.factor = factor(data$c_manganese_source, levels = names(mapping_c_manganese_source), labels = mapping_c_manganese_source)
        
        mapping_c_manganese_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_manganese_units.factor = factor(data$c_manganese_units, levels = names(mapping_c_manganese_units), labels = mapping_c_manganese_units)
        
        mapping_c_mercury = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_mercury.factor = factor(data$c_mercury, levels = names(mapping_c_mercury), labels = mapping_c_mercury)
        
        mapping_c_mercury_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_mercury_source.factor = factor(data$c_mercury_source, levels = names(mapping_c_mercury_source), labels = mapping_c_mercury_source)
        
        mapping_c_mercury_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_mercury_units.factor = factor(data$c_mercury_units, levels = names(mapping_c_mercury_units), labels = mapping_c_mercury_units)
        
        mapping_c_nickel = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_nickel.factor = factor(data$c_nickel, levels = names(mapping_c_nickel), labels = mapping_c_nickel)
        
        mapping_c_nickel_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_nickel_source.factor = factor(data$c_nickel_source, levels = names(mapping_c_nickel_source), labels = mapping_c_nickel_source)
        
        mapping_c_nickel_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_nickel_units.factor = factor(data$c_nickel_units, levels = names(mapping_c_nickel_units), labels = mapping_c_nickel_units)
        
        mapping_c_zinc = c(
                "1" = "Yes",
                "0" = "No",
                "98" = "Unknown"
        )
        data$c_zinc.factor = factor(data$c_zinc, levels = names(mapping_c_zinc), labels = mapping_c_zinc)
        
        mapping_c_zinc_source = c(
                "1" = "Serum",
                "2" = "Plasma",
                "3" = "Whole blood",
                "4" = "Hair",
                "5" = "Urine",
                "6" = "Ascitic fluid",
                "7" = "Pleural Fluid"
        )
        data$c_zinc_source.factor = factor(data$c_zinc_source, levels = names(mapping_c_zinc_source), labels = mapping_c_zinc_source)
        
        mapping_c_zinc_units = c(
                "1" = "ppm",
                "2" = "microg/L"
        )
        data$c_zinc_units.factor = factor(data$c_zinc_units, levels = names(mapping_c_zinc_units), labels = mapping_c_zinc_units)
        
        mapping_module_2_complete = c(
                "0" = "Incomplete",
                "1" = "Unverified",
                "2" = "Complete"
        )
        data$module_2_complete.factor = factor(data$module_2_complete, levels = names(mapping_module_2_complete), labels = mapping_module_2_complete)
        
        ls(pattern="^mapping_")
        rm(list=ls(pattern="^mapping_"))
        
        data <- data|>
                dplyr::filter(redcap_data_access_group=="sokoto")|>
                # dplyr::filter(c_ad_state.factor=="Sokoto")|>
                dplyr::filter(!is.na(c_ad_state.factor))|>
                dplyr::select(-c_age)|>
                # hiv_fun()|>
                dplyr::mutate(Age=unlabel(c_age.factor),
                              Sex=unlabel(c_sex.factor),
                              adm1_name=toupper(c_ad_state.factor),
                              iso_3_code="NGA")|>
                dplyr::mutate(c_ad_lga_so=as.character(c_ad_lga_so))|>
                dplyr::mutate(adm2_name=case_when(c_ad_lga_so=="1"~"BINJI",
                                                  c_ad_lga_so=="2"~"BODINGA",
                                                  c_ad_lga_so=="3"~"DANGE-SHUNI",
                                                  c_ad_lga_so=="4"~"GADA",
                                                  c_ad_lga_so=="5"~"GORONYO",
                                                  c_ad_lga_so=="6"~"GUDU",
                                                  c_ad_lga_so=="7"~"GWADABAWA",
                                                  c_ad_lga_so=="8"~"ILLELA",
                                                  c_ad_lga_so=="9"~"ISA",
                                                  c_ad_lga_so=="10"~"KEBBE",
                                                  c_ad_lga_so=="11"~"KWARE",
                                                  c_ad_lga_so=="12"~"RABAH",
                                                  c_ad_lga_so=="13"~"SABON BIRNI",
                                                  c_ad_lga_so=="14"~"SHAGARI",
                                                  c_ad_lga_so=="15"~"SILAME",
                                                  c_ad_lga_so=="16"~"SOKOTO NORTH",
                                                  c_ad_lga_so=="17"~"SOKOTO SOUTH",
                                                  c_ad_lga_so=="18"~"TAMBUWAL",
                                                  c_ad_lga_so=="19"~"TANGAZA",
                                                  c_ad_lga_so=="20"~"TURETA",
                                                  c_ad_lga_so=="21"~"WAMAKO",
                                                  c_ad_lga_so=="22"~"WURNO",
                                                  c_ad_lga_so=="23"~"YABO",
                                                  .default =c_ad_lga_so ))|>
                dplyr::mutate(c_date_hosp_admit = dplyr::if_else(
                        as.Date(c_date_hosp_admit) > Sys.Date(),
                        as.Date(NA),  # Explicitly typed NA as Date
                        as.Date(c_date_hosp_admit)
                ))|>
                dplyr::mutate(
                        hiv_status=case_when(
                                c_dx_hiv.factor=="Yes"~"People with HIV",
                                c_dx_hiv.factor=="No"~"Peoples without HIV",
                                c_dx_hiv.factor=="Unknown"~"Unknown HIV status",.default = NA))
        
        data <- data %>%
                rename_with(~ str_remove(.x, "^c_"), starts_with("c_"))
        
        
        return(data)
        # saveRDS(data,here("data","controls.RDS"))
        
        
}

#Read Data
process_cases <- function(data_in) {
        # Read data
        data <- data_in # read.csv(csv_path, stringsAsFactors = FALSE)
        
label(data$record_id) = "Record ID"
label(data$redcap_data_access_group) = "Data Access Group"
label(data$latitude) = "Latitude:"
label(data$longitude) = "Longitude:"
label(data$hosp_id) = "Health facility ID"
label(data$hosp_name) = "Health facility name"
label(data$ad_country) = "Country"
label(data$ad_state) = "State"
label(data$ad_lga_so) = "Local Government Area"
label(data$ad_lga_za) = "Local Government Area"
label(data$pid) = "Participant ID"
label(data$pid_mr) = "Participant ID recorded on the patients medical record"
label(data$pid_lab) = "Participant ID recorded on the patients lab records/tests"
label(data$date_hosp_admit) = "Date of admission/arrival at facility"
label(data$consent) = "Informed consent obtained from the parents of patients OR assent from children over the age of 12 years"
label(data$sex) = "Sex"
label(data$age) = "Age"
label(data$race) = "Race"
label(data$temp_unit) = "Temperature units"
label(data$temp_c) = "Temperature"
label(data$temp_f) = "Temperature"
label(data$temp) = "Temperature"
label(data$bp_sys) = "BP (systolic)"
label(data$bp_dia) = "BP (diastolic)"
label(data$heart_rate) = "Heart rate"
label(data$spo2_trace_ok) = "Good SpO2 trace"
label(data$spo2) = "SpO2"
label(data$resp_rate) = "Respiratory rate"
label(data$conscious_level) = "Conscious level"
label(data$avpu) = "AVPU"
label(data$gcs_eyes) = "GCS: eyes"
label(data$gcs_motor) = "GCS: motor"
label(data$gcs_verbal) = "GCS: verbal"
label(data$gcs) = "GCS"
label(data$cap_refill) = "Capillary refill ≥ 3 sec"
label(data$sunken_eyes) = "Sunken Eyes"
label(data$urine_12hours) = "Passed urine in preceding 12 hours"
label(data$drinking) = "Drinking"
label(data$eating) = "Eating"
label(data$route_eating) = "Route"
label(data$walking) = "Walking"
label(data$exam_dehyd_skin_pinch) = "Skin Pinch"
label(data$exam_dehyd_resp_depth) = "Eye Level"
label(data$exam_dehyd_eyes) = "Respiration Depth"
label(data$exam_dehyd_urine_output) = "Urine Output"
label(data$exam_dehyd_radial_pulse) = "Radial Pulse"
label(data$exam_dehyd_fontanelle) = "Sunken fontanelle"
label(data$malnutrition) = "Clinically malnourished"
label(data$weight) = "Weight"
label(data$height) = "Height"
label(data$muac) = "MUAC (Mid-upper arm circumference)"
label(data$weight_age_z_score) = "Weight-for-age Z-Score"
label(data$weight_height_z_score) = "Weight-for-length/height Z-Score"
label(data$eating_6m) = "Current feeding method for the child"
label(data$eating_6_59m_bm) = "Is the child still receiving breastmilk?"
label(data$eating_6_59m_bm_s) = "What age was breastmilk stopped? "
label(data$eating_6_59m_fm) = "Is the child still receiving infant formula?"
label(data$eating_6_59m_fm_s) = "What age was infant formula stopped? "
label(data$eating_6_59m_f) = "What age did the child start complementary foods other than breastmilk/infant formula? "
label(data$sx_fever) = "Fever"
label(data$sx_sweat) = "Sweating or chills (day or night)"
label(data$sx_gi_tract) = "Any problem of gastrointestinal tract"
label(data$sx_abdo_distention) = "Abdominal distention"
label(data$sx_abdo_distention_d) = ".. duration"
label(data$sx_vomit) = "Vomiting"
label(data$sx_vomit_blood) = "...with blood"
label(data$sx_diarrhoea) = "Diarrhoea"
label(data$sx_blood_stool) = "Blood in stool"
label(data$sx_pale_stool) = "Pale stool"
label(data$sx_abdo_pain) = "Abdominal pain"
label(data$sx_anorexia) = "Loss of appetite"
label(data$sx_ex_salivation) = "Excessive salivation"
label(data$sx_brain) = "Any neurological problems"
label(data$sx_alt_consciousness) = "Altered level of consciousness"
label(data$sx_seizures) = "Seizures"
label(data$sx_numbness) = "Numbness"
label(data$sx_tingling) = "Tingling of extremities"
label(data$sx_musculoskeletal) = "Any muscle or bone problem"
label(data$sx_msk_cramps) = "Muscle cramps"
label(data$sx_fatigue) = "Fatigue or malaise"
label(data$sx_myalgia) = "Muscle pain or aching"
label(data$sx_chest) = "Any chest problem"
label(data$sx_cough) = "Cough"
label(data$sx_cough_sputum) = "...with sputum"
label(data$sx_cough_blood) = "...with blood"
label(data$sx_dyspnoea) = "Breathlessness"
label(data$sx_acute_wheeze) = "Wheeze"
label(data$sx_ent) = "Any ear, nose or throat problem"
label(data$sx_oral_pain) = "Pain in mouth"
label(data$sx_sore_throat) = "Sore throat"
label(data$sx_rhinorrhea) = "Runny nose"
label(data$sx_swallow) = "Swallowing problem"
label(data$sx_dysphagia) = "Difficult swallow"
label(data$sx_odynophagia) = "Painful swallow"
label(data$sx_eye) = "Any eye problem"
label(data$sx_ocular_pain) = "Pain or redness in the eye"
label(data$exam_jaundice) = "Skin Jaundice"
label(data$exam_conjunct_infect) = "Conjunctival infection"
label(data$sclera_icterus) = "Sclera icterus"
label(data$palmar_erythema) = "Palmar erythema"
label(data$exam_resp_abn) = "Respiratory abnormality"
label(data$exam_resp_distress) = "...respiratory distress"
label(data$exam_resp_cyanosis) = "...cyanosis"
label(data$exam_resp_asymm_expansion) = "...asymmetrical expansion"
label(data$exam_resp_tenderness) = "...tenderness"
label(data$exam_resp_dullness) = "...dullness"
label(data$exam_resp_abn_sound) = "...abnormal lung sounds"
label(data$exam_resp_dim_sound) = "...diminished lung sounds"
label(data$exam_resp_adven_sound) = "...adventitious lung sounds"
label(data$exam_resp_effusion) = "Signs of pleural effusion"
label(data$exam_resp_effusion_side) = "Side"
label(data$exam_abdo_abn) = "Abdominal abnormality"
label(data$exam_abdo_ascites) = "Signs of ascites"
label(data$exam_abdo_tender) = "Tender abdomen"
label(data$exam_abdo_liver) = "Palpable liver"
label(data$exam_abdo_spleen) = "Palpable spleen"
label(data$exam_abdo_caput_medusa) = "Caput medusa"
label(data$exam_neuro_abn) = "Neurological abormality"
label(data$exam_neuro_mental_status) = "...confusion, disorientation or abnormal mental status"
label(data$exam_neuro_tremor) = "...flapping hands /tremor"
label(data$exam_neuro_weakness) = "...motor weakness"
label(data$exam_skin) = "Skin abnormality"
label(data$pigmentation) = "Skin pigmentation"
label(data$hyperkeratosis) = "Patchy lesions (hyperkeratosis)"
label(data$bleeding) = "Any bruising or bleeding"
label(data$bleeding_stool) = "Blood in stool (melaena or PR bleeding) "
label(data$bleeding_epistaxis) = "Epistaxis"
label(data$bleeding_iv_site) = "From IV site"
label(data$bleeding_hematemesis) = "Hematemesis "
label(data$bleeding_hemoptysis) = "Hemoptysis"
label(data$bleeding_hematomas) = "Petechiae/Hematomas"
label(data$bleeding_mouth_gums) = "Mouth/gums"
label(data$bleeding_haematuria) = "Urine (haematuria)"
label(data$bleeding_other) = "Other site"
label(data$exam_oedema) = "Oedema"
label(data$exam_oedema_legs) = "...lower limb"
label(data$exam_oedema_sacrum) = "...sacral"
label(data$exam_oedema_trunk) = "...trunk"
label(data$exam_oedema_arms) = "...upper limb"
label(data$exam_oedema_face) = "...face or neck"
label(data$ch_hx_premature) = "Born prematurely (< 37 weeks gestation)"
label(data$ch_hx_lbw) = "Born at low birth weight (< 2.5 kg)"
label(data$dx_cong_anom) = "Congenital anomaly"
label(data$dx_ch_cong_anom_spec) = "please specify:"
label(data$dx_heart) = "Chronic heart disease"
label(data$dx_lung) = "Chronic lung disease"
label(data$dx_neuro) = "Chronic neurologic condition"
label(data$dx_liver) = "Chronic liver disease"
label(data$dx_kidney) = "Chronic kidney disease"
label(data$dx_diabetes) = "Diabetes"
label(data$dx_hemato) = "Hematological Disorders"
label(data$dx_hemato_sickle_cell) = "Sickle cell disease"
label(data$dx_hemato_thalassaemia) = "Thalassaemia"
label(data$dx_hemato_g6p_def) = "G6P deficiency"
label(data$dx_hemato_gald) = "Haemochromatosis (GALD) - neonatal"
label(data$dx_hiv) = "HIV"
label(data$dx_hiv_art) = "...prescribed ART"
label(data$dx_tb) = "Tuberculosis (active)"
label(data$dx_tb_site) = ".. site "
label(data$dx_cancer) = "Cancer"
label(data$dx_cancer_chemo) = "Cancer treated with chemotherapy"
label(data$dx_cancer_chemo_current) = "Cancer with chemotherapy ongoing"
label(data$dx_cancer_radio) = "Cancer treated with radiotherapy"
label(data$dx_immune) = "Other immunosuppressive condition"
label(data$ch_vac_hepa) = "Hepatitis A vaccine"
label(data$ch_vac_hepb) = "Hepatitis B vaccine"
label(data$vac_rotavirus) = "Rotavirus"
label(data$vac_ipv) = "IPV"
label(data$vac_mmr) = "Mumps and Rubella (MMR)"
label(data$vac_bcg) = "BCG"
label(data$vac_yellow_fever) = "Yellow fever"
label(data$paracetamol) = "Paracetamol/acetaminophen"
label(data$paracetamol_dose) = "Dose"
label(data$paracetamol_unit) = "Unit"
label(data$paracetamol_frequency) = "Frequency"
label(data$paracetamol_units) = "Route"
label(data$paracetamol_duration) = "Total duration"
label(data$allergy_med) = "Allergy medicine"
label(data$allergy_med_dose) = "Dose"
label(data$allergy_med_unit) = "Unit"
label(data$allergy_med_frequency) = "Frequency"
label(data$allergy_med_units) = "Route"
label(data$allergy_med_duration) = "Total duration"
label(data$aspirin) = "Aspirin"
label(data$aspirin_dose) = "Dose"
label(data$aspirin_unit) = "Unit"
label(data$aspirin_frequency) = "Frequency"
label(data$aspirin_units) = "Route"
label(data$aspirin_duration) = "Total duration"
label(data$cough_med) = "Cough Medicine"
label(data$cough_med_dose) = "Dose"
label(data$cough_med_unit) = "Unit"
label(data$cough_med_frequency) = "Frequency"
label(data$cough_med_units) = "Route"
label(data$cough_med_duration) = "Total duration"
label(data$ibuprofen) = "Ibuprofen"
label(data$ibuprofen_dose) = "Dose"
label(data$ibuprofen_unit) = "Unit"
label(data$ibuprofen_frequency) = "Frequency"
label(data$ibuprofen_units) = "Route"
label(data$ibuprofen_duration) = "Total duration"
label(data$hx_abx) = "Antibiotics"
label(data$hx_abx_typ) = "Type:"
label(data$hx_abx_tx_typ) = "Type of therapy:"
label(data$hx_abx_dose) = "Dose"
label(data$hx_abx_unit) = "Unit"
label(data$hx_abx_frequency) = "Frequency"
label(data$hx_abx_units) = "Route"
label(data$hx_abx_duration) = "Total duration"
label(data$herbal_med) = "Herbal medicine/naturopathic/homeopathic medicine"
label(data$herbal_med_dose) = "Dose"
label(data$herbal_med_unit) = "Unit"
label(data$herbal_med_frequency) = "Frequency"
label(data$herbal_med_units) = "Route"
label(data$herbal_med_duration) = "Total duration"
label(data$other_med) = "Other medications"
label(data$other_med_s) = "specify"
label(data$res_fbc) = "Blood count results available"
label(data$res_fbc_date) = "Date of blood count sample"
label(data$res_hb) = "Hemoglobin"
label(data$res_hct) = "Hematocrit"
label(data$res_wcc_total) = "WCC total"
label(data$res_wcc_neutro) = "Neutrophils"
label(data$res_wcc_lymph) = "Lymphocytes"
label(data$res_wcc_eosin) = "Eosinophils"
label(data$res_wcc_baso) = "Basophils"
label(data$res_platelets) = "Platelets"
label(data$res_clotting) = "Other haematology results available"
label(data$res_clotting_date) = "Date of clotting sample"
label(data$res_pt) = "PT"
label(data$res_aptt) = "APTT"
label(data$res_inr) = "INR"
label(data$res_fibrinogen) = "Fibrinogen"
label(data$res_ddimer) = "D-dimer"
label(data$res_esr) = "ESR"
label(data$res_lft) = "Liver function test (LFT) results available"
label(data$res_lft_date) = "Date of liver function test sample"
label(data$res_alt) = "ALT"
label(data$res_ast) = "AST"
label(data$res_ggt) = "GGT"
label(data$res_albumin) = "Albumin"
label(data$res_electrolyte) = "Electrolyte (U+E) results available"
label(data$res_electrolyte_date) = "Date of electrolyte sample"
label(data$res_sodium) = "Na+"
label(data$res_potassium) = "K+"
label(data$res_chloride) = "Cl-"
label(data$res_bicarbonate) = "HCO3-"
label(data$magnesium_units) = "Units for magnesium"
label(data$tmp_magnesium) = "Mg++"
label(data$tmp_magnesium_mg) = "Mg++"
label(data$res_magnesium) = "Mg++"
label(data$calcium_units) = "Units for calcium"
label(data$tmp_calcium) = "Ca2+"
label(data$tmp_calcium_mg) = "Ca2+"
label(data$res_calcium) = "Ca2+"
label(data$urea_units) = "Units for urea"
label(data$tmp_urea) = "Urea/BUN"
label(data$tmp_urea_mg) = "Urea/BUN"
label(data$res_urea) = "Urea/BUN"
label(data$creatinine_units) = "Units for creatinine"
label(data$tmp_creatinine) = "Creatinine"
label(data$tmp_creatinine_mg) = "Creatinine"
label(data$res_creatinine) = "Creatinine"
label(data$res_glc) = "Glucose results available"
label(data$res_glucose_date) = "Date of glucose sample"
label(data$glucose_units) = "Units for glucose"
label(data$tmp_glucose) = "Glucose"
label(data$tmp_glucose_mg) = "Glucose"
label(data$res_glucose) = "Glucose"
label(data$res_enzymes) = "Enzymes results available"
label(data$res_enzymes_date) = "Date of enzymes sample"
label(data$res_lipase) = "Serum lipase"
label(data$res_amylase) = "Amylase"
label(data$res_udt) = "Urine dipstick test results available"
label(data$res_udt_date) = "Date of urine dipstick test sample"
label(data$res_udt_gravity) = "Specific Gravity"
label(data$res_udt_ph) = "pH"
label(data$res_udt_leuk) = "Leukocytes"
label(data$res_udt_blood) = "Blood/Hemoglobin"
label(data$res_udt_nitrates) = "Nitrate"
label(data$res_udt_ketone) = "Ketone"
label(data$res_udt_bilirubin) = "Bilirubin"
label(data$res_udt_urobilinogen) = "Urobilinogen"
label(data$res_udt_protein) = "Protein"
label(data$res_udt_glucose) = "Glucose"
label(data$exp_water_so) = "What is the main source of drinking water?"
label(data$exp_water_so_1) = "Please specify:"
label(data$exp_water_so_2) = "Please specify:"
label(data$exp_water_so_3) = "Please specify:"
label(data$exp_water) = "Any problem or exposure to different water prior to symptom onset"
label(data$exp_soil_sand) = "Does the patient frequently handle or come in contact with soil or sand?"
label(data$exp_personal_prod) = "Did the patient or household member start using any new personal care products (e.g. soaps, lotions) prior to symptom onset?"
label(data$exp_smoke_house) = "Does anyone smoke cigarettes or tobacco inside the building where you sleep (do not include yourself)?"
label(data$exp_smoke_work) = "Does anyone smoke cigarettes or tobacco inside any building where you work or spend other time?"
label(data$exp_household_n) = "What is the number of houses inhabitants "
label(data$exp_rooms_n) = "What is the number of rooms used for sleeping"
label(data$exp_floor_material) = "House flooring material "
label(data$exp_cook_typ) = "Please specify the cookstove type"
label(data$exp_cook_fuel_typ) = "What is the main type of fuel or energy source does it use?"
label(data$occ_head_household) = "Occupation of the head of household"
label(data$ed_head_household) = "Highest level of education completed by the head of household"
label(data$toilet_access) = "Access to a latrine or toilet"
label(data$toilet_access_typ) = "Type of latrine or toilet"
label(data$health_beh) = "Health seeking behaviour"
label(data$exp_household_ill) = "Any new illnesses or infections in household members or other close contacts prior to symptom onset"
label(data$exp_school) = "Attendance to in-person school or day care prior to symptom onset"
label(data$exp_school_outbreak) = "Any outbreaks reported by school or day care prior to symptom onset"
label(data$exp_travel) = "Any national or overseas trip prior to symptom onset"
label(data$exp_travel_illness) = "During the trip, did the child get sick?"
label(data$exp_anims_w) = "Any contact with wild animals at the time of the illness"
label(data$exp_anim_s) = "Any contact with stray animals"
label(data$exp_anim_bite) = "Any animal bite/scracth prior to symptoms onset"
label(data$exp_anim_pet) = "Do you keep any animals as pets or domestic animals"
label(data$exp_anim_pet_typ) = "What type of animals do you keep as pets/domestic animals "
label(data$bread) = "Any type of bread"
label(data$oatmeal) = "Oatmeal"
label(data$wheat_germ) = "Wheat germ"
label(data$couscous) = "Couscous"
label(data$pasta) = "Any pasta (on average)"
label(data$groundnut_flour) = "Groundnut flour"
label(data$rice_any) = "Rice (any)"
label(data$sugar) = "Sugar"
label(data$honey) = "Honey"
label(data$veg_oil) = "Vegetable oil (any type, including margarine)"
label(data$nuts) = "Any Nuts (including groundnuts)"
label(data$beans_chickp_lentils) = "Beans, chickpeas or lentils"
label(data$veg_exclude_potatoes) = "Any vegetables (excluding potatoes)"
label(data$leafy_veg) = "Green leafy vegetables (e.g. lettuce, spinach, cassava leaves)"
label(data$maize_corn) = "Maize (corn)"
label(data$potatoes_any) = "Potatoes (any forms)"
label(data$sweet_potato) = "Sweet potato"
label(data$fruits_any) = "Fresh fruits (any)"
label(data$black_tea) = "Black tea"
label(data$herbal_infus) = "Other herbal infusions"
label(data$red_meat_domestic) = "Any red meat from domestic animals (e.g. beef, veal, lamb, pork)"
label(data$red_meat_game) = "Any red meat from game animal"
label(data$poultry) = "Any poultry"
label(data$fish_seafood) = "Any fish or seafood (fresh, tinned, smoked, etc)"
label(data$eggs) = "Eggs (any, on average)"
label(data$milk_liquid_cow_goat) = "Milk as liquid (from cow or goat)"
label(data$milk_powder) = "Milk powder"
label(data$milk_products) = "Other milk products (e.g. cheese, butter, cream)"
label(data$soya) = "Soya"
label(data$module_1_complete) = "Complete?"
label(data$res_toxin) = "Toxin screen results available"
label(data$arsenic) = "Arsenic"
label(data$arsenic_spc) = "..specify"
label(data$arsenic_source) = "Source"
label(data$arsenic_units) = "Unit"
label(data$arsenic_ppm) = "Arsenic"
label(data$arsenic_micl) = "Arsenic"
label(data$res_arsenic) = "Arsenic"
label(data$boron) = "Boron"
label(data$boron_source) = "Source"
label(data$boron_units) = "Unit"
label(data$boron_ppm) = "Boron"
label(data$boron_micl) = "Boron"
label(data$res_boron) = "Boron"
label(data$cadmium) = "Cadmium"
label(data$cadmium_source) = "Source"
label(data$cadmium_units) = "Unit"
label(data$cadmium_ppm) = "Cadmium"
label(data$cadmium_micl) = "Cadmium"
label(data$res_cadmium) = "Cadmium"
label(data$chromium) = "Chromium"
label(data$chromium_source) = "Source"
label(data$chromium_units) = "Unit"
label(data$chromium_ppm) = "Chromium"
label(data$chromium_micl) = "Chromium"
label(data$res_chromium) = "Chromium"
label(data$cobalt) = "Cobalt"
label(data$cobalt_source) = "Source"
label(data$cobalt_units) = "Unit"
label(data$cobalt_ppm) = "Cobalt"
label(data$cobalt_micl) = "Cobalt"
label(data$res_cobalt) = "Cobalt"
label(data$copper) = "Copper"
label(data$copper_source) = "Source"
label(data$copper_units) = "Unit"
label(data$copper_ppm) = "Copper"
label(data$copper_micl) = "Copper"
label(data$res_copper) = "Copper"
label(data$lead) = "Lead"
label(data$lead_source) = "Source"
label(data$lead_units) = "Unit"
label(data$lead_ppm) = "Lead"
label(data$lead_micl) = "Lead"
label(data$res_lead) = "Lead"
label(data$manganese) = "Manganese"
label(data$manganese_source) = "Source"
label(data$manganese_units) = "Unit"
label(data$manganese_ppm) = "Manganese"
label(data$manganese_micl) = "Manganese"
label(data$res_manganese) = "Manganese"
label(data$mercury) = "Mercury"
label(data$mercury_source) = "Source"
label(data$mercury_units) = "Unit"
label(data$mercury_ppm) = "Mercury"
label(data$mercury_micl) = "Mercury"
label(data$res_mercury) = "Mercury"
label(data$nickel) = "Nickel"
label(data$nickel_source) = "Source"
label(data$nickel_units) = "Unit"
label(data$nickel_ppm) = "Nickel"
label(data$nickel_micl) = "Nickel"
label(data$res_nickel) = "Nickel"
label(data$zinc) = "Zinc"
label(data$zinc_source) = "Source"
label(data$zinc_units) = "Unit"
label(data$zinc_ppm) = "Zinc"
label(data$zinc_micl) = "Zinc"
label(data$res_zinc) = "Zinc"
label(data$res_umicro) = "Urine microscopy results available"
label(data$res_umicro_date) = "Date of urine microscopy test sample"
label(data$res_umicro_casts) = "Casts"
label(data$res_umicro_casts_s___1) = ".. Specify (choice=Bacterial casts)"
label(data$res_umicro_casts_s___2) = ".. Specify (choice=Bilirubin casts)"
label(data$res_umicro_casts_s___3) = ".. Specify (choice=Epithelial casts)"
label(data$res_umicro_casts_s___4) = ".. Specify (choice=Erythrocyte casts)"
label(data$res_umicro_casts_s___5) = ".. Specify (choice=Fatty casts)"
label(data$res_umicro_casts_s___6) = ".. Specify (choice=Granular casts)"
label(data$res_umicro_casts_s___7) = ".. Specify (choice=Hemoglobin casts)"
label(data$res_umicro_casts_s___8) = ".. Specify (choice=Hyaline casts)"
label(data$res_umicro_casts_s___9) = ".. Specify (choice=Leukocyte casts)"
label(data$res_umicro_casts_s___10) = ".. Specify (choice=Mixed cellular casts)"
label(data$res_umicro_casts_s___11) = ".. Specify (choice=Pseudocasts)"
label(data$res_umicro_casts_s___12) = ".. Specify (choice=Waxy casts)"
label(data$res_umicro_crystals) = "Crystals"
label(data$res_umicro_cells) = "Presence of cells"
label(data$res_umicro_sediment) = "Amorphous urinary sediment"
label(data$res_umicro_fat) = "Fat globules"
label(data$res_umicro_f_body) = "Foreign body present"
label(data$res_pleural_fluid) = "Pleural fluid analysis results available"
label(data$pleural_fluid_protein) = "Protein"
label(data$pleural_fluid_ldh) = "LDH"
label(data$res_ascitic_fluid) = "Ascitic fluid analysis results available"
label(data$ascitic_fluid_protein) = "Protein"
label(data$ascitic_fluid_albumin) = "Albumin"
label(data$ascitic_fluid_ldh) = "LDH"
label(data$ca125) = "CA 125"
label(data$hep_tst) = "Hepatitis viruses"
label(data$hep_a) = "Hepatitis A"
label(data$hep_a_igm_antihav) = "IgM anti-HAV"
label(data$hep_a_igg_antihav) = "IgG anti-HAV"
label(data$hep_a_t_antihav) = "Total anti-HAV"
label(data$hep_b) = "Hepatitis B"
label(data$hep_b_hbsag) = "HBsAg"
label(data$hep_b_igm_antihbc) = "IgM anti-HBc"
label(data$hep_b_t_antihbc) = "Total anti-HBc"
label(data$hep_b_hbeag) = "HBeAg"
label(data$hep_b_antihbeag) = "Anti-HBeAg"
label(data$hep_b_dna) = "HBV DNA"
label(data$hep_c) = "Hepatitis C"
label(data$hep_c_antihcv) = "Anti-HCV"
label(data$hep_c_rna) = "HCV RNA"
label(data$hep_d) = "Hepatitis D"
label(data$hep_d_antihdv) = "Anti-HDV"
label(data$hep_d_rna) = "HDV RNA"
label(data$hep_e) = "Hepatitis E"
label(data$hep_e_igm_antihev) = "IgM anti-HEV"
label(data$hep_e_igg_antihev) = "IgG anti-HEV"
label(data$hep_e_rna) = "HEV RNA"
label(data$hiv_tst) = "HIV test:"
label(data$hiv_tst_date) = "Date:"
label(data$hiv_tst_culture) = "Culture"
label(data$hiv_tst_pcr) = "PCR"
label(data$hiv_tst_serology) = "Serology"
label(data$tb_tst) = "TB test:"
label(data$tb_tst_date) = "Date:"
label(data$tb_tst_culture) = "Culture"
label(data$tb_tst_expert) = "Xpert-TB"
label(data$mal_tst) = "Malaria test:"
label(data$mal_tst_date) = "Date:"
label(data$mal_tst_thick_film) = "Thick film:"
label(data$mal_tst_rdt) = "RDT:"
label(data$res_radio) = "Radiology results available"
label(data$res_abd_ultrasound) = "Abdominal ultrasound with echo doppler"
label(data$abd_ultrasound_findings) = "Key findings"
label(data$res_abd_ct) = "Abdominal CT scan"
label(data$abd_ct_findings) = "Key findings"
label(data$res_xray) = "Chest X-ray"
label(data$xray_findings) = "Key findings"
label(data$abx) = "Antibiotics"
label(data$abx_typ___1) = "Type: (choice=PEN (Penicillins))"
label(data$abx_typ___2) = "Type: (choice=CEP (Cephalosporins))"
label(data$abx_typ___3) = "Type: (choice=MAC (Macrolides))"
label(data$abx_typ___4) = "Type: (choice=TET (Tetracyclines))"
label(data$abx_typ___5) = "Type: (choice=FLQ (Fluoroquinolones))"
label(data$abx_typ___6) = "Type: (choice=AMG (Aminoglycosides))"
label(data$abx_typ___7) = "Type: (choice=SUL (Sulfonamides))"
label(data$abx_typ___8) = "Type: (choice=GLY (Glycopeptides))"
label(data$abx_typ___9) = "Type: (choice=CARB (Carbapenems))"
label(data$abx_typ___10) = "Type: (choice=MONO (Monobactams))"
label(data$abx_typ___11) = "Type: (choice=LINC (Lincosamides))"
label(data$abx_typ___12) = "Type: (choice=OXA (Oxazolidinones))"
label(data$abx_typ___13) = "Type: (choice=NITRO (Nitrofurans))"
label(data$abx_typ___14) = "Type: (choice=POLY (Polymyxins))"
label(data$abx_tx_typ) = "Type of therapy:"
label(data$abx_d) = "Duration:"
label(data$n_acetyl_l_cysteine) = "N-acetyl-L-cysteine "
label(data$n_acetyl_l_cysteine_route) = "Route"
label(data$n_acetyl_l_cysteine_dose) = "Dose"
label(data$n_acetyl_l_cysteine_unit) = "Unit"
label(data$n_acetyl_l_cysteine_freq) = "Frequency"
label(data$n_acetyl_l_cysteine_d) = "Duration"
label(data$dmps) = "Sodium 2,3 Dimercaptopropane-L-Sulphonate (DMPS)"
label(data$dmps_route) = "Route"
label(data$dmps_dose) = "Dose"
label(data$dmps_unit) = "Unit"
label(data$dmps_frequency) = "Frequency"
label(data$dmps_duration) = "Duration"
label(data$dmsa) = "Dimercaptosuccinic acid (DMSA) "
label(data$dmsa_route) = "Route"
label(data$dmsa_dose) = "Dose"
label(data$dmsa_unit) = "Unit"
label(data$dmsa_frequency) = "Frequency"
label(data$dmsa_duration) = "Duration"
label(data$steriods) = "Steroids"
label(data$steriods_typ) = "Type:"
label(data$steriods_dose) = "Dose:"
label(data$nsaids) = "NSAIDs"
label(data$antiviral) = "Antiviral drugs"
label(data$med_vitamins) = "Vitamins and micronutrients"
label(data$outcome_escalation) = "Escalation of care"
label(data$outcome_escalation_to) = "Escalation to which level"
label(data$outcome_escalation_date) = "Date of escalation of care"
label(data$tx_o2) = "Supplemental oxygen"
label(data$outcome_o2_support) = "Oxygen interface"
label(data$o2_flow_low) = "Oxygen flow"
label(data$o2_flow_high) = "Oxygen flow"
label(data$o2_flow) = "Oxygen flow"
label(data$tx_rrt) = "Renal replacement therapy (eg dialysis)"
label(data$tx_plasma_exchange) = "Plasma exchange"
label(data$vasoactives) = "Vasopressor or inotrope"
label(data$tx_thoracentesis) = "Therapeutic pleural tap"
label(data$tx_paracentesis) = "Therapeutic ascitic tap"
label(data$iv_fluid_tx) = "IV fluid therapy"
label(data$iv_fluid_tx_typ___1) = ".. type (choice=Crystalloid)"
label(data$iv_fluid_tx_typ___2) = ".. type (choice=0.9% w/v (Normal) saline)"
label(data$iv_fluid_tx_typ___3) = ".. type (choice=5% Dextrose)"
label(data$iv_fluid_tx_typ___4) = ".. type (choice=Ringers lactate)"
label(data$iv_fluid_tx_typ___5) = ".. type (choice=Albumin)"
label(data$iv_fluid_tx_typ___6) = ".. type (choice=Gelatin)"
label(data$iv_fluid_tx_typ___7) = ".. type (choice=Starches)"
label(data$iv_fluid_tx_typ___8) = ".. type (choice=Fibrinogen concentrate)"
label(data$iv_fluid_tx_typ___99) = ".. type (choice=Other fluid)"
label(data$iv_fluid_tx_typ___98) = ".. type (choice=Unknown)"
label(data$iv_access) = "Access type"
label(data$iv_fluid_volume) = "Total fluid volume"
label(data$enteral_feeding) = "Enteral feeding"
label(data$enteral_feeding_d) = "Total duration"
label(data$ors_feeding) = "Oral Rehydration Solution (ORS)"
label(data$ors_feeding_vol) = "Volume"
label(data$f75_feeding) = "F75"
label(data$f100_feeding) = "F100/Ready to use therapeutic Food"
label(data$tx_fluid_overload) = "Treatment of fluid overload:"
label(data$furosemide) = "Furosemide"
label(data$vital_outcome) = "Vital Outcome"
label(data$discharge_date) = "Date of Discharge/transfer from health facility/death:"
label(data$outcome_at_discharge) = "Outcome at discharge"
label(data$module_2_complete) = "Complete?"
#Setting Units


#Setting Factors(will create new variable for factors)
mapping_redcap_data_access_group = c(
	"sokoto" = "Sokoto",
	"zamfara" = "Zamfara"
)
data$redcap_data_access_group.factor = factor(data$redcap_data_access_group, levels = names(mapping_redcap_data_access_group), labels = mapping_redcap_data_access_group)

mapping_ad_country = c(
	"1" = "Nigeria",
	"99" = "Other"
)
data$ad_country.factor = factor(data$ad_country, levels = names(mapping_ad_country), labels = mapping_ad_country)

mapping_ad_state = c(
	"1" = "Abia",
	"2" = "Adamawa",
	"3" = "Akwa Ibom",
	"4" = "Anambra",
	"5" = "Bauchi",
	"6" = "Bayelsa",
	"7" = "Benue",
	"8" = "Borno",
	"9" = "Cross River",
	"10" = "Delta",
	"11" = "Ebonyi",
	"12" = "Edo",
	"13" = "Ekiti",
	"14" = "Enugu",
	"15" = "Gombe",
	"16" = "Imo",
	"17" = "Jigawa",
	"18" = "Kaduna",
	"19" = "Kano",
	"20" = "Katsina",
	"21" = "Kebbi",
	"22" = "Kogi",
	"23" = "Kwara",
	"24" = "Lagos",
	"25" = "Nasarawa",
	"26" = "Niger",
	"27" = "Ogun",
	"28" = "Ondo",
	"29" = "Osun",
	"30" = "Oyo",
	"31" = "Plateau",
	"32" = "Rivers",
	"33" = "Sokoto",
	"34" = "Taraba",
	"35" = "Yobe",
	"36" = "Zamfara"
)
data$ad_state.factor = factor(data$ad_state, levels = names(mapping_ad_state), labels = mapping_ad_state)

mapping_ad_lga_so = c(
	"1" = "Binji",
	"2" = "Bodinga",
	"3" = "Dange Shuni",
	"4" = "Gada",
	"5" = "Goronyo",
	"6" = "Gudu",
	"7" = "Gwadabawa",
	"8" = "Illela",
	"9" = "Isa",
	"10" = "Kebbe",
	"11" = "Kware",
	"12" = "Rabah",
	"13" = "Sabon Birni",
	"14" = "Shagari",
	"15" = "Silame",
	"16" = "Sokoto North",
	"17" = "Sokoto South",
	"18" = "Tambuwal",
	"19" = "Tangaza",
	"20" = "Tureta",
	"21" = "Wamako",
	"22" = "Wurno",
	"23" = "Yabo"
)
data$ad_lga_so.factor = factor(data$ad_lga_so, levels = names(mapping_ad_lga_so), labels = mapping_ad_lga_so)

mapping_ad_lga_za = c(
	"1" = "Anka",
	"2" = "Bakura",
	"3" = "Birnin Magaji/Kiyaw",
	"4" = "Bukkuyum",
	"5" = "Bungudu",
	"6" = "Chafe (Tsafe)",
	"7" = "Gummi",
	"8" = "Gusau",
	"9" = "Kaura Namoda",
	"10" = "Maradun",
	"11" = "Maru",
	"12" = "Shinkafi",
	"13" = "Talata Mafara",
	"14" = "Zurmi"
)
data$ad_lga_za.factor = factor(data$ad_lga_za, levels = names(mapping_ad_lga_za), labels = mapping_ad_lga_za)

mapping_pid_mr = c(
	"1" = "Yes",
	"0" = "No"
)
data$pid_mr.factor = factor(data$pid_mr, levels = names(mapping_pid_mr), labels = mapping_pid_mr)

mapping_pid_lab = c(
	"1" = "Yes",
	"0" = "No"
)
data$pid_lab.factor = factor(data$pid_lab, levels = names(mapping_pid_lab), labels = mapping_pid_lab)

mapping_consent = c(
	"1" = "Yes",
	"0" = "No"
)
data$consent.factor = factor(data$consent, levels = names(mapping_consent), labels = mapping_consent)

mapping_sex = c(
	"1" = "Male",
	"2" = "Female",
	"3" = "Intersex",
	"98" = "Unknown"
)
data$sex.factor = factor(data$sex, levels = names(mapping_sex), labels = mapping_sex)

mapping_age = c(
	"1" = "0-6 days",
	"2" = "7-27 days",
	"3" = "28-182 days",
	"4" = "183-364 days",
	"5" = "1-4 years",
	"6" = "5-9 years",
	"7" = "10-14 years",
	"8" = "15-19 years",
	"9" = "20-24 years",
	"10" = "25-29 years",
	"11" = "30-34 years",
	"12" = "35-39 years",
	"13" = "40-44 years",
	"14" = "45-49 years",
	"15" = "50-54 years",
	"16" = "55-59 years",
	"17" = "60-64 years",
	"18" = "65-69 years",
	"19" = "70-74 years",
	"20" = "75-79 years",
	"21" = "80-84 years",
	"22" = "85-89 years",
	"23" = "90-94 years",
	"24" = "95-99 years",
	"25" = "100+ years",
	"98" = "Unknown"
)
data$age.factor = factor(data$age, levels = names(mapping_age), labels = mapping_age)

mapping_race = c(
	"1" = "African/Black",
	"2" = "Arab",
	"3" = "Asian",
	"4" = "Hispanic/Latino",
	"5" = "Mixed Race",
	"6" = "White",
	"98" = "Unknown",
	"99" = "Other"
)
data$race.factor = factor(data$race, levels = names(mapping_race), labels = mapping_race)

mapping_temp_unit = c(
	"1" = "°C",
	"2" = "°F"
)
data$temp_unit.factor = factor(data$temp_unit, levels = names(mapping_temp_unit), labels = mapping_temp_unit)

mapping_spo2_trace_ok = c(
	"1" = "Yes",
	"0" = "No"
)
data$spo2_trace_ok.factor = factor(data$spo2_trace_ok, levels = names(mapping_spo2_trace_ok), labels = mapping_spo2_trace_ok)

mapping_conscious_level = c(
	"1" = "AVPU",
	"2" = "Glasgow coma scale",
	"98" = "Unknown"
)
data$conscious_level.factor = factor(data$conscious_level, levels = names(mapping_conscious_level), labels = mapping_conscious_level)

mapping_avpu = c(
	"1" = "Alert",
	"2" = "Unresponsive",
	"3" = "Pain",
	"4" = "Voice"
)
data$avpu.factor = factor(data$avpu, levels = names(mapping_avpu), labels = mapping_avpu)

mapping_gcs_eyes = c(
	"1" = "1 = No eye opening",
	"2" = "2 = Opens eyes to pain",
	"3" = "3 = Opens eyes in response to voice",
	"4" = "4 = Opens eyes spontaneously"
)
data$gcs_eyes.factor = factor(data$gcs_eyes, levels = names(mapping_gcs_eyes), labels = mapping_gcs_eyes)

mapping_gcs_motor = c(
	"1" = "1 = No motor response",
	"2" = "2 = Extension to pain",
	"3" = "3 = Flexion to pain",
	"4" = "4 = Withdrawal from pain",
	"5" = "5 = Localises to pain",
	"6" = "6 = Obeys commands"
)
data$gcs_motor.factor = factor(data$gcs_motor, levels = names(mapping_gcs_motor), labels = mapping_gcs_motor)

mapping_gcs_verbal = c(
	"1" = "1 = No verbal response",
	"2" = "2 = Incomprehensible sounds",
	"3" = "3 = Inappropriate words",
	"4" = "4 = Confused",
	"5" = "5 = Orientated"
)
data$gcs_verbal.factor = factor(data$gcs_verbal, levels = names(mapping_gcs_verbal), labels = mapping_gcs_verbal)

mapping_cap_refill = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$cap_refill.factor = factor(data$cap_refill, levels = names(mapping_cap_refill), labels = mapping_cap_refill)

mapping_sunken_eyes = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sunken_eyes.factor = factor(data$sunken_eyes, levels = names(mapping_sunken_eyes), labels = mapping_sunken_eyes)

mapping_urine_12hours = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$urine_12hours.factor = factor(data$urine_12hours, levels = names(mapping_urine_12hours), labels = mapping_urine_12hours)

mapping_drinking = c(
	"1" = "Able",
	"0" = "Not Able",
	"98" = "Unknown"
)
data$drinking.factor = factor(data$drinking, levels = names(mapping_drinking), labels = mapping_drinking)

mapping_eating = c(
	"1" = "Able",
	"0" = "Not Able",
	"98" = "Unknown"
)
data$eating.factor = factor(data$eating, levels = names(mapping_eating), labels = mapping_eating)

mapping_route_eating = c(
	"1" = "PO (Oral)",
	"2" = "NG (Nasogastric)",
	"3" = "Breastfeeding",
	"98" = "Unknown"
)
data$route_eating.factor = factor(data$route_eating, levels = names(mapping_route_eating), labels = mapping_route_eating)

mapping_walking = c(
	"1" = "Able",
	"0" = "Not Able",
	"98" = "Unknown"
)
data$walking.factor = factor(data$walking, levels = names(mapping_walking), labels = mapping_walking)

mapping_exam_dehyd_skin_pinch = c(
	"0" = "Rapid",
	"2" = "Slow",
	"4" = "Very Slow",
	"98" = "Unknown"
)
data$exam_dehyd_skin_pinch.factor = factor(data$exam_dehyd_skin_pinch, levels = names(mapping_exam_dehyd_skin_pinch), labels = mapping_exam_dehyd_skin_pinch)

mapping_exam_dehyd_resp_depth = c(
	"0" = "Deep",
	"2" = "Normal",
	"98" = "Unknown"
)
data$exam_dehyd_resp_depth.factor = factor(data$exam_dehyd_resp_depth, levels = names(mapping_exam_dehyd_resp_depth), labels = mapping_exam_dehyd_resp_depth)

mapping_exam_dehyd_eyes = c(
	"0" = "Normal",
	"2" = "Sunken",
	"98" = "Unknown"
)
data$exam_dehyd_eyes.factor = factor(data$exam_dehyd_eyes, levels = names(mapping_exam_dehyd_eyes), labels = mapping_exam_dehyd_eyes)

mapping_exam_dehyd_urine_output = c(
	"0" = "Decreased or dark",
	"1" = "Minimal or none",
	"2" = "Normal",
	"98" = "Unknown"
)
data$exam_dehyd_urine_output.factor = factor(data$exam_dehyd_urine_output, levels = names(mapping_exam_dehyd_urine_output), labels = mapping_exam_dehyd_urine_output)

mapping_exam_dehyd_radial_pulse = c(
	"0" = "Absent",
	"1" = "Decreased",
	"4" = "Strong",
	"98" = "Unknown"
)
data$exam_dehyd_radial_pulse.factor = factor(data$exam_dehyd_radial_pulse, levels = names(mapping_exam_dehyd_radial_pulse), labels = mapping_exam_dehyd_radial_pulse)

mapping_exam_dehyd_fontanelle = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_dehyd_fontanelle.factor = factor(data$exam_dehyd_fontanelle, levels = names(mapping_exam_dehyd_fontanelle), labels = mapping_exam_dehyd_fontanelle)

mapping_malnutrition = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$malnutrition.factor = factor(data$malnutrition, levels = names(mapping_malnutrition), labels = mapping_malnutrition)

mapping_weight_age_z_score = c(
	"1" = "< -3",
	"2" = "≥ -3 and < -2",
	"3" = "≥ -2"
)
data$weight_age_z_score.factor = factor(data$weight_age_z_score, levels = names(mapping_weight_age_z_score), labels = mapping_weight_age_z_score)

mapping_weight_height_z_score = c(
	"1" = "< -3",
	"2" = "≥ -3 and < -2",
	"3" = "≥ -2"
)
data$weight_height_z_score.factor = factor(data$weight_height_z_score, levels = names(mapping_weight_height_z_score), labels = mapping_weight_height_z_score)

mapping_eating_6m = c(
	"1" = "Exclusively breastfeeding",
	"2" = "Replacement feeding (infant formula)",
	"3" = "Mixed feeding",
	"98" = "Unknown"
)
data$eating_6m.factor = factor(data$eating_6m, levels = names(mapping_eating_6m), labels = mapping_eating_6m)

mapping_eating_6_59m_bm = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$eating_6_59m_bm.factor = factor(data$eating_6_59m_bm, levels = names(mapping_eating_6_59m_bm), labels = mapping_eating_6_59m_bm)

mapping_eating_6_59m_fm = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$eating_6_59m_fm.factor = factor(data$eating_6_59m_fm, levels = names(mapping_eating_6_59m_fm), labels = mapping_eating_6_59m_fm)

mapping_sx_fever = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_fever.factor = factor(data$sx_fever, levels = names(mapping_sx_fever), labels = mapping_sx_fever)

mapping_sx_sweat = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_sweat.factor = factor(data$sx_sweat, levels = names(mapping_sx_sweat), labels = mapping_sx_sweat)

mapping_sx_gi_tract = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_gi_tract.factor = factor(data$sx_gi_tract, levels = names(mapping_sx_gi_tract), labels = mapping_sx_gi_tract)

mapping_sx_abdo_distention = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_abdo_distention.factor = factor(data$sx_abdo_distention, levels = names(mapping_sx_abdo_distention), labels = mapping_sx_abdo_distention)

mapping_sx_vomit = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_vomit.factor = factor(data$sx_vomit, levels = names(mapping_sx_vomit), labels = mapping_sx_vomit)

mapping_sx_vomit_blood = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_vomit_blood.factor = factor(data$sx_vomit_blood, levels = names(mapping_sx_vomit_blood), labels = mapping_sx_vomit_blood)

mapping_sx_diarrhoea = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_diarrhoea.factor = factor(data$sx_diarrhoea, levels = names(mapping_sx_diarrhoea), labels = mapping_sx_diarrhoea)

mapping_sx_blood_stool = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_blood_stool.factor = factor(data$sx_blood_stool, levels = names(mapping_sx_blood_stool), labels = mapping_sx_blood_stool)

mapping_sx_pale_stool = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_pale_stool.factor = factor(data$sx_pale_stool, levels = names(mapping_sx_pale_stool), labels = mapping_sx_pale_stool)

mapping_sx_abdo_pain = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_abdo_pain.factor = factor(data$sx_abdo_pain, levels = names(mapping_sx_abdo_pain), labels = mapping_sx_abdo_pain)

mapping_sx_anorexia = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_anorexia.factor = factor(data$sx_anorexia, levels = names(mapping_sx_anorexia), labels = mapping_sx_anorexia)

mapping_sx_ex_salivation = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_ex_salivation.factor = factor(data$sx_ex_salivation, levels = names(mapping_sx_ex_salivation), labels = mapping_sx_ex_salivation)

mapping_sx_brain = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_brain.factor = factor(data$sx_brain, levels = names(mapping_sx_brain), labels = mapping_sx_brain)

mapping_sx_alt_consciousness = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_alt_consciousness.factor = factor(data$sx_alt_consciousness, levels = names(mapping_sx_alt_consciousness), labels = mapping_sx_alt_consciousness)

mapping_sx_seizures = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_seizures.factor = factor(data$sx_seizures, levels = names(mapping_sx_seizures), labels = mapping_sx_seizures)

mapping_sx_numbness = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_numbness.factor = factor(data$sx_numbness, levels = names(mapping_sx_numbness), labels = mapping_sx_numbness)

mapping_sx_tingling = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_tingling.factor = factor(data$sx_tingling, levels = names(mapping_sx_tingling), labels = mapping_sx_tingling)

mapping_sx_musculoskeletal = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_musculoskeletal.factor = factor(data$sx_musculoskeletal, levels = names(mapping_sx_musculoskeletal), labels = mapping_sx_musculoskeletal)

mapping_sx_msk_cramps = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_msk_cramps.factor = factor(data$sx_msk_cramps, levels = names(mapping_sx_msk_cramps), labels = mapping_sx_msk_cramps)

mapping_sx_fatigue = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_fatigue.factor = factor(data$sx_fatigue, levels = names(mapping_sx_fatigue), labels = mapping_sx_fatigue)

mapping_sx_myalgia = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_myalgia.factor = factor(data$sx_myalgia, levels = names(mapping_sx_myalgia), labels = mapping_sx_myalgia)

mapping_sx_chest = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_chest.factor = factor(data$sx_chest, levels = names(mapping_sx_chest), labels = mapping_sx_chest)

mapping_sx_cough = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_cough.factor = factor(data$sx_cough, levels = names(mapping_sx_cough), labels = mapping_sx_cough)

mapping_sx_cough_sputum = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_cough_sputum.factor = factor(data$sx_cough_sputum, levels = names(mapping_sx_cough_sputum), labels = mapping_sx_cough_sputum)

mapping_sx_cough_blood = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_cough_blood.factor = factor(data$sx_cough_blood, levels = names(mapping_sx_cough_blood), labels = mapping_sx_cough_blood)

mapping_sx_dyspnoea = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_dyspnoea.factor = factor(data$sx_dyspnoea, levels = names(mapping_sx_dyspnoea), labels = mapping_sx_dyspnoea)

mapping_sx_acute_wheeze = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_acute_wheeze.factor = factor(data$sx_acute_wheeze, levels = names(mapping_sx_acute_wheeze), labels = mapping_sx_acute_wheeze)

mapping_sx_ent = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_ent.factor = factor(data$sx_ent, levels = names(mapping_sx_ent), labels = mapping_sx_ent)

mapping_sx_oral_pain = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_oral_pain.factor = factor(data$sx_oral_pain, levels = names(mapping_sx_oral_pain), labels = mapping_sx_oral_pain)

mapping_sx_sore_throat = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_sore_throat.factor = factor(data$sx_sore_throat, levels = names(mapping_sx_sore_throat), labels = mapping_sx_sore_throat)

mapping_sx_rhinorrhea = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_rhinorrhea.factor = factor(data$sx_rhinorrhea, levels = names(mapping_sx_rhinorrhea), labels = mapping_sx_rhinorrhea)

mapping_sx_swallow = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_swallow.factor = factor(data$sx_swallow, levels = names(mapping_sx_swallow), labels = mapping_sx_swallow)

mapping_sx_dysphagia = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_dysphagia.factor = factor(data$sx_dysphagia, levels = names(mapping_sx_dysphagia), labels = mapping_sx_dysphagia)

mapping_sx_odynophagia = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_odynophagia.factor = factor(data$sx_odynophagia, levels = names(mapping_sx_odynophagia), labels = mapping_sx_odynophagia)

mapping_sx_eye = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_eye.factor = factor(data$sx_eye, levels = names(mapping_sx_eye), labels = mapping_sx_eye)

mapping_sx_ocular_pain = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sx_ocular_pain.factor = factor(data$sx_ocular_pain, levels = names(mapping_sx_ocular_pain), labels = mapping_sx_ocular_pain)

mapping_exam_jaundice = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_jaundice.factor = factor(data$exam_jaundice, levels = names(mapping_exam_jaundice), labels = mapping_exam_jaundice)

mapping_exam_conjunct_infect = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_conjunct_infect.factor = factor(data$exam_conjunct_infect, levels = names(mapping_exam_conjunct_infect), labels = mapping_exam_conjunct_infect)

mapping_sclera_icterus = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$sclera_icterus.factor = factor(data$sclera_icterus, levels = names(mapping_sclera_icterus), labels = mapping_sclera_icterus)

mapping_palmar_erythema = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$palmar_erythema.factor = factor(data$palmar_erythema, levels = names(mapping_palmar_erythema), labels = mapping_palmar_erythema)

mapping_exam_resp_abn = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_resp_abn.factor = factor(data$exam_resp_abn, levels = names(mapping_exam_resp_abn), labels = mapping_exam_resp_abn)

mapping_exam_resp_distress = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_resp_distress.factor = factor(data$exam_resp_distress, levels = names(mapping_exam_resp_distress), labels = mapping_exam_resp_distress)

mapping_exam_resp_cyanosis = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_resp_cyanosis.factor = factor(data$exam_resp_cyanosis, levels = names(mapping_exam_resp_cyanosis), labels = mapping_exam_resp_cyanosis)

mapping_exam_resp_asymm_expansion = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_resp_asymm_expansion.factor = factor(data$exam_resp_asymm_expansion, levels = names(mapping_exam_resp_asymm_expansion), labels = mapping_exam_resp_asymm_expansion)

mapping_exam_resp_tenderness = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_resp_tenderness.factor = factor(data$exam_resp_tenderness, levels = names(mapping_exam_resp_tenderness), labels = mapping_exam_resp_tenderness)

mapping_exam_resp_dullness = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_resp_dullness.factor = factor(data$exam_resp_dullness, levels = names(mapping_exam_resp_dullness), labels = mapping_exam_resp_dullness)

mapping_exam_resp_abn_sound = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_resp_abn_sound.factor = factor(data$exam_resp_abn_sound, levels = names(mapping_exam_resp_abn_sound), labels = mapping_exam_resp_abn_sound)

mapping_exam_resp_dim_sound = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_resp_dim_sound.factor = factor(data$exam_resp_dim_sound, levels = names(mapping_exam_resp_dim_sound), labels = mapping_exam_resp_dim_sound)

mapping_exam_resp_adven_sound = c(
	"1" = "Coarse Crackles",
	"2" = "Fine Crackles",
	"3" = "Pleural Rub",
	"4" = "Rhonchus",
	"5" = "Stridor",
	"6" = "Wheezes"
)
data$exam_resp_adven_sound.factor = factor(data$exam_resp_adven_sound, levels = names(mapping_exam_resp_adven_sound), labels = mapping_exam_resp_adven_sound)

mapping_exam_resp_effusion = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_resp_effusion.factor = factor(data$exam_resp_effusion, levels = names(mapping_exam_resp_effusion), labels = mapping_exam_resp_effusion)

mapping_exam_resp_effusion_side = c(
	"1" = "Unilateral",
	"2" = "Bilateral"
)
data$exam_resp_effusion_side.factor = factor(data$exam_resp_effusion_side, levels = names(mapping_exam_resp_effusion_side), labels = mapping_exam_resp_effusion_side)

mapping_exam_abdo_abn = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_abdo_abn.factor = factor(data$exam_abdo_abn, levels = names(mapping_exam_abdo_abn), labels = mapping_exam_abdo_abn)

mapping_exam_abdo_ascites = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_abdo_ascites.factor = factor(data$exam_abdo_ascites, levels = names(mapping_exam_abdo_ascites), labels = mapping_exam_abdo_ascites)

mapping_exam_abdo_tender = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_abdo_tender.factor = factor(data$exam_abdo_tender, levels = names(mapping_exam_abdo_tender), labels = mapping_exam_abdo_tender)

mapping_exam_abdo_liver = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_abdo_liver.factor = factor(data$exam_abdo_liver, levels = names(mapping_exam_abdo_liver), labels = mapping_exam_abdo_liver)

mapping_exam_abdo_spleen = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_abdo_spleen.factor = factor(data$exam_abdo_spleen, levels = names(mapping_exam_abdo_spleen), labels = mapping_exam_abdo_spleen)

mapping_exam_abdo_caput_medusa = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_abdo_caput_medusa.factor = factor(data$exam_abdo_caput_medusa, levels = names(mapping_exam_abdo_caput_medusa), labels = mapping_exam_abdo_caput_medusa)

mapping_exam_neuro_abn = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_neuro_abn.factor = factor(data$exam_neuro_abn, levels = names(mapping_exam_neuro_abn), labels = mapping_exam_neuro_abn)

mapping_exam_neuro_mental_status = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_neuro_mental_status.factor = factor(data$exam_neuro_mental_status, levels = names(mapping_exam_neuro_mental_status), labels = mapping_exam_neuro_mental_status)

mapping_exam_neuro_tremor = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_neuro_tremor.factor = factor(data$exam_neuro_tremor, levels = names(mapping_exam_neuro_tremor), labels = mapping_exam_neuro_tremor)

mapping_exam_neuro_weakness = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_neuro_weakness.factor = factor(data$exam_neuro_weakness, levels = names(mapping_exam_neuro_weakness), labels = mapping_exam_neuro_weakness)

mapping_exam_skin = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_skin.factor = factor(data$exam_skin, levels = names(mapping_exam_skin), labels = mapping_exam_skin)

mapping_pigmentation = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$pigmentation.factor = factor(data$pigmentation, levels = names(mapping_pigmentation), labels = mapping_pigmentation)

mapping_hyperkeratosis = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$hyperkeratosis.factor = factor(data$hyperkeratosis, levels = names(mapping_hyperkeratosis), labels = mapping_hyperkeratosis)

mapping_bleeding = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding.factor = factor(data$bleeding, levels = names(mapping_bleeding), labels = mapping_bleeding)

mapping_bleeding_stool = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding_stool.factor = factor(data$bleeding_stool, levels = names(mapping_bleeding_stool), labels = mapping_bleeding_stool)

mapping_bleeding_epistaxis = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding_epistaxis.factor = factor(data$bleeding_epistaxis, levels = names(mapping_bleeding_epistaxis), labels = mapping_bleeding_epistaxis)

mapping_bleeding_iv_site = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding_iv_site.factor = factor(data$bleeding_iv_site, levels = names(mapping_bleeding_iv_site), labels = mapping_bleeding_iv_site)

mapping_bleeding_hematemesis = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding_hematemesis.factor = factor(data$bleeding_hematemesis, levels = names(mapping_bleeding_hematemesis), labels = mapping_bleeding_hematemesis)

mapping_bleeding_hemoptysis = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding_hemoptysis.factor = factor(data$bleeding_hemoptysis, levels = names(mapping_bleeding_hemoptysis), labels = mapping_bleeding_hemoptysis)

mapping_bleeding_hematomas = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding_hematomas.factor = factor(data$bleeding_hematomas, levels = names(mapping_bleeding_hematomas), labels = mapping_bleeding_hematomas)

mapping_bleeding_mouth_gums = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding_mouth_gums.factor = factor(data$bleeding_mouth_gums, levels = names(mapping_bleeding_mouth_gums), labels = mapping_bleeding_mouth_gums)

mapping_bleeding_haematuria = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding_haematuria.factor = factor(data$bleeding_haematuria, levels = names(mapping_bleeding_haematuria), labels = mapping_bleeding_haematuria)

mapping_bleeding_other = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$bleeding_other.factor = factor(data$bleeding_other, levels = names(mapping_bleeding_other), labels = mapping_bleeding_other)

mapping_exam_oedema = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_oedema.factor = factor(data$exam_oedema, levels = names(mapping_exam_oedema), labels = mapping_exam_oedema)

mapping_exam_oedema_legs = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_oedema_legs.factor = factor(data$exam_oedema_legs, levels = names(mapping_exam_oedema_legs), labels = mapping_exam_oedema_legs)

mapping_exam_oedema_sacrum = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_oedema_sacrum.factor = factor(data$exam_oedema_sacrum, levels = names(mapping_exam_oedema_sacrum), labels = mapping_exam_oedema_sacrum)

mapping_exam_oedema_trunk = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_oedema_trunk.factor = factor(data$exam_oedema_trunk, levels = names(mapping_exam_oedema_trunk), labels = mapping_exam_oedema_trunk)

mapping_exam_oedema_arms = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_oedema_arms.factor = factor(data$exam_oedema_arms, levels = names(mapping_exam_oedema_arms), labels = mapping_exam_oedema_arms)

mapping_exam_oedema_face = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exam_oedema_face.factor = factor(data$exam_oedema_face, levels = names(mapping_exam_oedema_face), labels = mapping_exam_oedema_face)

mapping_ch_hx_premature = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$ch_hx_premature.factor = factor(data$ch_hx_premature, levels = names(mapping_ch_hx_premature), labels = mapping_ch_hx_premature)

mapping_ch_hx_lbw = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$ch_hx_lbw.factor = factor(data$ch_hx_lbw, levels = names(mapping_ch_hx_lbw), labels = mapping_ch_hx_lbw)

mapping_dx_cong_anom = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_cong_anom.factor = factor(data$dx_cong_anom, levels = names(mapping_dx_cong_anom), labels = mapping_dx_cong_anom)

mapping_dx_ch_cong_anom_spec = c(
	"1" = "CNS (anencephaly, microcephaly, spina bifida, encephalocele, hydrocephalus, holoproscencephaly)",
	"2" = "Complex congenital heart disease (e.g., transposition or totally anomalous pulmonary venous connection, Tetralogy of Fallot)",
	"3" = "Extremely complex heart disease (e.g., functionally univentricular heart, hypoplastic left heart syndrome)",
	"4" = "Eye-Ear (Anophthalmia/ microphthalmia, Cataracts, anotia, microtia)",
	"5" = "Genitourinary (Hypospadias, Hermaphroditism, Phimosis, hypospadias, renal agenesis)",
	"6" = "GI (Gastroschisis, omphalocele, Diaphragmatic hernia, Atresia: choanal, esophageal, intestinal, biliary, rectal)",
	"7" = "Mild congenital heart disease (e.g., ventricular septal defect without an associated genetic syndrome)",
	"8" = "MSK (club foot, Limb deficiency, Reduction deformity upper limbs, Reduction deformity upper limbs, hip dysplasia)",
	"9" = "Oro-facial (cleft palate, cleft lip)",
	"10" = "Multiple",
	"99" = "Other",
	"98" = "Unknown"
)
data$dx_ch_cong_anom_spec.factor = factor(data$dx_ch_cong_anom_spec, levels = names(mapping_dx_ch_cong_anom_spec), labels = mapping_dx_ch_cong_anom_spec)

mapping_dx_heart = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_heart.factor = factor(data$dx_heart, levels = names(mapping_dx_heart), labels = mapping_dx_heart)

mapping_dx_lung = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_lung.factor = factor(data$dx_lung, levels = names(mapping_dx_lung), labels = mapping_dx_lung)

mapping_dx_neuro = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_neuro.factor = factor(data$dx_neuro, levels = names(mapping_dx_neuro), labels = mapping_dx_neuro)

mapping_dx_liver = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_liver.factor = factor(data$dx_liver, levels = names(mapping_dx_liver), labels = mapping_dx_liver)

mapping_dx_kidney = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_kidney.factor = factor(data$dx_kidney, levels = names(mapping_dx_kidney), labels = mapping_dx_kidney)

mapping_dx_diabetes = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_diabetes.factor = factor(data$dx_diabetes, levels = names(mapping_dx_diabetes), labels = mapping_dx_diabetes)

mapping_dx_hemato = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_hemato.factor = factor(data$dx_hemato, levels = names(mapping_dx_hemato), labels = mapping_dx_hemato)

mapping_dx_hemato_sickle_cell = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_hemato_sickle_cell.factor = factor(data$dx_hemato_sickle_cell, levels = names(mapping_dx_hemato_sickle_cell), labels = mapping_dx_hemato_sickle_cell)

mapping_dx_hemato_thalassaemia = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_hemato_thalassaemia.factor = factor(data$dx_hemato_thalassaemia, levels = names(mapping_dx_hemato_thalassaemia), labels = mapping_dx_hemato_thalassaemia)

mapping_dx_hemato_g6p_def = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_hemato_g6p_def.factor = factor(data$dx_hemato_g6p_def, levels = names(mapping_dx_hemato_g6p_def), labels = mapping_dx_hemato_g6p_def)

mapping_dx_hemato_gald = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_hemato_gald.factor = factor(data$dx_hemato_gald, levels = names(mapping_dx_hemato_gald), labels = mapping_dx_hemato_gald)

mapping_dx_hiv = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_hiv.factor = factor(data$dx_hiv, levels = names(mapping_dx_hiv), labels = mapping_dx_hiv)

mapping_dx_hiv_art = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_hiv_art.factor = factor(data$dx_hiv_art, levels = names(mapping_dx_hiv_art), labels = mapping_dx_hiv_art)

mapping_dx_tb = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_tb.factor = factor(data$dx_tb, levels = names(mapping_dx_tb), labels = mapping_dx_tb)

mapping_dx_tb_site = c(
	"1" = "Pulmonary TB",
	"2" = "Gastrointestinal TB",
	"3" = "Genitourinary TB",
	"4" = "Laryngeal TB",
	"5" = "Meningitis TB",
	"6" = "Ocular TB",
	"7" = "Peritoneal TB",
	"8" = "Skeletal TB",
	"98" = "Unknown"
)
data$dx_tb_site.factor = factor(data$dx_tb_site, levels = names(mapping_dx_tb_site), labels = mapping_dx_tb_site)

mapping_dx_cancer = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_cancer.factor = factor(data$dx_cancer, levels = names(mapping_dx_cancer), labels = mapping_dx_cancer)

mapping_dx_cancer_chemo = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_cancer_chemo.factor = factor(data$dx_cancer_chemo, levels = names(mapping_dx_cancer_chemo), labels = mapping_dx_cancer_chemo)

mapping_dx_cancer_chemo_current = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_cancer_chemo_current.factor = factor(data$dx_cancer_chemo_current, levels = names(mapping_dx_cancer_chemo_current), labels = mapping_dx_cancer_chemo_current)

mapping_dx_cancer_radio = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_cancer_radio.factor = factor(data$dx_cancer_radio, levels = names(mapping_dx_cancer_radio), labels = mapping_dx_cancer_radio)

mapping_dx_immune = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dx_immune.factor = factor(data$dx_immune, levels = names(mapping_dx_immune), labels = mapping_dx_immune)

mapping_ch_vac_hepa = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$ch_vac_hepa.factor = factor(data$ch_vac_hepa, levels = names(mapping_ch_vac_hepa), labels = mapping_ch_vac_hepa)

mapping_ch_vac_hepb = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$ch_vac_hepb.factor = factor(data$ch_vac_hepb, levels = names(mapping_ch_vac_hepb), labels = mapping_ch_vac_hepb)

mapping_vac_rotavirus = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$vac_rotavirus.factor = factor(data$vac_rotavirus, levels = names(mapping_vac_rotavirus), labels = mapping_vac_rotavirus)

mapping_vac_ipv = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$vac_ipv.factor = factor(data$vac_ipv, levels = names(mapping_vac_ipv), labels = mapping_vac_ipv)

mapping_vac_mmr = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$vac_mmr.factor = factor(data$vac_mmr, levels = names(mapping_vac_mmr), labels = mapping_vac_mmr)

mapping_vac_bcg = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$vac_bcg.factor = factor(data$vac_bcg, levels = names(mapping_vac_bcg), labels = mapping_vac_bcg)

mapping_vac_yellow_fever = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$vac_yellow_fever.factor = factor(data$vac_yellow_fever, levels = names(mapping_vac_yellow_fever), labels = mapping_vac_yellow_fever)

mapping_paracetamol = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$paracetamol.factor = factor(data$paracetamol, levels = names(mapping_paracetamol), labels = mapping_paracetamol)

mapping_paracetamol_units = c(
	"1" = "Oral",
	"2" = "Sublingual",
	"3" = "Buccal",
	"4" = "Rectal",
	"5" = "Topical",
	"6" = "Transdermal",
	"7" = "Inhalation",
	"8" = "Intramuscular (IM)",
	"9" = "Subcutaneous (SC or SQ)",
	"10" = "Intravenous (IV)",
	"11" = "Intradermal (ID)",
	"12" = "Intranasal",
	"13" = "Ophthalmic",
	"14" = "Otic",
	"98" = "Unknown"
)
data$paracetamol_units.factor = factor(data$paracetamol_units, levels = names(mapping_paracetamol_units), labels = mapping_paracetamol_units)

mapping_allergy_med = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$allergy_med.factor = factor(data$allergy_med, levels = names(mapping_allergy_med), labels = mapping_allergy_med)

mapping_allergy_med_units = c(
	"1" = "Oral",
	"2" = "Sublingual",
	"3" = "Buccal",
	"4" = "Rectal",
	"5" = "Topical",
	"6" = "Transdermal",
	"7" = "Inhalation",
	"8" = "Intramuscular (IM)",
	"9" = "Subcutaneous (SC or SQ)",
	"10" = "Intravenous (IV)",
	"11" = "Intradermal (ID)",
	"12" = "Intranasal",
	"13" = "Ophthalmic",
	"14" = "Otic",
	"98" = "Unknown"
)
data$allergy_med_units.factor = factor(data$allergy_med_units, levels = names(mapping_allergy_med_units), labels = mapping_allergy_med_units)

mapping_aspirin = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$aspirin.factor = factor(data$aspirin, levels = names(mapping_aspirin), labels = mapping_aspirin)

mapping_aspirin_units = c(
	"1" = "Oral",
	"2" = "Sublingual",
	"3" = "Buccal",
	"4" = "Rectal",
	"5" = "Topical",
	"6" = "Transdermal",
	"7" = "Inhalation",
	"8" = "Intramuscular (IM)",
	"9" = "Subcutaneous (SC or SQ)",
	"10" = "Intravenous (IV)",
	"11" = "Intradermal (ID)",
	"12" = "Intranasal",
	"13" = "Ophthalmic",
	"14" = "Otic",
	"98" = "Unknown"
)
data$aspirin_units.factor = factor(data$aspirin_units, levels = names(mapping_aspirin_units), labels = mapping_aspirin_units)

mapping_cough_med = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$cough_med.factor = factor(data$cough_med, levels = names(mapping_cough_med), labels = mapping_cough_med)

mapping_cough_med_units = c(
	"1" = "Oral",
	"2" = "Sublingual",
	"3" = "Buccal",
	"4" = "Rectal",
	"5" = "Topical",
	"6" = "Transdermal",
	"7" = "Inhalation",
	"8" = "Intramuscular (IM)",
	"9" = "Subcutaneous (SC or SQ)",
	"10" = "Intravenous (IV)",
	"11" = "Intradermal (ID)",
	"12" = "Intranasal",
	"13" = "Ophthalmic",
	"14" = "Otic",
	"98" = "Unknown"
)
data$cough_med_units.factor = factor(data$cough_med_units, levels = names(mapping_cough_med_units), labels = mapping_cough_med_units)

mapping_ibuprofen = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$ibuprofen.factor = factor(data$ibuprofen, levels = names(mapping_ibuprofen), labels = mapping_ibuprofen)

mapping_ibuprofen_units = c(
	"1" = "Oral",
	"2" = "Sublingual",
	"3" = "Buccal",
	"4" = "Rectal",
	"5" = "Topical",
	"6" = "Transdermal",
	"7" = "Inhalation",
	"8" = "Intramuscular (IM)",
	"9" = "Subcutaneous (SC or SQ)",
	"10" = "Intravenous (IV)",
	"11" = "Intradermal (ID)",
	"12" = "Intranasal",
	"13" = "Ophthalmic",
	"14" = "Otic",
	"98" = "Unknown"
)
data$ibuprofen_units.factor = factor(data$ibuprofen_units, levels = names(mapping_ibuprofen_units), labels = mapping_ibuprofen_units)

mapping_hx_abx = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$hx_abx.factor = factor(data$hx_abx, levels = names(mapping_hx_abx), labels = mapping_hx_abx)

mapping_hx_abx_typ = c(
	"1" = "PEN (Penicillins)",
	"2" = "CEP (Cephalosporins)",
	"3" = "MAC (Macrolides)",
	"4" = "TET (Tetracyclines)",
	"5" = "FLQ (Fluoroquinolones)",
	"6" = "AMG (Aminoglycosides)",
	"7" = "SUL (Sulfonamides)",
	"8" = "GLY (Glycopeptides)",
	"9" = "CARB (Carbapenems)",
	"10" = "MONO (Monobactams)",
	"11" = "LINC (Lincosamides)",
	"12" = "OXA (Oxazolidinones)",
	"13" = "NITRO (Nitrofurans)",
	"14" = "POLY (Polymyxins)"
)
data$hx_abx_typ.factor = factor(data$hx_abx_typ, levels = names(mapping_hx_abx_typ), labels = mapping_hx_abx_typ)

mapping_hx_abx_tx_typ = c(
	"1" = "Empiric",
	"2" = "Empiric and Targeted",
	"3" = "Targeted",
	"98" = "Unknown"
)
data$hx_abx_tx_typ.factor = factor(data$hx_abx_tx_typ, levels = names(mapping_hx_abx_tx_typ), labels = mapping_hx_abx_tx_typ)

mapping_hx_abx_units = c(
	"1" = "Oral",
	"2" = "Sublingual",
	"3" = "Buccal",
	"4" = "Rectal",
	"5" = "Topical",
	"6" = "Transdermal",
	"7" = "Inhalation",
	"8" = "Intramuscular (IM)",
	"9" = "Subcutaneous (SC or SQ)",
	"10" = "Intravenous (IV)",
	"11" = "Intradermal (ID)",
	"12" = "Intranasal",
	"13" = "Ophthalmic",
	"14" = "Otic",
	"98" = "Unknown"
)
data$hx_abx_units.factor = factor(data$hx_abx_units, levels = names(mapping_hx_abx_units), labels = mapping_hx_abx_units)

mapping_herbal_med = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$herbal_med.factor = factor(data$herbal_med, levels = names(mapping_herbal_med), labels = mapping_herbal_med)

mapping_herbal_med_units = c(
	"1" = "Oral",
	"2" = "Sublingual",
	"3" = "Buccal",
	"4" = "Rectal",
	"5" = "Topical",
	"6" = "Transdermal",
	"7" = "Inhalation",
	"8" = "Intramuscular (IM)",
	"9" = "Subcutaneous (SC or SQ)",
	"10" = "Intravenous (IV)",
	"11" = "Intradermal (ID)",
	"12" = "Intranasal",
	"13" = "Ophthalmic",
	"14" = "Otic",
	"98" = "Unknown"
)
data$herbal_med_units.factor = factor(data$herbal_med_units, levels = names(mapping_herbal_med_units), labels = mapping_herbal_med_units)

mapping_other_med = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$other_med.factor = factor(data$other_med, levels = names(mapping_other_med), labels = mapping_other_med)

mapping_res_fbc = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_fbc.factor = factor(data$res_fbc, levels = names(mapping_res_fbc), labels = mapping_res_fbc)

mapping_res_clotting = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_clotting.factor = factor(data$res_clotting, levels = names(mapping_res_clotting), labels = mapping_res_clotting)

mapping_res_lft = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_lft.factor = factor(data$res_lft, levels = names(mapping_res_lft), labels = mapping_res_lft)

mapping_res_electrolyte = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_electrolyte.factor = factor(data$res_electrolyte, levels = names(mapping_res_electrolyte), labels = mapping_res_electrolyte)

mapping_magnesium_units = c(
	"1" = "mg/dL",
	"2" = "mmol/L"
)
data$magnesium_units.factor = factor(data$magnesium_units, levels = names(mapping_magnesium_units), labels = mapping_magnesium_units)

mapping_calcium_units = c(
	"1" = "mg/dL",
	"2" = "mmol/L"
)
data$calcium_units.factor = factor(data$calcium_units, levels = names(mapping_calcium_units), labels = mapping_calcium_units)

mapping_urea_units = c(
	"1" = "mg/dL",
	"2" = "mmol/L"
)
data$urea_units.factor = factor(data$urea_units, levels = names(mapping_urea_units), labels = mapping_urea_units)

mapping_creatinine_units = c(
	"1" = "mg/dL",
	"2" = "μmol/L"
)
data$creatinine_units.factor = factor(data$creatinine_units, levels = names(mapping_creatinine_units), labels = mapping_creatinine_units)

mapping_res_glc = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_glc.factor = factor(data$res_glc, levels = names(mapping_res_glc), labels = mapping_res_glc)

mapping_glucose_units = c(
	"1" = "mg/dL",
	"2" = "mmol/L"
)
data$glucose_units.factor = factor(data$glucose_units, levels = names(mapping_glucose_units), labels = mapping_glucose_units)

mapping_res_enzymes = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_enzymes.factor = factor(data$res_enzymes, levels = names(mapping_res_enzymes), labels = mapping_res_enzymes)

mapping_res_udt = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_udt.factor = factor(data$res_udt, levels = names(mapping_res_udt), labels = mapping_res_udt)

mapping_res_udt_gravity = c(
	"1" = "1.000",
	"2" = "1.005",
	"3" = "1.010",
	"4" = "1.015",
	"5" = "1.020",
	"6" = "1.025",
	"7" = "1.030",
	"98" = "Unknown"
)
data$res_udt_gravity.factor = factor(data$res_udt_gravity, levels = names(mapping_res_udt_gravity), labels = mapping_res_udt_gravity)

mapping_res_udt_ph = c(
	"1" = "5.0",
	"2" = "6.0",
	"3" = "6.5",
	"4" = "7.0",
	"5" = "8.0",
	"6" = "9.0",
	"98" = "Unknown"
)
data$res_udt_ph.factor = factor(data$res_udt_ph, levels = names(mapping_res_udt_ph), labels = mapping_res_udt_ph)

mapping_res_udt_leuk = c(
	"1" = "leukocytes not detected",
	"2" = "+",
	"3" = "++",
	"4" = "+++",
	"98" = "Unknown"
)
data$res_udt_leuk.factor = factor(data$res_udt_leuk, levels = names(mapping_res_udt_leuk), labels = mapping_res_udt_leuk)

mapping_res_udt_blood = c(
	"1" = "blood not detected",
	"2" = "+",
	"3" = "++",
	"4" = "+++",
	"5" = "trace hemolyzed blood",
	"6" = "trace non-hemolyzed blood",
	"98" = "Unknown"
)
data$res_udt_blood.factor = factor(data$res_udt_blood, levels = names(mapping_res_udt_blood), labels = mapping_res_udt_blood)

mapping_res_udt_nitrates = c(
	"1" = "nitrate not detected",
	"2" = "+",
	"3" = "++",
	"4" = "+++",
	"98" = "Unknown"
)
data$res_udt_nitrates.factor = factor(data$res_udt_nitrates, levels = names(mapping_res_udt_nitrates), labels = mapping_res_udt_nitrates)

mapping_res_udt_ketone = c(
	"1" = "ketones not detected",
	"2" = "+",
	"3" = "++",
	"4" = "+++",
	"5" = "++++",
	"98" = "Unknown"
)
data$res_udt_ketone.factor = factor(data$res_udt_ketone, levels = names(mapping_res_udt_ketone), labels = mapping_res_udt_ketone)

mapping_res_udt_bilirubin = c(
	"1" = "bilirubin not detected",
	"2" = "+",
	"3" = "++",
	"4" = "+++",
	"98" = "Unknown"
)
data$res_udt_bilirubin.factor = factor(data$res_udt_bilirubin, levels = names(mapping_res_udt_bilirubin), labels = mapping_res_udt_bilirubin)

mapping_res_udt_urobilinogen = c(
	"1" = "urobilinogen not detected",
	"2" = "+",
	"3" = "++",
	"4" = "+++",
	"5" = "++++",
	"98" = "Unknown"
)
data$res_udt_urobilinogen.factor = factor(data$res_udt_urobilinogen, levels = names(mapping_res_udt_urobilinogen), labels = mapping_res_udt_urobilinogen)

mapping_res_udt_protein = c(
	"1" = "protein not detected",
	"2" = "+",
	"3" = "++",
	"4" = "+++",
	"5" = "++++",
	"98" = "Unknown"
)
data$res_udt_protein.factor = factor(data$res_udt_protein, levels = names(mapping_res_udt_protein), labels = mapping_res_udt_protein)

mapping_res_udt_glucose = c(
	"1" = "glucose not detected",
	"2" = "+",
	"3" = "++",
	"4" = "+++",
	"5" = "++++",
	"98" = "Unknown"
)
data$res_udt_glucose.factor = factor(data$res_udt_glucose, levels = names(mapping_res_udt_glucose), labels = mapping_res_udt_glucose)

mapping_exp_water_so = c(
	"1" = "Piped water",
	"2" = "Dug well",
	"3" = "Water from spring",
	"4" = "Rainwater",
	"5" = "Tanker truck",
	"6" = "Cart with small tank",
	"7" = "Surface water (river/dam/lake/pond/stream/canal/irrigation channel)",
	"99" = "Other"
)
data$exp_water_so.factor = factor(data$exp_water_so, levels = names(mapping_exp_water_so), labels = mapping_exp_water_so)

mapping_exp_water_so_1 = c(
	"1" = "Piped into dwelling",
	"2" = "Piped to yard/plot",
	"3" = "Piped to neighbor",
	"4" = "Public tap/standpipe",
	"5" = "Tube well or borehole"
)
data$exp_water_so_1.factor = factor(data$exp_water_so_1, levels = names(mapping_exp_water_so_1), labels = mapping_exp_water_so_1)

mapping_exp_water_so_2 = c(
	"1" = "Protected well",
	"2" = "Unprotected well"
)
data$exp_water_so_2.factor = factor(data$exp_water_so_2, levels = names(mapping_exp_water_so_2), labels = mapping_exp_water_so_2)

mapping_exp_water_so_3 = c(
	"1" = "Protected spring",
	"2" = "Unprotected spring"
)
data$exp_water_so_3.factor = factor(data$exp_water_so_3, levels = names(mapping_exp_water_so_3), labels = mapping_exp_water_so_3)

mapping_exp_water = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_water.factor = factor(data$exp_water, levels = names(mapping_exp_water), labels = mapping_exp_water)

mapping_exp_soil_sand = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_soil_sand.factor = factor(data$exp_soil_sand, levels = names(mapping_exp_soil_sand), labels = mapping_exp_soil_sand)

mapping_exp_personal_prod = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_personal_prod.factor = factor(data$exp_personal_prod, levels = names(mapping_exp_personal_prod), labels = mapping_exp_personal_prod)

mapping_exp_smoke_house = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_smoke_house.factor = factor(data$exp_smoke_house, levels = names(mapping_exp_smoke_house), labels = mapping_exp_smoke_house)

mapping_exp_smoke_work = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_smoke_work.factor = factor(data$exp_smoke_work, levels = names(mapping_exp_smoke_work), labels = mapping_exp_smoke_work)

mapping_exp_rooms_n = c(
	"1" = "1 room",
	"2" = "2 rooms",
	"3" = "≥ 3 rooms",
	"98" = "Unknown"
)
data$exp_rooms_n.factor = factor(data$exp_rooms_n, levels = names(mapping_exp_rooms_n), labels = mapping_exp_rooms_n)

mapping_exp_floor_material = c(
	"1" = "Earth, sand",
	"2" = "Dung",
	"3" = "Wood/planks",
	"4" = "Ceramic tiles",
	"5" = "Cement",
	"6" = "Carpet",
	"99" = "Others",
	"98" = "Unknown"
)
data$exp_floor_material.factor = factor(data$exp_floor_material, levels = names(mapping_exp_floor_material), labels = mapping_exp_floor_material)

mapping_exp_cook_typ = c(
	"1" = "Electric cooker",
	"2" = "Solar cooker",
	"3" = "Gas cooker",
	"4" = "Liquid fuel cooker",
	"5" = "Solid fuel cooker",
	"6" = "Three stone stove / open fire",
	"99" = "Other",
	"98" = "Unknown"
)
data$exp_cook_typ.factor = factor(data$exp_cook_typ, levels = names(mapping_exp_cook_typ), labels = mapping_exp_cook_typ)

mapping_exp_cook_fuel_typ = c(
	"1" = "Electric",
	"2" = "Solar",
	"3" = "Gas",
	"4" = "Liquid",
	"5" = "Solid",
	"6" = "Fire",
	"99" = "Other",
	"98" = "Unknown"
)
data$exp_cook_fuel_typ.factor = factor(data$exp_cook_fuel_typ, levels = names(mapping_exp_cook_fuel_typ), labels = mapping_exp_cook_fuel_typ)

mapping_occ_head_household = c(
	"1" = "Health Care Worker",
	"2" = "Traditional Leader",
	"3" = "Religious Leader",
	"4" = "Student",
	"5" = "Farmer",
	"6" = "Mining",
	"7" = "Trader/Business",
	"8" = "Artisan",
	"9" = "Civil Servant",
	"10" = "Housewife",
	"11" = "Transporter/Driver",
	"12" = "Chemist",
	"13" = "Hunter",
	"14" = "Spiritual Healer",
	"15" = "Caregiver",
	"16" = "Health Worker",
	"99" = "Others",
	"98" = "Unknown"
)
data$occ_head_household.factor = factor(data$occ_head_household, levels = names(mapping_occ_head_household), labels = mapping_occ_head_household)

mapping_ed_head_household = c(
	"1" = "No Education",
	"2" = "Primary",
	"3" = "Secondary",
	"4" = "Tertiary",
	"98" = "Unknown"
)
data$ed_head_household.factor = factor(data$ed_head_household, levels = names(mapping_ed_head_household), labels = mapping_ed_head_household)

mapping_toilet_access = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$toilet_access.factor = factor(data$toilet_access, levels = names(mapping_toilet_access), labels = mapping_toilet_access)

mapping_toilet_access_typ = c(
	"1" = "Pit Latrine",
	"2" = "Flush Toilet",
	"3" = "Open Defecation",
	"99" = "Other",
	"98" = "Unknown"
)
data$toilet_access_typ.factor = factor(data$toilet_access_typ, levels = names(mapping_toilet_access_typ), labels = mapping_toilet_access_typ)

mapping_health_beh = c(
	"1" = "Clinic",
	"2" = "Traditional Healer",
	"3" = "Pharmacy",
	"99" = "Other",
	"98" = "Unknown"
)
data$health_beh.factor = factor(data$health_beh, levels = names(mapping_health_beh), labels = mapping_health_beh)

mapping_exp_household_ill = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_household_ill.factor = factor(data$exp_household_ill, levels = names(mapping_exp_household_ill), labels = mapping_exp_household_ill)

mapping_exp_school = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_school.factor = factor(data$exp_school, levels = names(mapping_exp_school), labels = mapping_exp_school)

mapping_exp_school_outbreak = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_school_outbreak.factor = factor(data$exp_school_outbreak, levels = names(mapping_exp_school_outbreak), labels = mapping_exp_school_outbreak)

mapping_exp_travel = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_travel.factor = factor(data$exp_travel, levels = names(mapping_exp_travel), labels = mapping_exp_travel)

mapping_exp_travel_illness = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_travel_illness.factor = factor(data$exp_travel_illness, levels = names(mapping_exp_travel_illness), labels = mapping_exp_travel_illness)

mapping_exp_anims_w = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_anims_w.factor = factor(data$exp_anims_w, levels = names(mapping_exp_anims_w), labels = mapping_exp_anims_w)

mapping_exp_anim_s = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_anim_s.factor = factor(data$exp_anim_s, levels = names(mapping_exp_anim_s), labels = mapping_exp_anim_s)

mapping_exp_anim_bite = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_anim_bite.factor = factor(data$exp_anim_bite, levels = names(mapping_exp_anim_bite), labels = mapping_exp_anim_bite)

mapping_exp_anim_pet = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$exp_anim_pet.factor = factor(data$exp_anim_pet, levels = names(mapping_exp_anim_pet), labels = mapping_exp_anim_pet)

mapping_exp_anim_pet_typ = c(
	"1" = "Milk cows or bulls",
	"2" = "Other cattle",
	"3" = "Horses, donkeys, or mules",
	"4" = "Goats",
	"5" = "Sheep",
	"6" = "Chickens or other poultry",
	"7" = "Pigs",
	"8" = "Camels",
	"9" = "Dogs or Cats",
	"99" = "Others"
)
data$exp_anim_pet_typ.factor = factor(data$exp_anim_pet_typ, levels = names(mapping_exp_anim_pet_typ), labels = mapping_exp_anim_pet_typ)

mapping_bread = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$bread.factor = factor(data$bread, levels = names(mapping_bread), labels = mapping_bread)

mapping_oatmeal = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$oatmeal.factor = factor(data$oatmeal, levels = names(mapping_oatmeal), labels = mapping_oatmeal)

mapping_wheat_germ = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$wheat_germ.factor = factor(data$wheat_germ, levels = names(mapping_wheat_germ), labels = mapping_wheat_germ)

mapping_couscous = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$couscous.factor = factor(data$couscous, levels = names(mapping_couscous), labels = mapping_couscous)

mapping_pasta = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$pasta.factor = factor(data$pasta, levels = names(mapping_pasta), labels = mapping_pasta)

mapping_groundnut_flour = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$groundnut_flour.factor = factor(data$groundnut_flour, levels = names(mapping_groundnut_flour), labels = mapping_groundnut_flour)

mapping_rice_any = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$rice_any.factor = factor(data$rice_any, levels = names(mapping_rice_any), labels = mapping_rice_any)

mapping_sugar = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$sugar.factor = factor(data$sugar, levels = names(mapping_sugar), labels = mapping_sugar)

mapping_honey = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$honey.factor = factor(data$honey, levels = names(mapping_honey), labels = mapping_honey)

mapping_veg_oil = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$veg_oil.factor = factor(data$veg_oil, levels = names(mapping_veg_oil), labels = mapping_veg_oil)

mapping_nuts = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$nuts.factor = factor(data$nuts, levels = names(mapping_nuts), labels = mapping_nuts)

mapping_beans_chickp_lentils = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$beans_chickp_lentils.factor = factor(data$beans_chickp_lentils, levels = names(mapping_beans_chickp_lentils), labels = mapping_beans_chickp_lentils)

mapping_veg_exclude_potatoes = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$veg_exclude_potatoes.factor = factor(data$veg_exclude_potatoes, levels = names(mapping_veg_exclude_potatoes), labels = mapping_veg_exclude_potatoes)

mapping_leafy_veg = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$leafy_veg.factor = factor(data$leafy_veg, levels = names(mapping_leafy_veg), labels = mapping_leafy_veg)

mapping_maize_corn = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$maize_corn.factor = factor(data$maize_corn, levels = names(mapping_maize_corn), labels = mapping_maize_corn)

mapping_potatoes_any = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$potatoes_any.factor = factor(data$potatoes_any, levels = names(mapping_potatoes_any), labels = mapping_potatoes_any)

mapping_sweet_potato = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$sweet_potato.factor = factor(data$sweet_potato, levels = names(mapping_sweet_potato), labels = mapping_sweet_potato)

mapping_fruits_any = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$fruits_any.factor = factor(data$fruits_any, levels = names(mapping_fruits_any), labels = mapping_fruits_any)

mapping_black_tea = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$black_tea.factor = factor(data$black_tea, levels = names(mapping_black_tea), labels = mapping_black_tea)

mapping_herbal_infus = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$herbal_infus.factor = factor(data$herbal_infus, levels = names(mapping_herbal_infus), labels = mapping_herbal_infus)

mapping_red_meat_domestic = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$red_meat_domestic.factor = factor(data$red_meat_domestic, levels = names(mapping_red_meat_domestic), labels = mapping_red_meat_domestic)

mapping_red_meat_game = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$red_meat_game.factor = factor(data$red_meat_game, levels = names(mapping_red_meat_game), labels = mapping_red_meat_game)

mapping_poultry = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$poultry.factor = factor(data$poultry, levels = names(mapping_poultry), labels = mapping_poultry)

mapping_fish_seafood = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$fish_seafood.factor = factor(data$fish_seafood, levels = names(mapping_fish_seafood), labels = mapping_fish_seafood)

mapping_eggs = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$eggs.factor = factor(data$eggs, levels = names(mapping_eggs), labels = mapping_eggs)

mapping_milk_liquid_cow_goat = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$milk_liquid_cow_goat.factor = factor(data$milk_liquid_cow_goat, levels = names(mapping_milk_liquid_cow_goat), labels = mapping_milk_liquid_cow_goat)

mapping_milk_powder = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$milk_powder.factor = factor(data$milk_powder, levels = names(mapping_milk_powder), labels = mapping_milk_powder)

mapping_milk_products = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$milk_products.factor = factor(data$milk_products, levels = names(mapping_milk_products), labels = mapping_milk_products)

mapping_soya = c(
	"0" = "Rarely/Never",
	"1" = "1-3 times a month",
	"2" = "Once a week",
	"3" = "2-4 week",
	"4" = "5-6 week",
	"5" = "Once a day",
	"6" = "2-3 day",
	"7" = "4+ day"
)
data$soya.factor = factor(data$soya, levels = names(mapping_soya), labels = mapping_soya)

mapping_module_1_complete = c(
	"0" = "Incomplete",
	"1" = "Unverified",
	"2" = "Complete"
)
data$module_1_complete.factor = factor(data$module_1_complete, levels = names(mapping_module_1_complete), labels = mapping_module_1_complete)

mapping_res_toxin = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_toxin.factor = factor(data$res_toxin, levels = names(mapping_res_toxin), labels = mapping_res_toxin)

mapping_arsenic = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$arsenic.factor = factor(data$arsenic, levels = names(mapping_arsenic), labels = mapping_arsenic)

mapping_arsenic_spc = c(
	"1" = "Total",
	"2" = "Inorganic"
)
data$arsenic_spc.factor = factor(data$arsenic_spc, levels = names(mapping_arsenic_spc), labels = mapping_arsenic_spc)

mapping_arsenic_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$arsenic_source.factor = factor(data$arsenic_source, levels = names(mapping_arsenic_source), labels = mapping_arsenic_source)

mapping_arsenic_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$arsenic_units.factor = factor(data$arsenic_units, levels = names(mapping_arsenic_units), labels = mapping_arsenic_units)

mapping_boron = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$boron.factor = factor(data$boron, levels = names(mapping_boron), labels = mapping_boron)

mapping_boron_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$boron_source.factor = factor(data$boron_source, levels = names(mapping_boron_source), labels = mapping_boron_source)

mapping_boron_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$boron_units.factor = factor(data$boron_units, levels = names(mapping_boron_units), labels = mapping_boron_units)

mapping_cadmium = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$cadmium.factor = factor(data$cadmium, levels = names(mapping_cadmium), labels = mapping_cadmium)

mapping_cadmium_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$cadmium_source.factor = factor(data$cadmium_source, levels = names(mapping_cadmium_source), labels = mapping_cadmium_source)

mapping_cadmium_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$cadmium_units.factor = factor(data$cadmium_units, levels = names(mapping_cadmium_units), labels = mapping_cadmium_units)

mapping_chromium = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$chromium.factor = factor(data$chromium, levels = names(mapping_chromium), labels = mapping_chromium)

mapping_chromium_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$chromium_source.factor = factor(data$chromium_source, levels = names(mapping_chromium_source), labels = mapping_chromium_source)

mapping_chromium_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$chromium_units.factor = factor(data$chromium_units, levels = names(mapping_chromium_units), labels = mapping_chromium_units)

mapping_cobalt = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$cobalt.factor = factor(data$cobalt, levels = names(mapping_cobalt), labels = mapping_cobalt)

mapping_cobalt_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$cobalt_source.factor = factor(data$cobalt_source, levels = names(mapping_cobalt_source), labels = mapping_cobalt_source)

mapping_cobalt_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$cobalt_units.factor = factor(data$cobalt_units, levels = names(mapping_cobalt_units), labels = mapping_cobalt_units)

mapping_copper = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$copper.factor = factor(data$copper, levels = names(mapping_copper), labels = mapping_copper)

mapping_copper_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$copper_source.factor = factor(data$copper_source, levels = names(mapping_copper_source), labels = mapping_copper_source)

mapping_copper_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$copper_units.factor = factor(data$copper_units, levels = names(mapping_copper_units), labels = mapping_copper_units)

mapping_lead = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$lead.factor = factor(data$lead, levels = names(mapping_lead), labels = mapping_lead)

mapping_lead_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$lead_source.factor = factor(data$lead_source, levels = names(mapping_lead_source), labels = mapping_lead_source)

mapping_lead_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$lead_units.factor = factor(data$lead_units, levels = names(mapping_lead_units), labels = mapping_lead_units)

mapping_manganese = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$manganese.factor = factor(data$manganese, levels = names(mapping_manganese), labels = mapping_manganese)

mapping_manganese_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$manganese_source.factor = factor(data$manganese_source, levels = names(mapping_manganese_source), labels = mapping_manganese_source)

mapping_manganese_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$manganese_units.factor = factor(data$manganese_units, levels = names(mapping_manganese_units), labels = mapping_manganese_units)

mapping_mercury = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$mercury.factor = factor(data$mercury, levels = names(mapping_mercury), labels = mapping_mercury)

mapping_mercury_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$mercury_source.factor = factor(data$mercury_source, levels = names(mapping_mercury_source), labels = mapping_mercury_source)

mapping_mercury_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$mercury_units.factor = factor(data$mercury_units, levels = names(mapping_mercury_units), labels = mapping_mercury_units)

mapping_nickel = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$nickel.factor = factor(data$nickel, levels = names(mapping_nickel), labels = mapping_nickel)

mapping_nickel_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$nickel_source.factor = factor(data$nickel_source, levels = names(mapping_nickel_source), labels = mapping_nickel_source)

mapping_nickel_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$nickel_units.factor = factor(data$nickel_units, levels = names(mapping_nickel_units), labels = mapping_nickel_units)

mapping_zinc = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$zinc.factor = factor(data$zinc, levels = names(mapping_zinc), labels = mapping_zinc)

mapping_zinc_source = c(
	"1" = "Serum",
	"2" = "Plasma",
	"3" = "Whole blood",
	"4" = "Hair",
	"5" = "Urine",
	"6" = "Ascitic fluid",
	"7" = "Pleural Fluid"
)
data$zinc_source.factor = factor(data$zinc_source, levels = names(mapping_zinc_source), labels = mapping_zinc_source)

mapping_zinc_units = c(
	"1" = "ppm",
	"2" = "microg/L"
)
data$zinc_units.factor = factor(data$zinc_units, levels = names(mapping_zinc_units), labels = mapping_zinc_units)

mapping_res_umicro = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_umicro.factor = factor(data$res_umicro, levels = names(mapping_res_umicro), labels = mapping_res_umicro)

mapping_res_umicro_casts = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_umicro_casts.factor = factor(data$res_umicro_casts, levels = names(mapping_res_umicro_casts), labels = mapping_res_umicro_casts)

mapping_res_umicro_casts_s___1 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___1.factor = factor(data$res_umicro_casts_s___1, levels = names(mapping_res_umicro_casts_s___1), labels = mapping_res_umicro_casts_s___1)

mapping_res_umicro_casts_s___2 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___2.factor = factor(data$res_umicro_casts_s___2, levels = names(mapping_res_umicro_casts_s___2), labels = mapping_res_umicro_casts_s___2)

mapping_res_umicro_casts_s___3 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___3.factor = factor(data$res_umicro_casts_s___3, levels = names(mapping_res_umicro_casts_s___3), labels = mapping_res_umicro_casts_s___3)

mapping_res_umicro_casts_s___4 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___4.factor = factor(data$res_umicro_casts_s___4, levels = names(mapping_res_umicro_casts_s___4), labels = mapping_res_umicro_casts_s___4)

mapping_res_umicro_casts_s___5 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___5.factor = factor(data$res_umicro_casts_s___5, levels = names(mapping_res_umicro_casts_s___5), labels = mapping_res_umicro_casts_s___5)

mapping_res_umicro_casts_s___6 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___6.factor = factor(data$res_umicro_casts_s___6, levels = names(mapping_res_umicro_casts_s___6), labels = mapping_res_umicro_casts_s___6)

mapping_res_umicro_casts_s___7 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___7.factor = factor(data$res_umicro_casts_s___7, levels = names(mapping_res_umicro_casts_s___7), labels = mapping_res_umicro_casts_s___7)

mapping_res_umicro_casts_s___8 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___8.factor = factor(data$res_umicro_casts_s___8, levels = names(mapping_res_umicro_casts_s___8), labels = mapping_res_umicro_casts_s___8)

mapping_res_umicro_casts_s___9 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___9.factor = factor(data$res_umicro_casts_s___9, levels = names(mapping_res_umicro_casts_s___9), labels = mapping_res_umicro_casts_s___9)

mapping_res_umicro_casts_s___10 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___10.factor = factor(data$res_umicro_casts_s___10, levels = names(mapping_res_umicro_casts_s___10), labels = mapping_res_umicro_casts_s___10)

mapping_res_umicro_casts_s___11 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___11.factor = factor(data$res_umicro_casts_s___11, levels = names(mapping_res_umicro_casts_s___11), labels = mapping_res_umicro_casts_s___11)

mapping_res_umicro_casts_s___12 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$res_umicro_casts_s___12.factor = factor(data$res_umicro_casts_s___12, levels = names(mapping_res_umicro_casts_s___12), labels = mapping_res_umicro_casts_s___12)

mapping_res_umicro_crystals = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_umicro_crystals.factor = factor(data$res_umicro_crystals, levels = names(mapping_res_umicro_crystals), labels = mapping_res_umicro_crystals)

mapping_res_umicro_cells = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_umicro_cells.factor = factor(data$res_umicro_cells, levels = names(mapping_res_umicro_cells), labels = mapping_res_umicro_cells)

mapping_res_umicro_sediment = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_umicro_sediment.factor = factor(data$res_umicro_sediment, levels = names(mapping_res_umicro_sediment), labels = mapping_res_umicro_sediment)

mapping_res_umicro_fat = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_umicro_fat.factor = factor(data$res_umicro_fat, levels = names(mapping_res_umicro_fat), labels = mapping_res_umicro_fat)

mapping_res_umicro_f_body = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_umicro_f_body.factor = factor(data$res_umicro_f_body, levels = names(mapping_res_umicro_f_body), labels = mapping_res_umicro_f_body)

mapping_res_pleural_fluid = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_pleural_fluid.factor = factor(data$res_pleural_fluid, levels = names(mapping_res_pleural_fluid), labels = mapping_res_pleural_fluid)

mapping_res_ascitic_fluid = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_ascitic_fluid.factor = factor(data$res_ascitic_fluid, levels = names(mapping_res_ascitic_fluid), labels = mapping_res_ascitic_fluid)

mapping_hep_tst = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$hep_tst.factor = factor(data$hep_tst, levels = names(mapping_hep_tst), labels = mapping_hep_tst)

mapping_hep_a = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_a.factor = factor(data$hep_a, levels = names(mapping_hep_a), labels = mapping_hep_a)

mapping_hep_a_igm_antihav = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_a_igm_antihav.factor = factor(data$hep_a_igm_antihav, levels = names(mapping_hep_a_igm_antihav), labels = mapping_hep_a_igm_antihav)

mapping_hep_a_igg_antihav = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_a_igg_antihav.factor = factor(data$hep_a_igg_antihav, levels = names(mapping_hep_a_igg_antihav), labels = mapping_hep_a_igg_antihav)

mapping_hep_a_t_antihav = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_a_t_antihav.factor = factor(data$hep_a_t_antihav, levels = names(mapping_hep_a_t_antihav), labels = mapping_hep_a_t_antihav)

mapping_hep_b = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_b.factor = factor(data$hep_b, levels = names(mapping_hep_b), labels = mapping_hep_b)

mapping_hep_b_hbsag = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_b_hbsag.factor = factor(data$hep_b_hbsag, levels = names(mapping_hep_b_hbsag), labels = mapping_hep_b_hbsag)

mapping_hep_b_igm_antihbc = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_b_igm_antihbc.factor = factor(data$hep_b_igm_antihbc, levels = names(mapping_hep_b_igm_antihbc), labels = mapping_hep_b_igm_antihbc)

mapping_hep_b_t_antihbc = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_b_t_antihbc.factor = factor(data$hep_b_t_antihbc, levels = names(mapping_hep_b_t_antihbc), labels = mapping_hep_b_t_antihbc)

mapping_hep_b_hbeag = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_b_hbeag.factor = factor(data$hep_b_hbeag, levels = names(mapping_hep_b_hbeag), labels = mapping_hep_b_hbeag)

mapping_hep_b_antihbeag = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_b_antihbeag.factor = factor(data$hep_b_antihbeag, levels = names(mapping_hep_b_antihbeag), labels = mapping_hep_b_antihbeag)

mapping_hep_b_dna = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_b_dna.factor = factor(data$hep_b_dna, levels = names(mapping_hep_b_dna), labels = mapping_hep_b_dna)

mapping_hep_c = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_c.factor = factor(data$hep_c, levels = names(mapping_hep_c), labels = mapping_hep_c)

mapping_hep_c_antihcv = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_c_antihcv.factor = factor(data$hep_c_antihcv, levels = names(mapping_hep_c_antihcv), labels = mapping_hep_c_antihcv)

mapping_hep_c_rna = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_c_rna.factor = factor(data$hep_c_rna, levels = names(mapping_hep_c_rna), labels = mapping_hep_c_rna)

mapping_hep_d = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_d.factor = factor(data$hep_d, levels = names(mapping_hep_d), labels = mapping_hep_d)

mapping_hep_d_antihdv = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_d_antihdv.factor = factor(data$hep_d_antihdv, levels = names(mapping_hep_d_antihdv), labels = mapping_hep_d_antihdv)

mapping_hep_d_rna = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_d_rna.factor = factor(data$hep_d_rna, levels = names(mapping_hep_d_rna), labels = mapping_hep_d_rna)

mapping_hep_e = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_e.factor = factor(data$hep_e, levels = names(mapping_hep_e), labels = mapping_hep_e)

mapping_hep_e_igm_antihev = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_e_igm_antihev.factor = factor(data$hep_e_igm_antihev, levels = names(mapping_hep_e_igm_antihev), labels = mapping_hep_e_igm_antihev)

mapping_hep_e_igg_antihev = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_e_igg_antihev.factor = factor(data$hep_e_igg_antihev, levels = names(mapping_hep_e_igg_antihev), labels = mapping_hep_e_igg_antihev)

mapping_hep_e_rna = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hep_e_rna.factor = factor(data$hep_e_rna, levels = names(mapping_hep_e_rna), labels = mapping_hep_e_rna)

mapping_hiv_tst = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$hiv_tst.factor = factor(data$hiv_tst, levels = names(mapping_hiv_tst), labels = mapping_hiv_tst)

mapping_hiv_tst_culture = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hiv_tst_culture.factor = factor(data$hiv_tst_culture, levels = names(mapping_hiv_tst_culture), labels = mapping_hiv_tst_culture)

mapping_hiv_tst_pcr = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hiv_tst_pcr.factor = factor(data$hiv_tst_pcr, levels = names(mapping_hiv_tst_pcr), labels = mapping_hiv_tst_pcr)

mapping_hiv_tst_serology = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$hiv_tst_serology.factor = factor(data$hiv_tst_serology, levels = names(mapping_hiv_tst_serology), labels = mapping_hiv_tst_serology)

mapping_tb_tst = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$tb_tst.factor = factor(data$tb_tst, levels = names(mapping_tb_tst), labels = mapping_tb_tst)

mapping_tb_tst_culture = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$tb_tst_culture.factor = factor(data$tb_tst_culture, levels = names(mapping_tb_tst_culture), labels = mapping_tb_tst_culture)

mapping_tb_tst_expert = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$tb_tst_expert.factor = factor(data$tb_tst_expert, levels = names(mapping_tb_tst_expert), labels = mapping_tb_tst_expert)

mapping_mal_tst = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$mal_tst.factor = factor(data$mal_tst, levels = names(mapping_mal_tst), labels = mapping_mal_tst)

mapping_mal_tst_thick_film = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$mal_tst_thick_film.factor = factor(data$mal_tst_thick_film, levels = names(mapping_mal_tst_thick_film), labels = mapping_mal_tst_thick_film)

mapping_mal_tst_rdt = c(
	"1" = "Positive",
	"2" = "Negative",
	"3" = "Indeterminate",
	"98" = "Unknown"
)
data$mal_tst_rdt.factor = factor(data$mal_tst_rdt, levels = names(mapping_mal_tst_rdt), labels = mapping_mal_tst_rdt)

mapping_res_radio = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_radio.factor = factor(data$res_radio, levels = names(mapping_res_radio), labels = mapping_res_radio)

mapping_res_abd_ultrasound = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_abd_ultrasound.factor = factor(data$res_abd_ultrasound, levels = names(mapping_res_abd_ultrasound), labels = mapping_res_abd_ultrasound)

mapping_res_abd_ct = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_abd_ct.factor = factor(data$res_abd_ct, levels = names(mapping_res_abd_ct), labels = mapping_res_abd_ct)

mapping_res_xray = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$res_xray.factor = factor(data$res_xray, levels = names(mapping_res_xray), labels = mapping_res_xray)

mapping_abx = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$abx.factor = factor(data$abx, levels = names(mapping_abx), labels = mapping_abx)

mapping_abx_typ___1 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___1.factor = factor(data$abx_typ___1, levels = names(mapping_abx_typ___1), labels = mapping_abx_typ___1)

mapping_abx_typ___2 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___2.factor = factor(data$abx_typ___2, levels = names(mapping_abx_typ___2), labels = mapping_abx_typ___2)

mapping_abx_typ___3 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___3.factor = factor(data$abx_typ___3, levels = names(mapping_abx_typ___3), labels = mapping_abx_typ___3)

mapping_abx_typ___4 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___4.factor = factor(data$abx_typ___4, levels = names(mapping_abx_typ___4), labels = mapping_abx_typ___4)

mapping_abx_typ___5 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___5.factor = factor(data$abx_typ___5, levels = names(mapping_abx_typ___5), labels = mapping_abx_typ___5)

mapping_abx_typ___6 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___6.factor = factor(data$abx_typ___6, levels = names(mapping_abx_typ___6), labels = mapping_abx_typ___6)

mapping_abx_typ___7 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___7.factor = factor(data$abx_typ___7, levels = names(mapping_abx_typ___7), labels = mapping_abx_typ___7)

mapping_abx_typ___8 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___8.factor = factor(data$abx_typ___8, levels = names(mapping_abx_typ___8), labels = mapping_abx_typ___8)

mapping_abx_typ___9 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___9.factor = factor(data$abx_typ___9, levels = names(mapping_abx_typ___9), labels = mapping_abx_typ___9)

mapping_abx_typ___10 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___10.factor = factor(data$abx_typ___10, levels = names(mapping_abx_typ___10), labels = mapping_abx_typ___10)

mapping_abx_typ___11 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___11.factor = factor(data$abx_typ___11, levels = names(mapping_abx_typ___11), labels = mapping_abx_typ___11)

mapping_abx_typ___12 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___12.factor = factor(data$abx_typ___12, levels = names(mapping_abx_typ___12), labels = mapping_abx_typ___12)

mapping_abx_typ___13 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___13.factor = factor(data$abx_typ___13, levels = names(mapping_abx_typ___13), labels = mapping_abx_typ___13)

mapping_abx_typ___14 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$abx_typ___14.factor = factor(data$abx_typ___14, levels = names(mapping_abx_typ___14), labels = mapping_abx_typ___14)

mapping_abx_tx_typ = c(
	"1" = "Empiric",
	"2" = "Empiric and Targeted",
	"3" = "Targeted",
	"98" = "Unknown"
)
data$abx_tx_typ.factor = factor(data$abx_tx_typ, levels = names(mapping_abx_tx_typ), labels = mapping_abx_tx_typ)

mapping_n_acetyl_l_cysteine = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$n_acetyl_l_cysteine.factor = factor(data$n_acetyl_l_cysteine, levels = names(mapping_n_acetyl_l_cysteine), labels = mapping_n_acetyl_l_cysteine)

mapping_n_acetyl_l_cysteine_route = c(
	"1" = "Oral",
	"10" = "Intravenous"
)
data$n_acetyl_l_cysteine_route.factor = factor(data$n_acetyl_l_cysteine_route, levels = names(mapping_n_acetyl_l_cysteine_route), labels = mapping_n_acetyl_l_cysteine_route)

mapping_dmps = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dmps.factor = factor(data$dmps, levels = names(mapping_dmps), labels = mapping_dmps)

mapping_dmps_route = c(
	"1" = "Oral",
	"10" = "Intravenous"
)
data$dmps_route.factor = factor(data$dmps_route, levels = names(mapping_dmps_route), labels = mapping_dmps_route)

mapping_dmsa = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$dmsa.factor = factor(data$dmsa, levels = names(mapping_dmsa), labels = mapping_dmsa)

mapping_dmsa_route = c(
	"1" = "Oral",
	"10" = "Intravenous"
)
data$dmsa_route.factor = factor(data$dmsa_route, levels = names(mapping_dmsa_route), labels = mapping_dmsa_route)

mapping_steriods = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$steriods.factor = factor(data$steriods, levels = names(mapping_steriods), labels = mapping_steriods)

mapping_steriods_typ = c(
	"1" = "Dexamethasone",
	"2" = "Hydrocortisone",
	"3" = "Methyleprednisolone",
	"4" = "Prednisone",
	"99" = "Other"
)
data$steriods_typ.factor = factor(data$steriods_typ, levels = names(mapping_steriods_typ), labels = mapping_steriods_typ)

mapping_steriods_dose = c(
	"1" = "High dose",
	"2" = "Low dose"
)
data$steriods_dose.factor = factor(data$steriods_dose, levels = names(mapping_steriods_dose), labels = mapping_steriods_dose)

mapping_nsaids = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$nsaids.factor = factor(data$nsaids, levels = names(mapping_nsaids), labels = mapping_nsaids)

mapping_antiviral = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$antiviral.factor = factor(data$antiviral, levels = names(mapping_antiviral), labels = mapping_antiviral)

mapping_med_vitamins = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$med_vitamins.factor = factor(data$med_vitamins, levels = names(mapping_med_vitamins), labels = mapping_med_vitamins)

mapping_outcome_escalation = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$outcome_escalation.factor = factor(data$outcome_escalation, levels = names(mapping_outcome_escalation), labels = mapping_outcome_escalation)

mapping_outcome_escalation_to = c(
	"1" = "Level 0: Usual ward care",
	"2" = "Level 1: Enhanced ward care",
	"3" = "Level 2: High dependency unit",
	"4" = "Level 3: Intensive care unit"
)
data$outcome_escalation_to.factor = factor(data$outcome_escalation_to, levels = names(mapping_outcome_escalation_to), labels = mapping_outcome_escalation_to)

mapping_tx_o2 = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$tx_o2.factor = factor(data$tx_o2, levels = names(mapping_tx_o2), labels = mapping_tx_o2)

mapping_outcome_o2_support = c(
	"1" = "Nasal prongs",
	"2" = "Simple Facemask",
	"3" = "Venturi Mask",
	"4" = "Mask with reservoir",
	"5" = "High flow Nasal Cannula (HFNC)",
	"6" = "Non Invasive Ventilation eg. Continuous positive airway pressure (CPAP) or bi-level positive airway pressure (BiPAP)",
	"7" = "Invasive Ventilation/Intubation",
	"8" = "ECMO"
)
data$outcome_o2_support.factor = factor(data$outcome_o2_support, levels = names(mapping_outcome_o2_support), labels = mapping_outcome_o2_support)

mapping_tx_rrt = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$tx_rrt.factor = factor(data$tx_rrt, levels = names(mapping_tx_rrt), labels = mapping_tx_rrt)

mapping_tx_plasma_exchange = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$tx_plasma_exchange.factor = factor(data$tx_plasma_exchange, levels = names(mapping_tx_plasma_exchange), labels = mapping_tx_plasma_exchange)

mapping_vasoactives = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$vasoactives.factor = factor(data$vasoactives, levels = names(mapping_vasoactives), labels = mapping_vasoactives)

mapping_tx_thoracentesis = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$tx_thoracentesis.factor = factor(data$tx_thoracentesis, levels = names(mapping_tx_thoracentesis), labels = mapping_tx_thoracentesis)

mapping_tx_paracentesis = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$tx_paracentesis.factor = factor(data$tx_paracentesis, levels = names(mapping_tx_paracentesis), labels = mapping_tx_paracentesis)

mapping_iv_fluid_tx = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$iv_fluid_tx.factor = factor(data$iv_fluid_tx, levels = names(mapping_iv_fluid_tx), labels = mapping_iv_fluid_tx)

mapping_iv_fluid_tx_typ___1 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___1.factor = factor(data$iv_fluid_tx_typ___1, levels = names(mapping_iv_fluid_tx_typ___1), labels = mapping_iv_fluid_tx_typ___1)

mapping_iv_fluid_tx_typ___2 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___2.factor = factor(data$iv_fluid_tx_typ___2, levels = names(mapping_iv_fluid_tx_typ___2), labels = mapping_iv_fluid_tx_typ___2)

mapping_iv_fluid_tx_typ___3 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___3.factor = factor(data$iv_fluid_tx_typ___3, levels = names(mapping_iv_fluid_tx_typ___3), labels = mapping_iv_fluid_tx_typ___3)

mapping_iv_fluid_tx_typ___4 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___4.factor = factor(data$iv_fluid_tx_typ___4, levels = names(mapping_iv_fluid_tx_typ___4), labels = mapping_iv_fluid_tx_typ___4)

mapping_iv_fluid_tx_typ___5 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___5.factor = factor(data$iv_fluid_tx_typ___5, levels = names(mapping_iv_fluid_tx_typ___5), labels = mapping_iv_fluid_tx_typ___5)

mapping_iv_fluid_tx_typ___6 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___6.factor = factor(data$iv_fluid_tx_typ___6, levels = names(mapping_iv_fluid_tx_typ___6), labels = mapping_iv_fluid_tx_typ___6)

mapping_iv_fluid_tx_typ___7 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___7.factor = factor(data$iv_fluid_tx_typ___7, levels = names(mapping_iv_fluid_tx_typ___7), labels = mapping_iv_fluid_tx_typ___7)

mapping_iv_fluid_tx_typ___8 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___8.factor = factor(data$iv_fluid_tx_typ___8, levels = names(mapping_iv_fluid_tx_typ___8), labels = mapping_iv_fluid_tx_typ___8)

mapping_iv_fluid_tx_typ___99 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___99.factor = factor(data$iv_fluid_tx_typ___99, levels = names(mapping_iv_fluid_tx_typ___99), labels = mapping_iv_fluid_tx_typ___99)

mapping_iv_fluid_tx_typ___98 = c(
	"0" = "Unchecked",
	"1" = "Checked"
)
data$iv_fluid_tx_typ___98.factor = factor(data$iv_fluid_tx_typ___98, levels = names(mapping_iv_fluid_tx_typ___98), labels = mapping_iv_fluid_tx_typ___98)

mapping_iv_access = c(
	"1" = "CVC",
	"2" = "Intra-osseous",
	"3" = "Peripheral IV"
)
data$iv_access.factor = factor(data$iv_access, levels = names(mapping_iv_access), labels = mapping_iv_access)

mapping_enteral_feeding = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$enteral_feeding.factor = factor(data$enteral_feeding, levels = names(mapping_enteral_feeding), labels = mapping_enteral_feeding)

mapping_ors_feeding = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$ors_feeding.factor = factor(data$ors_feeding, levels = names(mapping_ors_feeding), labels = mapping_ors_feeding)

mapping_f75_feeding = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$f75_feeding.factor = factor(data$f75_feeding, levels = names(mapping_f75_feeding), labels = mapping_f75_feeding)

mapping_f100_feeding = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$f100_feeding.factor = factor(data$f100_feeding, levels = names(mapping_f100_feeding), labels = mapping_f100_feeding)

mapping_tx_fluid_overload = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$tx_fluid_overload.factor = factor(data$tx_fluid_overload, levels = names(mapping_tx_fluid_overload), labels = mapping_tx_fluid_overload)

mapping_furosemide = c(
	"1" = "Yes",
	"0" = "No",
	"98" = "Unknown"
)
data$furosemide.factor = factor(data$furosemide, levels = names(mapping_furosemide), labels = mapping_furosemide)

mapping_vital_outcome = c(
	"1" = "Death",
	"2" = "Discharged alive",
	"3" = "Left against medical advice",
	"4" = "Transfer to other facility",
	"5" = "Ongoing Hospitalization",
	"98" = "Unknown"
)
data$vital_outcome.factor = factor(data$vital_outcome, levels = names(mapping_vital_outcome), labels = mapping_vital_outcome)

mapping_outcome_at_discharge = c(
	"1" = "Full recovery with sequelae",
	"2" = "Full recovery without sequelae at the time of discharge",
	"3" = "Clinically stable"
)
data$outcome_at_discharge.factor = factor(data$outcome_at_discharge, levels = names(mapping_outcome_at_discharge), labels = mapping_outcome_at_discharge)

mapping_module_2_complete = c(
	"0" = "Incomplete",
	"1" = "Unverified",
	"2" = "Complete"
)
data$module_2_complete.factor = factor(data$module_2_complete, levels = names(mapping_module_2_complete), labels = mapping_module_2_complete)

rm(list=ls(pattern="^mapping_"))


data<- data|>
        dplyr::filter(ad_state.factor=="Sokoto")|>
        dplyr::filter(!is.na(ad_state.factor))|>
        dplyr::select(-age)|>
        # hiv_fun()|>
        dplyr::mutate(Age=unlabel(age.factor),
                      Sex=unlabel(sex.factor),
                      adm1_name=toupper(ad_state.factor),
                      iso_3_code="NGA")|>
        dplyr::mutate(ad_lga_so=as.character(ad_lga_so))|>
        dplyr::mutate(adm2_name=case_when(ad_lga_so=="1"~"BINJI",
                                          ad_lga_so=="2"~"BODINGA",
                                          ad_lga_so=="3"~"DANGE-SHUNI",
                                          ad_lga_so=="4"~"GADA",
                                          ad_lga_so=="5"~"GORONYO",
                                          ad_lga_so=="6"~"GUDU",
                                          ad_lga_so=="7"~"GWADABAWA",
                                          ad_lga_so=="8"~"ILLELA",
                                          ad_lga_so=="9"~"ISA",
                                          ad_lga_so=="10"~"KEBBE",
                                          ad_lga_so=="11"~"KWARE",
                                          ad_lga_so=="12"~"RABAH",
                                          ad_lga_so=="13"~"SABON BIRNI",
                                          ad_lga_so=="14"~"SHAGARI",
                                          ad_lga_so=="15"~"SILAME",
                                          ad_lga_so=="16"~"SOKOTO NORTH",
                                          ad_lga_so=="17"~"SOKOTO SOUTH",
                                          ad_lga_so=="18"~"TAMBUWAL",
                                          ad_lga_so=="19"~"TANGAZA",
                                          ad_lga_so=="20"~"TURETA",
                                          ad_lga_so=="21"~"WAMAKO",
                                          ad_lga_so=="22"~"WURNO",
                                          ad_lga_so=="23"~"YABO",
                                          .default =ad_lga_so ))|>
        dplyr::mutate(date_hosp_admit = dplyr::if_else(
                as.Date(date_hosp_admit) > Sys.Date(),
                as.Date(NA),  # Explicitly typed NA as Date
                as.Date(date_hosp_admit)
        ))|>
        dplyr::mutate(
                hiv_status=case_when(
                        dx_hiv.factor=="Yes"~"People with HIV",
                        dx_hiv.factor=="No"~"Peoples without HIV",
                        dx_hiv.factor=="Unknown"~"Unknown HIV status",.default = NA))


return(data)

# saveRDS(data,here("data","cases.RDS"))

}

