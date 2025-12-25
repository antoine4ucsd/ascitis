#Clear existing data and graphics
rm(list=ls())
graphics.off()
#Load Hmisc library
library(Hmisc)
library(here)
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

#Read Data
# data_1=read.csv(here('data/redcap/controls','MultinationalOutbrea_DATA_2025-06-24_1141.csv'))
# datadump_1=read.csv(here('data/redcap/controls','1749647620445.data.csv'))
# head(data_1[,1:5])
# dim(data_1)
# datadump_2=read.csv(here('data/redcap/controls','1741012656326.data.csv'))
# 
# datadump_1 <- datadump_1|>dplyr::mutate(redcap_data_access_group=NA)|>
#         dplyr::relocate(redcap_data_access_group,.after = record_id)
# datadump_2 <- datadump_2|>dplyr::mutate(redcap_data_access_group=NA)|>
#         dplyr::relocate(redcap_data_access_group,.after = record_id)
# 
# data=rbind(data_1,datadump_1,datadump_2)
process_controls <- function(csv_path) {
        # Read data
        data <- read.csv(csv_path, stringsAsFactors = FALSE)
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

saveRDS(data,here("data","controls.RDS"))


}
