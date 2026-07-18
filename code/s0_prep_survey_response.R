# PURPOSE: Preprocess the raw google sheets collected data

library(tidyverse)

# Load the data ----------------------------------------------------------

raw_survey_data <- 
  read_csv("data/raw-teaching-sports-analytics-survey-responses.csv")

# Clean the column names -------------------------------------------------

clean_survey_data <- raw_survey_data |>
  janitor::clean_names()
colnames(clean_survey_data)
# [1] "timestamp"                                                                                                                                          
#  [2] "what_is_the_title_of_the_sports_analytics_course_you_taught_please_provide_the_official_title_e_g_sds_375_sports_analytics"                         
#  [3] "at_what_university_was_this_course_offered"                                                                                                         
#  [4] "in_which_department_was_this_course_offered_e_g_statistics_business"                                                                                
#  [5] "please_provide_a_brief_paragraph_description_of_the_course"                                                                                         
#  [6] "what_level_is_the_course_select_all_that_apply"                                                                                                     
#  [7] "what_were_the_prerequisites_for_your_course_select_all_that_apply"                                                                                  
#  [8] "how_many_years_has_your_course_been_offered_at_your_institution"                                                                                    
#  [9] "how_often_is_this_course_offered_at_your_institution"                                                                                               
# [10] "what_is_the_average_class_size_for_this_course"                                                                                                     
# [11] "who_is_the_target_audience_of_your_course_select_all_that_apply"                                                                                    
# [12] "what_is_your_current_role"                                                                                                                          
# [13] "which_of_the_following_describes_your_background_in_sports_analytics_select_all_that_apply"                                                         
# [14] "what_motivated_the_creation_of_your_sports_analytics_course"                                                                                        
# [15] "which_of_the_following_best_captures_the_role_of_your_sports_analytics_course_select_the_one_that_most_closely_matches_your_courses_primary_purpose"
# [16] "what_components_does_your_course_include_select_all_that_apply"                                                                                     
# [17] "what_are_the_learning_objectives_of_the_course"                                                                                                     
# [18] "which_of_the_following_topics_do_you_cover_in_your_course_select_all_that_apply"                                                                    
# [19] "which_of_the_following_sports_are_used_e_g_as_examples_data_sources_or_case_studies_in_your_course_select_all_that_apply"                           
# [20] "which_of_the_following_software_and_programming_languages_are_used_in_your_course_select_all_that_apply"                                            
# [21] "what_level_of_coding_is_expected_of_students_in_your_course"                                                                                        
# [22] "what_type_of_data_do_you_incorporate_into_your_course_select_all_that_apply"                                                                        
# [23] "how_do_you_assess_student_learning_select_all_that_apply"                                                                                           
# [24] "do_the_students_complete_a_project"                                                                                                                 
# [25] "do_students_work_on_projects_individually_or_in_groups"                                                                                             
# [26] "on_average_how_many_students_are_in_each_project_group"                                                                                             
# [27] "what_are_the_biggest_challenges_you_face_in_your_course"                                                                                            
# [28] "what_advice_would_you_give_to_someone_creating_teaching_a_sports_analytics_course"  

# Create manual titles for ease since these are a nightmare to work with:
colnames(clean_survey_data) <- 
  c("timestamp", "course_title", "school", "dept", "course_description",
    "course_level", "prereq", "years_offered", "how_often", "ave_class_size",
    "target_audience", "instructor_role", "instructor_background", 
    "motivation", "course_purpose", "course_components", "learning_obj",
    "course_topics", "course_sports", "prog_lang", "level_coding",
    "type_of_data", "assessments", "has_project", "project_ind_or_group",
    "project_group_size", "challenges", "advice")


# Remove the missing entries ---------------------------------------------

clean_survey_data <- clean_survey_data |>
  filter(!is.na(course_title))

# Save updated version ---------------------------------------------------

write_csv(clean_survey_data, "data/clean-survey-responses.csv")

