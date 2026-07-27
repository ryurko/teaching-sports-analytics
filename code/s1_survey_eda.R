# PURPOSE: Explore survey results and create relevant figures for manuscript

library(tidyverse)

# Load clean survey data -------------------------------------------------

survey_data <- read_csv("data/clean-survey-responses.csv")

# Basics about course background -----------------------------------------

# How many unique schools:
length(unique(survey_data$school))
# [1] 24
# On inspection - UT Austin, Trinity University (TX), and SMU each have 2

# Unique dept names (this is probably ugly)
unique(survey_data$dept)
# [1] "Statistics"
#  [2] "Department of Kinesiology & Health Education"
#  [3] "Statistics & Data Science"
#  [4] "Complex Network Analysis MS Program (university-level interdisciplinary program)"
#  [5] "Statistical & Data Sciences"
#  [6] "Business (Data Analytics)"
#  [7] "Mathematics"
#  [8] "Mathematics and Science"
#  [9] "Mathematical Sciences"
# [10] "Kinesiology"
# [11] "Department of Statistics"
# [12] "School of Business, Dept. of Marketing, Sport Management Program"
# [13] "\"Discovery Seminar\" (a first-semester undergrad seminar in the faculty's area of expertise; not tied to specific department)"
# [14] "Statistics and Operations Research"
# [15] "Department of Mathematics"
# [16] "Business Analytics"
# [17] "Department of Statistics & Data Science"
# [18] "Statistics and Data Sciences"
# [19] "Sport Management"

# Since this will be targeted towards stats ds ed journal, will create a similar
# figure to Fig 3 in Branson et al that displays the count of course type by whether or not
# it is taught by a statistics and/or data science department

# Should also report in the paper how many are taught by sports management, along with mentioning
# of the other types (eg Kinesiology)

survey_data <- survey_data |>
  mutate(
    is_stats = as.numeric(str_detect(tolower(dept), "stat")),
    is_ds = as.numeric(str_detect(tolower(dept), "data sci")),
    is_sm = as.numeric(str_detect(tolower(dept), "sport man"))
  )

table(survey_data$is_stats)
#  0  1
# 13 14
table(survey_data$is_ds)
#  0  1
# 22  5
table(survey_data$is_sm)
#  0  1
# 25  2
# only 2 sport management classes

# View the course level
table(survey_data$course_level)
#  Graduate           Undergraduate Undergraduate, Graduate
#         3                      19                       5
table(survey_data$course_level) / nrow(survey_data)
#  Graduate           Undergraduate Undergraduate, Graduate
# 0.1111111               0.7037037               0.1851852

# Create the same visual as Fig 3:
dept_level_bars <- survey_data |>
  mutate(
    is_stat_ds = pmax(is_stats, is_ds),
    course_level = recode_values(
      course_level,
      "Undergraduate" ~ "Undergraduate-only",
      "Graduate" ~ "Graduate-only",
      "Undergraduate, Graduate" ~ "Both"
    )
  ) |>
  group_by(course_level, is_stat_ds) |>
  summarize(n_classes = n(), .groups = "drop") |>
  mutate(
    course_level = fct_relevel(
      course_level,
      "Undergraduate-only",
      "Graduate-only",
      "Both"
    )
  ) |>
  ggplot(aes(x = course_level, y = n_classes, fill = as.factor(is_stat_ds))) +
  geom_bar(stat = "identity", position = "stack") +
  ggthemes::scale_fill_colorblind(labels = c("No", "Yes")) +
  labs(
    x = "Student-level",
    y = "Number of classes",
    fill = "Taught by statistics and/or data science department?"
  ) +
  theme_light() +
  theme(legend.position = "bottom")
dept_level_bars
cowplot::save_plot(
  "figs/dept_level_bars.pdf",
  dept_level_bars,
  ncol = 1,
  nrow = 1
)

# See that roughly half are stats/ds for undergrad or both, while most of
# grad are from stat/ds

# Make a summary about prereqs, first by making a helper function to
# process multi-select options
process_multi_select <- function(data, column_name) {
  data |>
    select(all_of(column_name)) |>
    drop_na() |>
    # Split by comma only if it's NOT inside parentheses
    mutate(choices = str_split(!!sym(column_name), ",(?![^()]*\\))")) |>
    unnest(choices) |>
    mutate(choices = str_trim(choices)) |>
    filter(choices != "") |>
    count(choices, name = "count") |>
    mutate(pct = count / nrow(data)) |>
    arrange(desc(count))
}

# Make the list of the predefined selections (adding Excel):
prereq_list <- c(
  "None (it's an introductory course).",
  "Introductory statistics / data science course",
  "Calculus",
  "Linear algebra",
  "Linear regression",
  "Machine learning fundamentals",
  "Mathematical statistics (undergraduate level)",
  "Calculus-based probability theory",
  "Basic R programming",
  "Basic Python programming",
  "Familiarity with Excel"
)

prereq_summary <- survey_data |>
  process_multi_select("prereq") |>
  # clean up to merge the excel together
  mutate(
    choices = ifelse(
      str_detect(choices, "Excel"),
      "Familiarity with Excel",
      choices
    ),
    choices = ifelse(choices %in% prereq_list, choices, "Other")
  ) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  # Add 1 to Basic R programming due to the intermediate input:
  mutate(
    count = ifelse(choices == "Basic R programming", count + 1, count),
    pct = count / nrow(survey_data),
    choices = str_remove(choices, "\\.")
  )

# Make a bar chart for prereqs
prereq_count_bars <- prereq_summary |>
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = count)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  coord_flip() +
  theme_light() +
  # theme(plot.margin = margin(t = 5.5,
  #                            r = 8.5,
  #                            b = 5.5,
  #                            l = 5.5)) +
  labs(x = "", y = "Number of courses with prerequisite")
prereq_count_bars
cowplot::save_plot(
  "figs/prereq_count_bars.pdf",
  prereq_count_bars,
  ncol = 1,
  nrow = 1
)

# Create summaries for each of the years and how often variables:
# (feels better for tables)
years_summary <- survey_data |>
  group_by(years_offered) |>
  count() |>
  mutate(pct = n / nrow(survey_data) * 100)
years_summary
#   years_offered         n   pct
#   <chr>             <int> <dbl>
# 1 0-1 years             8  29.6
# 2 2-3 years             8  29.6
# 3 4-6 years             6  22.2
# 4 more than 6 years     5  18.5
how_often_summary <- survey_data |>
  group_by(how_often) |>
  count() |>
  mutate(pct = n / nrow(survey_data) * 100)
how_often_summary
#   how_often                                 n   pct
#   <chr>                                 <int> <dbl>
# 1 Every other year                          6 22.2
# 2 Every semester                            3 11.1
# 3 Less frequently than every other year     2  7.41
# 4 Once a year                              16 59.3

# Display class size as bar chart (vertical bars to be like histogram)
class_size_bars <- survey_data |>
  mutate(
    ave_class_size = str_remove(ave_class_size, " students"),
    ave_class_size = fct_relevel(
      ave_class_size,
      "Fewer than 10",
      "10-19",
      "20-29",
      "30-49",
      "50-99",
      "100 or more"
    )
  ) |>
  group_by(ave_class_size) |>
  count() |>
  ggplot(aes(x = ave_class_size, y = n)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  theme_light() +
  labs(x = "Average number of students in class", y = "Number of courses")
class_size_bars
cowplot::save_plot(
  "figs/class_size_bars.pdf",
  class_size_bars,
  ncol = 1,
  nrow = 1
)

# Target audience? Following similar structure to prereq
target_list <- c(
  "Statistics and/or Data Science majors",
  "Sports Analytics majors",
  "Computer Science majors",
  "Business or Economics majors",
  "First year undergraduate students (e.g., freshman seminar)",
  "Students interested in working in sports analytics",
  "Students getting exposure in sports analytics",
  # Adding sports management majors due to frequency
  "Sports Management majors"
)

target_summary <- survey_data |>
  process_multi_select("target_audience") |>
  # clean up to merge the excel together
  mutate(
    choices = ifelse(
      str_detect(tolower(choices), "sport man"),
      "Sports Management majors",
      choices
    ),
    choices = ifelse(choices %in% target_list, choices, "Other")
  ) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Make a bar chart for target audience
target_count_bars <- target_summary |>
  filter(choices != "Other") |>
  mutate(
    choices = replace_values(
      choices,
      "First year undergraduate students (eg., freshman seminar)" ~ "First year undergraduate students"
    ),
    choices = fct_reorder(choices, count)
  ) |>
  ggplot(aes(x = choices, y = count)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Number of courses aimed at target audience")
target_count_bars
cowplot::save_plot(
  "figs/target_count_bars.pdf",
  target_count_bars,
  ncol = 1,
  nrow = 1
)


# Instructor background --------------------------------------------------

# Current role
table(survey_data$instructor_role)
# Affiliate Assistant Professor                       Faculty
#                             1                            26
# well that's easy

# background in sports analytics
background_list <- c(
  "Currently or previously worked full-time in the sports industry (i.e., for a professional or collegiate team, in sports media, or for a sports data/technology vendor)",
  "Currently or previously worked part-time, interned, or consulted in the sports industry",
  "Actively publish sports analytics research",
  "Educator that uses sports datasets for class examples"
)

background_summary <- survey_data |>
  process_multi_select("instructor_background") |>
  # Fix the fact the one is broke up:
  mutate(
    choices = replace_values(
      choices,
      "Currently or previously worked part-time" ~ "Currently or previously worked part-time, interned, or consulted in the sports industry"
    )
  ) |>
  filter(
    !(choices %in% c("interned", "or consulted in the sports industry"))
  ) |>
  mutate(choices = ifelse(choices %in% background_list, choices, "Other")) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Feels like a good one for in-text description:
#   choices                                                              count    pct
#   <chr>                                                                <int>  <dbl>
# 1 Actively publish sports analytics research                              20 0.741
# 2 Currently or previously worked full-time in the sports industry (ie…     4 0.148
# 3 Currently or previously worked part-time, interned, or consulted in…     7 0.259
# 4 Educator that uses sports datasets for class examples                   22 0.815
# 5 Other                                                                    1 0.0370

# Course structure and content -------------------------------------------

table(survey_data$course_purpose)
# 17 - sports analytics course focused on answering meainingful sports questions
# 8 - a statistics or data science course using sports examples to teach core methods
# 1 - A sports analytics course focused on exposing students to high level of math and stats in sports analytics and providing students an opportunity to actually produce quality work on high-level projects.
# 1 - providing Sport Management students with statistical tools they can apply in their professional careers

# Components (similar to prereq)
comp_list <- c(
  "Lectures",
  "Student-led projects (i.e., students originate problem scope on their own)",
  "Projects provided by instructor (i.e., instructor provides list of potential projects for students to choose from)",
  "Projects with school athletics",
  "Projects with external partners (e.g., professional sports teams/leagues, vendors)",
  "Guest talks from industry professionals",
  "Discussion-based seminars",
  "Labs (e.g., students working on in-class data analysis in R/Python)"
)

component_summary <- survey_data |>
  process_multi_select("course_components") |>
  # clean up to merge the excel together
  mutate(
    choices = ifelse(choices %in% comp_list, choices, "Other"),
    choices = replace_values(
      choices,
      "Student-led projects (i.e., students originate problem scope on their own)" ~ "Student-led projects",
      "Projects provided by instructor (i.e., instructor provides list of potential projects for students to choose from)" ~ "Projects provided by instructor",
      "Projects with external partners (e.g., professional sports teams/leagues, vendors)" ~ "Projects with external partners",
      "Labs (e.g., students working on in-class data analysis in R/Python)" ~ "Labs"
    )
  ) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Make a bar chart for prereqs
comp_count_bars <- component_summary |>
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = count)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Number of courses with component")
comp_count_bars
cowplot::save_plot(
  "figs/component_count_bars.pdf",
  comp_count_bars,
  ncol = 1,
  nrow = 1
)

# Learning objectives... maybe a word cloud??? Or just description summary...

# Next - topics (should also do the histogram on number of topics taught)
topic_list <- c(
  "Expected value of discrete game states",
  "Win probability",
  "(Regularized) Adjusted Plus-Minus",
  "Bradley-Terry models for pairwise comparisons",
  "Regression to the mean",
  "Linear regression",
  "Hypothesis testing",
  "Drafts",
  "Strength of schedule",
  "Elo ratings",
  "State-space models",
  "Mixed-effects or multilevel models",
  "Hierarchical Bayesian models",
  "Simulations",
  "Generalized linear models",
  "Generalized additive models",
  "Machine learning techniques",
  "Markov chains",
  "Markov decision processes",
  "Player-tracking data",
  "Pose/skeletal data",
  "Aging curves",
  "Sports betting",
  "Spatio-temporal statistics"
)

topic_summary <- survey_data |>
  mutate(
    course_topics = str_remove(
      course_topics,
      " \\(e\\.g\\., run expectancy, expected goals, expected points\\)"
    ),
    course_topics = str_remove(
      course_topics,
      " \\(e\\.g\\., draft value chart\\)"
    ),
    course_topics = str_remove(course_topics, " \\(e\\.g\\., Kalman filter\\)"),
    course_topics = str_remove(course_topics, " \\(e\\.g\\., random forests\\)")
  ) |>
  process_multi_select("course_topics")
topic_summary <- topic_summary |>
  # clean up to merge the excel together
  mutate(choices = ifelse(choices %in% topic_list, choices, "Other")) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Make a bar chart for prereqs
topic_count_bars <- topic_summary |>
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = count)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Number of courses with topic")
topic_count_bars
cowplot::save_plot(
  "figs/topic_count_bars.pdf",
  topic_count_bars,
  ncol = 1,
  nrow = 1
)


# Next the sports:
sports_list <- c(
  "Baseball",
  "Softball",
  "Basketball",
  "American Football",
  "Soccer",
  "Hockey",
  "Tennis",
  "Golf",
  "Racing",
  "Combat sports",
  "Esports",
  "Cricket",
  "Volleyball",
  "Lacrosse",
  "Field Hockey",
  "Swimming",
  "Track & Field",
  "Wrestling"
)

sports_summary <- survey_data |>
  process_multi_select("course_sports")
sports_summary <- sports_summary |>
  mutate(choices = ifelse(choices %in% sports_list, choices, "Other")) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Make a bar chart for prereqs
sports_count_bars <- sports_summary |>
  # Remove other from the plot:
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = count)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Number of courses with sport")
sports_count_bars
cowplot::save_plot(
  "figs/sports_count_bars.pdf",
  sports_count_bars,
  ncol = 1,
  nrow = 1
)

# Repeat for programming languages:

language_list <- c(
  "R",
  "Python",
  "Excel",
  "Power BI or Tableau",
  "Stan",
  "Stan",
  "PyMC",
  "Stata",
  "Minitab",
  "SAS"
)

language_summary <- survey_data |>
  process_multi_select("prog_lang")
# Just use the Others here...
# language_summary <- language_summary |>
#   mutate(choices = ifelse(choices %in% language_list, choices, "Other")) |>
#   group_by(choices) |>
#   summarize(count = sum(count), .groups = "drop") |>
#   mutate(pct = count / nrow(survey_data),
#          choices = str_remove(choices, "\\."))

# Make a bar chart for language
lang_count_bars <- language_summary |>
  # Remove other from the plot:
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = count)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Number of courses with programming language")
lang_count_bars
cowplot::save_plot(
  "figs/lang_count_bars.pdf",
  lang_count_bars,
  ncol = 1,
  nrow = 1
)

# Coding expectation:

coding_exp_bars <- survey_data |>
  group_by(level_coding) |>
  count() |>
  ungroup() |>
  mutate(
    level_coding = str_remove(level_coding, "(Students are expected to )"),
    level_coding = str_remove(level_coding, "(Students are )"),
    level_coding = str_remove(level_coding, "\\."),
    level_coding = fct_reorder(level_coding, n)
  ) |>
  ggplot(aes(x = level_coding, y = n)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  coord_flip() +
  theme_light() +
  labs(x = "Expectation for level of coding", y = "Number of courses")
# Better as just reported numbers in text:
survey_data |>
  group_by(level_coding) |>
  count()
#   level_coding                                                               n
#   <chr>                                                                  <int>
# 1 Students are expected to develop code scripts to complete assignments.    18
# 2 Students are expected to develop software packages.                        1
# 3 Students are expected to insert code into a terminal or notebook inte…     4
# 4 Students are not expected to do any coding.                                4
# # coding_exp_bars
# cowplot::save_plot("figs/coding_exp_bars.pdf",
#                    coding_exp_bars, ncol = 1, nrow = 1)

# Type of data:
survey_data |>
  group_by(type_of_data) |>
  count() |>
  View()

data_list <- c(
  "Publicly available sports data",
  "Datasets from your institution's athletic programs",
  "Proprietary datasets provided by external partners"
)

data_summary <- survey_data |>
  process_multi_select("type_of_data")
# 1 person said:
# data sets I have collected                             1 0.0370
# Will mark as other and not include in the plot
data_summary
# # A tibble: 4 × 3
#   choices                                            count    pct
#   <chr>                                              <int>  <dbl>
# 1 Publicly available sports data                        27 1
# 2 Datasets from your institution's athletic programs     6 0.222
# 3 Proprietary datasets provided by external partners     6 0.222
# 4 data sets I have collected                             1 0.0370
# Another one that feels fine as just in-line text

# Assessments, learning, and projects ------------------------------------

# Assessments:
assess_list <- c(
  "In-class quizzes and/or exams",
  "Take-home quizzes and/or exams",
  "Homework assignments",
  "In-class lab assignments",
  "Project",
  "Attendance / participation"
)

assess_summary <- survey_data |>
  process_multi_select("assessments")

# Make a bar chart for language
assess_count_bars <- assess_summary |>
  # Remove other from the plot:
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = count)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Number of courses with assessment")
assess_count_bars
cowplot::save_plot(
  "figs/assess_count_bars.pdf",
  assess_count_bars,
  ncol = 1,
  nrow = 1
)

# Courses with project:
table(survey_data$has_project)
#  No Yes
#   3  24
# Good - agrees with the other question!

# For projects, whats the type?
survey_data |>
  filter(has_project == "Yes") |>
  pull(project_ind_or_group) |>
  table()
#  Group projects Individual projects
#              15                   9

# Project size:
project_size_bars <- survey_data |>
  filter(has_project == "Yes", project_ind_or_group == "Group projects") |>
  group_by(project_group_size) |>
  count() |>
  ggplot(aes(x = project_group_size, y = n)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  theme_light() +
  labs(
    x = "Average number of students in each project group",
    y = "Number of courses"
  )
project_size_bars
cowplot::save_plot(
  "figs/project_size_bars.pdf",
  project_size_bars,
  ncol = 1,
  nrow = 1
)

# None with 6 or more - not surprising

# Biggest challenges -----------------------------------------------------

challenge_list <- c(
  "Designing assessments that fairly evaluate student learning",
  "Finding datasets",
  "Students' varying levels of statistical or programming background",
  "Lack of existing teaching materials or textbooks",
  "Keeping course content up to date",
  "Engaging students who are primarily interested in sports but not analytics",
  "Engaging students who are primarily interested in analytics but not sports",
  "The amount of grading required",
  "Access to guest speakers",
  "Finding collaborations with athletics departments or teams",
  "Low or inconsistent student enrollment"
)

challenge_summary <- survey_data |>
  process_multi_select("challenges")
challenge_summary <- challenge_summary |>
  mutate(choices = ifelse(choices %in% challenge_list, choices, "Other")) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Make a bar chart for prereqs
challenge_count_bars <- challenge_summary |>
  # Remove other from the plot:
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = count)) +
  geom_bar(stat = "identity", fill = "black", color = "white") +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Number of courses with challenge")
challenge_count_bars

# Maybe with the text this is better as a table
challenge_summary |>
  # Remove other from the plot:
  filter(choices != "Other") |>
  arrange(desc(count))
#    choices                                                                    count    pct
#    <chr>                                                                      <int>  <dbl>
#  1 Students' varying levels of statistical or programming background             21 0.778
#  2 Designing assessments that fairly evaluate student learning                   14 0.519
#  3 Keeping course content up to date                                             13 0.481
#  4 Engaging students who are primarily interested in sports but not analytics    10 0.370
#  5 The amount of grading required                                                 9 0.333
#  6 Finding collaborations with athletics departments or teams                     8 0.296
#  7 Finding datasets                                                               7 0.259
#  8 Lack of existing teaching materials or textbooks                               7 0.259
#  9 Engaging students who are primarily interested in analytics but not sports     4 0.148
# 10 Access to guest speakers                                                       2 0.0741
# 11 Low or inconsistent student enrollment                                         1 0.0370

# Summary of advice... maybe just in text? dont want too many word clouds...
