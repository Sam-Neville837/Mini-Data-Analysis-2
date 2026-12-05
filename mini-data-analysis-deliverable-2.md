# Mini Data-Analysis: Deliverable 2


Total points available: 61

# Task 0: Setup

Begin by loading your data and the tidyverse package below:

**0.1: Load Packages**

Typically, R Packages are loaded in at the very beginning of the
analysis. If you later want to use other packages, please come back and
add them here:

``` r
library(tidyverse)
library(diversedata)

#--- Add any other packages below this line ---#
library(moderndive)
library(infer)
library(here)
```

# Task 1: Your Research Questions

### 1.1: Write Research Questions (1 point)

First, write out the two research questions you defined in Milestone 1.
If you’d like to refine them, you can do so here and just write the new
question. This will guide your work through Milestone 2:

<!-------------------------- Start your work below ---------------------------->

Q1 (Primary): The question I want to explore is if there is a difference
in reported relationship quality based on sex

Q2 (Secondary): My secondary question is if disagreements/fights are
corelated with relationship duration

<!----------------------------------------------------------------------------->

# Task 2: Summarizing Your Data

### 2.1: Summarize Over Levels of a Categorical Variable **(8 points)**

Use your `tidyverse` knowledge to create one table that calculates mean
of one numeric variable for each of the levels of another categorical
variable (for example, the mean age of each class in the titanic data).

Show the outputted table.

<!-------------------------- Start your work below ---------------------------->

``` r
hcmst_clean <- hcmst |>
    mutate(relationship_quality = factor(relationship_quality, levels = c("very_poor", "poor", "fair", "good", "excellent"))) |>
    mutate(relationship_quality_binary = if_else(relationship_quality %in% c("excellent", "good", "fair"), "good", "bad")) |>
    mutate(fights_with_partner = str_replace(fights_with_partner, "_times", ""),
         fights_with_partner = str_replace(fights_with_partner, "_time", ""),
         fights_with_partner = str_replace(fights_with_partner, "_or_more", "+"),
         fights_with_partner = factor(fights_with_partner))

qualityBySex <- hcmst_clean |>
    select(relationship_quality_binary, subject_sex) |>
    group_by(subject_sex, relationship_quality_binary) |>
    summarize(count = n()) |>
    mutate(prop = count / sum(count)) |>
    select(subject_sex, relationship_quality_binary, prop)
```

    `summarise()` has regrouped the output.
    ℹ Summaries were computed grouped by subject_sex and
      relationship_quality_binary.
    ℹ Output is grouped by subject_sex.
    ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ℹ Use `summarise(.by = c(subject_sex, relationship_quality_binary))` for
      per-operation grouping (`?dplyr::dplyr_by`) instead.

``` r
qualityBySex
```

    # A tibble: 4 × 3
    # Groups:   subject_sex [2]
      subject_sex relationship_quality_binary   prop
      <chr>       <chr>                        <dbl>
    1 female      bad                         0.0274
    2 female      good                        0.973 
    3 male        bad                         0.0229
    4 male        good                        0.977 

<!----------------------------------------------------------------------------->

### 2.2: Plot Distributions (8 points)

- **2.2.1** Use `ggplot` to plot the distribution of one of the numeric
  variables in your tidied data set.

- **2.2.2** Use `ggplot` to create a visualization showing the relative
  proportions of each category/level for one of categorical variable in
  your tidied data set.

Clearly label the variable that is being plotted in each plot. Make sure
the output is as clear as possible, provide an English title along with
readable x and y column names

<!-------------------------- Start your work below ---------------------------->

``` r
hcmst_clean |>
  ggplot(aes(x=relationship_duration)) +
  geom_histogram(bins=20, color="orange") +
  labs(
    title = "Spread of Relationship Duration",
    x = "Relationship Duration (years)",
    y = "Number of Respondants"
  )
```

    Warning: Removed 35 rows containing non-finite outside the scale range
    (`stat_bin()`).

![](mini-data-analysis-deliverable-2_files/figure-commonmark/unnamed-chunk-3-1.png)

``` r
hcmst_clean |>
    ggplot(aes(x=relationship_quality, fill = subject_sex)) +
    geom_bar(position= "dodge") +
    labs(title = "Reported Relationship Quality by Men and Women",
    x = "Relationship Quality",
    y = "Number of Responses")
```

![](mini-data-analysis-deliverable-2_files/figure-commonmark/unnamed-chunk-3-2.png)

<!----------------------------------------------------------------------------->

# Task 3: Exploring Relationships

### 3.1: Visualize Relationships **(12 points)**

Now, for *each* of your research questions, choose one Graphing Task.
Discuss the results (does this help answer your research question, or
point toward more things to further explore?).

Ensure that the output of each operation is printed!

Also make sure that you’re using `dplyr` and `ggplot2` rather than base
R. Outside of this project, you may find that you prefer using base R
functions for certain tasks, and that’s just fine! But part of this
project is for you to practice the tools we learned in class, which is
dplyr and ggplot2.

**Graphing Tasks:**

- G1. Create a graph of your choosing, make one of the axes logarithmic,
  and format the axes labels so that they are easier to read but still
  say what is being measured (log-scaled).

- G2. Make a graph where it makes sense to customize the alpha
  transparency.

- G3. Create a graph that has at least two geom\_\* layers.

- G4. Create 3 histograms, with each histogram having different sized
  bins. Pick the “best” one and explain why it is the best.

- G5: Create a graph where you map the colour of a line/point/plot to
  the level of categorical variable, using a colourblind-friendly
  palette

- G6: Create a plot that involves facets (sub-panels)

All of your plots should follow the guidelines presented in class with
clear axis labels, titles, etc.

<!------------------------- Start your work below ----------------------------->

**Primary Question:**

Task:Create a graph where you map the colour of a line/point/plot to the
level of categorical variable, using a colourblind-friendly palette AND
Create a graph that has at least two geom\_\* layers.

``` r
hcmst_clean |>
  group_by(subject_sex, relationship_quality) |>
  summarize(n = n()) |>
  mutate(prop = n / sum(n)) |>
  ggplot(aes(x = relationship_quality, y = prop,
             color = subject_sex, group = subject_sex)) +
  geom_line() +
  geom_point() +
  scale_color_viridis_d(end = 0.7) +
  labs(title = "Reported Relationship Quality by Sex",
       x = "Relationship Quality",
       y = "Proportion of Responses",
       color = "Sex")
```

    `summarise()` has regrouped the output.
    ℹ Summaries were computed grouped by subject_sex and relationship_quality.
    ℹ Output is grouped by subject_sex.
    ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ℹ Use `summarise(.by = c(subject_sex, relationship_quality))` for per-operation
      grouping (`?dplyr::dplyr_by`) instead.

![](mini-data-analysis-deliverable-2_files/figure-commonmark/unnamed-chunk-4-1.png)

Discussion: This helps us answer the question of if there is a
difference in reported relationship quality based on sex. We can see the
differences in the proportion of respondents that reported a
relationship quality of each category changes as the relationship
quality improves. For example, there are slightly more female
respondents that said that they had a very poor relationship quality,
but at the other extreme, there were more men that reported and
excellent relationship quality than there were women. This graph also
does a good job of showing the differences between the two sexes in the
different categories. Some, such as poor, the proportion of respondents
is nearly the same for men and women, but others, such as excellent, the
proportions are very different.

**Secondary Question:**

Task: Make a graph where it makes sense to customize the alpha
transparency. AND Create a graph that has at least two geom\_\* layers.

``` r
ggplot(hcmst_clean, aes(x = fights_with_partner, y = relationship_duration)) +
  geom_boxplot() +
  geom_jitter(alpha = 0.2, width = 0.2) +
  labs(
    title = "Weekly Fights vs Relationship Duration",
    x = "Fights per Week",
    y = "Relationship Duration (years)"
  )
```

    Warning: Removed 35 rows containing non-finite outside the scale range
    (`stat_boxplot()`).

    Warning: Removed 35 rows containing missing values or values outside the scale range
    (`geom_point()`).

![](mini-data-analysis-deliverable-2_files/figure-commonmark/unnamed-chunk-5-1.png)

Discussion: This graph shows us the average relationship for each
quantity of fights. While this graph doesn’t directly answer the
question it does open up some intersting questions. For example, the
category with the longest relationship duration did not respond to how
many fights they have per week. From the data we do have however, it
appears that newer relatiosnhips tend to have slightly mroe fights than
older ones but there is not a strong enough correlation to say anything
concrete.

<!----------------------------------------------------------------------------->

### 3.2: Fit a Model **(3 points)**

Fit a linear model or run a hypothesis test that provides insight on
this variable with respect to the research question. Store the model
object as a variable, and print its output to screen.

<!-------------------------- Start your work below ---------------------------->

``` r
null_distribution <- hcmst_clean |>
  specify(formula = relationship_quality_binary ~ subject_sex, success='good') |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type="permute") |>
  calculate(stat = "diff in props", order = c("male", "female"))

null_distribution
```

    Response: relationship_quality_binary (factor)
    Explanatory: subject_sex (fact...
    # A tibble: 1,000 × 2
       replicate     stat
           <int>    <dbl>
     1         1  0.0197 
     2         2  0.0136 
     3         3 -0.00775
     4         4 -0.0139 
     5         5 -0.00470
     6         6  0.00753
     7         7 -0.00164
     8         8 -0.0139 
     9         9  0.0106 
    10        10 -0.00164
    # ℹ 990 more rows

``` r
obs_diff_prop <- hcmst_clean |>
  specify(formula = relationship_quality_binary ~ subject_sex, success='good') |>
  calculate(stat = "diff in props", order = c("male", "female"))


visualize(null_distribution) + 
  shade_p_value(obs_stat = obs_diff_prop, direction = "both")
```

![](mini-data-analysis-deliverable-2_files/figure-commonmark/unnamed-chunk-6-1.png)

<!----------------------------------------------------------------------------->

### 3.3: Investigate Your Model (3 points)

Produce something relevant from your fitted model: either predictions on
Y, or a single value like a regression coefficient or a p-value.

- Be sure to indicate in writing what you chose to produce.
- Your code should either output a tibble (in which case you should
  indicate the column that contains the thing you’re looking for), or
  the thing you’re looking for itself.
- Obtain your results using the `moderndive` package we have used in
  class.

<!-------------------------- Start your work below ---------------------------->

I chose to produce the p-value from my hypothesis test. This p-value is
very large which indicates that that there is not a relationship and we
fail to reject the null hypothesis.

``` r
null_distribution |> 
  get_p_value(obs_stat = obs_diff_prop, direction = "both")
```

    # A tibble: 1 × 1
      p_value
        <dbl>
    1   0.648

<!----------------------------------------------------------------------------->

# Task 4: Reading and writing data

Get set up for this exercise by making a folder called `output` in the
top level of your project folder / repository. You’ll be saving things
there.

### 4.1 Output Using `here()` (3 points)

Take a summary table that you made from Task 2.1, and write it as a csv
file in your `output` folder. Use the `here::here()` function.

- **Robustness criteria**: You should be able to move your Mini Project
  repository / project folder to some other location on your computer,
  or move this very `.qmd` file to another location within your project
  repository / folder, and your code should still work.
- **Reproducibility criteria**: You should be able to delete the csv
  file, and remake it simply by rendering this `.qmd` file.

<!-------------------------- Start your work below ---------------------------->

``` r
dir.create(here('output'))
```

    Warning in dir.create(here("output")): '/Users/samneville/Library/Mobile
    Documents/com~apple~CloudDocs/Baylor/Sophmore/Fall 2026/2300/Mini Data Analysis
    2/output' already exists

``` r
write_csv(qualityBySex, here("output", "quality_by_sex.csv"))
```

<!----------------------------------------------------------------------------->

### 4.2 Input Using `here()` (3 points)

Write your model object from Task 3.2 to an R binary file (an RDS), and
load it again. Be sure to save the binary file in your `output` folder.
Use the functions `saveRDS()` and `readRDS()`.

- The same robustness and reproducibility criteria as in 4.1 apply here.

<!-------------------------- Start your work below ---------------------------->

``` r
saveRDS(null_distribution, here('output', 'null_distribution.rds'))
null_distribution_loaded <- readRDS(here('output', 'null_distribution.rds'))

null_distribution_loaded
```

    Response: relationship_quality_binary (factor)
    Explanatory: subject_sex (fact...
    # A tibble: 1,000 × 2
       replicate     stat
           <int>    <dbl>
     1         1  0.0197 
     2         2  0.0136 
     3         3 -0.00775
     4         4 -0.0139 
     5         5 -0.00470
     6         6  0.00753
     7         7 -0.00164
     8         8 -0.0139 
     9         9  0.0106 
    10        10 -0.00164
    # ℹ 990 more rows

<!----------------------------------------------------------------------------->

# Task 5: Tidy Your Submission Overall

Check over your document and GitHub repository for the following:

### 5.1: Coherence **(2 points)**

The document should read sensibly from top to bottom, with no major
continuity errors. An example of a major continuity error is having a
data set listed for Task 3 that is not part of one of the data sets
listed in Task 1.

### 5.2: Error-free code **(2 points)**

For full marks, all code in the document should run without error and be
completely reproducible.

### 5.3 README **(6 points)**

There should be a file named `README.md` at the top level of your
repository. Its contents should automatically appear when you visit the
repository on GitHub.

Minimum contents of the README file:

- In a sentence or two, explains what this repository is, so that
  future-you or someone else stumbling on your repository can be
  oriented to the repository.
- List the files/folders contained in the repository
- In a sentence or two, briefly explains how to engage with the
  repository. You can assume the person reading knows the material from
  CSI 2300. Basically, if a visitor to your repository wants to explore
  your project, what should they know? How can they reproduce your
  report?

### 5.4 Generative AI Disclosure **(3 points)**

In this course, Generative AI can be used in the following ways:

- to clarify concepts discussed in class

- as an “advanced search engine” (i.e., searching error codes)

- debugging code that students wrote and attempted to debug on their own

Generative AI **CANNOT** be used to generate text or code (including
comments) from scratch.

Any use of Generative AI must be disclosed.

**To disclose your use, please copy and paste the following template
into the README of your GitHub Repository and fill out the relevant
details** \[in square brackets\]. BE SPECIFIC. Saying you used it to
debug your code is not enough. Explicitly describe where you got stuck

Here is an example of a specific, explicit debug:

> “I had the error `attempt to apply non-function` after running my
> code. I used Claude to help me identify that this error was due to me
> attempting to multiply two numbers together without the use of a `*`,
> i.e. `(2)(3)` instead of `2*3`.”

``` markdown

## Generative AI Statement 

Generative AI (through [LIST MODELS USED, i.e. ChatGPT, CoPilot)] was used to 
help me complete  this assignment in the following ways. 

1. [Describe here]

2. [Describe here]

...

I affirm that Generative AI was not used to generate text, code, or comments for 
my assessments. 
```

If you did not use Generative AI, please include the following in your
README:

``` markdown

## Generative AI Statement 

Generative AI was not used in any way throughout this assignment.
```

Assessments suspected of having AI-generated text and/or code, or
assignments where the Generative AI use was not disclosed, will be
flagged and temporarily assigned a grade of zero. Students will be
required to meet with the instructor to receive a grade.

### 5.5 Output **(4 points)**

All output on GitHub is readable, recent and relevant:

- All `.qmd` files have been rendered to their output `.md` files.
- All rendered `.md` files are viewable without errors on Github.
  Examples of errors: Missing plots, “Sorry about that, but we can’t
  show files that are this big right now” messages, error messages from
  broken R code
- All of these output files are up-to-date – that is, they haven’t
  fallen behind after the source (`.qmd`) files have been updated.
- There should be no relic output files. For example, if you were
  rendering a `.qmd` to `.html`, but then changed the output to be only
  a markdown file, then the `.html` file is a relic and should be
  deleted.

# Step 4: Submission

### 4.1: Tag a Release **(1 point)**

To submit this milestone, tag a release on GitHub and submit the link to
Canvas.
