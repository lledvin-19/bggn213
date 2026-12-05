# Class 19: Pertussis_MiniProject
Leya Ledvin A15629760

## Background

Pertussis (a.k.a whooping cough) is a lung infection caused by the
bacteria *B. Petussis*.

Anyone of any age can become infected but it is most dangerous for
infants under 1 year old.

## Case number from the CDC

> Q1. Using either the archival file (pertussis.csv) or the most recent
> data on the NNDSS assign the CDC pertussis case number data to a data
> frame called cdc and use ggplot to make a plot of cases numbers over
> time. To this plot add a line for the introduction of the first
> pertussis vaccine in 1946. You can use the geom_vline() function to
> add this line.

``` r
library(readr)
cdc <- read_csv("pertussis.csv")
head(cdc)
```

    # A tibble: 6 × 3
       Year  Cases Status   
      <dbl>  <dbl> <chr>    
    1  1922 107473 Finalized
    2  1923 164191 Finalized
    3  1924 165418 Finalized
    4  1925 152003 Finalized
    5  1926 202210 Finalized
    6  1927 181411 Finalized

``` r
library(ggplot2)
ggplot(cdc) + 
  aes(Year, Cases) + 
  geom_point() + 
  geom_line() + 
  labs(title = "Pertussis Cases by Year (1922-2025)",
       x = "Year",
       y = "Number of cases") + 
  scale_y_continuous(labels = scales::label_comma())
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-2-1.png)

> Q2. Using the ggplot geom_vline() function add lines to your previous
> plot for the 1992 switch to the aP vaccine (DTaP), along with the
> roll-out of “booster shots” in 2005 (Tdap). You can also add a line
> for your birthday or any other notable event that you think might be
> relevant. See example in the hint below. What do you notice about case
> numbers around these events?

After 1946 when a vaccine was made, the number of cases starts to go
down. In 1992 they started using DTaP, one of the major aP vaccines and
in 2005 they introduced a booster shot. In 2020, Covid occurred and the
number of cases went down because of masking and social distancing.
There could’ve been an uptick after 2005 because immunity could’ve
started wearing off and it is also possible that less people started
getting vaccinated.

``` r
base <- ggplot(cdc) + 
  aes(Year, Cases) + 
  geom_point() + 
  geom_line() + 
  labs(title = "Pertussis Cases by Year (1922-2025)",
       x = "Year",
       y = "Number of cases") + 
  scale_y_continuous(labels = scales::label_comma()) + 
  geom_vline(xintercept= 1946, col = "blue", linetype = "dashed") + 
  geom_vline(xintercept = 1992, col = "red", linetype = "dashed") +
  geom_vline(xintercept = 2005, col = "green", linetype = "dashed") + 
  geom_vline(xintercept = 2020, col = "orange", linetype = "dashed")
print(base)
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-3-1.png)

``` r
base + 
  geom_vline(xintercept = 1946, )
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-4-1.png)

> Q3. Describe in your own words what happened after the introduction of
> the aP vaccine? Do you have a possible explanation for the observed
> trend? Discuss this with your classmates and/or instructor.

aP induced protection wanes faster than the previous wP vaccine which
you can see in the uptick in cases near 2005. It could be becasue the aP
vaccine only protects you against a limited number of strains of the
Pertussis virus compared to the wP vaccine. They may also just trigger
different types of immune responses where after Wp vaccine the body
retains “memory” better. There could also be an increase in the
hesitancy for parents to vaccinate their children which could also be
leading to the uptick.

Key question for the field:

<u>Why does aP induced protection wane faster than wP induced
protection? What is missing and how can we add it back?</u>

## CMI-PB

The CMI-PB project aims to help answer this big question by making data
about the immune response to Pertussis booster (PB) shots available.

The project website returns data via a JSON format API that we can read
with the help of the **jsonlite** package.

``` r
library(jsonlite)
subject <- read_json("https://www.cmi-pb.org/api/subject", simplifyVector = TRUE) 
head(subject, 3)
```

      subject_id infancy_vac biological_sex              ethnicity  race
    1          1          wP         Female Not Hispanic or Latino White
    2          2          wP         Female Not Hispanic or Latino White
    3          3          wP         Female                Unknown White
      year_of_birth date_of_boost      dataset
    1    1986-01-01    2016-09-12 2020_dataset
    2    1968-01-01    2019-01-28 2020_dataset
    3    1983-01-01    2016-10-10 2020_dataset

> Q4. How many aP and wP infancy vaccinated subjects are in the dataset?

``` r
table(subject$infancy_vac)
```

    aP wP 
    87 85 

There are 87 individuals with the aP vaccine and 85 individuals with the
wP vaccine.

> Q5. How many Male and Female subjects/patients are in the dataset?

``` r
table(subject$biological_sex)
```

    Female   Male 
       112     60 

There are 112 females and 60 males.

> Q6. What is the breakdown of race and biological sex (e.g. number of
> Asian females, White males etc…)?

``` r
table(subject$race, subject$biological_sex)
```

                                               
                                                Female Male
      American Indian/Alaska Native                  0    1
      Asian                                         32   12
      Black or African American                      2    3
      More Than One Race                            15    4
      Native Hawaiian or Other Pacific Islander      1    1
      Unknown or Not Reported                       14    7
      White                                         48   32

``` r
library(lubridate)
today()
```

    [1] "2026-12-04"

``` r
today() - ymd("2000-11-19")
```

    Time difference of 9511 days

``` r
time_length( today() - ymd("2000-11-19"),  "years")
```

    [1] 26.0397

> Q7. Using this approach determine (i) the average age of wP
> individuals, (ii) the average age of aP individuals; and (iii) are
> they significantly different?

``` r
library(lubridate)

subject$age <- time_length(today() - ymd(subject$year_of_birth), "years")

mean(subject$age)
```

    [1] 33.14385

> Q8. Determine the age of all individuals at time of boost?

``` r
int <- ymd(subject$date_of_boost) - ymd(subject$year_of_birth)
age_at_boost <- time_length(int, "year")
head(age_at_boost)
```

    [1] 30.69678 51.07461 33.77413 28.65982 25.65914 28.77481

> Q9. With the help of a faceted boxplot or histogram (see below), do
> you think these two groups are significantly different?

``` r
ggplot(subject) +
  aes(time_length(age, "year"),
      fill=as.factor(infancy_vac)) +
  geom_histogram(show.legend=FALSE) +
  facet_wrap(vars(infancy_vac), nrow=2) +
  xlab("Age in years")
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-12-1.png)

``` r
library(dplyr)

wp <- subject |> filter(infancy_vac == "wP")
ap <- subject |> filter(infancy_vac == "aP")

x <- t.test(time_length(wp$age, "years"),
            time_length(ap$age, "years"))

x$p.value
```

    [1] 2.372101e-23

These groups are significantly different with the group having the aP
vaccine being on average significantly younger than the group with the
wP vaccine.

## Joining multiple tables

``` r
specimen <- read_json("http://cmi-pb.org/api/v5_1/specimen", simplifyVector = TRUE)
head(specimen)
```

      specimen_id subject_id actual_day_relative_to_boost
    1           1          1                           -3
    2           2          1                            1
    3           3          1                            3
    4           4          1                            7
    5           5          1                           11
    6           6          1                           32
      planned_day_relative_to_boost specimen_type visit
    1                             0         Blood     1
    2                             1         Blood     2
    3                             3         Blood     3
    4                             7         Blood     4
    5                            14         Blood     5
    6                            30         Blood     6

> Q10. Complete the code to join specimen and subject tables to make a
> new merged data frame containing all specimen records along with their
> associated subject details:

``` r
library(dplyr)
meta <- inner_join(subject, specimen)
head(meta)
```

      subject_id infancy_vac biological_sex              ethnicity  race
    1          1          wP         Female Not Hispanic or Latino White
    2          1          wP         Female Not Hispanic or Latino White
    3          1          wP         Female Not Hispanic or Latino White
    4          1          wP         Female Not Hispanic or Latino White
    5          1          wP         Female Not Hispanic or Latino White
    6          1          wP         Female Not Hispanic or Latino White
      year_of_birth date_of_boost      dataset      age specimen_id
    1    1986-01-01    2016-09-12 2020_dataset 40.92266           1
    2    1986-01-01    2016-09-12 2020_dataset 40.92266           2
    3    1986-01-01    2016-09-12 2020_dataset 40.92266           3
    4    1986-01-01    2016-09-12 2020_dataset 40.92266           4
    5    1986-01-01    2016-09-12 2020_dataset 40.92266           5
    6    1986-01-01    2016-09-12 2020_dataset 40.92266           6
      actual_day_relative_to_boost planned_day_relative_to_boost specimen_type
    1                           -3                             0         Blood
    2                            1                             1         Blood
    3                            3                             3         Blood
    4                            7                             7         Blood
    5                           11                            14         Blood
    6                           32                            30         Blood
      visit
    1     1
    2     2
    3     3
    4     4
    5     5
    6     6

> Q11. Now using the same procedure join meta with titer data so we can
> further analyze this data in terms of time of visit aP/wP, male/female
> etc.

``` r
titer <- read_json("http://cmi-pb.org/api/v5_1/plasma_ab_titer", simplifyVector = TRUE)

abdata <- inner_join(meta, titer)
dim(abdata)
```

    [1] 61956    21

``` r
head(abdata)
```

      subject_id infancy_vac biological_sex              ethnicity  race
    1          1          wP         Female Not Hispanic or Latino White
    2          1          wP         Female Not Hispanic or Latino White
    3          1          wP         Female Not Hispanic or Latino White
    4          1          wP         Female Not Hispanic or Latino White
    5          1          wP         Female Not Hispanic or Latino White
    6          1          wP         Female Not Hispanic or Latino White
      year_of_birth date_of_boost      dataset      age specimen_id
    1    1986-01-01    2016-09-12 2020_dataset 40.92266           1
    2    1986-01-01    2016-09-12 2020_dataset 40.92266           1
    3    1986-01-01    2016-09-12 2020_dataset 40.92266           1
    4    1986-01-01    2016-09-12 2020_dataset 40.92266           1
    5    1986-01-01    2016-09-12 2020_dataset 40.92266           1
    6    1986-01-01    2016-09-12 2020_dataset 40.92266           1
      actual_day_relative_to_boost planned_day_relative_to_boost specimen_type
    1                           -3                             0         Blood
    2                           -3                             0         Blood
    3                           -3                             0         Blood
    4                           -3                             0         Blood
    5                           -3                             0         Blood
    6                           -3                             0         Blood
      visit isotype is_antigen_specific antigen        MFI MFI_normalised  unit
    1     1     IgE               FALSE   Total 1110.21154       2.493425 UG/ML
    2     1     IgE               FALSE   Total 2708.91616       2.493425 IU/ML
    3     1     IgG                TRUE      PT   68.56614       3.736992 IU/ML
    4     1     IgG                TRUE     PRN  332.12718       2.602350 IU/ML
    5     1     IgG                TRUE     FHA 1887.12263      34.050956 IU/ML
    6     1     IgE                TRUE     ACT    0.10000       1.000000 IU/ML
      lower_limit_of_detection
    1                 2.096133
    2                29.170000
    3                 0.530000
    4                 6.205949
    5                 4.679535
    6                 2.816431

> Q12. How many specimens (i.e. entries in abdata) do we have for each
> isotype?

``` r
table(abdata$isotype)
```

      IgE   IgG  IgG1  IgG2  IgG3  IgG4 
     6698  7265 11993 12000 12000 12000 

How many antigens?

``` r
table(abdata$antigen)
```

        ACT   BETV1      DT   FELD1     FHA  FIM2/3   LOLP1     LOS Measles     OVA 
       1970    1970    6318    1970    6712    6318    1970    1970    1970    6318 
        PD1     PRN      PT     PTM   Total      TT 
       1970    6712    6712    1970     788    6318 

## Examine IgG Ab titer levels

> Q13. Complete the following code to make a summary boxplot of Ab titer
> levels (MFI) for all antigens:

``` r
ggplot(abdata) +
  aes(MFI_normalised, antigen) +
  geom_boxplot()
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-20-1.png)

## Focus on IgG only

``` r
igg <- abdata |> filter(isotype == "IgG")
head(igg)
```

      subject_id infancy_vac biological_sex              ethnicity  race
    1          1          wP         Female Not Hispanic or Latino White
    2          1          wP         Female Not Hispanic or Latino White
    3          1          wP         Female Not Hispanic or Latino White
    4          1          wP         Female Not Hispanic or Latino White
    5          1          wP         Female Not Hispanic or Latino White
    6          1          wP         Female Not Hispanic or Latino White
      year_of_birth date_of_boost      dataset      age specimen_id
    1    1986-01-01    2016-09-12 2020_dataset 40.92266           1
    2    1986-01-01    2016-09-12 2020_dataset 40.92266           1
    3    1986-01-01    2016-09-12 2020_dataset 40.92266           1
    4    1986-01-01    2016-09-12 2020_dataset 40.92266           2
    5    1986-01-01    2016-09-12 2020_dataset 40.92266           2
    6    1986-01-01    2016-09-12 2020_dataset 40.92266           2
      actual_day_relative_to_boost planned_day_relative_to_boost specimen_type
    1                           -3                             0         Blood
    2                           -3                             0         Blood
    3                           -3                             0         Blood
    4                            1                             1         Blood
    5                            1                             1         Blood
    6                            1                             1         Blood
      visit isotype is_antigen_specific antigen        MFI MFI_normalised  unit
    1     1     IgG                TRUE      PT   68.56614       3.736992 IU/ML
    2     1     IgG                TRUE     PRN  332.12718       2.602350 IU/ML
    3     1     IgG                TRUE     FHA 1887.12263      34.050956 IU/ML
    4     2     IgG                TRUE      PT   41.38442       2.255534 IU/ML
    5     2     IgG                TRUE     PRN  174.89761       1.370393 IU/ML
    6     2     IgG                TRUE     FHA  246.00957       4.438960 IU/ML
      lower_limit_of_detection
    1                 0.530000
    2                 6.205949
    3                 4.679535
    4                 0.530000
    5                 6.205949
    6                 4.679535

``` r
ggplot(igg) +
  aes(MFI_normalised, antigen, color = infancy_vac) +
  geom_boxplot()
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-21-1.png)

> Q14. What antigens show differences in the level of IgG antibody
> titers recognizing them over time? Why these and not others? To help
> address this question you can modify your simple boxplot code above to
> facet by visit (i.e. a proxy for the time of sample collection) and
> limit the x-axis to 0-75 MFI units.

``` r
ggplot(igg) +
  aes(MFI_normalised, antigen, col = infancy_vac) +
  geom_boxplot() + 
    xlim(0,50) +
  facet_wrap(vars(visit), nrow=2)
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-22-1.png)

IgG levels to PT, FIM2/3, FHA and PRN increase after the booster (visits
4–7) and decline by visits 9–12, while OVA (negative control), TT and DT
stay low throughout. PT is in the vaccine so it makes sense that this
increases after getting the vaccine.

> Q15. Filter to pull out only two specific antigens for analysis and
> create a boxplot for each. You can chose any you like. Below I picked
> a “control” antigen (“OVA”, that is not in our vaccines) and a clear
> antigen of interest (“FIM2/3”, one of the key virulence factors
> produced by the bacterium B. pertussis).

``` r
igg |>
  filter(antigen %in% c("FIM2/3", "OVA")) |>
  filter(visit %in% c(1:8)) |>
  ggplot() +
    aes(x=MFI_normalised , 
        y=antigen,
        col=infancy_vac) +
  geom_boxplot(show.legend = TRUE) +
  facet_wrap(vars(visit), nrow=2) +
  theme_bw()
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-23-1.png)

> Q16. What do you notice about these two antigens time courses? What
> other antigens follow this trend of FIM2/3 and why?

The level of antibodies for OVA stays low the entire time since this is
the negative control while levels of FIM2/3 are low during the first few
visits and then start to rise after being given the vaccine and this
looks the same for the aP and wP vaccine. FHA also seems to increase
after getting the vaccine and this is because FIM2/3 and FHA are both
parts of the vaccine.

> Q17. Do you see any clear difference in aP vs. wP responses?

``` r
abdata |>
  filter(dataset == "2021_dataset") |>
  filter(isotype == "IgG") |>
  filter(antigen == "PT") |>
  ggplot() +
  aes(x = planned_day_relative_to_boost,
      y = MFI_normalised,
      col = infancy_vac) +
  geom_point(alpha = 0.3) +
  geom_line(aes(group = subject_id), alpha = 0.3) +
    geom_smooth(aes(group = infancy_vac), se = TRUE, linewidth = 1.5) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 14, linetype = "dashed") +
  labs(title = "2021 dataset IgG PT",
       subtitle = "Dashed lines indicate day 0 (pre-boost) and 14 (apparent peak levels)")
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-24-1.png)

For the individuals that got a wP vaccine it looks they have a larger
antibody response to the booster compared to the individuals that got
the aP vaccine even though they seem to start at similar levels on the
day of receiving the booster. wP individuals maintain this higher
antibody response at 125 days after getting the booster compared to
individuals that got the aP vaccines.

## Obtaining CMI-PB RNASeq data

``` r
url <- "https://www.cmi-pb.org/api/v2/rnaseq?versioned_ensembl_gene_id=eq.ENSG00000211896.7"

rna <- read_json(url, simplifyVector = TRUE) 
```

``` r
#meta <- inner_join(specimen, subject)
ssrna <- inner_join(rna, meta)
head(ssrna)
```

      versioned_ensembl_gene_id specimen_id raw_count      tpm subject_id
    1         ENSG00000211896.7         344     18613  929.640         44
    2         ENSG00000211896.7         243      2011  112.584         31
    3         ENSG00000211896.7         261      2161  124.759         33
    4         ENSG00000211896.7         282      2428  138.292         36
    5         ENSG00000211896.7         345     51963 2946.136         44
    6         ENSG00000211896.7         244     49652 2356.749         31
      infancy_vac biological_sex              ethnicity               race
    1          aP         Female     Hispanic or Latino More Than One Race
    2          wP         Female Not Hispanic or Latino              Asian
    3          wP           Male     Hispanic or Latino More Than One Race
    4          aP         Female     Hispanic or Latino              White
    5          aP         Female     Hispanic or Latino More Than One Race
    6          wP         Female Not Hispanic or Latino              Asian
      year_of_birth date_of_boost      dataset      age
    1    1998-01-01    2016-11-07 2020_dataset 28.92266
    2    1989-01-01    2016-09-26 2020_dataset 37.92197
    3    1990-01-01    2016-10-10 2020_dataset 36.92266
    4    1997-01-01    2016-10-24 2020_dataset 29.92197
    5    1998-01-01    2016-11-07 2020_dataset 28.92266
    6    1989-01-01    2016-09-26 2020_dataset 37.92197
      actual_day_relative_to_boost planned_day_relative_to_boost specimen_type
    1                            3                             3         Blood
    2                            3                             3         Blood
    3                           92                           120         Blood
    4                            1                             1         Blood
    5                            7                             7         Blood
    6                            7                             7         Blood
      visit
    1     3
    2     3
    3     7
    4     2
    5     4
    6     4

> Q18. Make a plot of the time course of gene expression for IGHG1 gene
> (i.e. a plot of visit vs. tpm).

``` r
ggplot(ssrna) +
  aes(visit, tpm, group=subject_id) +
  geom_point() +
  geom_line(alpha=0.2)
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-27-1.png)

> Q19.: Change your last plot to use x axis of
> planned_day_relative_to_boost and filter to include only days less
> than 100. What do you notice about the expression of this gene
> (i.e. when is it at it’s maximum level)?

``` r
ssrna |>
  filter(planned_day_relative_to_boost < 100) |>
  ggplot() +
  aes(planned_day_relative_to_boost, tpm, group = subject_id, col = infancy_vac) +
  geom_point() +
  geom_line(alpha = 0.2)
```

![](Class_19_Pertussis_files/figure-commonmark/unnamed-chunk-28-1.png)

> Q20. Does this pattern in time match the trend of antibody titer data?
> If not, why not? What peaks first gene expression or antibody levels?

The pattern doesn’t match exactly since the RNA mostly goes up at around
day 7 after the booster and returns to baseline after a few weeks while
the antibody titer increases later and stays higher for longer. It makes
sense that gene expression rises before antibody levels because the RNA
must be made before the protein and the antibodies in this case have a
longer half life.
