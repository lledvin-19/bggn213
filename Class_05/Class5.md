# Class_05: Data viz with ggplot
Leya (A15629760)

- [Background](#background)
  - [Comparing base graphics with
    ggplot](#comparing-base-graphics-with-ggplot)
  - [Gene Expression Plot](#gene-expression-plot)
  - [The Gap Minder](#the-gap-minder)

## Background

Today we are going to learn all about the **ggplot2** package in R.

These are tones of graphics packages in R. These include “base R
graphics” (like the \`plot()’ function we used last day) and add on
packages like **ggplot2**.

### Comparing base graphics with ggplot

We can use the in-built data frame `cars` to play with plotting:

``` r
cars
```

       speed dist
    1      4    2
    2      4   10
    3      7    4
    4      7   22
    5      8   16
    6      9   10
    7     10   18
    8     10   26
    9     10   34
    10    11   17
    11    11   28
    12    12   14
    13    12   20
    14    12   24
    15    12   28
    16    13   26
    17    13   34
    18    13   34
    19    13   46
    20    14   26
    21    14   36
    22    14   60
    23    14   80
    24    15   20
    25    15   26
    26    15   54
    27    16   32
    28    16   40
    29    17   32
    30    17   40
    31    17   50
    32    18   42
    33    18   56
    34    18   76
    35    18   84
    36    19   36
    37    19   46
    38    19   68
    39    20   32
    40    20   48
    41    20   52
    42    20   56
    43    20   64
    44    22   66
    45    23   54
    46    24   70
    47    24   92
    48    24   93
    49    24  120
    50    25   85

``` r
head(cars)
```

      speed dist
    1     4    2
    2     4   10
    3     7    4
    4     7   22
    5     8   16
    6     9   10

``` r
plot(cars)
```

![](Class5_files/figure-commonmark/unnamed-chunk-3-1.png)

Now with ggplot: \> I do not want to run `install.packages("ggplot")` in
my quarto document as this will result in me re-installing the package
every time I render my report.

``` r
library(ggplot2)
ggplot(cars)
```

![](Class5_files/figure-commonmark/unnamed-chunk-4-1.png)

Every ggplot needs at least 3 things

- the **data** (data.frame we want to plot from)
- the **aesthetics** (how the columns of the input data map to the plot)
- the **geom** (the way you want the plot drawn, like points, lines,
  columns)

``` r
library(ggsci)
theme_nature <- function(base_size = 7, base_family = "Arial") {
  theme_classic(base_size = base_size, base_family = base_family) +
    theme(
      axis.line = element_line(linewidth = 0.25),
      axis.ticks = element_line(linewidth = 0.25),
      axis.text = element_text(color = "black"),
      legend.key.size = unit(3, "mm"),
      strip.background = element_blank()
    )
}
ggplot(data=cars) +
  aes(x=speed, y=dist) + 
  geom_point() + 
  geom_smooth(method= "lm", se=TRUE, color = "blue") + 
  theme_nature() + 
  labs(x="Speed (MPH)", 
       y="Stopping Distance (ft)", 
       title = "The Long Drive")
```

### Gene Expression Plot

Read the data from online:

``` r
url <- "https://bioboot.github.io/bimm143_S20/class-material/up_down_expression.txt"
genes <- read.delim(url)
head(genes)
```

            Gene Condition1 Condition2      State
    1      A4GNT -3.6808610 -3.4401355 unchanging
    2       AAAS  4.5479580  4.3864126 unchanging
    3      AASDH  3.7190695  3.4787276 unchanging
    4       AATF  5.0784720  5.0151916 unchanging
    5       AATK  0.4711421  0.5598642 unchanging
    6 AB015752.4 -3.6808610 -3.5921390 unchanging

``` r
nrow(genes)
```

    [1] 5196

``` r
ncol(genes)
```

    [1] 4

``` r
table(genes$State)
```

          down unchanging         up 
            72       4997        127 

``` r
library(viridis)
```

    Loading required package: viridisLite

``` r
GLP1plot <- ggplot(genes) + 
  aes(Condition1, Condition2, col=State) +
  geom_point() + 
  scale_colour_manual( values=c("orange","purple","red") ) +
  labs(x="Control (no drug)", 
       y="Drug Treated",
       title = "Gene expression changes upon drug treatment", 
       subtitle = "GLP-1 inhibitor from Novo") 
GLP1plot
```

![](Class5_files/figure-commonmark/unnamed-chunk-6-1.png)

!= is the not equals function

``` r
sum(genes$State == "up")
```

    [1] 127

> Q. What percentage of genes are “down” regulated?

``` r
down_genes <-  sum(genes$State == "down")
total_genes <- sum(nrow(genes))
down_genes/total_genes
```

    [1] 0.01385681

``` r
ans <- round(down_genes/total_genes * 100,4)
ans
```

    [1] 1.3857

\##I could’ve also done n.total \<- nrow(genes)

The percentage of down genes is 1.3857 %

``` r
library(patchwork)

# Setup some example plots 
p1 <- ggplot(mtcars) + geom_point(aes(mpg, disp))
p2 <- ggplot(mtcars) + geom_boxplot(aes(gear, disp, group = gear))
p3 <- ggplot(mtcars) + geom_smooth(aes(disp, qsec))
p4 <- ggplot(mtcars) + geom_bar(aes(carb))

# Use patchwork to combine them here:
(p1 | p2 ) /
      (p3 | p4)
```

    `geom_smooth()` using method = 'loess' and formula = 'y ~ x'

![](Class5_files/figure-commonmark/unnamed-chunk-9-1.png)

``` r
GLP1plot + 
  facet_wrap(~State)
```

![](Class5_files/figure-commonmark/unnamed-chunk-10-1.png)

### The Gap Minder

The gapminder dataset is rather famous and has lots of stuff to plot.

``` r
# File location online
url <- "https://raw.githubusercontent.com/jennybc/gapminder/master/inst/extdata/gapminder.tsv"

gapminder <- read.delim(url)

head(gapminder)
```

          country continent year lifeExp      pop gdpPercap
    1 Afghanistan      Asia 1952  28.801  8425333  779.4453
    2 Afghanistan      Asia 1957  30.332  9240934  820.8530
    3 Afghanistan      Asia 1962  31.997 10267083  853.1007
    4 Afghanistan      Asia 1967  34.020 11537966  836.1971
    5 Afghanistan      Asia 1972  36.088 13079460  739.9811
    6 Afghanistan      Asia 1977  38.438 14880372  786.1134

> Q. How many data entires are there in this dataset?

``` r
nrow(gapminder)
```

    [1] 1704

> Q. How many countries are in this dataset?

``` r
length(unique(gapminder$country))
```

    [1] 142

``` r
ggplot(gapminder) +
  aes(lifeExp, gdpPercap, col = continent) + 
  geom_point() + 
  geom_smooth() 
```

    `geom_smooth()` using method = 'loess' and formula = 'y ~ x'

![](Class5_files/figure-commonmark/unnamed-chunk-14-1.png)

Histograms of

``` r
ggplot(gapminder) + 
  aes(lifeExp, fill= continent) + 
  geom_histogram()
```

    `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](Class5_files/figure-commonmark/unnamed-chunk-15-1.png)

``` r
ggplot(gapminder) + 
  aes(lifeExp, fill = continent) + 
  geom_boxplot()
```

![](Class5_files/figure-commonmark/unnamed-chunk-16-1.png)
