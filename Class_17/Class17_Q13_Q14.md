# Class17_Section4


## Section 4

One sample is obviously not enough to know what is happening in a
population. You are interested in assessing genetic differences on a
population scale. So, you processed about ~230 samples and did the
normalization on a genome level. Now, you want to find whether there is
any association of the 4 asthma-associated SNPs (rs8067378…) on ORMDL3
expression.

How many samples do we have?

``` r
expr <- read.table("rs8067378_ENSG00000172057.6.txt")
head(expr)
```

       sample geno      exp
    1 HG00367  A/G 28.96038
    2 NA20768  A/G 20.24449
    3 HG00361  A/A 31.32628
    4 HG00135  A/A 34.11169
    5 NA18870  G/G 18.25141
    6 NA11993  A/A 32.89721

``` r
nrow(expr)
```

    [1] 462

``` r
table(expr$geno)
```

    A/A A/G G/G 
    108 233 121 

``` r
tapply(expr$exp, expr$geno, median)
```

         A/A      A/G      G/G 
    31.24847 25.06486 20.07363 

> Q13. Read this file into R and determine the sample size for each
> genotype and their corresponding median expression levels for each of
> these genotypes.

There are 462 samples in total: 108 A/A, 233 A/G and 121 G/G. The median
ORMDL3 expression is 31.25 for A/A, 25.06 for A/G and 20.07 for G/G.

``` r
library(ggplot2)
```

Lets make a boxplot

> Q14: Generate a boxplot with a box per genotype, what could you infer
> from the relative expression value between A/A and G/G displayed in
> this plot? Does the SNP effect the expression of ORMDL3?

``` r
ggplot(expr) + aes(x=geno, exp, fill = geno) +
  geom_boxplot(notch=TRUE)
```

![](Class17_Q13_Q14_files/figure-commonmark/unnamed-chunk-6-1.png)

The boxplot shows that ORMDL3 expression is lower in G/G individuals
than in A/A individuals, with A/G in between. The notches of the A/A and
G/G boxes do not overlap, which suggests the difference is significant.
So yes, the SNP appears to affect ORMDL3 expression with the G allele
being associated with lower expression.
