# Class_15_Unix
Leya Ledvin A15629760

## Class 15: Using AWS Instances

nano: a very basic text editor pwd: print working dir ls: list files and
dirs cd: change dir rm: remove files mv: moves files

> Q1. What does the star character accomplish in gunzip \*.faa.gz
> command here? Ask Barry, or your class neighbor, if you are not sure!

This takes all of the files that end in .faa.gz and will perform the
gunzip command to all of them.

> Q2. How many sequences are in this mouse.1.protein.faa file? Hint: Try
> using grep to figure this out.

There are 57055 sequences in this file.

> Q3. What happens if you run the above head command without the \>
> mm-first.fa part?

The first 11 lines of the fasta file will just pop up in terminal
instead of creating a separate saved file with the first 11 lines of the
fasta file.

> Q4. What happens if you were to use two ‘\>’ symbols (i.e. \>\>
> mm-first.fa)?

It copies the first 11 lines twice into the mm-first.fa file if you have
that symbol twice.

> Q5. How would you determine how many sequences are in the mm-second.fa
> file?

I can just do grep -c “\>” mm-second.fa. I find that there are 95
sequences in this file.

> Q6. From reading your results into R how many alignments did we
> generate statistics for in total?

``` r
res <- read.delim("results.tsv", header=FALSE)

# Set the colnames
colnames(res) <- c("qseqid", "sseqid", "pident",
                   "length", "mismatch", "gapopen",
                   "qstart", "qend", "sstart",
                   "send", "evalue", "bitscore")
```

> Q7. Using the ggplot2 package make a histogram of the bitscore values.
> What do you notice here? Recall that larger bitscores are better. What
> are the 6 number summary statistics of these bitscore values?

``` r
library(ggplot2)
summary(res)
```

           qseqid            sseqid          pident          length     
     Length   :52447   Length   :52447   Min.   :18.46   Min.   : 15.0  
     N.unique :   87   N.unique : 2008   1st Qu.:39.64   1st Qu.:225.0  
     N.blank  :    0   N.blank  :    0   Median :43.84   Median :272.0  
     Min.nchar:   11   Min.nchar:   11   Mean   :42.68   Mean   :287.5  
     Max.nchar:   14   Max.nchar:   14   3rd Qu.:47.12   3rd Qu.:319.0  
                                         Max.   :96.54   Max.   :960.0  
        mismatch        gapopen           qstart           qend      
     Min.   :  4.0   Min.   : 0.000   Min.   :  1.0   Min.   : 37.0  
     1st Qu.:120.0   1st Qu.: 0.000   1st Qu.: 81.0   1st Qu.:367.0  
     Median :146.0   Median : 1.000   Median :159.0   Median :462.0  
     Mean   :155.4   Mean   : 1.937   Mean   :181.3   Mean   :459.1  
     3rd Qu.:175.0   3rd Qu.: 2.000   3rd Qu.:249.0   3rd Qu.:551.0  
     Max.   :519.0   Max.   :30.000   Max.   :807.0   Max.   :905.0  
         sstart            send            evalue           bitscore    
     Min.   :   1.0   Min.   :  34.0   Min.   :0.00000   Min.   : 26.2  
     1st Qu.:  57.0   1st Qu.: 307.0   1st Qu.:0.00000   1st Qu.:184.0  
     Median :  80.0   Median : 364.0   Median :0.00000   Median :225.0  
     Mean   : 178.9   Mean   : 462.5   Mean   :0.07323   Mean   :223.3  
     3rd Qu.: 147.0   3rd Qu.: 467.0   3rd Qu.:0.00000   3rd Qu.:266.0  
     Max.   :7163.0   Max.   :7207.0   Max.   :9.90000   Max.   :897.0  

``` r
ggplot(res, aes(x=bitscore)) +
geom_histogram()
```

    `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](Class15_Unix_files/figure-commonmark/unnamed-chunk-2-1.png)

The number are: Min. 1st Qu. Median Mean 3rd Qu. Max. 26.2 184.0 225.0
223.3 266.0 897.0

The bitscores are on average quite high so there is good homology
between proteins from mice and zebrafish. There are some proteins that
have really high bitscores so those are probably highly evolutionarily
conserved.

> Q8. From a new plot determine if there is a straightforward
> relationship between percent identity (pident) and bitscore (bitscore)
> for the alignments we generated (i.e. a plot of pident vs bitscore)?

``` r
library(ggplot2)
ggplot(res, aes(pident, bitscore)) +
geom_point(alpha = 0.2) + 
  geom_smooth(method = "lm", se = FALSE, color = "blue")
```

    `geom_smooth()` using formula = 'y ~ x'

![](Class15_Unix_files/figure-commonmark/unnamed-chunk-3-1.png)

There doesn’t seem to be a very clear linear relationahip between
bitscore and percentage identity.

> Q9. Finally, generate the following plot with associated trend line?

``` r
ggplot(res, aes(pident*length, bitscore)) +
geom_point(alpha = 0.2) + 
  geom_smooth(method = "lm", se = FALSE, color = "blue")
```

    `geom_smooth()` using formula = 'y ~ x'

![](Class15_Unix_files/figure-commonmark/unnamed-chunk-4-1.png)

``` r
alignment_length <- res$qend - res$qstart
ggplot(res, aes(pident*alignment_length, bitscore)) +
geom_point(alpha = 0.2) + 
  geom_smooth(method = "lm", se = FALSE, color = "blue")
```

    `geom_smooth()` using formula = 'y ~ x'

![](Class15_Unix_files/figure-commonmark/unnamed-chunk-4-2.png)

These plots are not the same because the length column takes into
account the entire alignment and will even count gap positions but
qend-qstart doesn’t count the gap positions so that accounts for the
difference.

> Q10. Can you generate a similar plot with -log(evalue) on the y-axis?
> Why do we typically work with -log values in this case? Note that an
> E-value of exactly 0 gives Inf here, so those points will be dropped
> from your plot.

``` r
ggplot(res, aes(x = pident * length, y = -log(evalue))) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "lm", color = "red")
```

    `geom_smooth()` using formula = 'y ~ x'

    Warning: Removed 284 rows containing non-finite outside the scale range
    (`stat_smooth()`).

![](Class15_Unix_files/figure-commonmark/unnamed-chunk-5-1.png)

We use log because E-values span huge ranges which would make it very
hard to plot this so log helps better visualize these values. Also
taking the -log makes more sense because a smaller E-value generally
means that it’s a better hit so when you take the inverse it makes it
easier to compare to the other metrics where a higher value means that
it’s better.
