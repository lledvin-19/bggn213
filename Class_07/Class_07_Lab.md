Machine Learning 1
================
Leya Ledvin A15629760
2026-10-21

# Clustering with kmeans() and hclust()

We will begin by making up some data to cluster.

``` r
tmp <- c(rnorm(30, 3), rnorm(30, -3))
x <- cbind(x = tmp, y = rev(tmp))
plot(x)
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-1-1.png)<!-- --> \## Run
kmeans()

``` r
k <- kmeans(x, centers = 2, nstart=20)
k
```

    ## K-means clustering with 2 clusters of sizes 30, 30
    ## 
    ## Cluster means:
    ##           x         y
    ## 1  3.255334 -2.823896
    ## 2 -2.823896  3.255334
    ## 
    ## Clustering vector:
    ##  [1] 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2
    ## [39] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2
    ## 
    ## Within cluster sum of squares by cluster:
    ## [1] 47.95959 47.95959
    ##  (between_SS / total_SS =  92.0 %)
    ## 
    ## Available components:
    ## 
    ## [1] "cluster"      "centers"      "totss"        "withinss"     "tot.withinss"
    ## [6] "betweenss"    "size"         "iter"         "ifault"

> Q. What size is each cluster?

``` r
k$size
```

    ## [1] 30 30

> Q. Cluster centers

``` r
k$centers
```

    ##           x         y
    ## 1  3.255334 -2.823896
    ## 2 -2.823896  3.255334

> Q. Membership Vector

``` r
k$cluster
```

    ##  [1] 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2
    ## [39] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2

Plot our data with the clustering result

``` r
plot(x, col=k$cluster)
points(k$centers, col="blue", pch=16, cex=2)
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

## hclust()

Hierarchical Clustering

``` r
hc <- hclust( dist(x) )
hc
```

    ## 
    ## Call:
    ## hclust(d = dist(x))
    ## 
    ## Cluster method   : complete 
    ## Distance         : euclidean 
    ## Number of objects: 60

There is a cool and useful plot method for hclust()

``` r
plot(hc)
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->
\#Principal Component Analysis

First we will look at data from the UK and look at the foods they eat
and drink.

First read the data from online.

``` r
url <- "https://tinyurl.com/UK-foods"
x <- read.csv(url, row.names=1)
x
```

    ##                     England Wales Scotland N.Ireland
    ## Cheese                  105   103      103        66
    ## Carcass_meat            245   227      242       267
    ## Other_meat              685   803      750       586
    ## Fish                    147   160      122        93
    ## Fats_and_oils           193   235      184       209
    ## Sugars                  156   175      147       139
    ## Fresh_potatoes          720   874      566      1033
    ## Fresh_Veg               253   265      171       143
    ## Other_Veg               488   570      418       355
    ## Processed_potatoes      198   203      220       187
    ## Processed_Veg           360   365      337       334
    ## Fresh_fruit            1102  1137      957       674
    ## Cereals                1472  1582     1462      1494
    ## Beverages                57    73       53        47
    ## Soft_drinks            1374  1256     1572      1506
    ## Alcoholic_drinks        375   475      458       135
    ## Confectionery            54    64       62        41

Let’s make some typical plots

``` r
mycols <- rainbow(nrow(x))
barplot( as.matrix(x), col=mycols)
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

Make it side by side i.e. not sstacked

``` r
barplot(as.matrix(x), col = mycols, beside = T)
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

One plot that is helpful here.

``` r
pairs(x, col=mycols)
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

# PCA!

Do PCA of this 17D UK food data. The main function in base R is called
`prcomp()`. This function wants the inverse of this data so the
countries in the rows and the foods in the columns.

``` r
pca <- prcomp(t(x))
summary(pca)
```

    ## Importance of components:
    ##                             PC1      PC2      PC3       PC4
    ## Standard deviation     324.1502 212.7478 73.87622 2.921e-14
    ## Proportion of Variance   0.6744   0.2905  0.03503 0.000e+00
    ## Cumulative Proportion    0.6744   0.9650  1.00000 1.000e+00

The `prcomp()` function returns a list object.

``` r
plot(pca)
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

The “PCA plot” a.k.a a PCA score plot is a plot of PC1 vs PC2. Basically
using the new PCA axis to view our data.

``` r
attributes(pca)
```

    ## $names
    ## [1] "sdev"     "rotation" "center"   "scale"    "x"       
    ## 
    ## $class
    ## [1] "prcomp"

We will focus on `pca$x` for this plot

``` r
pca$x
```

    ##                  PC1         PC2        PC3           PC4
    ## England   -144.99315   -2.532999 105.768945 -9.152022e-15
    ## Wales     -240.52915 -224.646925 -56.475555  5.560040e-13
    ## Scotland   -91.86934  286.081786 -44.415495 -6.638419e-13
    ## N.Ireland  477.39164  -58.901862  -4.877895  1.329771e-13

``` r
plot(pca$x[,1], pca$x[,2], xlab="PC1", ylab = "PC2")
text(pca$x[,1], pca$x[,2], labels = colnames(x))
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

> Q7. Complete the code below to generate a plot of PC1 vs PC2. The
> second line adds text labels over the data points.

``` r
library(ggplot2)
# Create a data frame for plotting
df <- as.data.frame(pca$x)
df$Country <- rownames(df)

# Plot PC1 vs PC2 with ggplot
ggplot(pca$x) +
  aes(PC1, PC2, label = rownames(pca$x)) +
  geom_point(size = 3) +
  geom_text(vjust = -0.5) +
  xlim(-270, 500) +
  xlab("PC1") +
  ylab("PC2") +
  theme_bw()
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-18-1.png)<!-- --> \> Q8.
Customize your plot so that the colors of the country names match the
colors in our UK and Ireland map and table at start of this document.

``` r
library(ggplot2)
# Create a data frame for plotting
df <- as.data.frame(pca$x)
df$Country <- rownames(df)

# Plot PC1 vs PC2 with ggplot
ggplot(df) +
  aes(x = PC1, PC2, label = Country, color = Country) +
  geom_point(size = 3) +
  geom_text(vjust = -0.5) +
  xlim(-270, 500) +
  xlab("PC1") +
  ylab("PC2") +
  theme_bw() +
  scale_color_manual(values = c("red", "yellow", "blue", "green"))
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-19-1.png)<!-- --> \> Q9:
Generate a similar ‘loadings plot’ for PC2. What two food groups feature
prominantely and what does PC2 mainly tell us about?

### What this type of plot for PC2 is what specific types of food drive the separation for this principal component. So Scotland sits where it does in principal component 2 because they consume way more soft drinks than other countries, and also less fresh potatoes than Wales which has the highest levels of fresh potato consumption. This principal component is mostly driven by soft drink and fresh potato consumption.

``` r
ggplot(pca$rotation) +
  aes(x = PC2, 
      y = reorder(rownames(pca$rotation), PC2)) +
  geom_col(fill = "steelblue") +
  xlab("PC2 Loading Score") +
  ylab("") +
  theme_bw() +
  theme(axis.text.y = element_text(size = 9))
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-20-1.png)<!-- -->

## PCA of a RNA-seq

``` r
url2 <- "https://tinyurl.com/expression-CSV"
rna.data <- read.csv(url2, row.names=1)
head(rna.data)
```

    ##        wt1 wt2  wt3  wt4 wt5 ko1 ko2 ko3 ko4 ko5
    ## gene1  439 458  408  429 420  90  88  86  90  93
    ## gene2  219 200  204  210 187 427 423 434 433 426
    ## gene3 1006 989 1030 1017 973 252 237 238 226 210
    ## gene4  783 792  829  856 760 849 856 835 885 894
    ## gene5  181 249  204  244 225 277 305 272 270 279
    ## gene6  460 502  491  491 493 612 594 577 618 638

``` r
pcaRNA <- prcomp(t(rna.data))
summary(pcaRNA)
```

    ## Importance of components:
    ##                              PC1     PC2      PC3      PC4      PC5      PC6
    ## Standard deviation     2214.2633 88.9209 84.33908 77.74094 69.66341 67.78516
    ## Proportion of Variance    0.9917  0.0016  0.00144  0.00122  0.00098  0.00093
    ## Cumulative Proportion     0.9917  0.9933  0.99471  0.99593  0.99691  0.99784
    ##                             PC7      PC8      PC9      PC10
    ## Standard deviation     65.29428 59.90981 53.20803 2.809e-13
    ## Proportion of Variance  0.00086  0.00073  0.00057 0.000e+00
    ## Cumulative Proportion   0.99870  0.99943  1.00000 1.000e+00

Make our PCA score

``` r
plot(pcaRNA$x[,1], pcaRNA$x[,2])
text(pcaRNA$x[,1], pcaRNA$x[,2], labels = colnames(rna.data))
```

![](Class_07_Lab_files/figure-gfm/unnamed-chunk-23-1.png)<!-- -->
