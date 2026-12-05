# Class011_AlphaFold
Leya Ledvin (A15629760)

## 1. Background

- Alpha Fold helps you predict structure from sequence
- **pLDDT**: per-residue confidence (0-100). \>70 = high confidence,
  \<50 = low/unreliable.
- **PAE** (Predicted Aligned Error): confidence in the *relative*
  position of residues/domains. Lower = better.

## 2. Searching the AlphaFold Database

I searched the database with the HIV-Pr sequence:

    PQITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGIGGFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNF

> Top hit: Gag-Pol polyprotein (organism: Homo Sapien, UniProt ID:
> P04585)
>
> Observations: which regions had low pLDDT? What does the PAE plot
> show?

Almost the entire protein is very high confidence except for the end of
the C-terminus at Leucine 97. The PAE plot is dark green throughout so
the structure is compact and well-folded.

## 3. Running ColabFold

1.  HIV-Pr monomer
2.  HIV-Pr homodimer (`SEQ:SEQ`)

## 4. Visualizing models in Mol\*

![Superposed dimer models colored by pLDDT](Overlapping.png)

> Q: Which regions are most variable between models?

The models are very similar in the central region and are variable
closer to the ends and loops at the tops.

> **Q: How do the monomer models compare to the dimer?**

## 5. Custom analysis of the dimer models in R

``` r
library(bio3d)
library(pheatmap)
library(jsonlite)
```

``` r
# CHANGE THIS to your own results folder name
results_dir <- "Dimer/"

pdb_files <- list.files(path = results_dir, pattern = "*.pdb", full.names = TRUE)
basename(pdb_files)
```

    [1] "test_23119_0_unrelaxed_rank_001_alphafold2_multimer_v3_model_4_seed_000.pdb"
    [2] "test_23119_0_unrelaxed_rank_002_alphafold2_multimer_v3_model_1_seed_000.pdb"
    [3] "test_23119_0_unrelaxed_rank_003_alphafold2_multimer_v3_model_5_seed_000.pdb"
    [4] "test_23119_0_unrelaxed_rank_004_alphafold2_multimer_v3_model_2_seed_000.pdb"
    [5] "test_23119_0_unrelaxed_rank_005_alphafold2_multimer_v3_model_3_seed_000.pdb"

### Align and superpose the models

``` r
# Needs the 'msa' package: BiocManager::install("msa") in the console
pdbs <- pdbaln(pdb_files, fit = TRUE, exefile = "msa")
```

    Reading PDB files:
    Dimer//test_23119_0_unrelaxed_rank_001_alphafold2_multimer_v3_model_4_seed_000.pdb
    Dimer//test_23119_0_unrelaxed_rank_002_alphafold2_multimer_v3_model_1_seed_000.pdb
    Dimer//test_23119_0_unrelaxed_rank_003_alphafold2_multimer_v3_model_5_seed_000.pdb
    Dimer//test_23119_0_unrelaxed_rank_004_alphafold2_multimer_v3_model_2_seed_000.pdb
    Dimer//test_23119_0_unrelaxed_rank_005_alphafold2_multimer_v3_model_3_seed_000.pdb
    .....

    Extracting sequences

    pdb/seq: 1   name: Dimer//test_23119_0_unrelaxed_rank_001_alphafold2_multimer_v3_model_4_seed_000.pdb 
    pdb/seq: 2   name: Dimer//test_23119_0_unrelaxed_rank_002_alphafold2_multimer_v3_model_1_seed_000.pdb 
    pdb/seq: 3   name: Dimer//test_23119_0_unrelaxed_rank_003_alphafold2_multimer_v3_model_5_seed_000.pdb 
    pdb/seq: 4   name: Dimer//test_23119_0_unrelaxed_rank_004_alphafold2_multimer_v3_model_2_seed_000.pdb 
    pdb/seq: 5   name: Dimer//test_23119_0_unrelaxed_rank_005_alphafold2_multimer_v3_model_3_seed_000.pdb 

``` r
pdbs
```

                                   1        .         .         .         .         50 
    [Truncated_Name:1]test_23119   PQITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGI
    [Truncated_Name:2]test_23119   PQITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGI
    [Truncated_Name:3]test_23119   PQITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGI
    [Truncated_Name:4]test_23119   PQITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGI
    [Truncated_Name:5]test_23119   PQITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGI
                                   ************************************************** 
                                   1        .         .         .         .         50 

                                  51        .         .         .         .         100 
    [Truncated_Name:1]test_23119   GGFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNFP
    [Truncated_Name:2]test_23119   GGFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNFP
    [Truncated_Name:3]test_23119   GGFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNFP
    [Truncated_Name:4]test_23119   GGFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNFP
    [Truncated_Name:5]test_23119   GGFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNFP
                                   ************************************************** 
                                  51        .         .         .         .         100 

                                 101        .         .         .         .         150 
    [Truncated_Name:1]test_23119   QITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGIG
    [Truncated_Name:2]test_23119   QITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGIG
    [Truncated_Name:3]test_23119   QITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGIG
    [Truncated_Name:4]test_23119   QITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGIG
    [Truncated_Name:5]test_23119   QITLWQRPLVTIKIGGQLKEALLDTGADDTVLEEMSLPGRWKPKMIGGIG
                                   ************************************************** 
                                 101        .         .         .         .         150 

                                 151        .         .         .         .       198 
    [Truncated_Name:1]test_23119   GFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNF
    [Truncated_Name:2]test_23119   GFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNF
    [Truncated_Name:3]test_23119   GFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNF
    [Truncated_Name:4]test_23119   GFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNF
    [Truncated_Name:5]test_23119   GFIKVRQYDQILIEICGHKAIGTVLVGPTPVNIIGRNLLTQIGCTLNF
                                   ************************************************ 
                                 151        .         .         .         .       198 

    Call:
      pdbaln(files = pdb_files, fit = TRUE, exefile = "msa")

    Class:
      pdbs, fasta

    Alignment dimensions:
      5 sequence rows; 198 position columns (198 non-gap, 0 gap) 

    + attr: xyz, resno, b, chain, id, ali, resid, sse, call

### RMSD between models

``` r
rd <- rmsd(pdbs, fit = TRUE)
```

    Warning in rmsd(pdbs, fit = TRUE): No indices provided, using the 198 non NA positions

``` r
range(rd)
```

    [1]  0.000 13.504

``` r
colnames(rd) <- paste0("m", 1:5)
rownames(rd) <- paste0("m", 1:5)
pheatmap(rd)
```

![](Class_11_AlphaFold_files/figure-commonmark/unnamed-chunk-4-1.png)

> **Q: Which models are most similar to each other?** \_\_\_\_\_

### pLDDT across all models

``` r
pdb <- read.pdb("1hsg")
```

      Note: Accessing on-line PDB file

``` r
plotb3(pdbs$b[1,], typ = "l", lwd = 2, sse = pdb)
points(pdbs$b[2,], typ = "l", col = "red")
points(pdbs$b[3,], typ = "l", col = "blue")
points(pdbs$b[4,], typ = "l", col = "darkgreen")
points(pdbs$b[5,], typ = "l", col = "orange")
abline(v = 100, col = "gray")
```

![](Class_11_AlphaFold_files/figure-commonmark/unnamed-chunk-5-1.png)

> **Q: Where is confidence lowest, and in which chain?** \_\_\_\_\_

### Core superposition

``` r
core <- core.find(pdbs)
```

     core size 197 of 198  vol = 6422.227 
     core size 196 of 198  vol = 6279.648 
     core size 195 of 198  vol = 6076.219 
     core size 194 of 198  vol = 5814.652 
     core size 193 of 198  vol = 5358.327 
     core size 192 of 198  vol = 4755.784 
     core size 191 of 198  vol = 4331.644 
     core size 190 of 198  vol = 4108.103 
     core size 189 of 198  vol = 3912.9 
     core size 188 of 198  vol = 3778.002 
     core size 187 of 198  vol = 3667.199 
     core size 186 of 198  vol = 3552.169 
     core size 185 of 198  vol = 3456.803 
     core size 184 of 198  vol = 3358.411 
     core size 183 of 198  vol = 3281.822 
     core size 182 of 198  vol = 3218.191 
     core size 181 of 198  vol = 3126.236 
     core size 180 of 198  vol = 3039.603 
     core size 179 of 198  vol = 2956.643 
     core size 178 of 198  vol = 2872.805 
     core size 177 of 198  vol = 2799.123 
     core size 176 of 198  vol = 2708.703 
     core size 175 of 198  vol = 2629.361 
     core size 174 of 198  vol = 2539.107 
     core size 173 of 198  vol = 2388.402 
     core size 172 of 198  vol = 2332.039 
     core size 171 of 198  vol = 2219.266 
     core size 170 of 198  vol = 2107.855 
     core size 169 of 198  vol = 2041.506 
     core size 168 of 198  vol = 1976.318 
     core size 167 of 198  vol = 1904.532 
     core size 166 of 198  vol = 1831.448 
     core size 165 of 198  vol = 1766.788 
     core size 164 of 198  vol = 1710.415 
     core size 163 of 198  vol = 1638.273 
     core size 162 of 198  vol = 1569.323 
     core size 161 of 198  vol = 1521.849 
     core size 160 of 198  vol = 1474.398 
     core size 159 of 198  vol = 1389.356 
     core size 158 of 198  vol = 1312.803 
     core size 157 of 198  vol = 1242.154 
     core size 156 of 198  vol = 1168.313 
     core size 155 of 198  vol = 1120.161 
     core size 154 of 198  vol = 1075.611 
     core size 153 of 198  vol = 1025.534 
     core size 152 of 198  vol = 984.394 
     core size 151 of 198  vol = 945.036 
     core size 150 of 198  vol = 900.681 
     core size 149 of 198  vol = 864.468 
     core size 148 of 198  vol = 811.97 
     core size 147 of 198  vol = 763.41 
     core size 146 of 198  vol = 714.016 
     core size 145 of 198  vol = 685.424 
     core size 144 of 198  vol = 657.77 
     core size 143 of 198  vol = 627.851 
     core size 142 of 198  vol = 603.684 
     core size 141 of 198  vol = 571.975 
     core size 140 of 198  vol = 546.695 
     core size 139 of 198  vol = 519.672 
     core size 138 of 198  vol = 492.719 
     core size 137 of 198  vol = 464.866 
     core size 136 of 198  vol = 437.743 
     core size 135 of 198  vol = 407.84 
     core size 134 of 198  vol = 383.886 
     core size 133 of 198  vol = 358.412 
     core size 132 of 198  vol = 333.459 
     core size 131 of 198  vol = 315.363 
     core size 130 of 198  vol = 290.441 
     core size 129 of 198  vol = 268.281 
     core size 128 of 198  vol = 241.614 
     core size 127 of 198  vol = 226.073 
     core size 126 of 198  vol = 209.7 
     core size 125 of 198  vol = 198.323 
     core size 124 of 198  vol = 190.011 
     core size 123 of 198  vol = 173.921 
     core size 122 of 198  vol = 163.813 
     core size 121 of 198  vol = 149.73 
     core size 120 of 198  vol = 135.336 
     core size 119 of 198  vol = 126.62 
     core size 118 of 198  vol = 115.131 
     core size 117 of 198  vol = 100.643 
     core size 116 of 198  vol = 92.68 
     core size 115 of 198  vol = 81.82 
     core size 114 of 198  vol = 75.551 
     core size 113 of 198  vol = 69.454 
     core size 112 of 198  vol = 64.992 
     core size 111 of 198  vol = 59.511 
     core size 110 of 198  vol = 57.417 
     core size 109 of 198  vol = 55.412 
     core size 108 of 198  vol = 51.225 
     core size 107 of 198  vol = 47.051 
     core size 106 of 198  vol = 46.346 
     core size 105 of 198  vol = 41.523 
     core size 104 of 198  vol = 41.16 
     core size 103 of 198  vol = 38.738 
     core size 102 of 198  vol = 33.478 
     core size 101 of 198  vol = 26.506 
     core size 100 of 198  vol = 24.072 
     core size 99 of 198  vol = 18.037 
     core size 98 of 198  vol = 13.368 
     core size 97 of 198  vol = 9.224 
     core size 96 of 198  vol = 7.857 
     core size 95 of 198  vol = 6.812 
     core size 94 of 198  vol = 5.174 
     core size 93 of 198  vol = 3.711 
     core size 92 of 198  vol = 3.236 
     core size 91 of 198  vol = 2.505 
     core size 90 of 198  vol = 1.982 
     core size 89 of 198  vol = 1.426 
     core size 88 of 198  vol = 1.1 
     core size 87 of 198  vol = 0.848 
     core size 86 of 198  vol = 0.661 
     core size 85 of 198  vol = 0.527 
     core size 84 of 198  vol = 0.487 
     FINISHED: Min vol ( 0.5 ) reached

``` r
core.inds <- print(core, vol = 0.5)
```

    # 85 positions (cumulative volume <= 0.5 Angstrom^3) 
      start end length
    1     8  48     41
    2    52  95     44

``` r
xyz <- pdbfit(pdbs, core.inds, outpath = "corefit_structures")
```

<!-- ![Core-fitted models colored by pLDDT](corefit_plddt.png) -->

### RMSF (variability along the structure)

``` r
rf <- rmsf(xyz)
plotb3(rf, sse = pdb, ylab = "RMSF")
abline(v = 100, col = "gray")
```

![](Class_11_AlphaFold_files/figure-commonmark/unnamed-chunk-7-1.png)

> **Q: Which chain is more variable across models?** \_\_\_\_\_

## 6. Predicted Aligned Error (PAE)

``` r
pae_files <- list.files(path = results_dir, pattern = ".*model.*\\.json", full.names = TRUE)

pae1 <- read_json(pae_files[1], simplifyVector = TRUE)
pae5 <- read_json(pae_files[5], simplifyVector = TRUE)

attributes(pae1)
```

    $names
    [1] "plddt"   "max_pae" "pae"     "ptm"     "iptm"    "ipsae"   "pdockq" 
    [8] "pdockq2"

``` r
head(pae1$plddt)
```

    [1] 91.50 93.88 94.31 93.56 95.75 90.12

``` r
# Max PAE for all five models (lower = better)
sapply(pae_files, function(f) read_json(f, simplifyVector = TRUE)$max_pae)
```

    Dimer//test_23119_0_scores_rank_001_alphafold2_multimer_v3_model_4_seed_000.json 
                                                                            12.34375 
    Dimer//test_23119_0_scores_rank_002_alphafold2_multimer_v3_model_1_seed_000.json 
                                                                            19.89062 
    Dimer//test_23119_0_scores_rank_003_alphafold2_multimer_v3_model_5_seed_000.json 
                                                                            16.73438 
    Dimer//test_23119_0_scores_rank_004_alphafold2_multimer_v3_model_2_seed_000.json 
                                                                            28.84375 
    Dimer//test_23119_0_scores_rank_005_alphafold2_multimer_v3_model_3_seed_000.json 
                                                                            30.15625 

> **Q: What are the max PAE values for each model? Which is best?**
> \_\_\_\_\_

``` r
plot.dmat(pae1$pae, xlab = "Residue Position (i)", ylab = "Residue Position (j)",
          grid.col = "black", zlim = c(0, 30))
```

![](Class_11_AlphaFold_files/figure-commonmark/unnamed-chunk-10-1.png)

``` r
plot.dmat(pae5$pae, xlab = "Residue Position (i)", ylab = "Residue Position (j)",
          grid.col = "black", zlim = c(0, 30))
```

![](Class_11_AlphaFold_files/figure-commonmark/unnamed-chunk-10-2.png)

> **Q: How do the PAE plots of model 1 and model 5 differ?** \_\_\_\_\_

## 7. Residue conservation from the MSA

``` r
aln_file <- list.files(path = results_dir, pattern = ".a3m$", full.names = TRUE)
aln <- read.fasta(aln_file[1], to.upper = TRUE)
```

    [1] " ** Duplicated sequence id's: 101 **"
    [2] " ** Duplicated sequence id's: 101 **"

``` r
dim(aln$ali)
```

    [1] 5397  132

> **Q: How many sequences are in the alignment?** \_\_\_\_\_

``` r
sim <- conserv(aln)
plotb3(sim[1:99], sse = trim.pdb(pdb, chain = "A"), ylab = "Conservation Score")
```

![](Class_11_AlphaFold_files/figure-commonmark/unnamed-chunk-12-1.png)

``` r
con <- consensus(aln, cutoff = 0.9)
con$seq
```

      [1] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [19] "-" "-" "-" "-" "-" "-" "D" "T" "G" "A" "-" "-" "-" "-" "-" "-" "-" "-"
     [37] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [55] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [73] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
     [91] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
    [109] "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-" "-"
    [127] "-" "-" "-" "-" "-" "-"

> **Q: Which residues are highly conserved, and why might that be?**
> \_\_\_\_\_

### Map conservation onto the structure

``` r
m1.pdb <- read.pdb(pdb_files[1])
occ <- vec2resno(c(sim[1:99], sim[1:99]), m1.pdb$atom$resno)
write.pdb(m1.pdb, o = occ, file = "m1_conserv.pdb")
```

<!-- ![Top model colored by conservation](m1_conserv.png) -->

## 8. Summary

\_\_\_\_\_ (2-4 sentences on what you learned about the HIV-Pr models,
pLDDT/PAE confidence, and AlphaFold’s limitations.)

## Session info

``` r
sessionInfo()
```

    R version 4.6.1 (2026-06-24)
    Platform: aarch64-apple-darwin23
    Running under: macOS Golden Gate 27.2.1

    Matrix products: default
    BLAS:   /Library/Frameworks/R.framework/Versions/4.6/Resources/lib/libRblas.0.dylib 
    LAPACK: /Library/Frameworks/R.framework/Versions/4.6/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.1

    locale:
    [1] en_US.UTF-8/en_US.UTF-8/en_US.UTF-8/C/en_US.UTF-8/en_US.UTF-8

    time zone: America/Los_Angeles
    tzcode source: internal

    attached base packages:
    [1] stats     graphics  grDevices utils     datasets  methods   base     

    other attached packages:
    [1] jsonlite_2.0.0  pheatmap_1.0.13 bio3d_2.4-5    

    loaded via a namespace (and not attached):
     [1] crayon_1.5.3        cli_3.6.6           knitr_1.51         
     [4] rlang_1.3.0         xfun_0.60           otel_0.2.0         
     [7] generics_0.1.4      glue_1.8.1          S4Vectors_0.50.3   
    [10] Biostrings_2.80.2   htmltools_0.5.9     stats4_4.6.1       
    [13] scales_1.4.0        rmarkdown_2.32      Seqinfo_1.2.0      
    [16] grid_4.6.1          evaluate_1.0.5      fastmap_1.2.0      
    [19] IRanges_2.46.0      yaml_2.3.12         lifecycle_1.0.5    
    [22] compiler_4.6.1      RColorBrewer_1.1-3  Rcpp_1.1.2         
    [25] XVector_0.52.0      rstudioapi_0.19.0   farver_2.1.2       
    [28] digest_0.6.39       R6_2.6.1            parallel_4.6.1     
    [31] tools_4.6.1         gtable_0.3.6        msa_1.44.1         
    [34] BiocGenerics_0.58.1
