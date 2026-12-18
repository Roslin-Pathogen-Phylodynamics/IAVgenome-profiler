# How to run

This short document explains how to define segment-specific clusters from phylogenetic trees.

The directory segment_trees contains trees generated using fastree. Each tree was then midpoint rooted using FigTree and saved in newick format.

These newick format trees are read in by the R (markdown) script define_profiles.Rmd 

## define_profiles.Rmd

Defines phylogenetic clusters for each segment, the phylogenetic clustering algorithm is applied.

A numeric value is assigned to each segment-specific cluster and the combination of these becomes the genomic profile

Output is saved by default to define_profiles.Rdata

## label_profiles.Rmd

This scripts reads in the output from Define_profiles.Rmd

The file then uses a system to apply labels to genomic profiles.

By default labels are assigned to genomic profiles with at least 10 representatives, though this threshold can be adjusted.

Output is saved by default to genome_profiles.csv