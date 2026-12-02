# Dataset block

The dataset block loads a data frame that an installed package ships,
such as `iris` from the datasets package. The block class
`dataset_block` defines it, and its constructor `new_dataset_block()`
makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
dataset_block

new_dataset_block(
  dataset,
  package = "datasets",
  block_name = NULL,
  locked = NA
)
```

## Arguments

- dataset:

  Selected dataset

- package:

  Name of an R package containing datasets

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `dataset_block` is an object of class `block_class`, and
its constructor `new_dataset_block()` returns a block of that class.

## Details

This data block allows to select a dataset from a package, such as the
datasets package available in most R installations as one of the
packages with "recommended" priority. The source package can be chosen
at time of block instantiation and can be set to any R package, for
which then a set of candidate datasets is computed. This includes
exported objects that inherit from `data.frame`.

## Block class

The block has no data inputs. Its state arg `dataset` has no default, so
a new block leaves it unset and is `invalid` until something sets it,
while `package` defaults to datasets. The block expression names the
dataset in its package, such as
[`datasets::iris`](https://rdrr.io/r/datasets/iris.html). The block's UI
asks R for the data frames a package exports through the request
`datasets`, which reads the state arg `package`, and its results show as
a table, through
[`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md).

## Examples

``` r
new_dataset_block("iris")
#> <dataset_block<block>>
#> Name: "Dataset"
#> No data inputs
#> Block state:
#>  $ dataset: chr "iris"
#>  $ package: chr "datasets"

evaluate_block(dataset_block, list(dataset = "BOD"))
#> <block_evaluation> ok
#> Block expression: datasets::BOD
#> Summary: <data.frame> [6 × 2]

run_block_request(dataset_block, "datasets",
                  args = list(package = "datasets"))
#>  [1] "BOD"              "CO2"              "ChickWeight"      "DNase"           
#>  [5] "Formaldehyde"     "Indometh"         "InsectSprays"     "LifeCycleSavings"
#>  [9] "Loblolly"         "Orange"           "OrchardSprays"    "PlantGrowth"     
#> [13] "Puromycin"        "Theoph"           "ToothGrowth"      "USArrests"       
#> [17] "USJudgeRatings"   "airquality"       "anscombe"         "attenu"          
#> [21] "attitude"         "beaver1"          "beaver2"          "cars"            
#> [25] "chickwts"         "esoph"            "faithful"         "freeny"          
#> [29] "infert"           "iris"             "longley"          "morley"          
#> [33] "mtcars"           "npk"              "penguins"         "penguins_raw"    
#> [37] "pressure"         "quakes"           "randu"            "rock"            
#> [41] "sleep"            "stackloss"        "swiss"            "trees"           
#> [45] "warpbreaks"       "women"           
```
