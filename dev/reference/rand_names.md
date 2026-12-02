# Random IDs

Random unique IDs are drawn by `rand_names()`, in one of the shapes that
the blockr option `rand_id` names. The client of blockr.core mints IDs
in the same shapes, so that an ID looks the same whichever side drew it:

## Usage

``` r
rand_names(
  old_names = character(0L),
  n = 1L,
  max_tries = 100L,
  rand_id = blockr_option("rand_id", "adjective_animal")
)

adjective_animal(n)

to_sentence_case(x, replace = character(), with = character())

id_to_sentence_case(x)
```

## Arguments

- old_names:

  Disallowed IDs

- n:

  Number of IDs to draw

- max_tries:

  Number of draws for one ID before it is counted up

- rand_id:

  The shape of the IDs, as the blockr option `rand_id` names it

- x:

  Character vector to transform

- replace, with:

  Mapped to [`base::gsub()`](https://rdrr.io/r/base/grep.html)

## Value

A character vector of length `n`, whose entries are unique and none of
`old_names` for `rand_names()`, and draws that may repeat for
`adjective_animal()`.

## Details

- An adjective and an animal, as `calm_heron`, for `adjective_animal`,
  the default;

- Two different adjectives and an animal, as `calm_brave_heron`, for
  `adjective_adjective_animal`;

- That many lowercase letters, as `qkzvtmwa`, for `letters_6`,
  `letters_8` and `letters_12`;

- That many random bytes in hex, as `9f04a1c7`, for `bytes_4` and
  `bytes_8`;

- A version 4 UUID, as `f47ac10b-58cc-4372-a567-0e02b2c3d479`, for
  `uuid`.

The words are familiar ones of at most six letters, picked from those of
the ids package, which blockr.core ships in `inst/ids`. An ID that may
not clash with a set of existing values is drawn by passing those as
`old_names`. A draw made of digits alone, which no ID may be, is drawn
again. Where `max_tries` draws in a row are all taken, the ID is a
further draw with the lowest number from 2 that makes it new, as
`calm_heron_2`, as the client counts up. The draws of
`adjective_animal()` may repeat.

## Examples

``` r
rand_names()
#> [1] "sugar_bug"
rand_names(n = 5L)
#> [1] "bubbly_tapir" "eager_teal"   "peppy_guppy"  "speedy_mouse" "fixed_boa"   
rand_names(n = 2L, rand_id = "uuid")
#> [1] "5e8045a1-b2ad-4018-aef1-a407a0df6b52"
#> [2] "5b1b2f4a-d922-4156-a982-25c3e940e685"
adjective_animal(3L)
#> [1] "sudden_bass"   "floral_cicada" "elated_dingo" 
```
