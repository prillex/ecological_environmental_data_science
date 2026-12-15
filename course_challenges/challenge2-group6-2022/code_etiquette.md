## Coding Etiquette for Group 6, Challenge 2

-   Libraries should be loaded in at the beginning of each script under the heading 'library(/libraries) - - - -'
-   Dividing sections of script should also be done where possible using '- - - -'
-   Opt to use piping workflows rather than creating multiple objects
-   Use concise, informative object names
-   Leave comments at the end corresponding lines after 2 spaces and with a space after '\#'. For example:

``` r
print("Hello World and Group 6")  # Outputs "Hello World and Group 6"
```

-   Comments should be informative and explain any code that's difficult to interpret
-   Indent lines to make scripts as readable as possible
-   Aim for each line to be \< 80 characters and do not exceed 100.
-   Use spaces either side of symbols such as '\<', '\>', '+', '-', '=' etc.
-   Use a space after each comma. For Example:

``` r
ggplot(species_counts, aes(x = habitat_type, y = species richness)) +
    geom_histogram(stat = "identity", position = "dodge")
```

-   When naming files, use lowercase characters only and separate words with '\_'
