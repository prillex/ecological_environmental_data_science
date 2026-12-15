## The Repository's Coding Etiquette

-   Each script begins with my name, email, the date and topic of study:

``` r
#### Matt Prill 
#### prill.mattfb@gmail.com 
#### 25/12/22 
#### How to Decorate a Christmas Tree 
```

-   Libraries should be loaded in at the beginning of each script under the heading 'library(/libraries) - - - -'
-   Dividing sections of script should also be done where possible using '- - - -'
-   Opt to use piping workflows rather than creating multiple objects
-   Use concise, informative object names
-   Leave comments at the end corresponding lines after 2 spaces and with a space after '\#'. For example:

``` r
print("Merry Christmas World")  # Outputs "Merry Christmas World" 
```

-   Comments should be informative and explain any code that's difficult to interpret
-   Indent lines to make scripts as readable as possible
-   Aim for each line to be \< 80 characters and do not exceed 100.
-   Use spaces either side of symbols such as '\<', '\>', '+', '-', '=' etc.
-   Use a space after each comma. For Example:

``` r
ggplot(presents, aes(x = ribbon_length, y = postage_cost)) + 
    geom_histogram(stat = "identity", position = "dodge") 
```

-   When naming files, use lowercase characters only and separate words with '\_'

-   Do not use absolute file paths. Instead, use file paths stemming from the center of the repository

-   Use line breaks to separate lines of code to make it increasingly readable

-   Import/read all data as either a csv or an R.Data file:

``` r

read.csv(north_pole/reindeer/rudolphs_nose_in_lumens.csv) 
```
