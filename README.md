
# FiestaR - Quartet-style Game Cards for Social Events

The idea for these cards was inspired by a friend of a friend, who created them for a 
party as a fun way to help people get to know each other and spark conversations.
This repository contains the `R` code used to generate these types of cards, 
making it easy to customize their design and content, and to create new card sets 
for different events, parties, and social gatherings.

`FiestaR` is the R package for generating these Quartet-style game cards that represent 
relationships and characteristics of participants. For each participant, the package 
allows to identify a matching and anti-matching other participant based on selected traits. 
In addition, the cards incorporate a visual elevation profile showing the route from 
each participant’s home location to the event venue, providing a geographical perspective
on participant origins. Trait values are displayed using intuitive slider indicators, 
enabling rapid comparison of individual characteristics across players. 
By combining relational, geographic, and trait-based information,
`FiestaR` helps to transform participant data into engaging and visually informative 
game cards which help to facilitate social interaction and networking among attendees.


## How to get started?

### Get the participant data

First thing to do, is to get the list of participants, their locations/ origins and trait values. 
This can be done by letting rate the participants traits directly, themselves.
Or by asking them to fill in a questionnaire, which answers are then used to derivate their trait values.
Here your creativity is the limit regarding questions and traits, but make sure to 
get the data in a structured way, e.g. in a `csv` or `xlsx` file.

**Example data** you find attached to this package `example_data.xlsx`, download it 
using the function `download_example_data()`. 
Find the questionnaire used for generating this data [here](https://serigra.github.io/Webpage_Fiesta/RSVP/RSVP.html).
The Excel file contains a set of hypothetical participants, their location of residence
and their responses to 25 either-or questions. Each question required the participant to 
choose between two possible answers. For every question, an additional column was added to 
records the personality trait associated with the selected answer.  These trait columns 
indicate which of the five predefined traits is derived from each response (this is somewhat random!).
The final five columns of the dataset contain the aggregated trait scores for each participant. 
Each score represents the total number of times a particular trait was assigned across the 
participant’s 25 responses. Together, these five columns provide a summarized "personality profile"
for each individual.
For the card-generation process, only the participant’s Name, location of residence and the five aggregated 
trait score columns are required. These values are used to create participant cards and to identify both:
the match (the participant whose trait profile is most similar) and the anti-match 
(the participant whose trait profile is most dissimilar). 
The question responses and intermediate trait assignments are included for transparency and
illustration of how the final trait scores are calculated but are not used directly in the 
matching/ card generation process.
 
You can load the relevant columns of the example data directly into R using the function
`load_example_data()`. This function returns a data frame containing the participant names, 
location and their five aggregated trait scores, which can be used for card generation and matching.
Replace this data with your own participant data to create a customized set of cards for your event.


### Get FiestaR package

To generate the cards based on the participant data, you need to install the `FiestaR` package.
You can install the development version from [GitHub](https://github.com/serigra/FiestaR) with:

``` r
# install.packages("pak")
pak::pak("serigra/FiestaR")
```

When you loaded your participants data containing the names, locations and trait values, 
and you installed the `FiestaR` package, you are all set to generate the cards 🎉.


## Generate the cards

### Get the elevation profile for each participant


### Generate match and anti-match for each participant


### Generate the final cards

