
# FiestaR - Quartet-style Game Cards for Social Events

`FiestaR` is an R package for generating Quartet-style game cards for parties and events. 
The idea was inspired by a friend of a friend who made such cards as a fun way to help 
guests get to know each other and spark conversations.

Each card represents one participant and shows:

- **Match and anti-match:** the participants who are most and least similar, based on selected traits
- **Route profile:** an elevation profile of the way from the participant's home to the event venue
- **Trait sliders:** intuitive slider indicators that allow quick comparison between players

Both the design and the content of the cards are easy to customize.

<br><br>

## 1. Install FiestaR

Install the development version from [GitHub](https://github.com/serigra/FiestaR):

``` r
# install.packages("pak")
pak::pak("serigra/FiestaR")

library(FiestaR)
```

<br><br>

## 2. Prepare the participant data

To generate cards, you need a list of participants with their locations and trait values.

**What you need per participant:**

| Column | Description |
|---|---|
| Name | The participant's name |
| Location | Place of residence / origin |
| Trait scores | One score per predefined trait |

**How to get trait values:** you can either

- let participants rate their traits themselves, or
- have them fill in a questionnaire and derive the trait values from their answers.

**Example data:** the package includes `example_data.xlsx`. You can

- load only the relevant columns with `load_example_data()`, or
- download the complete underlying data set with `download_example_data()`.

<details>
<summary>More about the example data</summary>

The example file contains hypothetical participants, their place of residence, and their answers to a [questionnaire with 25 either-or questions](https://serigra.github.io/Webpage_Fiesta/RSVP/RSVP.html).

**How the trait scores are calculated**

- For each question, the participant picks one of two answers.
- Each answer is linked to one of five predefined personality traits (the assignment is somewhat random).
- An extra column per question records which trait the chosen answer belongs to.
- The final five columns count how often each trait was assigned across the 25 answers. Together they form the participant's "personality profile".

**What is used for card generation**

- Only the **Name**, the **location of residence**, and the **five aggregated trait scores** are required.
- These are used to create the participant cards and to find each participant's
  - **match** (the most similar trait profile), and
  - **anti-match** (the most dissimilar trait profile).
- The individual answers and intermediate trait columns are included only to show how the scores are derived. They are not used in card generation.

</details>

**Load the example data:**

``` r
data_example <- load_example_data()
```

<br><br>

## 3. Generate the cards

Once the package is installed and your participant data is loaded, you are all set to generate the cards 🎉 .

### 3.1 Generate match and anti-match for each participant

`get_match_antimatch()` compares participants on the selected trait columns using Euclidean distance. Each participant gets exactly one **match** (the pairing with the smallest total distance) and exactly one **anti-match** (the pairing with the largest total distance). Pairs are mutual, so if A is B's match, B is A's match too.

``` r
data_example |>
  get_match_antimatch(trait_names = c("Hipster", "Nerd", "Optimist", "Adventurer", "Dreamer"))
```

If the number of participants is odd, one person cannot be paired. A warning is issued, and that person has `NA` in the match or anti-match columns.

### 3.2 Get the elevation profile for each participant (optional!)



### 3.3 Generate the final cards

