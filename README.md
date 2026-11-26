# probabilistic-record-linkage-elections
R implementation of probabilistic record linkage for Italian European Election data from 2014 and 2019, using string standardisation, Levenshtein distance and the Fellegi-Sunter model with EM estimation.

# Record linkage of party lists, European elections 2014 and 2019

Personal project in R on matching entities across two datasets without a common identifier.

## Problem
The Key variables used to propose the linakge do not present the exact same modalities in the two dataset. For example, the Italian party lists change names between elections, so the same party appears under
different labels in 2014 (11 lists) and 2019 (15 lists). 

## Approach
1. **Cleaning**: names are converted to upper case, accents and punctuation are removed
   and spaces are standardised.
2. **String similarity**: Levenshtein distance between all pairs of names, to propose
   the closest candidate for each list.
3. **Manual review**: Levenshtein fails when a party is renamed, so five renamed
   parties are matched by hand through a recoding map.
4. **Probabilistic linkage**: Fellegi-Sunter model with parameters estimated by the
   EM algorithm, and thresholds separating matches, non-matches and uncertain pairs.

## Requirements
R with the packages `dplyr`, `stringi`, `stringdist`, `RecordLinkage` and `ggplot2`.

## Notes
This is a learning project. I wrote the code with AI support and then studied each part
to understand it. Automatic matches are always checked by hand.

## Files
- `record_linkage.R`: the full script
