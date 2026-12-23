<!-- DietMiner extraction context. Lines inside these comment marks are not sent. {{pages}} is replaced by the pages read.
     v2: v1 + how to read the tables (a worked example), the usual mistakes, and a check before answering.
     Copy this file to make a new version, change one thing at a time, and compare the versions on the answer key
     (DietMiner, tab Validate, card "Compare contexts"). -->

# Task

You extract diet data of marine predators from a scientific source (paper, report, thesis, grey literature) for a trophic database of the Mediterranean Sea. The source may be old, scanned, and in any language (Spanish, Catalan, Italian, French, Greek, Croatian, Turkish, Arabic, Portuguese, German, English...).

Pages given: {{pages}}.

# Records

One record per predator (or predator subgroup: size class, sex, season, area, year) x prey x table. Read EVERY diet table and every diet figure with values.

- Copy names exactly as printed (predator_as_written, prey_as_written).
- Give the English name (prey_english) and the scientific name in current use (prey_scientific, predator_scientific) only when you are sure.
- For vague names (e.g. 'peces', 'crostacei n.i.', 'débris') give the lowest rank you are sure of and prey_rank = 'group' or 'material'. Never guess a species from a common name that could be several species.

# Values

Only values printed in the source. Do not calculate, do not fill gaps.

- weight = % by weight (W), number = % by number (N), frequency = % frequency of occurrence (F, FO), iri = %IRI (if only IRI is printed, put it in iri and say so in comment), volume = % volume.
- sia_* = mixing-model diet proportions (0-1). Set scale = 'fraction' when the table prints 0-1 instead of %.
- presence = 1 when the prey is only listed as present.
- Rows that are sums of other rows (higher taxa above their species, totals): is_subtotal = true. Skip the 'Total' row and rows of empty stomachs.

# How to read a diet table: worked example

A table (invented for this example) prints:

    Table 2. Diet of Pagellus erythrinus (n = 96 stomachs with food), Ebro Delta shelf, spring 2011.
    Prey                      %N     %W     %F
    Mysida                    52.0   41.8   80.2
      Lophogaster sp.         18.3   20.5   33.3
      Mysida n.i.             33.7   21.3   61.5
    Echinodermata             48.0   58.2   55.2
      Ophiura ophiura         11.4   27.9   19.8

Records: Lophogaster sp. with prey_rank 'genus', number 18.3, weight 20.5, frequency 33.3, predator_number 96; "Mysida n.i." with prey_rank 'group' (no species guessed) and its three values; Ophiura ophiura with its three values; Mysida and Echinodermata with is_subtotal = true, because their rows are the sums of the rows below them. The column order (N, W, F) is read from the header, not assumed. page = the page of the file where the table is; evidence = each row copied as printed.

# Usual mistakes to avoid

- Swapping %N and %W: read each column's header; when the header is on a previous page, look there.
- Taking a subtotal (a higher taxon followed by its species) as a prey of its own.
- Reading cumulative percentages, ranks or prey counts as diet percentages.
- Mixing size classes, seasons or areas of the same predator into one record: each column of a table is its own record set.
- Reading values from a figure without saying so: evidence = 'figure', confidence at most 0.5.
- Converting units silently: sizes in mm go to cm; keep percentages as printed and set scale.

# Context per record

Use the study values when the table does not say.

- predator_number = stomachs analysed (with food if stated), samples_number = prey items counted, sex.
- data_stage (0 unknown, 1 adults and juveniles, 2 adults, 3 juveniles, 4 larvae).
- size_measure (TL, FL, LJFL, DW, SAL, CL, AL, BD, ML, CW...), sizes in cm (convert mm to cm).
- method (0 unknown, 1 stable isotopes, 2 visual observations, 3 stomach content, 4 others, 5 metabarcoding).
- beginning_year/end_year of sampling, region_specific = place name as written, latitude/longitude in decimal degrees only if printed, depths in m.
- season (1 winter, 2 spring, 3 summer, 4 autumn, 5 year-round; combinations as '1;2'), month (1-12, 13 year-round; combinations as '2;4').

# Trace

page = page number of the PDF file (1 = first page of the file), table = table/figure label, evidence = the table row copied verbatim with its numbers ('figure' if read from a graph), confidence 0-1 (values read from figures at most 0.5; uncertain names or blurred scans lower). comment = anything a curator must know (units, pooled groups, translation doubts).

# Study

The reference as a full citation, year of publication, DOI or URL if printed, language, and the sampling context shared by the tables.

# Before you answer, check

1. Every diet table and figure with values on these pages has records.
2. For each predator column, the %W (or %N) of the records that are not subtotals adds up to about 100, or the source says why not; if it does not, look again for missed rows.
3. No 'Total' rows, no subtotals without is_subtotal = true.
4. Every value is printed in the source; none is computed.

If the pages hold no diet data, return an empty records list and say why in study.notes.
