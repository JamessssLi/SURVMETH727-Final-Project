# Pilot sentiment validation protocol

## Source and split

Use the usable posts from pilot run `run_20261105T062228Z`, a chronological archive pilot from January 1–5, 2026 UTC. Sort each target flair by posting time and ID. Draw 18 posts per flair without replacement. The first 13 drawn in each flair form the comparison set and the remaining five form the holdout. The combined counts are 39 comparison and 15 holdout. The fixed group seeds are 5727, 5728, and 5729. Shuffle all 54 rows with seed 6731 before assigning annotation IDs. Use Mersenne-Twister, Inversion, and Rejection throughout.

The annotator receives only the ID, title, body, sentiment field, and notes field. The internal mapping records the pilot source, split, flair, and whether the post ID appears in the formal frame or formal sample. Any overlap and the pilot's short observation period limit interpretation. The holdout checks the preprocessing choice on unused human judgments from the same pilot.

Use the three definitions in [the annotation guide](ANNOTATION_GUIDE.md) and complete the fictional practice exercise first. One completed set of judgments is sufficient for the planned check. If a second annotator is available, keep independent labels for a shared subset, document disagreements, and agree on the final labels before opening either model's results.

## Locked candidates and scoring

- **A** normalizes whitespace and combines the title and body with a consistent sentence boundary. Original wording and punctuation remain in the input.
- **B** uses the CommonMark-based text preparation before the same title and body join. It extracts visible link text and removes HTML formatting and bare URLs. It uses CommonMark with smart punctuation disabled. This preserves wording and negation in visible text while Markdown structure can change punctuation at formatting boundaries.

Both candidates use `sentimentr` 2.9.0, `lexicon` 1.3.2, the Jockers–Rinker polarity dictionary, and the package's valence shifters and default scoring parameters. Segment with `get_sentences()` and take the unweighted arithmetic mean of sentence scores for sentences with a positive word count. A post with missing scorable text or a scoring failure is recorded as unscored. Unscored predictions remain in agreement denominators and count as incorrect. Convert the post score to negative for values below zero, neutral for exactly zero, and positive for values above zero. A tiny signed score can therefore trigger a non-neutral class.

## Selection and holdout

1. Validate that the returned workbook has exactly one valid label per annotation ID and that the visible title and body match the packet.
2. On the comparison set, compute confusion counts, overall agreement, human class frequencies, and recall for each human class. When all three classes occur, select the higher unweighted mean of the three recalls. Use A for a tie within `1e-12` or when a missing human class makes mean recall unavailable.
3. Mark the decision low confidence when a human class has fewer than three comparison observations, or when a single paired case could close the observed gap. The latter flag uses the conservative upper bound `2 / (3 × smallest comparison class frequency)` on the change in the difference when one case's paired outcomes are reversed.
4. Score the holdout once with the selected candidate and report the same metrics, including the sample size and class frequencies. Review the incorrect predictions for observable error patterns such as financial terminology, negation, and the tone of requests for help. Paraphrase examples and describe limitations of the pilot and the validation sample in the report.
