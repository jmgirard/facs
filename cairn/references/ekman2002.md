# ekman2002

Citation: Ekman, P., Friesen, W. V., & Hager, J. C. (2002). *Facial action coding system: The manual* and *Facial action coding system: Investigator's guide*. Research Nexus. The shelf entry is the whole 2002 CD-ROM folder (both volumes, example and practice images and videos, and a prototype figure), linked from OneDrive rather than copied.
Read: on 2026-12-01, the Manual's contents (pp. i–iii), its AU 16 section (pp. 113–117), and its 9+16+25 section (pp. 121–125), and the Investigator's Guide's contents (pp. i–ii) and Chapter 12 (pp. 173–175); on 2026-12-01, the Manual's visibility codes section (p. 322) and its Chapter 10 scoring rules for codes 0 and 70–74 (p. 350); on 2026-12-01, the Head Turn section on one-sided visibility codes (p. 331) and the Score Sheet's list of codes by area (p. 513, per the contents); on 2026-12-01, the Investigator's Guide's Chapter 2 sections A to G on reliability (pp. 15–19); on 2026-12-01, the Manual's description of alternative scores (p. 12), Table 2-3 (p. 71), Table 7-4 (p. 293), and Appendix IV, the Master Table of Alternative AUs (pp. 455–456); the rest is unread.

## Taken from it

- Table 10-1, "Emotion predictions," lists the prototype and major-variant AU combinations for surprise, fear, happy, sadness, disgust, and anger, and `data-raw/fig2002_raw.csv` encodes it (Investigator's Guide, p. 174).
- In Table 10-1, `*` means the AU may be at any intensity in that combination, and 25 or 26 may occur with every sadness prototype or variant (Investigator's Guide, p. 174).
- The table's disgust prototype prints as "9+16+15, 26", while the parallel AU 10 row reads "10*+16+25, 26"; the package reads the 15 as a misprint for 25 and encodes 9+16 with 25, 26, or both (Investigator's Guide, p. 174).
- AU 16 usually parts the lips and is then scored 16+25, 16+25+26, or 16+25+27, and is scored 16 alone only when a weak action leaves the lips together (Manual, p. 113).
- The Manual gives 9+16+25 its own combination section, so 9+16 with 25 is a combination the authors treat as standard (Manual, p. 121).
- The `chapter` column of `facs_codes` follows the Manual's chapters: Chapter 2 for upper-face AUs, Chapters 4–7 for lower-face up/down, horizontal, oblique, and orbital AUs, Chapter 8 for miscellaneous actions and supplementary codes, and Chapter 9 for head and eye positions (Manual, pp. i–iii).
- Codes 70, 71, 72, and 73 mark the brows and forehead, eyes, lower face, or entire face as not visible, and are meant to tell apart stretches with no scores because nothing happened from stretches with no scores because the face could not be seen (Manual, p. 322).
- Code 74 (Unscorable) marks movement that could be scored but cannot be, as when the subject moves fast enough to smear the image or leaves the frame, and is not used for part of the face or with a side prefix (Manual, p. 322).
- An area is not scored as not visible if any AU that affects that area can be scored, and 70 to 73 may be scored for one side of the face only, as in L73 or R73 (Manual, p. 350).
- Neutral (code 0) is scored when there is no detectable action of any kind, cannot be scored with any other AU or AD, and like 74 is not scored for separate areas of the face or for one side (Manual, p. 350).
- Scores 70 and 71 sit on the Score Sheet with the AUs that can affect the brow and eye areas, and 72 sits with the Lower Face because it cannot be scored with any Lower Face score (Manual, p. 350).
- The Score Sheet lists 1, 2, 4, 5, 6, 7, 43, 45, 46, 70, and 71 as Upper Face; 9 to 18, 20, 22 to 24, 28, and 72 as Lower Face; 25 to 27 as Lip Parting and Jaw Opening; 8, 19, 21, and 29 to 39 as Miscellaneous; 51 to 58 as Head Positions; and 61 to 66 as Eye Positions (Manual, p. 513).
- When one side of the face cannot be seen, it is scored L73 or R73 and actions on the other side are scored as one-sided, even if the action may also be on the unseen side (Manual, p. 331).
- The FACS reliability study measured agreement with a ratio computed for each event and each pair of coders: twice the number of AUs both coders scored, divided by the total number of AUs the two coders scored, citing Wexler (1972) (Investigator's Guide, pp. 17–18).
- The Guide's worked example: scorings 1+5+7+22 and 1+7+16 agree on 2 AUs out of 7 scored, for a ratio of 4 / 7 = .57 (Investigator's Guide, p. 18).
- The authors chose this ratio over per-AU agreement on presence or absence because the latter gives as much credit to agreeing that an AU was not scored as to agreeing that it was, and would have given much higher reliability scores (Investigator's Guide, p. 18).
- With few AUs scored in an event, one disagreement lowers the ratio more than with many: one agreed AU and one disagreement give .50, four agreed and one disagreement give .80 (Investigator's Guide, p. 18).
- The study reported the mean ratio across coders and events: .822 against the experts' scoring and .756 between coders (Investigator's Guide, p. 19).
- Alternative scores are mutually exclusive: two AUs are alternatives when both cannot be done at once or the logic of FACS precludes scoring both, and the pair is written with `@` (Manual, p. 12).
- If one AU of an alternative pair is seen, the other cannot be scored (Manual, p. 71, note 5).
- Appendix IV lists 45 alternative pairs, which `data-raw/facs_exclusives.csv` encodes in 46 rows, with 22 @ 28 split into T22/T28 and B22/B28: 5 @ 7E, 43, 45, 46; 8 @ 24, 34; 16 @ B28; 18 @ 28; 19 @ 24, 31, 36, 37; 22 @ 28 if in same lip; 24 @ 25, 33, 37; 25 @ 34; 26 @ 27, 31; 27 @ 31, 32; 28 @ 31, 32; 31 @ 36, 37; 32 @ 37; 33 @ 34, 35; 34 @ 35; 36 @ 37; 38 @ 39; 43 @ 45, 46; 45 @ 46; 51 @ 52; 53 @ 54; 55 @ 56; 57 @ 58; 61 @ 62, 65, 66; 62 @ 65, 66; 63 @ 64; 65 @ 66 (Manual, pp. 455–456).
- 16 @ B28 allows 16+25+28 when the 28 is in the upper lip only (Manual, pp. 293, 455).
- 22 @ 28 applies when the two involve the same lip, and 22+28 may be scored when they are on different lips (Manual, pp. 293, 455).
- The table gives no exception for actions on opposite sides of the face (Manual, pp. 455–456).
