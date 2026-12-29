# sampsizer brag plan

**What it is:** a free R package and Shiny app that works out how many participants a study needs.
**Who it is for:** anyone writing a thesis, protocol or paper who has to justify N.
**What sets it apart:** you can start from what a published study reports (an F, a t, means and SDs), and it writes the sample-size section for you, with formulas and references.
**Tone:** `default` (punchy, clean), with a deadpan academic joke running through it.
**Format:** landscape 1920×1080, 30 fps, 24.0 s. Frame 0 and `brag.jpg` are the reveal frame at 5.2 s.

## Angle

Everyone who has written a protocol has typed "30 participants" and hoped nobody asked. Reviewer 2 asks.

- **Hook:** "We will recruit 30 participants." Reviewer 2: "Why 30?"
- **Highlights:** (1) take F(2, 87) = 4.56 from a paper and get N = 96; (2) see that 30 people would give a 30% chance of detecting the effect, and 96 gives 80%; (3) it writes the section.
- **Punchline:** the protocol now says 96, with the pasted justification. Reviewer 2: "Fine."

The study is still being planned, so changing 30 to 96 is what a power analysis is for. Nothing is changed after the data are in.

## Every number comes from the real app

| On screen | Source |
|---|---|
| F(2, 87) = 4.56, p = .013 | the app's own example ("Where to find the values", one-way ANOVA) |
| ηp² = 0.09488 | Determine ⇒ F statistic |
| N = 96, 32 per group, actual power 0.8047 | one-way ANOVA, 3 groups, α = .05, power = .80 |
| N = 30 → power 0.304; N = 96 → 0.805 | the app's power curve and its "Sample size fixed in advance?" field |
| N = 159, before the paper's result is entered | same calculator at its default effect size, η² = .0588 |
| the write-up, table, formulas, references | Manuscript text tab |

The app's markup, stylesheet, formulas and plot are captured from the running app, not redrawn. The study and the reviewer are fictional.

## Visual identity

- App blue `#1b64be` / `#257de0`, slider orange `#f47230`, ink `#191919`, wash `#f5f8fc`.
- UI in Roboto (named in the app's font stack); the protocol and the paper in STIX Two Text, with manuscript line numbers.
- Orange means the guess (30). Blue means the answer (96). The power curve is the recurring motif.

## Beat grid

160 BPM, felt in half time. One beat = 0.375 s, one bar = 1.5 s, 16 bars = 24.0 s. Every cut lands on a bar.

| Bars | Time | Scene | On screen | Sound |
|---|---|---|---|---|
| 1–2 | 0.0–3.0 | **Hook** | Protocol page. "30 participants." is typed; "Why 30?" pops at 0.75; the author replies "Everyone uses 30?" | sneaky pizzicato, key ticks, comment pop, riser |
| 3–4 | 3.0–6.0 | **Reveal** | Blue. "sampsizer works out how many participants you need"; the app's home page rises | drop, full groove |
| 5–6 | 6.0–9.0 | **Determine** | "Start from a published result." 4.56, 2 and 87 fly from the paper into the real dialog; ηp² appears; click | one chord tone per number, chime, click |
| 7 | 9.0–10.5 | **Answer** | Dialog closes, the camera pushes in, and "Required sample size" rolls from 159 (the app's default effect size) to 96 | downbeat hit |
| 8–10 | 10.5–15.0 | **Why not 30** | The power curve draws to N = 30: 30%. From 12.75 it climbs to N = 96: 80%, landing on 13.5 | filtered down, then a run that climbs with the curve |
| 11–12 | 15.0–18.0 | **Write-up** | Same card, Manuscript text tab: the section scrolls to the formulas (16.1), then the references (16.9); Copy for Word → Copied at 17.25 | build, line ticks, click |
| 13–14 | 18.0–21.0 | **Punchline** | Protocol again, with only "Why 30?" in the margin: 30 struck out, 96 in, justification pasted, "See lines 45–47". Reviewer 2 types… "Fine." at 19.5 | everything stops except the pizzicato |
| 15–16 | 21.0–24.0 | **End card** | sampsizer · Free R package and Shiny app · `pak::pak("jllcalorio/sampsizer")` · GitHub link, over the power curve with an orange dot at 30 and a white dot at 96 | final chord rings out |
