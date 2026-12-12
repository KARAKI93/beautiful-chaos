# Beautiful Chaos / Mind Atlas — Source Bundle

Verified 2026-12-11. This bundle supports the attached Codex implementation brief.

## Data files
- `items_en.csv`: 50 English public-domain assessment items from https://www.ipip.ori.org/New_IPIP-50-item-scale.htm, manually transcribed in original sample sequence.
- `forms.json`: complete item ID / scale / direction configurations checked against https://www.ipip.ori.org/newBigFive5broadKey.htm and https://www.ipip.ori.org/MiniIPIPKey.htm.
- All data are instrument source material, not population norms. The key distinction: Mini-IPIP factor IV = Neuroticism; original 50-item lexical Big Five factor IV = Emotional Stability.

## Scientific source references
- Licensing: https://ipip.ori.org/newPermission.htm
- Standard reverse-key: https://www.ipip.ori.org/newScoringInstructions.htm
- Score interpretation: https://www.ipip.ori.org/InterpretingIndividualIPIPScaleScores.htm
- Norm limitations: https://www.ipip.ori.org/newNorms.htm
- Official caution about original web implementation scoring confusion: https://ipip.ori.org/IPIPImplementationsAroundTheWeb.htm
- Arabic 50-item adaptation (different question/key set): https://ipip.ori.org/ArabicBigFiveFactorMarkers2.htm
- 120-item future test: https://www.ipip.ori.org/30FacetNEO-PI-RItems.htm

## Implementation notes
- `forms.json` groups item assignments by factor to simplify scoring. The UI for the 50-item form should sort by ID to restore original interleaved sample question order.
- Percentile data are NOT bundled, as the IPIP site warns that convenience norms can be misleading.
- 0–100 normalized score is `(raw - theoretical_min)/(theoretical_max - theoretical_min)*100` and NOT a percentile.
- Item bank and mapped keys were manually entered from official pages; an implementation must cross-check them against original source before deployment.
