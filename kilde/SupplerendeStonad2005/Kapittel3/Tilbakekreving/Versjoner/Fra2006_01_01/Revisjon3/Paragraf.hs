-- | § 13 fra 2006-01-01 som paragraf, revisjon 3: om stønaden for én måned
-- kreves tilbake, hvor mye som er for mye utbetalt for måneden, og
-- avregningen av kravet i en termin.
--
-- [Modellbeslutning]: revisjon 2 (@Fra2006_01_01.Revisjon2.Paragraf@) står
--   uendret. Revisjon 3 regner én måned om gangen (RB-SU-020): det som ble
--   utbetalt for måneden, mot stønaden for måneden etter § 7, § 9, § 10 og
--   § 11 med de riktige faktaene. Andre ledd har egne fakta og tar imot
--   kravet, summen av månedene som kreves tilbake, i stedet for å regne det
--   ut på nytt.
--
-- [Avgrensning]: om mottakeren forsto eller burde forstått at utbetalingen
--   skyldtes en feil, er en vurdering som tas imot som avklart. Vedtaket som
--   tvangsgrunnlag (første ledd andre punktum) og innkrevingen (tredje ledd)
--   er ingen regel for beløpet.
module SupplerendeStonad2005.Kapittel3.Tilbakekreving.Versjoner.Fra2006_01_01.Revisjon3.Paragraf
  ( Fakta (..),
    Avregningsfakta (..),
    Feilutbetaling (..),
    Aktsomhet (..),
    Tilbakekreving (..),
    tilbakekreving,
    tilbakekravet,
    hoyesteAvregning,
    tilbakekrevingen,
    avregningsadgangen,
    avregningen,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Kompetanse
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, punktumet, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.Tilbakekreving.Resultat (Tilbakekreving (..))
import SupplerendeStonad2005.Kapittel3.Tilbakekreving.Versjoner.Fra2006_01_01.Paragraf (Aktsomhet (..), Feilutbetaling (..))
import SupplerendeStonad2005.Typer (Kroner (..), Prosent (..), appliserProsent)

-- | Én måned.
data Fakta = Fakta
  { feilutbetalingen :: Faktum Feilutbetaling,
    aktsomheten :: Faktum Aktsomhet,
    -- | Stønaden som ble utbetalt for måneden
    utbetalt :: Faktum Kroner,
    -- | Stønaden for måneden etter § 7, § 9, § 10 og § 11, regnet med de
    -- riktige faktaene
    riktigStonad :: Faktum Kroner
  }
  deriving stock (Eq, Show)

-- | Avregningen av kravet i én termin.
data Avregningsfakta = Avregningsfakta
  { -- | Beløpet som skal kreves tilbake etter første ledd: summen av
    -- månedene som kreves tilbake
    kravet :: Faktum Kroner,
    -- | Terminbeløpet det avregnes i
    terminbelopet :: Faktum Kroner,
    -- | Avregningen saksbehandleren velger i terminen, med grunnen; spørres
    -- bare om når det er et krav
    avregningsvalget :: Faktum (Valg Kroner)
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 13

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 13

tilbakekreving :: Storrelse Fakta Tilbakekreving
tilbakekreving =
  storrelse "tilbakekreving" $
    ellers (punktum 1 Forste) (EtterBeslutning "RB-SU-016") KrevesIkkeTilbake
      & medUnntak
        [ regel (punktum 1 Forste) (utenOppfylteVilkaar .&&. forstoEllerBurde) "skal krevjast attende" KrevesTilbake,
          regel (ledd Fjerde) iStridMedParagraf4 "skal for mykje utbetalt stønad avreknast månad for månad i ein ny stønadsperiode" AvregnesINyStonadsperiode
        ]
  where
    utenOppfylteVilkaar = er (punktum 1 Forste) "utbetalt utan at vilkåra for det var oppfylte" feilOpplysning UtbetaltUtenOppfylteVilkaar
    iStridMedParagraf4 = er (ledd Fjerde) "utbetalt i utlandet i strid med reglane i § 4, jf. § 5 fjerde leddet" feilOpplysning UtbetaltIUtlandetIStridMedParagraf4 & tolket Presiserende "RB-SU-020"
    forstoEllerBurde = sitert (vilkaarI (punktum 1 Forste) "forsto eller burde ha forstått at utbetalinga grunna seg på ein feil" aktsomhetOpplysning (/= KunneIkkeForstaaFeilen))

-- | Første ledd: det som er «utbetalt utan at vilkåra for det var oppfylte»
-- for måneden, er det som ble utbetalt ut over stønaden for måneden med
-- riktige fakta, og aldri mindre enn null (RB-SU-017, RB-SU-020).
tilbakekravet :: Storrelse Fakta Kroner
tilbakekravet =
  storrelse "tilbakekravet" $
    regelBeregnet (punktum 1 Forste) alltid "Supplerande stønad som er utbetalt utan at vilkåra for det var oppfylte" (forMye <$> utbetaltOpplysning <*> riktigOpplysning)
      & regelbeslutning "RB-SU-017"
      & tolket Presiserende "RB-SU-020"
  where
    forMye u r = max (Kroner 0) (u - r)

-- | Andre ledd andre punktum: avregningen i en termin kan ikke være mer enn
-- 10 prosent av terminbeløpet, og aldri mer enn kravet.
hoyesteAvregning :: Storrelse Avregningsfakta Kroner
hoyesteAvregning =
  storrelse "høyeste avregning" $
    regelBeregnet (punktum 2 Andre) alltid "ikkje utgjere meir enn 10 prosent av dei aktuelle terminbeløpa" ((\krav termin -> min krav (appliserProsent termin (Prosent (10 / 100)))) <$> kravOpplysning <*> terminOpplysning)

-- [Normgrunnlag]: § 13 første ledd
-- [Normgrunnlag]: § 13 fjerde ledd
tilbakekrevingen :: Fakta -> Samlet Tilbakekreving
tilbakekrevingen = fastsett tilbakekreving

-- | Andre ledd: «Beløp som skal krevjast tilbake etter første leddet, kan
-- avreknast»: adgangen finnes når det er et krav, og rammen er den høyeste
-- avregningen.
--
-- [Normgrunnlag]: § 13 andre ledd første punktum
avregningsadgangen :: Avregningsfakta -> Samlet (Adgang Kroner)
avregningsadgangen fakta = adgang ((> Kroner 0) <$> lesFakta (punktum 1 Andre) "beløpet som skal krevjast tilbake" kravOpplysning fakta) (Inntil <$> fastsett hoyesteAvregning fakta)

-- | Avregningen saksbehandleren velger, prøvd mot rammen.
avregningen :: Avregningsfakta -> Samlet (Utovelse Kroner)
avregningen fakta = utoev "avregning i terminen" (punktum 1 Andre) avregningsOpplysning (avregningsadgangen fakta) fakta

feilOpplysning :: Opplysning Fakta Feilutbetaling
feilOpplysning = opplysning "Feilutbetalingen" vis feilutbetalingen
  where
    vis = \case
      UtbetaltUtenOppfylteVilkaar -> "utbetalt uten at vilkårene var oppfylt."
      UtbetaltIUtlandetIStridMedParagraf4 -> "utbetalt i utlandet i strid med § 4, jf. § 5 fjerde ledd."
      IngenFeilutbetaling -> "ingen."

aktsomhetOpplysning :: Opplysning Fakta Aktsomhet
aktsomhetOpplysning = opplysning "Aktsomheten" vis aktsomheten & medArt (Vurdering (punktum 1 Forste) Saksbehandler)
  where
    vis = \case
      ForstoFeilen -> "mottakeren forsto at utbetalingen skyldtes en feil."
      BurdeHaForstaattFeilen -> "mottakeren burde forstått at utbetalingen skyldtes en feil."
      KunneIkkeForstaaFeilen -> "mottakeren kunne ikke forstå at utbetalingen skyldtes en feil."

utbetaltOpplysning :: Opplysning Fakta Kroner
utbetaltOpplysning = opplysning "Utbetalt stønad for måneden" (\k -> kronerSomTekst k ++ " kroner.") utbetalt

riktigOpplysning :: Opplysning Fakta Kroner
riktigOpplysning = opplysning "Stønaden for måneden med riktige fakta" (\k -> kronerSomTekst k ++ " kroner.") riktigStonad & medArt (Kvalifisert (tilLovensParagraf 11))

kravOpplysning :: Opplysning Avregningsfakta Kroner
kravOpplysning = opplysning "Kravet" (\k -> kronerSomTekst k ++ " kroner.") kravet

terminOpplysning :: Opplysning Avregningsfakta Kroner
terminOpplysning = opplysning "Terminbeløpet" (\k -> kronerSomTekst k ++ " kroner.") terminbelopet

avregningsOpplysning :: Opplysning Avregningsfakta (Valg Kroner)
avregningsOpplysning = opplysning "Avregningen" (\(Valg k grunn) -> kronerSomTekst k ++ " kroner: " ++ grunn) avregningsvalget & medArt (Vurdering (punktum 1 Andre) Saksbehandler)

forbindelsene :: [Forbindelse]
forbindelsene =
  [ BegrepetTasImot (punktum 1 Forste) (tilLovensParagraf 11) "Stønaden for måneden med riktige fakta tas imot; klienten regner den med § 7, § 9, § 10 og § 11 kjørt på de riktige faktaene (RB-SU-020).",
    BegrepetTasImot (ledd Fjerde) (tilLovensParagraf 4) "Om stønaden for måneden er utbetalt i utlandet i strid med § 4, avgjøres av om § 4 gir bortfall for måneden med de riktige faktaene, og tas imot som feilutbetalingen (RB-SU-020).",
    BegrepetTasImot (ledd Fjerde) (tilLovensParagraf 5) "Om ektemake eller barn har hatt opphold i utlandet som nevnt i § 5 fjerde ledd, avklares utenfor modellen og tas imot som feilutbetalingen (RB-SU-020)."
  ]
