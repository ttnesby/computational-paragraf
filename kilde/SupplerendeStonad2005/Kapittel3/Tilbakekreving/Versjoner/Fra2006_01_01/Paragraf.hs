-- | § 13 fra 2006-01-01 som paragraf: om feilutbetalt stønad kreves tilbake,
-- og hvor mye som kan avregnes i en termin.
--
-- [Avgrensning]: om mottakeren forsto eller burde forstått at utbetalingen
--   skyldtes en feil, er en vurdering som tas imot som avklart. Vedtaket som
--   tvangsgrunnlag (første ledd andre punktum) og innkrevingen (tredje ledd)
--   er ingen regel for beløpet.
module SupplerendeStonad2005.Kapittel3.Tilbakekreving.Versjoner.Fra2006_01_01.Paragraf
  ( Fakta (..),
    Feilutbetaling (..),
    Aktsomhet (..),
    Tilbakekreving (..),
    tilbakekreving,
    hoyesteAvregning,
    tilbakekrevingen,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, punktumet, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.Tilbakekreving.Resultat (Tilbakekreving (..))
import SupplerendeStonad2005.Typer (Kroner (..), Prosent (..), appliserProsent)

-- | Hvordan stønaden ble utbetalt uten at vilkårene var oppfylt, avklart.
data Feilutbetaling = UtbetaltUtenOppfylteVilkaar | UtbetaltIUtlandetIStridMedParagraf4 | IngenFeilutbetaling
  deriving stock (Eq, Show)

-- | Om mottakeren forsto eller burde forstått at utbetalingen skyldtes en
-- feil, avklart.
data Aktsomhet = ForstoFeilen | BurdeHaForstaattFeilen | KunneIkkeForstaaFeilen
  deriving stock (Eq, Show)

data Fakta = Fakta
  { feilutbetalingen :: Faktum Feilutbetaling,
    aktsomheten :: Faktum Aktsomhet,
    -- | Beløpet som skal kreves tilbake
    tilbakekravet :: Faktum Kroner,
    -- | Terminbeløpet det avregnes i
    terminbelopet :: Faktum Kroner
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
    iStridMedParagraf4 = er (ledd Fjerde) "utbetalt i utlandet i strid med reglane i § 4, jf. § 5 fjerde leddet" feilOpplysning UtbetaltIUtlandetIStridMedParagraf4
    forstoEllerBurde = sitert (vilkaarI (punktum 1 Forste) "forsto eller burde ha forstått at utbetalinga grunna seg på ein feil" aktsomhetOpplysning (/= KunneIkkeForstaaFeilen))

-- | Andre ledd andre punktum: avregningen i en termin kan ikke være mer enn
-- 10 prosent av terminbeløpet, og aldri mer enn kravet.
hoyesteAvregning :: Storrelse Fakta Kroner
hoyesteAvregning =
  storrelse "høyeste avregning" $
    regelBeregnet (punktum 2 Andre) alltid "ikkje utgjere meir enn 10 prosent av dei aktuelle terminbeløpa" ((\krav termin -> min krav (appliserProsent termin (Prosent (10 / 100)))) <$> kravOpplysning <*> terminOpplysning)

-- [Normgrunnlag]: § 13 første ledd
-- [Normgrunnlag]: § 13 fjerde ledd
tilbakekrevingen :: Fakta -> Samlet Tilbakekreving
tilbakekrevingen = fastsett tilbakekreving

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

kravOpplysning :: Opplysning Fakta Kroner
kravOpplysning = opplysning "Tilbakekravet" (\k -> kronerSomTekst k ++ " kroner.") tilbakekravet

terminOpplysning :: Opplysning Fakta Kroner
terminOpplysning = opplysning "Terminbeløpet" (\k -> kronerSomTekst k ++ " kroner.") terminbelopet

forbindelsene :: [Forbindelse]
forbindelsene =
  [ BegrepetTasImot (ledd Fjerde) (tilLovensParagraf 4) "Om stønaden er utbetalt i utlandet i strid med § 4, avklares utenfor modellen og tas imot som feilutbetalingen.",
    BegrepetTasImot (ledd Fjerde) (tilLovensParagraf 5) "Om ektemake eller barn har hatt opphold i utlandet som nevnt i § 5 fjerde ledd, avklares utenfor modellen og tas imot som feilutbetalingen."
  ]
