-- | § 10 fra 2026-05-07 som paragraf: omregning når stønaden endres med minst
-- 10 prosent, og bortfall i stønadsperioden.
--
-- [Avgrensning]: andre og tredje ledd, reguleringen med satsene og
--   fradragene, er ingen regel her: satsene og inntektene på datoen er
--   inndata til § 5 og § 6, og en regulert stønad er § 5 til § 7 regnet på
--   nytt av klienten.
module SupplerendeStonad2005.Kapittel3.Endringer.Versjoner.Fra2026_05_07.Paragraf
  ( Fakta (..),
    Omregning (..),
    Bortfall (..),
    omregning,
    bortfall,
    omregningen,
    bortfallet,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (desimalSomTekst, kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.Endringer.Resultat (Bortfall (..), Omregning (..))
import SupplerendeStonad2005.Kapittel3.Formue.Resultat (Formuevurdering (..))
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadVerdi)
import SupplerendeStonad2005.Kapittel3.Inntekt (Inntektsgrunnlag, inntektsgrunnlagVerdi)
import SupplerendeStonad2005.Satser (Satsbelop, satsbelopVerdi)
import SupplerendeStonad2005.Typer (Kroner (..))

data Fakta = Fakta
  { -- | Den fastsatte stønaden, årsbeløpet
    fastsattStonad :: Faktum Satsbelop,
    -- | Stønaden etter endringen i inntektene eller de andre forholdene
    nyStonad :: Faktum Kroner,
    fullStonaden :: Faktum FullSupplerendeStonad,
    inntektsgrunnlaget :: Faktum Inntektsgrunnlag,
    formuevurderingen :: Faktum Formuevurdering
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 10

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 10

omregning :: Vilkaarsvurdering Fakta Omregning
omregning =
  oppfyltNaar
    "omregning"
    (ledd Forste)
    (Uttommende (EtterOrdlyden (ledd Forste)))
    SkalSettesOppEllerNed
    SkalIkkeEndres
    [ minst10Prosent
    ]
  where
    minst10Prosent =
      sammenligningI (ledd Forste) "ei endring av stønaden med minst 10 prosent" (endringen `erMinst` konstant (\r -> desimalSomTekst 4 (r * 100) ++ " %") (10 / 100))
        & sitert
    endringen = (\fastsatt (Kroner ny) -> let Kroner f = satsbelopVerdi fastsatt in abs (ny - f) / f) <$> fastsattOpplysning <*> nyOpplysning

bortfall :: Vilkaarsvurdering Fakta Bortfall
bortfall =
  oppfyltNaar
    "bortfall"
    (ledd Fjerde)
    (Uttommende (EtterOrdlyden (ledd Fjerde)))
    RettenFallerBort
    IngenBortfallEtterParagraf10
    [ staarI (punktum 1 Fjerde) inntektenNaarFullStonad,
      staarI (punktum 2 Fjerde) formuenOverGrensen
    ]
  where
    inntektenNaarFullStonad =
      sammenligningI
        (punktum 1 Fjerde)
        "tilsvarar eller er høgare enn full supplerande stønad etter § 5"
        (((-) <$> inntektKroner <*> fullKroner) `erMinst` konstant (\k -> kronerSomTekst k ++ " kroner") (Kroner 0))
        & sitert
    formuenOverGrensen = er (punktum 2 Fjerde) "får formue over grensa nemnd i § 8 første ledd" formueOpplysning AvslagForFormue

-- [Normgrunnlag]: § 10 første ledd
omregningen :: Fakta -> Samlet Omregning
omregningen = vurder omregning

-- [Normgrunnlag]: § 10 fjerde ledd
bortfallet :: Fakta -> Samlet Bortfall
bortfallet = vurder bortfall

fastsattOpplysning :: Opplysning Fakta Satsbelop
fastsattOpplysning = opplysning "Fastsatt stønad" (\s -> kronerSomTekst (satsbelopVerdi s) ++ " kroner.") fastsattStonad

nyOpplysning :: Opplysning Fakta Kroner
nyOpplysning = opplysning "Stønaden etter endringen" (\k -> kronerSomTekst k ++ " kroner.") nyStonad

fullKroner :: Opplysning Fakta Kroner
fullKroner = fullStonadVerdi <$> anvendtOpplysning fullStonadEtterParagraf5 (\f -> kronerSomTekst (fullStonadVerdi f) ++ " kroner.") fullStonaden

inntektKroner :: Opplysning Fakta Kroner
inntektKroner = inntektsgrunnlagVerdi <$> anvendtOpplysning inntektsgrunnlagetEtterParagraf6 (\i -> kronerSomTekst (inntektsgrunnlagVerdi i) ++ " kroner.") inntektsgrunnlaget

formueOpplysning :: Opplysning Fakta Formuevurdering
formueOpplysning =
  anvendtOpplysning formuenEtterParagraf8 (\case AvslagForFormue -> "over grensen."; FormuenErInnenforGrensen -> "innenfor grensen.") formuevurderingen

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender fullStonadEtterParagraf5,
    Anvender inntektsgrunnlagetEtterParagraf6,
    Anvender formuenEtterParagraf8,
    IkkeModellert (ledd Tredje) (tilLovensParagraf 6) "Reguleringen av fradragene etter § 6 er ingen regel her; inntektene på datoen er inndata til § 6.",
    IkkeModellert (ledd Andre) (tilLovensBegrep 2 "garantipensjonsnivå") "Reguleringen med garantipensjonsnivå er ingen regel her; satsene og inntektene på datoen er inndata til § 5 og § 6.",
    IkkeModellert (ledd Andre) (tilLovensBegrep 2 "grunnbeløpet") "Reguleringen med grunnbeløpet er ingen regel her; satsene og inntektene på datoen er inndata til § 5 og § 6.",
    BegrepetTasImot (punktum 2 Fjerde) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der; formuen til stønadstakeren og ektemaken tas imot samlet i vurderingen etter § 8."
  ]

fullStonadEtterParagraf5 :: Anvendelse
fullStonadEtterParagraf5 = Anvendelse (punktum 1 Fjerde) (tilLovensParagraf 5) EtterHenvisningen "full supplerende stønad" "Full supplerende stønad"

inntektsgrunnlagetEtterParagraf6 :: Anvendelse
inntektsgrunnlagetEtterParagraf6 = Anvendelse (punktum 1 Fjerde) (tilLovensParagraf 6) EtterHenvisningen "inntektsgrunnlag" "Inntektsgrunnlaget"

formuenEtterParagraf8 :: Anvendelse
formuenEtterParagraf8 = Anvendelse (punktum 2 Fjerde) (tilLovensParagraf 8) EtterHenvisningen "avslag for formue" "Formuen etter § 8"
