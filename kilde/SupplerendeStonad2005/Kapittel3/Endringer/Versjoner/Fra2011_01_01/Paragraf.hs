-- | § 10 fra 2011-01-01 som paragraf: omregning når stønaden endres med minst
-- 10 prosent.
--
-- [Avgrensning]: andre ledd, reguleringen med minste pensjonsnivå og fradragene,
--   er ingen regel her: satsene og inntektene på datoen er inndata til § 5 og
--   § 6, og en regulert stønad er § 5 til § 7 regnet på nytt av klienten.
module SupplerendeStonad2005.Kapittel3.Endringer.Versjoner.Fra2011_01_01.Paragraf
  ( Fakta (..),
    Omregning (..),
    omregning,
    omregningen,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (desimalSomTekst, kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.Endringer.Resultat (Omregning (..))
import SupplerendeStonad2005.Satser (Satsbelop, satsbelopVerdi)
import SupplerendeStonad2005.Typer (Kroner (..))

data Fakta = Fakta
  { -- | Den fastsatte stønaden, årsbeløpet
    fastsattStonad :: Faktum Satsbelop,
    -- | Stønaden etter endringen i inntektene eller de andre forholdene
    nyStonad :: Faktum Kroner
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 10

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

-- [Normgrunnlag]: § 10 første ledd
omregningen :: Fakta -> Samlet Omregning
omregningen = vurder omregning

fastsattOpplysning :: Opplysning Fakta Satsbelop
fastsattOpplysning = opplysning "Fastsatt stønad" (\s -> kronerSomTekst (satsbelopVerdi s) ++ " kroner.") fastsattStonad

nyOpplysning :: Opplysning Fakta Kroner
nyOpplysning = opplysning "Stønaden etter endringen" (\k -> kronerSomTekst k ++ " kroner.") nyStonad

forbindelsene :: [Forbindelse]
forbindelsene =
  [ IkkeModellert (ledd Andre) (tilLovensParagraf 6) "Reguleringen av fradragene etter § 6 er ingen regel her; inntektene på datoen er inndata til § 6.",
    IkkeModellert (ledd Andre) (tilLovensBegrep 2 "minste pensjonsnivå") "Reguleringen med minste pensjonsnivå er ingen regel her; satsene og inntektene på datoen er inndata til § 5 og § 6.",
    IkkeModellert (ledd Andre) (tilLovensBegrep 2 "grunnbeløpet") "Reguleringen med grunnbeløpet er ingen regel her; satsene og inntektene på datoen er inndata til § 5 og § 6."
  ]
