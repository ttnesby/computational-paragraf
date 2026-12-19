-- | § 9 fra 2006-01-01 som paragraf: stønad gis ikke når den er under to
-- prosent av full stønad etter § 5 første ledd bokstav a uten tillegg for
-- forsørgde barn.
module SupplerendeStonad2005.Kapittel3.LaveStonadsbelop.Versjoner.Fra2006_01_01.Paragraf
  ( Fakta (..),
    LavtBelop (..),
    underGrensen,
    lavtBelop,
    forbindelsene,
    bokstavA,
  )
where

import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (desimalSomTekst, kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadVerdi)
import SupplerendeStonad2005.Kapittel3.LaveStonadsbelop.Resultat (LavtBelop (..))
import SupplerendeStonad2005.Typer (Kroner (..))

data Fakta = Fakta
  { -- | Årsbeløpet etter § 7
    stonaden :: Faktum Kroner,
    -- | Full stønad etter § 5 første ledd bokstav a uten tillegg for
    -- forsørgde barn, slik § 5 fastsatte den på datoen: et antall ganger
    -- grunnbeløpet fram til 1. mai 2011, minste pensjonsnivå med høy sats
    -- etter det
    fullStonadBokstavA :: Faktum FullSupplerendeStonad
  }
  deriving stock (Eq, Show)

ledd :: Henvisning
ledd = leddet (normledd 9 Forste)

underGrensen :: Vilkaarsvurdering Fakta LavtBelop
underGrensen =
  oppfyltNaar
    "lavt stønadsbeløp"
    ledd
    (Uttommende (EtterOrdlyden ledd))
    GisIkkeForLavtBelop
    IkkeUnderGrensen
    [ underToProsent
    ]
  where
    underToProsent =
      sitert . sammenligningI ledd "eit mindre beløp enn to prosent av full supplerande stønad" $
        ((andel <$> stonadOpplysning <*> bokstavA) `erMindreEnn` konstant (\r -> desimalSomTekst 4 (r * 100) ++ " %") (2 / 100))
    andel (Kroner s) full = s / let Kroner f = fullStonadVerdi full in f

-- [Normgrunnlag]: § 9 første ledd
lavtBelop :: Fakta -> Samlet LavtBelop
lavtBelop = vurder underGrensen

stonadOpplysning :: Opplysning Fakta Kroner
stonadOpplysning = opplysning "Stønaden" (\k -> kronerSomTekst k ++ " kroner i året.") stonaden

bokstavA :: Opplysning Fakta FullSupplerendeStonad
bokstavA = anvendtOpplysning fullStonadBokstavAAnvendt (\f -> kronerSomTekst (fullStonadVerdi f) ++ " kroner.") fullStonadBokstavA

forbindelsene :: [Forbindelse]
forbindelsene = [Anvender fullStonadBokstavAAnvendt]

-- | Full stønad etter § 5 første ledd bokstav a uten tillegg for forsørgde
-- barn: satsen for einslege, uten andre ledd.
fullStonadBokstavAAnvendt :: Anvendelse
fullStonadBokstavAAnvendt = Anvendelse ledd (tilLovensParagraf 5) EtterHenvisningen "full stønad etter første ledd bokstav a" "Full stønad etter § 5 første ledd bokstav a uten tillegg for forsørgde barn"
