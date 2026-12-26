-- | § 9 fra 2015-01-01 som paragraf, revisjon 3: stønad gis ikke når den er
-- under to prosent av full stønad etter § 5 bokstav a, med full stønad tatt
-- imot slik § 5 fastsetter den på datoen.
--
-- [Modellbeslutning]: revisjon 2 tok garantipensjonsnivået og minste årlige
--   uføretrygd imot, som kom inn i § 5 først fra 2021. Fra 2015 til 2020 var
--   full stønad etter § 5 bokstav a minste pensjonsnivå med høy sats, så
--   paragrafen kunne ikke anvendes da. Revisjon 3 tar full stønad etter § 5
--   imot, slik versjonen fra 2006 gjør; klienten anvender versjonen av § 5
--   som gjelder. Fra 2021 er svaret det samme som etter revisjon 2, som står
--   uendret. Tolkningsvalget for en ufør flyktning er det samme (RB-SU-004).
module SupplerendeStonad2005.Kapittel3.LaveStonadsbelop.Versjoner.Fra2015_01_01.Revisjon3.Paragraf
  ( Fakta (..),
    Tolkningene (..),
    ingenTolkning,
    Stonadstaker (..),
    BokstavA (..),
    LavtBelop (..),
    underGrensen,
    lavtBelop,
    forbindelsene,
    stonadstakerOpplysning,
    forsteLeddsA,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (desimalSomTekst, kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadVerdi)
import SupplerendeStonad2005.Kapittel3.LaveStonadsbelop.Resultat (LavtBelop (..))
import SupplerendeStonad2005.Kapittel3.LaveStonadsbelop.Versjoner.Fra2015_01_01.Paragraf (BokstavA (..), Stonadstaker (..))
import SupplerendeStonad2005.Kapittel3.LaveStonadsbelop.Versjoner.Fra2015_01_01.Revisjon2.Paragraf (Tolkningene (..), ingenTolkning)
import SupplerendeStonad2005.Typer (Kroner (..))

data Fakta = Fakta
  { stonadstakeren :: Faktum Stonadstaker,
    -- | Årsbeløpet etter § 7
    stonaden :: Faktum Kroner,
    -- | full stønad etter § 5 bokstav a, før 2021 første og eneste ledd
    fullStonadForsteLeddA :: Faktum FullSupplerendeStonad,
    -- | full stønad etter § 5 andre ledd bokstav a, fra 2021
    fullStonadAndreLeddA :: Faktum FullSupplerendeStonad
  }
  deriving stock (Eq, Show)

ledd :: Henvisning
ledd = leddet (normledd 9 Forste)

underGrensen :: Tolkningene -> Vilkaarsvurdering Fakta LavtBelop
underGrensen valgene =
  oppfyltNaar
    "lavt stønadsbeløp"
    ledd
    (Uttommende (EtterOrdlyden ledd))
    GisIkkeForLavtBelop
    IkkeUnderGrensen
    [ over67 .&&. underToProsentAv forsteLeddsA
        & regelbeslutning "RB-SU-004",
      uforFlyktning .&&. underToProsentAv forsteLeddsA .&&. underToProsentAv andreLeddsA
        & regelbeslutning "RB-SU-004",
      uforFlyktning .&&. lesesSom ForsteLeddsBokstavA .&&. underToProsentAv forsteLeddsA
        & regelbeslutning "RB-SU-004",
      uforFlyktning .&&. lesesSom AndreLeddsBokstavA .&&. underToProsentAv andreLeddsA
        & regelbeslutning "RB-SU-004"
    ]
    & regelbeslutning "RB-SU-004"
  where
    over67 = omskrevet (vilkaar "stønadstakeren har fylt 67 år" stonadstakerOpplysning (== HarFylt67))
    uforFlyktning = omskrevet (vilkaar "stønadstakeren er ufør flyktning" stonadstakerOpplysning (== UforFlyktning))
    lesesSom b = tolket Presiserende "RB-SU-004" (vilkaar ("«§ 5 bokstav a» leses som " ++ bokstavASomTekst b) (bokstavAOpplysning valgene) (== b))
    underToProsentAv full =
      sitert . sammenligningI ledd "eit mindre beløp enn to prosent av full supplerande stønad" $
        ((andel <$> stonadOpplysning <*> full) `erMindreEnn` konstant (\r -> desimalSomTekst 4 (r * 100) ++ " %") (2 / 100))
    andel (Kroner s) full = s / let Kroner f = fullStonadVerdi full in f

-- [Normgrunnlag]: § 9 første ledd
lavtBelop :: Tolkningene -> Fakta -> Samlet LavtBelop
lavtBelop = vurder . underGrensen

stonadstakerOpplysning :: Opplysning Fakta Stonadstaker
stonadstakerOpplysning = opplysning "Stønadstakeren" (\case HarFylt67 -> "har fylt 67 år."; UforFlyktning -> "er ufør flyktning.") stonadstakeren

stonadOpplysning :: Opplysning Fakta Kroner
stonadOpplysning = opplysning "Stønaden" (\k -> kronerSomTekst k ++ " kroner i året.") stonaden

-- | Tolkningen leses fra paragrafens parameter, ikke fra saken.
bokstavAOpplysning :: Tolkningene -> Opplysning Fakta BokstavA
bokstavAOpplysning valgene = opplysning "Tolkningen av «§ 5 bokstav a»" ((++ ".") . bokstavASomTekst) (const (bokstavA valgene)) & medArt (Tolkningsvalg "RB-SU-004")

bokstavASomTekst :: BokstavA -> String
bokstavASomTekst = \case
  ForsteLeddsBokstavA -> "§ 5 første ledd bokstav a"
  AndreLeddsBokstavA -> "§ 5 andre ledd bokstav a"

forsteLeddsA :: Opplysning Fakta FullSupplerendeStonad
forsteLeddsA = anvendtOpplysning fullStonadForsteLeddA' ((++ ".") . kroner) fullStonadForsteLeddA

andreLeddsA :: Opplysning Fakta FullSupplerendeStonad
andreLeddsA = anvendtOpplysning fullStonadAndreLeddA' ((++ ".") . kroner) fullStonadAndreLeddA

kroner :: FullSupplerendeStonad -> String
kroner f = kronerSomTekst (fullStonadVerdi f) ++ " kroner"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender fullStonadForsteLeddA',
    Anvender fullStonadAndreLeddA'
  ]

-- | Full stønad etter § 5 første ledd bokstav a: satsen for einslege, slik
-- § 5 fastsetter den på datoen.
fullStonadForsteLeddA' :: Anvendelse
fullStonadForsteLeddA' = Anvendelse ledd (tilLovensParagraf 5) EtterHenvisningen "full stønad etter første ledd bokstav a" "Full stønad etter § 5 første ledd bokstav a"

-- | Full stønad etter § 5 andre ledd bokstav a: satsen for einslege uføre
-- flyktninger, fra 2021.
fullStonadAndreLeddA' :: Anvendelse
fullStonadAndreLeddA' = Anvendelse ledd (tilLovensParagraf 5) EtterHenvisningen "full stønad etter andre ledd bokstav a" "Full stønad etter § 5 andre ledd bokstav a"
