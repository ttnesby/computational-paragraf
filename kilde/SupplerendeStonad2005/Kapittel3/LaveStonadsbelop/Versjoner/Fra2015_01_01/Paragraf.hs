-- | § 9 fra 2015-01-01 som paragraf: stønad gis ikke når den er under to
-- prosent av full stønad etter § 5 bokstav a.
module SupplerendeStonad2005.Kapittel3.LaveStonadsbelop.Versjoner.Fra2015_01_01.Paragraf
  ( Fakta (..),
    Stonadstaker (..),
    BokstavA (..),
    LavtBelop (..),
    underGrensen,
    lavtBelop,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (desimalSomTekst, kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.LaveStonadsbelop.Resultat (LavtBelop (..))
import SupplerendeStonad2005.Satser (Garantipensjonsnivaa, MinsteUforetrygd, Satsbelop, garantipensjonHoy, satsbelopVerdi, uforetrygdHoy)
import SupplerendeStonad2005.Typer (Kroner (..))

-- | Hvem stønaden er til.
data Stonadstaker = HarFylt67 | UforFlyktning
  deriving stock (Eq, Show)

-- | Hvilken «§ 5 bokstav a» grensen regnes av for en ufør flyktning: § 5
-- fikk to ledd i 2021, og henvisningen ble stående. Et tolkningsvalg, ikke
-- en opplysning om saken; det har ingen standardverdi (RB-SU-004).
data BokstavA = ForsteLeddsBokstavA | AndreLeddsBokstavA
  deriving stock (Eq, Show)

data Fakta = Fakta
  { stonadstakeren :: Faktum Stonadstaker,
    -- | Årsbeløpet etter § 7
    stonaden :: Faktum Kroner,
    garantipensjonsnivaaet :: Faktum Garantipensjonsnivaa,
    minsteUforetrygden :: Faktum MinsteUforetrygd,
    bokstavAForUforFlyktning :: Faktum BokstavA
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
    lesesSom b = tolket Presiserende "RB-SU-004" (vilkaar ("«§ 5 bokstav a» leses som " ++ bokstavASomTekst b) bokstavAOpplysning (== b))
    underToProsentAv full =
      sitert . sammenligningI ledd "eit mindre beløp enn to prosent av full supplerande stønad" $
        ((andel <$> stonadOpplysning <*> full) `erMindreEnn` konstant (\r -> desimalSomTekst 4 (r * 100) ++ " %") (2 / 100))
    andel (Kroner s) sats = s / let Kroner f = satsbelopVerdi sats in f

-- [Normgrunnlag]: § 9 første ledd
lavtBelop :: Fakta -> Samlet LavtBelop
lavtBelop = vurder underGrensen

stonadstakerOpplysning :: Opplysning Fakta Stonadstaker
stonadstakerOpplysning = opplysning "Stønadstakeren" (\case HarFylt67 -> "har fylt 67 år."; UforFlyktning -> "er ufør flyktning.") stonadstakeren

stonadOpplysning :: Opplysning Fakta Kroner
stonadOpplysning = opplysning "Stønaden" (\k -> kronerSomTekst k ++ " kroner i året.") stonaden

bokstavAOpplysning :: Opplysning Fakta BokstavA
bokstavAOpplysning = opplysning "Tolkningen av «§ 5 bokstav a»" ((++ ".") . bokstavASomTekst) bokstavAForUforFlyktning & medArt (Tolkningsvalg "RB-SU-004")

bokstavASomTekst :: BokstavA -> String
bokstavASomTekst = \case
  ForsteLeddsBokstavA -> "§ 5 første ledd bokstav a"
  AndreLeddsBokstavA -> "§ 5 andre ledd bokstav a"

forsteLeddsA :: Opplysning Fakta Satsbelop
forsteLeddsA = anvendtOpplysning fullStonadForsteLeddA ((++ ".") . kroner) (fmap garantipensjonHoy . garantipensjonsnivaaet)

andreLeddsA :: Opplysning Fakta Satsbelop
andreLeddsA = anvendtOpplysning fullStonadAndreLeddA ((++ ".") . kroner) (fmap uforetrygdHoy . minsteUforetrygden)

kroner :: Satsbelop -> String
kroner s = kronerSomTekst (satsbelopVerdi s) ++ " kroner"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender fullStonadForsteLeddA,
    Anvender fullStonadAndreLeddA
  ]

-- | Full stønad etter § 5 første ledd bokstav a er garantipensjonsnivået med
-- høy sats.
fullStonadForsteLeddA :: Anvendelse
fullStonadForsteLeddA = Anvendelse ledd (tilLovensParagraf 5) EtterHenvisningen "full stønad etter første ledd bokstav a" "Full stønad etter § 5 første ledd bokstav a"

-- | Full stønad etter § 5 andre ledd bokstav a er minste årlige uføretrygd
-- med høy sats.
fullStonadAndreLeddA :: Anvendelse
fullStonadAndreLeddA = Anvendelse ledd (tilLovensParagraf 5) EtterHenvisningen "full stønad etter andre ledd bokstav a" "Full stønad etter § 5 andre ledd bokstav a"
