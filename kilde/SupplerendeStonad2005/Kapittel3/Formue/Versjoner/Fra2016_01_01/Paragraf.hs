-- | § 8 fra 2016-01-01 som paragraf: avslag når formuen er over 0,5 ganger
-- grunnbeløpet.
module SupplerendeStonad2005.Kapittel3.Formue.Versjoner.Fra2016_01_01.Paragraf
  ( Fakta (..),
    Ektemake (..),
    Formueart (..),
    Formuepost,
    formuepost,
    Formuevurdering (..),
    avslag,
    formuevurderingen,
    forbindelsene,
    gOpplysning,
    ektemakeOpplysning,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (desimalSomTekst, kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.Formue.Resultat (Formuevurdering (..))
import SupplerendeStonad2005.Satser (Grunnbelop, grunnbelopVerdi)
import SupplerendeStonad2005.Typer (Kroner (..))

-- | Om søkeren har ektemake, avklart av klienten.
data Ektemake = IngenEktemake | HarEktemake
  deriving stock (Eq, Show)

-- | Arten av en formuespost. Vanlig bolig og vanlige ting til daglig bruk
-- regnes ikke som formue (første ledd andre punktum); alt annet gjør det.
--
-- [Normgrunnlag]: § 8 første ledd andre punktum
data Formueart = VanligBolig | VanligeTingTilDagligBruk | AnnenFormue
  deriving stock (Eq, Show, Enum, Bounded)

-- | Én formuespost: arten og verdien.
data Formuepost = Formuepost Formueart Kroner
  deriving stock (Eq, Show)

-- | Posten, eller 'Nothing' når verdien er negativ: formuen regnes brutto,
-- og gjeld er ikke en negativ post (RB-SU-003).
formuepost :: Formueart -> Kroner -> Maybe Formuepost
formuepost art k
  | k >= Kroner 0 = Just (Formuepost art k)
  | otherwise = Nothing

data Fakta = Fakta
  { ektemaken :: Faktum Ektemake,
    soekerensFormue :: Faktum [Formuepost],
    ektemakensFormue :: Faktum [Formuepost],
    grunnbelopet :: Faktum Grunnbelop
  }
  deriving stock (Eq, Show)

punktum :: Int -> Henvisning
punktum n = punktumet n (normledd 8 Forste)

avslag :: Vilkaarsvurdering Fakta Formuevurdering
avslag =
  oppfyltNaar
    "avslag for formue"
    (punktum 1)
    (Uttommende (EtterOrdlyden (punktum 1)))
    AvslagForFormue
    FormuenErInnenforGrensen
    [ utenEktemake .&&. overGrensen (formuenIG <$> soekerens <*> gOpplysning)
        & regelbeslutning "RB-SU-003",
      medEktemake .&&. overGrensen (samletIG <$> soekerens <*> ektemakens <*> gOpplysning)
        & regelbeslutning "RB-SU-003"
    ]
    & regelbeslutning "RB-SU-003"
  where
    utenEktemake = omskrevet (vilkaar "søkeren har ingen ektemake" ektemakeOpplysning (== IngenEktemake))
    medEktemake = omskrevet (vilkaar "søkeren har ektemake" ektemakeOpplysning (== HarEktemake))
    overGrensen i = sitert (sammenligningI (punktum 1) "formue over 0,5 ganger grunnbeløpet" (i `erStorreEnn` konstant visG (1 / 2)))
    formuenIG poster g = regnetMed poster / gVerdi g
    samletIG egne ektemakens' g = (regnetMed egne + regnetMed ektemakens') / gVerdi g
    gVerdi g = let Kroner k = grunnbelopVerdi g in k
    regnetMed poster = sum [k | Formuepost AnnenFormue (Kroner k) <- poster]
    visG r = desimalSomTekst 4 r ++ " G"

-- [Normgrunnlag]: § 8 første ledd
formuevurderingen :: Fakta -> Samlet Formuevurdering
formuevurderingen = vurder avslag

ektemakeOpplysning :: Opplysning Fakta Ektemake
ektemakeOpplysning = opplysning "Ektemaken" (\case IngenEktemake -> "ingen."; HarEktemake -> "har ektemake.") ektemaken & medArt (Kvalifisert (tilLovensParagraf 2))

soekerens :: Opplysning Fakta [Formuepost]
soekerens = opplysning "Søkerens formue" posterSomTekst soekerensFormue

ektemakens :: Opplysning Fakta [Formuepost]
ektemakens = opplysning "Ektemakens formue" posterSomTekst ektemakensFormue

gOpplysning :: Opplysning Fakta Grunnbelop
gOpplysning = anvendtOpplysning grunnbelopetEtterParagraf2 (\g -> kronerSomTekst (grunnbelopVerdi g) ++ " kroner.") grunnbelopet

posterSomTekst :: [Formuepost] -> String
posterSomTekst = \case
  [] -> "ingen."
  poster -> unwords [artSomTekst art ++ " " ++ kronerSomTekst k ++ " kroner." | Formuepost art k <- poster]
  where
    artSomTekst = \case
      VanligBolig -> "Vanlig bolig (regnes ikke med):"
      VanligeTingTilDagligBruk -> "Vanlige ting til daglig bruk (regnes ikke med):"
      AnnenFormue -> "Formue:"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender grunnbelopetEtterParagraf2,
    BegrepetTasImot (punktum 1) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som faktum."
  ]

-- | Formuegrensen er 0,5 gonger grunnbeløpet, størrelsen § 2 første ledd fastsetter.
grunnbelopetEtterParagraf2 :: Anvendelse
grunnbelopetEtterParagraf2 = Anvendelse (punktum 1) (tilLovensBegrep 2 "grunnbeløpet") (BrukerBegrepet "grunnbeløpet") "grunnbeløpet" "Grunnbeløpet"
