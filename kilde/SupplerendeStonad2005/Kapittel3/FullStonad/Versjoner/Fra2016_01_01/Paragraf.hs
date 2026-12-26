-- | § 5 fra 2016-01-01 som paragraf: full supplerende stønad med høy eller
-- ordinær sats av minste pensjonsnivå.
module SupplerendeStonad2005.Kapittel3.FullStonad.Versjoner.Fra2016_01_01.Paragraf
  ( Fakta (..),
    Samliv (..),
    Ektemake (..),
    Bufellesskap (..),
    satsen,
    fullStonad,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), bokstaven, leddet, normledd, tilLovensBegrep)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadAvSats)
import SupplerendeStonad2005.Satser (MinstePensjonsnivaa, Satsbelop, minstePensjonsnivaaHoy, minstePensjonsnivaaOrdinaer, satsbelopVerdi)

-- | Ektemaken slik bokstav a og b skiller dem.
data Ektemake = EktemakeUnder67 | EktemakeHarFylt67
  deriving stock (Eq, Show)

-- | Einsleg eller med ektemake etter § 2 tredje ledd, avklart av klienten.
data Samliv = Einsleg | MedEktemake Ektemake
  deriving stock (Eq, Show)

-- | Om stønadstakeren deler bolig med voksne barn eller andre voksne uten
-- at forholdet er ekteskapsliknende, avklart av klienten.
data Bufellesskap = DelerBustadMedVaksne | IngenBufellesskap
  deriving stock (Eq, Show)

data Fakta = Fakta
  { samlivet :: Faktum Samliv,
    bufellesskapet :: Faktum Bufellesskap,
    minstePensjonsnivaaet :: Faktum MinstePensjonsnivaa
  }
  deriving stock (Eq, Show)

bokstav :: Char -> Henvisning
bokstav b = bokstaven b (normledd 5 Forste)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 5

-- | Bokstav a og b. Bokstav b er et unntak fra a: holder begge, som for en
-- einsleg i bufellesskap, gjelder b.
satsen :: Storrelse Fakta Satsbelop
satsen =
  storrelse "satsen" $
    regelBeregnet (bokstav 'a') (einsleg .||. ektemakeUnder67) "minste pensjonsnivå med høg sats" (minstePensjonsnivaaHoy <$> minstePensjonsnivaaOpplysning)
      & medUnntak
        [ regelBeregnet (bokstav 'b') (beggeHarFylt67 .||. bufellesskap) "minste pensjonsnivå med ordinær sats" (minstePensjonsnivaaOrdinaer <$> minstePensjonsnivaaOpplysning)
        ]
  where
    einsleg = er (bokstav 'a') "einslege stønadstakarar" samlivOpplysning Einsleg
    ektemakeUnder67 = er (bokstav 'a') "ektemake som ikkje har fylt 67 år" samlivOpplysning (MedEktemake EktemakeUnder67)
    beggeHarFylt67 = er (bokstav 'b') "begge har fylt 67 år" samlivOpplysning (MedEktemake EktemakeHarFylt67)
    bufellesskap = er (bokstav 'b') "deler bustad med sine vaksne barn eller andre vaksne, utan at forholdet mellom dei vert definert som ekteskapsliknande (bufellesskap)" bufellesskapOpplysning DelerBustadMedVaksne

-- [Normgrunnlag]: § 5 første ledd
fullStonad :: Fakta -> Samlet FullSupplerendeStonad
fullStonad fakta = fullStonadAvSats <$> fastsett satsen fakta

samlivOpplysning :: Opplysning Fakta Samliv
samlivOpplysning = opplysning "Samlivet" vis samlivet
  where
    vis = \case
      Einsleg -> "einsleg."
      MedEktemake EktemakeUnder67 -> "med ektemake som ikke har fylt 67 år."
      MedEktemake EktemakeHarFylt67 -> "med ektemake som har fylt 67 år."

bufellesskapOpplysning :: Opplysning Fakta Bufellesskap
bufellesskapOpplysning = opplysning "Bufellesskapet" vis bufellesskapet
  where
    vis = \case
      DelerBustadMedVaksne -> "deler bolig med voksne barn eller andre voksne."
      IngenBufellesskap -> "ingen bufellesskap."

minstePensjonsnivaaOpplysning :: Opplysning Fakta MinstePensjonsnivaa
minstePensjonsnivaaOpplysning =
  anvendtOpplysning minstePensjonsnivaaetEtterParagraf2 (\m -> "høy sats " ++ kroner (minstePensjonsnivaaHoy m) ++ ", ordinær sats " ++ kroner (minstePensjonsnivaaOrdinaer m) ++ ".") minstePensjonsnivaaet
  where
    kroner s = kronerSomTekst (satsbelopVerdi s) ++ " kroner"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender minstePensjonsnivaaetEtterParagraf2,
    BegrepetTasImot (ledd Forste) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som samliv."
  ]

-- | Satsene i bokstav a og b er minste pensjonsnivå, størrelsen § 2 andre ledd fastsetter.
minstePensjonsnivaaetEtterParagraf2 :: Anvendelse
minstePensjonsnivaaetEtterParagraf2 = Anvendelse (bokstav 'a') (tilLovensBegrep 2 "minste pensjonsnivå") (BrukerBegrepet "minste pensjonsnivå") "minste pensjonsnivå" "Minste pensjonsnivå"
