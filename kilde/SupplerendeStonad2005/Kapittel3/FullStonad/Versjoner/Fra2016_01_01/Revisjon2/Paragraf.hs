-- | § 5 fra 2016-01-01 som paragraf, revisjon 2: full supplerende stønad, og
-- bokstav b uten bufellesskapet for stønadsperioder som tok til før 2016.
--
-- [Modellbeslutning]: revisjon 1 (@Fra2016_01_01.Paragraf@) brukte
--   virkningsdatoen for bufellesskapet og står uendret, så et resultat regnet
--   med den kan gjenskapes. Revisjon 2 har stønadsperioden som faktum og
--   bruker faktatypene fra revisjon 1.
module SupplerendeStonad2005.Kapittel3.FullStonad.Versjoner.Fra2016_01_01.Revisjon2.Paragraf
  ( Fakta (..),
    Samliv (..),
    Ektemake (..),
    Bufellesskap (..),
    lov2015Nr103DelXNr3,
    satsen,
    fullStonad,
    forbindelsene,
    samlivOpplysning,
    minstePensjonsnivaaOpplysning,
  )
where

import Data.Function ((&))
import Data.Time.Calendar (fromGregorian)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), bokstaven, leddet, normledd, tilLovensBegrep)
import Rettskilde.Endringslov (LovId (..), Overgangsbestemmelse, del, iEndringsloven, nr)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadAvSats)
import SupplerendeStonad2005.Kapittel3.FullStonad.Versjoner.Fra2016_01_01.Paragraf (Bufellesskap (..), Ektemake (..), Samliv (..))
import SupplerendeStonad2005.Maaned (Maaned, maanedAv, maanedSomTekst)
import SupplerendeStonad2005.Satser (MinstePensjonsnivaa, Satsbelop, minstePensjonsnivaaHoy, minstePensjonsnivaaOrdinaer, satsbelopVerdi)

data Fakta = Fakta
  { samlivet :: Faktum Samliv,
    bufellesskapet :: Faktum Bufellesskap,
    -- | stønadsperiodens første måned: ankeret overgangen velger bokstav b
    -- etter (RB-SU-014)
    stonadsperiodenTokTil :: Faktum Maaned,
    minstePensjonsnivaaet :: Faktum MinstePensjonsnivaa
  }
  deriving stock (Eq, Show)

-- | «… endringene i lov 29. april 2005 nr. 21 om supplerande stønad for
-- personar med kort butid i Noreg trer i kraft 1. januar 2016.» Lest med
-- Prop. 11 L (2015–2016) punkt 5.2.4 (RB-SU-014).
lov2015Nr103DelXNr3 :: Overgangsbestemmelse
lov2015Nr103DelXNr3 = iEndringsloven (LovId (fromGregorian 2015 12 18) 103) & del "X" & nr 3

bokstav :: Char -> Henvisning
bokstav b = bokstaven b (normledd 5 Forste)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 5

-- | Bokstav a og b. Bokstav b er et unntak fra a: holder begge, som for en
-- einsleg i bufellesskap, gjelder b. For en stønadsperiode som tok til før
-- 2016, gjelder bokstav b slik den lød fra 2015, uten bufellesskapet: den
-- som ikke har en ektemake som har fylt 67 år, får høy sats etter bokstav a.
satsen :: Storrelse Fakta Satsbelop
satsen =
  storrelse "satsen" $
    regelBeregnet (bokstav 'a') (einsleg .||. ektemakeUnder67) "minste pensjonsnivå med høg sats" (minstePensjonsnivaaHoy <$> minstePensjonsnivaaOpplysning)
      & medUnntak
        [ regelBeregnet (bokstav 'b') (beggeHarFylt67 .||. bufellesskap) "minste pensjonsnivå med ordinær sats" (minstePensjonsnivaaOrdinaer <$> minstePensjonsnivaaOpplysning)
            & medUnntak
              [ regelBeregnet (bokstav 'a') (ikke beggeHarFylt67 .&&. bufellesskapFra2016 .&&. tokTilFoer2016) "minste pensjonsnivå med høg sats" (minstePensjonsnivaaHoy <$> minstePensjonsnivaaOpplysning)
                  & etterOvergangsbestemmelse lov2015Nr103DelXNr3
                  & medOrdlydFra (fromGregorian 2015 1 1)
                  & regelbeslutning "RB-SU-014"
              ]
        ]
  where
    einsleg = er (bokstav 'a') "einslege stønadstakarar" samlivOpplysning Einsleg
    ektemakeUnder67 = er (bokstav 'a') "ektemake som ikkje har fylt 67 år" samlivOpplysning (MedEktemake EktemakeUnder67)
    beggeHarFylt67 = er (bokstav 'b') "begge har fylt 67 år" samlivOpplysning (MedEktemake EktemakeHarFylt67)
    bufellesskap = er (bokstav 'b') "deler bustad med sine vaksne barn eller andre vaksne, utan at forholdet mellom dei vert definert som ekteskapsliknande (bufellesskap)" bufellesskapOpplysning DelerBustadMedVaksne
    -- Bufellesskapet står i bokstav b slik den lyder fra 2016, også i regelen
    -- som siterer bokstav b slik den lød før.
    bufellesskapFra2016 = bufellesskap & medOrdlydFra (fromGregorian 2016 1 1)

tokTilFoer2016 :: Vilkaar Fakta
tokTilFoer2016 =
  sammenligningI (bokstav 'b') "stønadsperioden tok til før 2016" (stonadsperiodenOpplysning `erMindreEnn` konstant maanedSomTekst (maanedAv (fromGregorian 2016 1 1)))
    & tolket Presiserende "RB-SU-014"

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

stonadsperiodenOpplysning :: Opplysning Fakta Maaned
stonadsperiodenOpplysning = opplysning "Stønadsperioden tok til" (\m -> maanedSomTekst m ++ ".") stonadsperiodenTokTil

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
