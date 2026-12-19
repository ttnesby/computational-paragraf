-- | § 5 fra 2021-01-01 som paragraf: full supplerende stønad, med høy eller
-- ordinær sats av garantipensjonsnivået eller minste årlige uføretrygd.
module SupplerendeStonad2005.Kapittel3.FullStonad.Versjoner.Fra2021_01_01.Paragraf
  ( Fakta (..),
    Stonadstaker (..),
    Samliv (..),
    Ektemake (..),
    Bufellesskap (..),
    etterForsteLedd,
    etterAndreLedd,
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
import SupplerendeStonad2005.Satser (Garantipensjonsnivaa, MinsteUforetrygd, Satsbelop, garantipensjonHoy, garantipensjonOrdinaer, satsbelopVerdi, uforetrygdHoy, uforetrygdOrdinaer)

-- | Hvem stønaden er til: første ledd gjelder den som har fylt 67 år, andre
-- ledd den uføre flyktningen.
data Stonadstaker = HarFylt67 | UforFlyktning
  deriving stock (Eq, Show)

-- | Ektemaken slik bokstav a og b skiller dem. En ektemake under 67 år er
-- ikke ufør flyktning; den uføre flyktningen er sin egen konstruktør.
data Ektemake = EktemakeUnder67 | EktemakeHarFylt67 | EktemakeErUforFlyktning
  deriving stock (Eq, Show)

-- | Einsleg eller med ektemake etter § 2 fjerde ledd, avklart av klienten.
data Samliv = Einsleg | MedEktemake Ektemake
  deriving stock (Eq, Show)

-- | Om stønadstakeren deler bolig med voksne barn eller andre voksne uten
-- at forholdet er ekteskapsliknende, avklart av klienten.
data Bufellesskap = DelerBustadMedVaksne | IngenBufellesskap
  deriving stock (Eq, Show)

data Fakta = Fakta
  { stonadstakeren :: Faktum Stonadstaker,
    samlivet :: Faktum Samliv,
    bufellesskapet :: Faktum Bufellesskap,
    garantipensjonsnivaaet :: Faktum Garantipensjonsnivaa,
    minsteUforetrygden :: Faktum MinsteUforetrygd
  }
  deriving stock (Eq, Show)

bokstav :: Char -> Ledd -> Henvisning
bokstav b = bokstaven b . normledd 5

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 5

etterForsteLedd :: Storrelse Fakta Satsbelop
etterForsteLedd =
  storrelse "full stønad over 67 år" $
    regelBeregnet (bokstav 'a' Forste) (hoySats Forste) "garantipensjonsnivå med høg sats" (garantipensjonHoy <$> garantipensjonOpplysning)
      & medUnntak
        [ regelBeregnet (bokstav 'b' Forste) (ordinaerSats Forste) "garantipensjonsnivå med ordinær sats" (garantipensjonOrdinaer <$> garantipensjonOpplysning)
        ]

etterAndreLedd :: Storrelse Fakta Satsbelop
etterAndreLedd =
  storrelse "full stønad for ufør flyktning" $
    regelBeregnet (bokstav 'a' Andre) (hoySats Andre) "minste årlege yting for uføretrygd med høg sats" (uforetrygdHoy <$> uforetrygdOpplysning)
      & medUnntak
        [ regelBeregnet (bokstav 'b' Andre) (ordinaerSats Andre) "minste årlege yting for uføretrygd med ordinær sats" (uforetrygdOrdinaer <$> uforetrygdOpplysning)
        ]

-- | Bokstav a: einslege, og den med ektemake under 67 år som ikke er ufør
-- flyktning.
hoySats :: Ledd -> Vilkaar Fakta
hoySats l =
  begrep "høg sats" (bokstav 'a' l) $
    er (bokstav 'a' l) "einslege stønadstakarar" samlivOpplysning Einsleg
      .||. er (bokstav 'a' l) "ektemake som ikkje har fylt 67 år, og som ikkje er ufør flyktning" samlivOpplysning (MedEktemake EktemakeUnder67)

-- | Bokstav b: den med ektemake som har fylt 67 år eller er ufør flyktning,
-- og den som deler bolig med voksne uten at forholdet er ekteskapsliknende.
-- Bokstav b er et unntak fra a: holder begge, som for en einsleg i
-- bufellesskap, gjelder b.
ordinaerSats :: Ledd -> Vilkaar Fakta
ordinaerSats l =
  begrep "ordinær sats" (bokstav 'b' l) $
    er (bokstav 'b' l) "med ektemake som har fylt 67 år" samlivOpplysning (MedEktemake EktemakeHarFylt67)
      .||. er (bokstav 'b' l) "som er ufør flyktning" samlivOpplysning (MedEktemake EktemakeErUforFlyktning)
      .||. er (bokstav 'b' l) "deler bustad med sine vaksne barn eller andre vaksne, utan at forholdet mellom dei vert definert som ekteskapsliknande (bufellesskap)" bufellesskapOpplysning DelerBustadMedVaksne

-- [Normgrunnlag]: § 5 første ledd
-- [Normgrunnlag]: § 5 andre ledd
fullStonad :: Fakta -> Samlet FullSupplerendeStonad
fullStonad fakta =
  lesFakta (ledd Forste) "Stønadstakeren" stonadstakerOpplysning fakta `gitt` \case
    HarFylt67 -> fullStonadAvSats <$> fastsett etterForsteLedd fakta
    UforFlyktning -> fullStonadAvSats <$> fastsett etterAndreLedd fakta

stonadstakerOpplysning :: Opplysning Fakta Stonadstaker
stonadstakerOpplysning = opplysning "Stønadstakeren" vis stonadstakeren
  where
    vis = \case
      HarFylt67 -> "har fylt 67 år."
      UforFlyktning -> "er ufør flyktning."

samlivOpplysning :: Opplysning Fakta Samliv
samlivOpplysning = opplysning "Samlivet" vis samlivet
  where
    vis = \case
      Einsleg -> "einsleg."
      MedEktemake EktemakeUnder67 -> "med ektemake som ikke har fylt 67 år og ikke er ufør flyktning."
      MedEktemake EktemakeHarFylt67 -> "med ektemake som har fylt 67 år."
      MedEktemake EktemakeErUforFlyktning -> "med ektemake som er ufør flyktning."

bufellesskapOpplysning :: Opplysning Fakta Bufellesskap
bufellesskapOpplysning = opplysning "Bufellesskapet" vis bufellesskapet
  where
    vis = \case
      DelerBustadMedVaksne -> "deler bolig med voksne barn eller andre voksne."
      IngenBufellesskap -> "ingen bufellesskap."

garantipensjonOpplysning :: Opplysning Fakta Garantipensjonsnivaa
garantipensjonOpplysning =
  anvendtOpplysning garantipensjonsnivaaetEtterParagraf2 (\g -> "høy sats " ++ kroner (garantipensjonHoy g) ++ ", ordinær sats " ++ kroner (garantipensjonOrdinaer g) ++ ".") garantipensjonsnivaaet

uforetrygdOpplysning :: Opplysning Fakta MinsteUforetrygd
uforetrygdOpplysning =
  opplysning "Minste årlige uføretrygd" (\u -> "høy sats " ++ kroner (uforetrygdHoy u) ++ ", ordinær sats " ++ kroner (uforetrygdOrdinaer u) ++ ".") minsteUforetrygden

kroner :: Satsbelop -> String
kroner s = kronerSomTekst (satsbelopVerdi s) ++ " kroner"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender garantipensjonsnivaaetEtterParagraf2,
    BegrepetTasImot (bokstav 'a' Forste) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som samliv.",
    BegrepetTasImot (ledd Andre) (tilLovensBegrep 2 "ufør flyktning") "Hvem som er ufør flyktning etter § 2, vurderes der og tas imot som stønadstaker."
  ]

-- | Satsene i første ledd er garantipensjonsnivået, størrelsen § 2 tredje ledd fastsetter.
garantipensjonsnivaaetEtterParagraf2 :: Anvendelse
garantipensjonsnivaaetEtterParagraf2 = Anvendelse (bokstav 'a' Forste) (tilLovensBegrep 2 "garantipensjonsnivå") (BrukerBegrepet "garantipensjonsnivå") "garantipensjonsnivået" "Garantipensjonsnivået"
