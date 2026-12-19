-- | § 5 fra 2021-01-01 som paragraf, revisjon 2: full supplerende stønad, og
-- § 5 slik den lød før 2021 for krav satt fram før 1. januar 2021.
--
-- [Modellbeslutning]: revisjon 1 (@Fra2021_01_01.Paragraf@) modellerte ikke
--   overgangsbestemmelsen i lov 20. desember 2019 nr. 84 del V nr. 6 og står
--   uendret, så et resultat regnet med den kan gjenskapes. Revisjon 2 har
--   kravdatoen som faktum og bruker faktatypene fra revisjon 1.
module SupplerendeStonad2005.Kapittel3.FullStonad.Versjoner.Fra2021_01_01.Revisjon2.Paragraf
  ( Fakta (..),
    Stonadstaker (..),
    Samliv (..),
    Ektemake (..),
    Bufellesskap (..),
    lov2019Nr84DelVNr6AndrePunktum,
    etterForsteLedd,
    etterAndreLedd,
    fullStonad,
    forbindelsene,
    stonadstakerOpplysning,
    samlivOpplysning,
    garantipensjonOpplysning,
  )
where

import Data.Function ((&))
import Data.Time.Calendar (Day, fromGregorian)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), bokstaven, leddet, normledd, tilLovensBegrep)
import Rettskilde.Endringslov (LovId (..), Overgangsbestemmelse, Punktumsplass (..), datoSomTekst, del, iEndringsloven, medPunktum, nr)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadAvSats)
import SupplerendeStonad2005.Kapittel3.FullStonad.Versjoner.Fra2021_01_01.Paragraf (Bufellesskap (..), Ektemake (..), Samliv (..), Stonadstaker (..))
import SupplerendeStonad2005.Satser (Garantipensjonsnivaa, MinsteUforetrygd, Satsbelop, garantipensjonHoy, garantipensjonOrdinaer, satsbelopVerdi, uforetrygdHoy, uforetrygdOrdinaer)

data Fakta = Fakta
  { stonadstakeren :: Faktum Stonadstaker,
    -- | dagen kravet om stønad ble satt fram: ankeret overgangsbestemmelsen
    -- velger reglene etter (RB-SU-012)
    kravetSattFram :: Faktum Day,
    samlivet :: Faktum Samliv,
    bufellesskapet :: Faktum Bufellesskap,
    garantipensjonsnivaaet :: Faktum Garantipensjonsnivaa,
    minsteUforetrygden :: Faktum MinsteUforetrygd
  }
  deriving stock (Eq, Show)

-- | «Endringene i lov om supplerande stønad gis virkning for krav om ytelser
-- som settes frem etter lovens ikrafttredelse.»
lov2019Nr84DelVNr6AndrePunktum :: Overgangsbestemmelse
lov2019Nr84DelVNr6AndrePunktum = iEndringsloven (LovId (fromGregorian 2019 12 20) 84) & del "V" & nr 6 & medPunktum (PunktumNr 2)

bokstav :: Char -> Ledd -> Henvisning
bokstav b = bokstaven b . normledd 5

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 5

-- | Bokstav a og b. For et krav satt fram før 1. januar 2021 gjelder bokstav
-- a slik den lød fra 1. januar 2016 for den med ektemake som er ufør
-- flyktning: ektemaken har ikke fylt 67 år, og satsen er høy.
etterForsteLedd :: Storrelse Fakta Satsbelop
etterForsteLedd =
  storrelse "full stønad over 67 år" $
    regelBeregnet (bokstav 'a' Forste) (hoySats Forste) "garantipensjonsnivå med høg sats" (garantipensjonHoy <$> garantipensjonOpplysning)
      & medUnntak
        [ regelBeregnet (bokstav 'b' Forste) (ordinaerSats Forste) "garantipensjonsnivå med ordinær sats" (garantipensjonOrdinaer <$> garantipensjonOpplysning)
            & medUnntak
              [ regelBeregnet (bokstav 'a' Forste) (ektemakenUnder67 .&&. kravetFoer2021 .&&. ikke bufellesskapFra2016) "minste pensjonsnivå med høg sats" (garantipensjonHoy <$> garantipensjonOpplysning)
                  & etterOvergangsbestemmelse lov2019Nr84DelVNr6AndrePunktum
                  & medOrdlydFra (fromGregorian 2016 1 1)
                  & regelbeslutning "RB-SU-012"
              ]
        ]
  where
    ektemakenUnder67 = er (bokstav 'a' Forste) "ektemake som ikkje har fylt 67 år" samlivOpplysning (MedEktemake EktemakeErUforFlyktning)
    bufellesskapFra2016 = er (bokstav 'b' Forste) "deler bustad med sine vaksne barn eller andre vaksne, utan at forholdet mellom dei vert definert som ekteskapsliknande (bufellesskap)" bufellesskapOpplysning DelerBustadMedVaksne

-- | Andre ledd kom med lov 2019 nr. 84, og gjelder ikke et krav satt fram
-- før 1. januar 2021.
etterAndreLedd :: Storrelse Fakta Satsbelop
etterAndreLedd =
  storrelse "full stønad for ufør flyktning" $
    regelBeregnet (bokstav 'a' Andre) (ikke andreLeddGjelderIkke .&&. hoySats Andre) "minste årlege yting for uføretrygd med høg sats" (uforetrygdHoy <$> uforetrygdOpplysning)
      & medUnntak
        [ regelBeregnet (bokstav 'b' Andre) (ikke andreLeddGjelderIkke .&&. ordinaerSats Andre) "minste årlege yting for uføretrygd med ordinær sats" (uforetrygdOrdinaer <$> uforetrygdOpplysning)
        ]
  where
    andreLeddGjelderIkke = kravetFoer2021 & etterOvergangsbestemmelse lov2019Nr84DelVNr6AndrePunktum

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

-- | Kravet er satt fram før lov 2019 nr. 84 trådte i kraft, 1. januar 2021.
kravetFoer2021 :: Vilkaar Fakta
kravetFoer2021 =
  sammenligning "kravet er satt fram før 1. januar 2021" (kravOpplysning `erMindreEnn` konstant datoSomTekst (fromGregorian 2021 1 1))
    & tolket Presiserende "RB-SU-012"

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

kravOpplysning :: Opplysning Fakta Day
kravOpplysning = opplysning "Kravet satt fram" (\d -> datoSomTekst d ++ ".") kravetSattFram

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
