{-# LANGUAGE DataKinds #-}

-- | § 2 fra 2011-01-01 som paragraf: grunnbeløpet, minste pensjonsnivå og ektemake.
module SupplerendeStonad2005.Kapittel1.Definisjoner.Versjoner.Fra2011_01_01.Paragraf
  ( Fakta (..),
    Samliv (..),
    Bufellesskap (..),
    Ektemakestatus (..),
    grunnbelopet,
    minstePensjonsnivaaet,
    ektemaken,
    forbindelsene,
  )
where

import qualified Folketrygdloven1997.Kapittel1.Grunnbelop as Ftrl
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), Lovhenvisning (..), Rettskilde (..), leddet, normledd, tilFtrlParagraf)
import SupplerendeStonad2005.Kapittel1.Definisjoner.Resultat (Ektemakestatus (..))
import SupplerendeStonad2005.Satser (Grunnbelop, MinstePensjonsnivaa, grunnbelopEtterFolketrygdloven)

-- | Samlivet mellom personen og den andre, avklart av klienten.
data Samliv = GiftEtterEkteskapsloven | SamboendeSomEktefolk | RegistrertePartnere | IntetSamliv
  deriving stock (Eq, Show)

-- | Om de to bor sammen i ett hushold, avklart av klienten.
data Bufellesskap = BurSamanIEittHushald | BurIkkeSaman
  deriving stock (Eq, Show)

-- | Alt paragrafen leser. Hver definisjon spør bare etter sine egne
-- opplysninger; resten kan være 'Ukjent'.
data Fakta = Fakta
  { grunnbelopetEtterFolketrygdloven :: Faktum (Ftrl.Grunnbelop 'Ftrl.PaaDato),
    satseneEtterFolketrygdloven :: Faktum MinstePensjonsnivaa,
    samlivet :: Faktum Samliv,
    bufellesskapet :: Faktum Bufellesskap
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 2

-- | Grunnbeløpet etter forste ledd: grunnbeløpet etter folketrygdloven § 1-4.
grunnbelopet :: Storrelse Fakta Grunnbelop
grunnbelopet =
  storrelse "grunnbeløpet" $
    regelBeregnet (ledd Forste) alltid "grunnbeløpet etter folketrygdlova § 1-4" (grunnbelopEtterFolketrygdloven <$> grunnbelopOpplysning)

-- | Minste pensjonsnivå etter andre ledd: minste pensjonsnivå etter
-- folketrygdloven § 19-8 tredje til femte ledd for en person med ugradert
-- pensjon uten avkorting for trygdetid.
minstePensjonsnivaaet :: Storrelse Fakta MinstePensjonsnivaa
minstePensjonsnivaaet =
  storrelse "minste pensjonsnivå" $
    regelBeregnet (ledd Andre) alltid "minste pensjonsnivå etter folketrygdlova § 19-8 tredje til femte leddet" satseneOpplysning

-- | Ektemake etter tredje ledd: tre grunnlag, og bufellesskapet i hvert.
ektemaken :: Vilkaarsvurdering Fakta Ektemakestatus
ektemaken =
  oppfyltNaar
    "ektemake"
    (ledd Tredje)
    (Uttommende (EtterOrdlyden (ledd Tredje)))
    HarEktemake
    HarIkkeEktemake
    [ er (ledd Tredje) "gifte etter ekteskapslova" samlivOpplysning GiftEtterEkteskapsloven .&&. burSaman,
      er (ledd Tredje) "bur saman som ektefolk utan å vere gifte med kvarandre" samlivOpplysning SamboendeSomEktefolk,
      er (ledd Tredje) "registrerte partnarar" samlivOpplysning RegistrertePartnere .&&. burSaman
    ]
  where
    burSaman = er (ledd Tredje) "bur saman i eitt hushald" bufellesskapOpplysning BurSamanIEittHushald

grunnbelopOpplysning :: Opplysning Fakta (Ftrl.Grunnbelop 'Ftrl.PaaDato)
grunnbelopOpplysning = anvendtOpplysning grunnbelopEtterFtrl ((++ ".") . visning) grunnbelopetEtterFolketrygdloven

satseneOpplysning :: Opplysning Fakta MinstePensjonsnivaa
satseneOpplysning = opplysning "Minste pensjonsnivå etter folketrygdloven § 19-8" ((++ ".") . visning) satseneEtterFolketrygdloven

samlivOpplysning :: Opplysning Fakta Samliv
samlivOpplysning = opplysning "Samlivet" vis samlivet
  where
    vis = \case
      GiftEtterEkteskapsloven -> "gift etter ekteskapsloven."
      SamboendeSomEktefolk -> "bor sammen som ektefolk uten å være gift."
      RegistrertePartnere -> "registrerte partnere."
      IntetSamliv -> "intet samliv."

bufellesskapOpplysning :: Opplysning Fakta Bufellesskap
bufellesskapOpplysning = opplysning "Bufellesskapet" (\case BurSamanIEittHushald -> "bor sammen i ett hushold."; BurIkkeSaman -> "bor ikke sammen.") bufellesskapet

-- | Grunnbeløpet etter folketrygdloven § 1-4 er størrelsen den paragrafen
-- fastsetter, og forste ledd leser den under begrepet.
grunnbelopEtterFtrl :: Anvendelse
grunnbelopEtterFtrl = Anvendelse (ledd Forste) (tilFtrlParagraf 1 4) (BrukerBegrepet "grunnbeløpet") "grunnbeløpet" "Grunnbeløpet etter folketrygdloven § 1-4"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender grunnbelopEtterFtrl,
    BegrepetTasImot (ledd Andre) (tilFtrlParagraf 19 8) "Minste pensjonsnivå etter folketrygdloven § 19-8 tredje til femte ledd tas imot som inndata.",
    BegrepetTasImot (ledd Tredje) (TilLoven Ekteskapsloven) "Om personene er gift etter ekteskapsloven, avklares utenfor modellen og tas imot som faktum."
  ]
