{-# LANGUAGE DataKinds #-}

-- | § 2 fra 2021-01-01 som paragraf: flyktning, ufør flyktning, grunnbeløpet, garantipensjonsnivå og ektemake.
--
-- [Modellbeslutning]: vilkårene i folketrygdloven §§ 12-4 til 12-7 er ett
--   faktum per paragraf, ikke ett for alle fire
-- [Avgrensning]: overgangsbestemmelsen i lov 20. desember 2019 nr. 84 del V
--   nr. 6 andre punktum, for krav satt fram før 2021, modelleres der
--   begrepene brukes: revisjon 2 av § 3, § 5 og § 6 fra 2021.
module SupplerendeStonad2005.Kapittel1.Definisjoner.Versjoner.Fra2021_01_01.Paragraf
  ( Fakta (..),
    Oppholdstillatelse (..),
    Alder (..),
    Uforevilkaar (..),
    Samliv (..),
    Bufellesskap (..),
    Flyktningstatus (..),
    Flyktning (..),
    Ektemakestatus (..),
    flyktningen,
    uforFlyktningen,
    grunnbelopet,
    garantipensjonsnivaaet,
    ektemaken,
    forbindelsene,
  )
where

import Data.Function ((&))
import qualified Folketrygdloven1997.Kapittel1.Grunnbelop as Ftrl
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), Lovhenvisning (..), Rettskilde (..), leddet, normledd, punktumet, tilFtrlParagraf, tilUtlendingslovensParagraf)
import SupplerendeStonad2005.Kapittel1.Definisjoner.Resultat (Ektemakestatus (..), Flyktning (..), Flyktningstatus (..))
import SupplerendeStonad2005.Satser (Garantipensjonsnivaa, Grunnbelop, grunnbelopEtterFolketrygdloven)

-- | Om personen har oppholdstillatelse etter utlendingsloven § 28, avklart av
-- klienten. Utlendingsdirektoratet avgjør hvem som er flyktning (R64-00 til
-- § 2 første ledd).
data Oppholdstillatelse = EtterUtlendingslovenParagraf28 | IkkeEtterUtlendingslovenParagraf28
  deriving stock (Eq, Show)

data Alder = HarFylt67 | HarIkkeFylt67
  deriving stock (Eq, Show)

-- | Om vilkåret i én av folketrygdloven §§ 12-4 til 12-7 er oppfylt, avklart
-- av klienten.
--
-- [Fortolkningsgrunnlag]: rundskriv R64-00 til § 2 første ledd: det må være
--   fattet vedtak om innvilgelse av uføretrygd, eller vedtak om avslag på grunn
--   av manglende forutgående medlemskap der vilkårene er oppfylt.
data Uforevilkaar = VilkaaretOppfylt | VilkaaretIkkeOppfylt
  deriving stock (Eq, Show)

-- | Samlivet mellom personen og den andre, avklart av klienten. En gift som
-- bor sammen med en annen i et ekteskapsliknende forhold, er samboende med den
-- andre.
--
-- [Fortolkningsgrunnlag]: rundskriv R64-00 til § 2 fjerde ledd: alle som
--   lever sammen i et ekteskapsliknende forhold, er samboere, uansett hvor
--   lenge og om de har barn sammen.
data Samliv = GiftEtterEkteskapsloven | SamboendeSomEktefolk | RegistrertePartnere | IntetSamliv
  deriving stock (Eq, Show)

-- | Om de to bor sammen i ett hushold, avklart av klienten. En gift som bor
-- atskilt, er einsleg (R64-00 til § 2 fjerde ledd).
data Bufellesskap = BurSamanIEittHushald | BurIkkeSaman
  deriving stock (Eq, Show)

-- | Alt paragrafen leser. Hver definisjon spør bare etter sine egne
-- opplysninger; resten kan være 'Ukjent'.
data Fakta = Fakta
  { oppholdstillatelsen :: Faktum Oppholdstillatelse,
    alderen :: Faktum Alder,
    -- | folketrygdloven § 12-4, alder
    vilkaaretOmAlder :: Faktum Uforevilkaar,
    -- | folketrygdloven § 12-5, hensiktsmessig behandling og arbeidsrettede tiltak
    vilkaaretOmBehandlingOgTiltak :: Faktum Uforevilkaar,
    -- | folketrygdloven § 12-6, sykdom, skade eller lyte
    vilkaaretOmSykdom :: Faktum Uforevilkaar,
    -- | folketrygdloven § 12-7, nedsatt inntektsevne
    vilkaaretOmInntektsevne :: Faktum Uforevilkaar,
    grunnbelopetEtterFolketrygdloven :: Faktum (Ftrl.Grunnbelop 'Ftrl.PaaDato),
    satseneEtterFolketrygdloven :: Faktum Garantipensjonsnivaa,
    samlivet :: Faktum Samliv,
    bufellesskapet :: Faktum Bufellesskap
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 2

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 2

-- | Flyktning etter første ledd første punktum.
flyktningen :: Vilkaarsvurdering Fakta Flyktningstatus
flyktningen = oppfyltNaar "flyktning" (punktum 1 Forste) (Uttommende (EtterOrdlyden (punktum 1 Forste))) ErFlyktning ErIkkeFlyktning [flyktning]

flyktning :: Vilkaar Fakta
flyktning = er (punktum 1 Forste) "har opphaldsløyve etter utlendingslova § 28" oppholdOpplysning EtterUtlendingslovenParagraf28

-- | Ufør flyktning etter første ledd andre punktum: en flyktning etter første
-- punktum som ikke har fylt 67 år og fyller vilkårene i folketrygdloven
-- §§ 12-4 til 12-7, hvert for seg.
uforFlyktningen :: Vilkaarsvurdering Fakta Flyktning
uforFlyktningen =
  oppfyltNaar
    "ufør flyktning"
    (punktum 2 Forste)
    (Uttommende (EtterOrdlyden (punktum 2 Forste)))
    UforFlyktning
    IkkeUforFlyktning
    [ begrep "flyktning" (punktum 1 Forste) flyktning
        .&&. er (punktum 2 Forste) "ikkje har fylt 67 år" alderOpplysning HarIkkeFylt67
        .&&. uforevilkaaret "§ 12-4" alderEtterFtrlOpplysning
        .&&. uforevilkaaret "§ 12-5" behandlingOgTiltakOpplysning
        .&&. uforevilkaaret "§ 12-6" sykdomOpplysning
        .&&. uforevilkaaret "§ 12-7" inntektsevneOpplysning
    ]
  where
    uforevilkaaret paragraf o = omskrevet (er (punktum 2 Forste) ("fyller vilkåret i folketrygdlova " ++ paragraf) o VilkaaretOppfylt)

-- | Grunnbeløpet etter andre ledd: grunnbeløpet etter folketrygdloven § 1-4.
grunnbelopet :: Storrelse Fakta Grunnbelop
grunnbelopet =
  storrelse "grunnbeløpet" $
    regelBeregnet (ledd Andre) alltid "grunnbeløpet etter folketrygdlova § 1-4" (grunnbelopEtterFolketrygdloven <$> grunnbelopOpplysning)

-- | Garantipensjonsnivået etter tredje ledd: satsene etter folketrygdloven
-- § 20-9.
garantipensjonsnivaaet :: Storrelse Fakta Garantipensjonsnivaa
garantipensjonsnivaaet =
  storrelse "garantipensjonsnivået" $
    regelBeregnet (ledd Tredje) alltid "satsene etter folketrygdlova § 20-9" satseneOpplysning

-- | Ektemake etter fjerde ledd: tre grunnlag, og bufellesskapet i hvert.
ektemaken :: Vilkaarsvurdering Fakta Ektemakestatus
ektemaken =
  oppfyltNaar
    "ektemake"
    (ledd Fjerde)
    (Uttommende (EtterOrdlyden (ledd Fjerde)))
    HarEktemake
    HarIkkeEktemake
    [ er (ledd Fjerde) "gifte etter ekteskapslova" samlivOpplysning GiftEtterEkteskapsloven .&&. burSaman,
      er (ledd Fjerde) "bur saman som ektefolk utan å vere gifte med kvarandre" samlivOpplysning SamboendeSomEktefolk,
      er (ledd Fjerde) "registrerte partnarar" samlivOpplysning RegistrertePartnere .&&. burSaman
    ]
  where
    burSaman = er (ledd Fjerde) "bur saman i eitt hushald" bufellesskapOpplysning BurSamanIEittHushald

oppholdOpplysning :: Opplysning Fakta Oppholdstillatelse
oppholdOpplysning = opplysning "Oppholdstillatelsen" vis oppholdstillatelsen & medArt (Kvalifisert (tilUtlendingslovensParagraf 28))
  where
    vis = \case
      EtterUtlendingslovenParagraf28 -> "etter utlendingsloven § 28."
      IkkeEtterUtlendingslovenParagraf28 -> "ikke etter utlendingsloven § 28."

alderOpplysning :: Opplysning Fakta Alder
alderOpplysning = opplysning "Alderen" (\case HarFylt67 -> "har fylt 67 år."; HarIkkeFylt67 -> "har ikke fylt 67 år.") alderen

alderEtterFtrlOpplysning, behandlingOgTiltakOpplysning, sykdomOpplysning, inntektsevneOpplysning :: Opplysning Fakta Uforevilkaar
alderEtterFtrlOpplysning = opplysning "Vilkåret i folketrygdloven § 12-4 (alder)" uforevilkaarSomTekst vilkaaretOmAlder & medArt (Kvalifisert (tilFtrlParagraf 12 4))
behandlingOgTiltakOpplysning = opplysning "Vilkåret i folketrygdloven § 12-5 (behandling og arbeidsrettede tiltak)" uforevilkaarSomTekst vilkaaretOmBehandlingOgTiltak & medArt (Kvalifisert (tilFtrlParagraf 12 5))
sykdomOpplysning = opplysning "Vilkåret i folketrygdloven § 12-6 (sykdom, skade eller lyte)" uforevilkaarSomTekst vilkaaretOmSykdom & medArt (Kvalifisert (tilFtrlParagraf 12 6))
inntektsevneOpplysning = opplysning "Vilkåret i folketrygdloven § 12-7 (nedsatt inntektsevne)" uforevilkaarSomTekst vilkaaretOmInntektsevne & medArt (Kvalifisert (tilFtrlParagraf 12 7))

uforevilkaarSomTekst :: Uforevilkaar -> String
uforevilkaarSomTekst = \case
  VilkaaretOppfylt -> "oppfylt."
  VilkaaretIkkeOppfylt -> "ikke oppfylt."

grunnbelopOpplysning :: Opplysning Fakta (Ftrl.Grunnbelop 'Ftrl.PaaDato)
grunnbelopOpplysning = anvendtOpplysning grunnbelopEtterFtrl ((++ ".") . visning) grunnbelopetEtterFolketrygdloven

satseneOpplysning :: Opplysning Fakta Garantipensjonsnivaa
satseneOpplysning = opplysning "Satsene etter folketrygdloven § 20-9" ((++ ".") . visning) satseneEtterFolketrygdloven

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
-- fastsetter, og andre ledd leser den under begrepet.
grunnbelopEtterFtrl :: Anvendelse
grunnbelopEtterFtrl = Anvendelse (ledd Andre) (tilFtrlParagraf 1 4) (BrukerBegrepet "grunnbeløpet") "grunnbeløpet" "Grunnbeløpet etter folketrygdloven § 1-4"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ BegrepetTasImot (punktum 1 Forste) (tilUtlendingslovensParagraf 28) "Om personen har oppholdstillatelse etter utlendingsloven § 28, avgjør Utlendingsdirektoratet; det tas imot som faktum.",
    BegrepetTasImot (punktum 2 Forste) (tilFtrlParagraf 12 4) "Om vilkåret i folketrygdloven § 12-4 er oppfylt, avklares utenfor modellen og tas imot som faktum.",
    BegrepetTasImot (punktum 2 Forste) (tilFtrlParagraf 12 5) "Om vilkåret i folketrygdloven § 12-5 er oppfylt, avklares utenfor modellen og tas imot som faktum.",
    BegrepetTasImot (punktum 2 Forste) (tilFtrlParagraf 12 6) "Om vilkåret i folketrygdloven § 12-6 er oppfylt, avklares utenfor modellen og tas imot som faktum.",
    BegrepetTasImot (punktum 2 Forste) (tilFtrlParagraf 12 7) "Om vilkåret i folketrygdloven § 12-7 er oppfylt, avklares utenfor modellen og tas imot som faktum.",
    Anvender grunnbelopEtterFtrl,
    BegrepetTasImot (ledd Tredje) (tilFtrlParagraf 20 9) "Satsene etter folketrygdloven § 20-9 tas imot som inndata.",
    BegrepetTasImot (ledd Fjerde) (TilLoven Ekteskapsloven) "Om personene er gift etter ekteskapsloven, avklares utenfor modellen og tas imot som faktum."
  ]
