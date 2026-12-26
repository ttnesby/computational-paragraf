-- | § 3 fra 2021-01-01 som paragraf, revisjon 3: hvem som kan få stønad, og
-- retten til pensjon prøvd for hver ordning fjerde ledd regner opp.
--
-- [Modellbeslutning]: revisjon 2 (@Fra2021_01_01.Revisjon2.Paragraf@) tok
--   imot retten til pensjon som én opplysning for alle ordningene. Den står
--   uendret, så et resultat regnet med den kan gjenskapes. Revisjon 3 har én
--   opplysning per ordning (RB-SU-021), og bruker de andre faktatypene fra
--   revisjon 1.
module SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2021_01_01.Revisjon3.Paragraf
  ( Fakta (..),
    Bosetting (..),
    Alder (..),
    Flyktning (..),
    Oppholdsgrunnlag (..),
    Slektskap (..),
    Underholdskrav (..),
    Pensjonsrett (..),
    Pensjonsrettene (..),
    Ektemake (..),
    Personkrets (..),
    Utelukkelse (..),
    Pensjonsvilkaar (..),
    Stonadsrett (..),
    Avslagsgrunn (..),
    lov2019Nr84DelVNr6AndrePunktum,
    personkretsen,
    familieinnvandringen,
    pensjonsretten,
    stonadsretten,
    forbindelsene,
    flyktningOpplysning,
    ektemakeOpplysning,
  )
where

import Data.Function ((&))
import Data.Time.Calendar (Day, fromGregorian)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), Lovhenvisning (..), Rettskilde (..), leddet, normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import Rettskilde.Endringslov (LovId (..), Overgangsbestemmelse, Punktumsplass (..), datoSomTekst, del, iEndringsloven, medPunktum, nr)
import SupplerendeStonad2005.Kapittel2.Personkrets.Resultat (Avslagsgrunn (..), Pensjonsvilkaar (..), Personkrets (..), Stonadsrett (..), Utelukkelse (..))
import SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2021_01_01.Paragraf (Alder (..), Bosetting (..), Ektemake (..), Flyktning (..), Oppholdsgrunnlag (..), Slektskap (..), Underholdskrav (..))

-- | Om en rett til pensjon fra én ordning nyttes fullt ut, avklart av
-- klienten. Den som ikke har noen rett der, har ingen rett å nytte
-- (RB-SU-021).
data Pensjonsrett = IngenRett | NytterFulltUt | NytterIkkeFulltUt
  deriving stock (Eq, Show)

-- | Retten til pensjon fra hver av ordningene leddet regner opp.
data Pensjonsrettene = Pensjonsrettene
  { fraFolketrygden :: Faktum Pensjonsrett,
    fraAndreNorskeOrdninger :: Faktum Pensjonsrett,
    fraUtenlandskeOrdninger :: Faktum Pensjonsrett
  }
  deriving stock (Eq, Show)

data Fakta = Fakta
  { bosettingen :: Faktum Bosetting,
    alderen :: Faktum Alder,
    flyktningen :: Faktum Flyktning,
    -- | dagen kravet om stønad ble satt fram: ankeret overgangsbestemmelsen
    -- velger reglene etter (RB-SU-012)
    kravetSattFram :: Faktum Day,
    oppholdsgrunnlaget :: Faktum Oppholdsgrunnlag,
    slektskapet :: Faktum Slektskap,
    underholdskravet :: Faktum Underholdskrav,
    egenPensjonsrett :: Pensjonsrettene,
    ektemaken :: Faktum Ektemake,
    ektemakensPensjonsrett :: Pensjonsrettene
  }
  deriving stock (Eq, Show)

-- | «Endringene i lov om supplerande stønad gis virkning for krav om ytelser
-- som settes frem etter lovens ikrafttredelse.»
lov2019Nr84DelVNr6AndrePunktum :: Overgangsbestemmelse
lov2019Nr84DelVNr6AndrePunktum = iEndringsloven (LovId (fromGregorian 2019 12 20) 84) & del "V" & nr 6 & medPunktum (PunktumNr 2)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 3

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 3

-- | Første ledd. Uføre flyktninger kom inn med lov 2019 nr. 84; for et krav
-- satt fram før 1. januar 2021 gjelder første ledd slik det lød før, og bare
-- den som har fylt 67 år, er i personkretsen.
personkretsen :: Vilkaarsvurdering Fakta Personkrets
personkretsen =
  oppfyltNaar
    "personkretsen"
    (punktum 1 Forste)
    (Uttommende (EtterBeslutning "RB-SU-015"))
    IPersonkretsen
    UtenforPersonkretsen
    [ busett .&&. fylt67,
      busett .&&. uforFlyktning .&&. ikke forsteLeddGjelderIkke
        & regelbeslutning "RB-SU-012"
    ]
  where
    busett =
      begrep
        "busett i Noreg"
        (punktum 2 Forste)
        ( er (punktum 2 Forste) "registrert i folkeregisteret og har norsk statsborgarskap" bosettingOpplysning RegistrertMedNorskStatsborgerskap
            .||. er (punktum 2 Forste) "permanent opphaldsløyve" bosettingOpplysning PermanentOppholdstillatelse
            .||. er (punktum 2 Forste) "mellombels opphaldsløyve som gir grunnlag for permanent opphaldsløyve" bosettingOpplysning MidlertidigOppholdstillatelseSomGirGrunnlagForPermanent
        )
    fylt67 = er (punktum 1 Forste) "har fylt 67 år" alderOpplysning HarFylt67
    uforFlyktning = er (punktum 1 Forste) "er uføre flyktningar" flyktningOpplysning UforFlyktning
    forsteLeddGjelderIkke = kravetFoer2021 & etterOvergangsbestemmelse lov2019Nr84DelVNr6AndrePunktum

-- | Kravet er satt fram før lov 2019 nr. 84 trådte i kraft, 1. januar 2021.
kravetFoer2021 :: Vilkaar Fakta
kravetFoer2021 =
  sammenligning "kravet er satt fram før 1. januar 2021" (kravOpplysning `erMindreEnn` konstant datoSomTekst (fromGregorian 2021 1 1))
    & tolket Presiserende "RB-SU-012"

familieinnvandringen :: Vilkaarsvurdering Fakta Utelukkelse
familieinnvandringen =
  oppfyltNaar
    "unntaket for familieinnvandring"
    (punktum 1 Andre)
    (Uttommende (EtterOrdlyden (punktum 1 Andre)))
    UtelukketVedFamilieinnvandring
    IkkeUtelukket
    [ familiesameining .&&. slektskap .&&. underholdskrav
        & regelbeslutning "RB-SU-010"
    ]
    & regelbeslutning "RB-SU-010"
  where
    familiesameining = er (punktum 1 Andre) "har fått opphaldsløyve i Noreg på grunnlag av familiesameining" oppholdsgrunnlagOpplysning Familiegjenforening
    slektskap =
      er (punktum 1 Andre) "Familiemedlemer i oppstigande linje" slektskapOpplysning OppstigendeLinje
        .||. er (punktum 1 Andre) "onkel eller tante til referansepersonen eller garantisten" slektskapOpplysning OnkelEllerTante
    underholdskrav = er (punktum 2 Andre) "vart stilt krav til referansepersonen eller garantisten sitt underhald" underholdskravOpplysning KravTilUnderhold

-- | Retten skal nyttes fullt ut i hver ordning personen har rett i, så lovens
-- «eller» mellom ordningene er «og» mellom vilkårene (RB-SU-021).
pensjonsretten :: Vilkaarsvurdering Fakta Pensjonsvilkaar
pensjonsretten =
  oppfyltNaar
    "vilkåret om pensjonsretten"
    (ledd Fjerde)
    (Uttommende (EtterOrdlyden (ledd Fjerde)))
    PensjonsvilkaaretOppfylt
    PensjonsvilkaaretIkkeOppfylt
    [ nyttesFulltUt "Stønadstakerens" egenPensjonsrett
        .&&. (ingenEktemakeOver67 .||. nyttesFulltUt "Ektemakens" ektemakensPensjonsrett)
        & regelbeslutning "RB-SU-021"
    ]
  where
    ingenEktemakeOver67 = omskrevet (er (ledd Fjerde) "har ingen ektemake over 67 år" ektemakeOpplysning IngenEktemakeOver67)

-- | Retten til pensjon er nyttet fullt ut i folketrygden, i andre norske og
-- i utenlandske ordninger; en ordning uten rett er ikke til hinder.
nyttesFulltUt :: String -> (Fakta -> Pensjonsrettene) -> Vilkaar Fakta
nyttesFulltUt hvem rettene = folketrygden .&&. andreNorske .&&. utenlandske
  where
    folketrygden =
      er (ledd Fjerde) "fullt ut nyttar retten sin til pensjon frå folketrygda" iFolketrygden NytterFulltUt
        .||. ingenRett "har ingen rett til pensjon fra folketrygden" iFolketrygden
    andreNorske =
      omskrevet (er (ledd Fjerde) "nytter fullt ut retten til pensjon fra andre norske ordninger" iAndreNorske NytterFulltUt)
        .||. ingenRett "har ingen rett til pensjon fra andre norske ordninger" iAndreNorske
    utenlandske =
      omskrevet (er (ledd Fjerde) "nytter fullt ut retten til pensjon fra utenlandske ordninger" iUtenlandske NytterFulltUt)
        .||. ingenRett "har ingen rett til pensjon fra utenlandske ordninger" iUtenlandske
    ingenRett tekst o = er (ledd Fjerde) tekst o IngenRett & tolket Presiserende "RB-SU-021"
    iFolketrygden = retten "folketrygden" fraFolketrygden
    iAndreNorske = retten "andre norske ordninger" fraAndreNorskeOrdninger
    iUtenlandske = retten "utenlandske ordninger" fraUtenlandskeOrdninger
    retten ordning felt = opplysning (hvem ++ " rett til pensjon fra " ++ ordning) pensjonsrettSomTekst (felt . rettene)

-- | Personkretsen først, så unntaket for familieinnvandring og vilkåret om
-- pensjonsretten; det spørres ikke om et ledd som ikke kan endre svaret.
--
-- [Normgrunnlag]: § 3 første ledd
-- [Normgrunnlag]: § 3 andre ledd
-- [Normgrunnlag]: § 3 fjerde ledd
stonadsretten :: Fakta -> Samlet Stonadsrett
stonadsretten fakta =
  vurder personkretsen fakta `gitt` \case
    UtenforPersonkretsen -> pure (KanIkkeFaaStonad IkkeIPersonkretsen)
    IPersonkretsen ->
      vurder familieinnvandringen fakta `gitt` \case
        UtelukketVedFamilieinnvandring -> pure (KanIkkeFaaStonad FamilieinnvandringMedUnderholdskrav)
        IkkeUtelukket ->
          vurder pensjonsretten fakta `gitt` \case
            PensjonsvilkaaretIkkeOppfylt -> pure (KanIkkeFaaStonad PensjonsrettenIkkeNyttetFulltUt)
            PensjonsvilkaaretOppfylt -> pure OppfyllerParagraf3

bosettingOpplysning :: Opplysning Fakta Bosetting
bosettingOpplysning = opplysning "Bosettingen" vis bosettingen
  where
    vis = \case
      RegistrertMedNorskStatsborgerskap -> "registrert i folkeregisteret med norsk statsborgerskap."
      PermanentOppholdstillatelse -> "permanent oppholdstillatelse."
      MidlertidigOppholdstillatelseSomGirGrunnlagForPermanent -> "midlertidig oppholdstillatelse som gir grunnlag for permanent oppholdstillatelse."
      IkkeBosatt -> "ikke bosatt etter § 3 første ledd andre punktum."

alderOpplysning :: Opplysning Fakta Alder
alderOpplysning = opplysning "Alderen" (\case HarFylt67 -> "har fylt 67 år."; HarIkkeFylt67 -> "har ikke fylt 67 år.") alderen

flyktningOpplysning :: Opplysning Fakta Flyktning
flyktningOpplysning = anvendtOpplysning uforFlyktningEtterParagraf2 (\case UforFlyktning -> "ufør flyktning."; IkkeUforFlyktning -> "ikke ufør flyktning.") flyktningen

kravOpplysning :: Opplysning Fakta Day
kravOpplysning = opplysning "Kravet satt fram" (\d -> datoSomTekst d ++ ".") kravetSattFram

oppholdsgrunnlagOpplysning :: Opplysning Fakta Oppholdsgrunnlag
oppholdsgrunnlagOpplysning = opplysning "Oppholdsgrunnlaget i det første vedtaket" (\case Familiegjenforening -> "familiegjenforening."; AnnetOppholdsgrunnlag -> "annet enn familiegjenforening.") oppholdsgrunnlaget & medArt (Kvalifisert (TilLoven Utlendingsloven))

slektskapOpplysning :: Opplysning Fakta Slektskap
slektskapOpplysning = opplysning "Slektskapet" vis slektskapet
  where
    vis = \case
      OppstigendeLinje -> "familiemedlem i oppstigende linje til referansepersonen eller garantisten."
      OnkelEllerTante -> "onkel eller tante til referansepersonen eller garantisten."
      AnnetSlektskap -> "annet slektskap til referansepersonen eller garantisten."

underholdskravOpplysning :: Opplysning Fakta Underholdskrav
underholdskravOpplysning = opplysning "Underholdskravet i det første vedtaket" (\case KravTilUnderhold -> "krav til underhold."; IngenKravTilUnderhold -> "ingen krav til underhold.") underholdskravet & medArt (Kvalifisert (TilLoven Utlendingsloven))

ektemakeOpplysning :: Opplysning Fakta Ektemake
ektemakeOpplysning = opplysning "Ektemaken" (\case EktemakeOver67 -> "ektemake over 67 år."; IngenEktemakeOver67 -> "ingen ektemake over 67 år.") ektemaken & medArt (Kvalifisert (tilLovensParagraf 2))

pensjonsrettSomTekst :: Pensjonsrett -> String
pensjonsrettSomTekst = \case
  IngenRett -> "ingen rett."
  NytterFulltUt -> "nyttes fullt ut."
  NytterIkkeFulltUt -> "nyttes ikke fullt ut."

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender uforFlyktningEtterParagraf2,
    BegrepetTasImot (ledd Fjerde) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som faktum.",
    BegrepetTasImot (punktum 2 Forste) (TilLoven Utlendingsloven) "Om oppholdstillatelsen er gitt med hjemmel i utlendingsloven, avklares utenfor modellen og tas imot som faktum."
  ]

-- | Første ledd gjelder uføre flyktningar, vilkårsvurderingen § 2 første ledd andre punktum gjør.
uforFlyktningEtterParagraf2 :: Anvendelse
uforFlyktningEtterParagraf2 = Anvendelse (punktum 1 Forste) (tilLovensBegrep 2 "ufør flyktning") (BrukerBegrepet "uføre flyktningar") "ufør flyktning" "Flyktningstatusen"
