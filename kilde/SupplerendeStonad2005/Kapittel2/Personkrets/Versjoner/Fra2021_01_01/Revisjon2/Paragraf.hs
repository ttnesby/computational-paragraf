-- | § 3 fra 2021-01-01 som paragraf, revisjon 2: hvem som kan få stønad, og
-- første ledd slik det lød før 2021 for krav satt fram før 1. januar 2021.
--
-- [Modellbeslutning]: revisjon 1 (@Fra2021_01_01.Paragraf@) modellerte ikke
--   overgangsbestemmelsen i lov 20. desember 2019 nr. 84 del V nr. 6 og står
--   uendret, så et resultat regnet med den kan gjenskapes. Revisjon 2 har
--   kravdatoen som faktum og bruker faktatypene fra revisjon 1.
module SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2021_01_01.Revisjon2.Paragraf
  ( Fakta (..),
    Bosetting (..),
    Alder (..),
    Flyktning (..),
    Oppholdsgrunnlag (..),
    Slektskap (..),
    Underholdskrav (..),
    Pensjonsrett (..),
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
import SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2021_01_01.Paragraf (Alder (..), Bosetting (..), Ektemake (..), Flyktning (..), Oppholdsgrunnlag (..), Pensjonsrett (..), Slektskap (..), Underholdskrav (..))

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
    egenPensjonsrett :: Faktum Pensjonsrett,
    ektemaken :: Faktum Ektemake,
    ektemakensPensjonsrett :: Faktum Pensjonsrett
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

pensjonsretten :: Vilkaarsvurdering Fakta Pensjonsvilkaar
pensjonsretten =
  oppfyltNaar
    "vilkåret om pensjonsretten"
    (ledd Fjerde)
    (Uttommende (EtterOrdlyden (ledd Fjerde)))
    PensjonsvilkaaretOppfylt
    PensjonsvilkaaretIkkeOppfylt
    [ egen .&&. (ingenEktemakeOver67 .||. ektemakens)
    ]
  where
    egen = er (ledd Fjerde) "fullt ut nyttar retten sin til pensjon" egenOpplysning NytterFulltUt
    ingenEktemakeOver67 = omskrevet (er (ledd Fjerde) "har ingen ektemake over 67 år" ektemakeOpplysning IngenEktemakeOver67)
    ektemakens = er (ledd Fjerde) "fullt ut nyttar retten sin til pensjon" ektemakensOpplysning NytterFulltUt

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

egenOpplysning :: Opplysning Fakta Pensjonsrett
egenOpplysning = opplysning "Stønadstakerens pensjonsrett" pensjonsrettSomTekst egenPensjonsrett

ektemakeOpplysning :: Opplysning Fakta Ektemake
ektemakeOpplysning = opplysning "Ektemaken" (\case EktemakeOver67 -> "ektemake over 67 år."; IngenEktemakeOver67 -> "ingen ektemake over 67 år.") ektemaken & medArt (Kvalifisert (tilLovensParagraf 2))

ektemakensOpplysning :: Opplysning Fakta Pensjonsrett
ektemakensOpplysning = opplysning "Ektemakens pensjonsrett" pensjonsrettSomTekst ektemakensPensjonsrett

pensjonsrettSomTekst :: Pensjonsrett -> String
pensjonsrettSomTekst = \case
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
