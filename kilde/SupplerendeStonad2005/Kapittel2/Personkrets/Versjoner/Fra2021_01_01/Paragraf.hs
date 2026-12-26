-- | § 3 fra 2021-01-01 som paragraf: hvem som kan få stønad.
module SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2021_01_01.Paragraf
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
    personkretsen,
    familieinnvandringen,
    pensjonsretten,
    stonadsretten,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), Lovhenvisning (..), Rettskilde (..), leddet, normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Kapittel1.Definisjoner.Resultat (Flyktning (..))
import SupplerendeStonad2005.Kapittel2.Personkrets.Resultat (Avslagsgrunn (..), Pensjonsvilkaar (..), Personkrets (..), Stonadsrett (..), Utelukkelse (..))

-- | Grunnlaget for at personen er busett etter første ledd andre punktum,
-- avklart av klienten: ett av lovens tre alternativer, eller ingen av dem.
data Bosetting
  = RegistrertMedNorskStatsborgerskap
  | PermanentOppholdstillatelse
  | MidlertidigOppholdstillatelseSomGirGrunnlagForPermanent
  | IkkeBosatt
  deriving stock (Eq, Show)

data Alder = HarFylt67 | HarIkkeFylt67
  deriving stock (Eq, Show)

-- | Grunnlaget for oppholdstillatelsen i det første vedtaket (RB-SU-010).
data Oppholdsgrunnlag = Familiegjenforening | AnnetOppholdsgrunnlag
  deriving stock (Eq, Show)

-- | Slektskapet til referansepersonen eller garantisten etter tredje ledd,
-- avklart av klienten.
data Slektskap = OppstigendeLinje | OnkelEllerTante | AnnetSlektskap
  deriving stock (Eq, Show)

-- | Om det første vedtaket om oppholdstillatelsen stilte krav til
-- referansepersonens eller garantistens underhold (RB-SU-010).
data Underholdskrav = KravTilUnderhold | IngenKravTilUnderhold
  deriving stock (Eq, Show)

-- | Om retten til pensjon fra folketrygden eller andre norske eller
-- utenlandske ordninger nyttes fullt ut, avklart av klienten.
data Pensjonsrett = NytterFulltUt | NytterIkkeFulltUt
  deriving stock (Eq, Show)

-- | En eventuell ektemake over 67 år etter fjerde ledd. Den som er einsleg,
-- eller har en ektemake som ikke er over 67 år, har ingen.
data Ektemake = EktemakeOver67 | IngenEktemakeOver67
  deriving stock (Eq, Show)

data Fakta = Fakta
  { bosettingen :: Faktum Bosetting,
    alderen :: Faktum Alder,
    flyktningen :: Faktum Flyktning,
    oppholdsgrunnlaget :: Faktum Oppholdsgrunnlag,
    slektskapet :: Faktum Slektskap,
    underholdskravet :: Faktum Underholdskrav,
    egenPensjonsrett :: Faktum Pensjonsrett,
    ektemaken :: Faktum Ektemake,
    ektemakensPensjonsrett :: Faktum Pensjonsrett
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 3

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 3

personkretsen :: Vilkaarsvurdering Fakta Personkrets
personkretsen =
  oppfyltNaar
    "personkretsen"
    (punktum 1 Forste)
    (Uttommende (EtterBeslutning "RB-SU-015"))
    IPersonkretsen
    UtenforPersonkretsen
    [ busett .&&. fylt67,
      busett .&&. uforFlyktning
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
