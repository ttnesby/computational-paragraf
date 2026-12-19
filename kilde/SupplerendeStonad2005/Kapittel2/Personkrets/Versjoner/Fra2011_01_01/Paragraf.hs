-- | § 3 fra 2011-01-01 som paragraf: hvem som kan få stønad.
module SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2011_01_01.Paragraf
  ( Fakta (..),
    Bosetting (..),
    Alder (..),
    Slektskap (..),
    Oppholdsgrunnlag (..),
    FastBusetjing (..),
    Pensjonsrett (..),
    Ektemake (..),
    Personkrets (..),
    FastBusetjingsvilkaar (..),
    Pensjonsvilkaar (..),
    Stonadsrett (..),
    Avslagsgrunn (..),
    personkretsen,
    forsorgdeFamiliemedlemer,
    pensjonsretten,
    stonadsretten,
    forbindelsene,
    ektemakeOpplysning,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Kapittel2.Personkrets.Resultat (Avslagsgrunn (..), FastBusetjingsvilkaar (..), Pensjonsvilkaar (..), Personkrets (..), Stonadsrett (..))

-- | Om personen er busett etter første ledd andre punktum: registrert i
-- folkeregisteret med opphaldsløyve som gir grunnlag for busetjing i riket,
-- avklart av klienten.
--
-- [Avgrensning]: om en norsk statsborger er busett etter denne ordlyden,
--   avklares av klienten (RB-SU-013)
data Bosetting = RegistrertMedOppholdsloyveSomGirGrunnlagForBusetjing | IkkeBosatt
  deriving stock (Eq, Show)

data Alder = HarFylt67 | HarIkkeFylt67
  deriving stock (Eq, Show)

-- | Om personen er familiemedlem i oppstigende linje etter andre ledd,
-- avklart av klienten.
data Slektskap = OppstigendeLinje | AnnetSlektskap
  deriving stock (Eq, Show)

-- | Om personen har fått oppholdstillatelse fordi hun eller han forsørges av
-- en person som oppholder seg her, avklart av klienten.
data Oppholdsgrunnlag = ForsorgdAvPersonHer | AnnetOppholdsgrunnlag
  deriving stock (Eq, Show)

-- | Om personen har fått løyve til fast busetjing i Noreg, avklart av
-- klienten.
data FastBusetjing = HarLoyveTilFastBusetjing | HarIkkeLoyveTilFastBusetjing
  deriving stock (Eq, Show)

-- | Om retten til pensjon fra folketrygden eller andre norske eller
-- utenlandske ordninger nyttes fullt ut, avklart av klienten.
data Pensjonsrett = NytterFulltUt | NytterIkkeFulltUt
  deriving stock (Eq, Show)

-- | En eventuell ektemake over 67 år etter tredje ledd. Den som er einsleg,
-- eller har en ektemake som ikke er over 67 år, har ingen.
data Ektemake = EktemakeOver67 | IngenEktemakeOver67
  deriving stock (Eq, Show)

data Fakta = Fakta
  { bosettingen :: Faktum Bosetting,
    alderen :: Faktum Alder,
    slektskapet :: Faktum Slektskap,
    oppholdsgrunnlaget :: Faktum Oppholdsgrunnlag,
    fastBusetjing :: Faktum FastBusetjing,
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
    [ busett .&&. fylt67
    ]
  where
    busett =
      begrep "busett i Noreg" (punktum 2 Forste) $
        er (punktum 2 Forste) "registrert i folkeregisteret og har opphaldsløyve som gir grunnlag for busetjing i riket" bosettingOpplysning RegistrertMedOppholdsloyveSomGirGrunnlagForBusetjing
    fylt67 = er (punktum 1 Forste) "har fylt 67 år" alderOpplysning HarFylt67

-- | Andre ledd: et familiemedlem i oppstigende linje som er forsørget av en
-- person som oppholder seg her, kan bare få stønad etter løyve til fast
-- busetjing.
forsorgdeFamiliemedlemer :: Vilkaarsvurdering Fakta FastBusetjingsvilkaar
forsorgdeFamiliemedlemer =
  oppfyltNaar
    "forsørgde familiemedlemmer"
    (ledd Andre)
    (Uttommende (EtterOrdlyden (ledd Andre)))
    AvskaaretForFastBusetjing
    IkkeAvskaaretForFastBusetjing
    [ oppstigande .&&. forsorgd .&&. ikke fastBusetjingen
    ]
  where
    oppstigande = er (ledd Andre) "Familiemedlemer i oppstigande linje" slektskapOpplysning OppstigendeLinje
    forsorgd = er (ledd Andre) "har fått opphaldsløyve av di dei er forsørgde av personar som oppheld seg her" oppholdsgrunnlagOpplysning ForsorgdAvPersonHer
    fastBusetjingen = er (ledd Andre) "har fått løyve til fast busetjing i Noreg" fastBusetjingOpplysning HarLoyveTilFastBusetjing

pensjonsretten :: Vilkaarsvurdering Fakta Pensjonsvilkaar
pensjonsretten =
  oppfyltNaar
    "vilkåret om pensjonsretten"
    (ledd Tredje)
    (Uttommende (EtterOrdlyden (ledd Tredje)))
    PensjonsvilkaaretOppfylt
    PensjonsvilkaaretIkkeOppfylt
    [ egen .&&. (ingenEktemakeOver67 .||. ektemakens)
    ]
  where
    egen = er (ledd Tredje) "fullt ut nyttar retten sin til pensjon" egenOpplysning NytterFulltUt
    ingenEktemakeOver67 = omskrevet (er (ledd Tredje) "har ingen ektemake over 67 år" ektemakeOpplysning IngenEktemakeOver67)
    ektemakens = er (ledd Tredje) "fullt ut nyttar retten sin til pensjon" ektemakensOpplysning NytterFulltUt

-- | Personkretsen først, så andre ledd og vilkåret om pensjonsretten; det
-- spørres ikke om et ledd som ikke kan endre svaret.
--
-- [Normgrunnlag]: § 3 første ledd
-- [Normgrunnlag]: § 3 andre ledd
-- [Normgrunnlag]: § 3 tredje ledd
stonadsretten :: Fakta -> Samlet Stonadsrett
stonadsretten fakta =
  vurder personkretsen fakta `gitt` \case
    UtenforPersonkretsen -> pure (KanIkkeFaaStonad IkkeIPersonkretsen)
    IPersonkretsen ->
      vurder forsorgdeFamiliemedlemer fakta `gitt` \case
        AvskaaretForFastBusetjing -> pure (KanIkkeFaaStonad ForsorgetFamiliemedlemUtenFastBusetjing)
        IkkeAvskaaretForFastBusetjing ->
          vurder pensjonsretten fakta `gitt` \case
            PensjonsvilkaaretIkkeOppfylt -> pure (KanIkkeFaaStonad PensjonsrettenIkkeNyttetFulltUt)
            PensjonsvilkaaretOppfylt -> pure OppfyllerParagraf3

bosettingOpplysning :: Opplysning Fakta Bosetting
bosettingOpplysning = opplysning "Bosettingen" vis bosettingen
  where
    vis = \case
      RegistrertMedOppholdsloyveSomGirGrunnlagForBusetjing -> "registrert i folkeregisteret med oppholdstillatelse som gir grunnlag for bosetting."
      IkkeBosatt -> "ikke bosatt etter § 3 første ledd andre punktum."

alderOpplysning :: Opplysning Fakta Alder
alderOpplysning = opplysning "Alderen" (\case HarFylt67 -> "har fylt 67 år."; HarIkkeFylt67 -> "har ikke fylt 67 år.") alderen

slektskapOpplysning :: Opplysning Fakta Slektskap
slektskapOpplysning = opplysning "Slektskapet" (\case OppstigendeLinje -> "familiemedlem i oppstigende linje."; AnnetSlektskap -> "annet slektskap.") slektskapet

oppholdsgrunnlagOpplysning :: Opplysning Fakta Oppholdsgrunnlag
oppholdsgrunnlagOpplysning = opplysning "Oppholdsgrunnlaget" (\case ForsorgdAvPersonHer -> "forsørget av en person som oppholder seg her."; AnnetOppholdsgrunnlag -> "annet grunnlag.") oppholdsgrunnlaget

fastBusetjingOpplysning :: Opplysning Fakta FastBusetjing
fastBusetjingOpplysning = opplysning "Løyvet til fast busetjing" (\case HarLoyveTilFastBusetjing -> "gitt."; HarIkkeLoyveTilFastBusetjing -> "ikke gitt.") fastBusetjing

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
  [ BegrepetTasImot (ledd Tredje) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som faktum."
  ]
