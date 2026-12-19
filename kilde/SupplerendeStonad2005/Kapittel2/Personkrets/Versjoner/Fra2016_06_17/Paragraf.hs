-- | § 3 fra 2016-06-17 som paragraf: hvem som kan få stønad, og andre ledd
-- slik det lød fra 2006 for stønadsperioder som tok til før 2016.
module SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2016_06_17.Paragraf
  ( Fakta (..),
    Bosetting (..),
    Alder (..),
    Oppholdsgrunnlag (..),
    Slektskap (..),
    Underholdskrav (..),
    Forsorging (..),
    FastBusetjing (..),
    Pensjonsrett (..),
    Ektemake (..),
    Overgangen (..),
    Personkrets (..),
    Utelukkelse (..),
    FastBusetjingsvilkaar (..),
    Pensjonsvilkaar (..),
    Stonadsrett (..),
    Avslagsgrunn (..),
    lov2015Nr103DelXNr3,
    personkretsen,
    familieinnvandringen,
    overgangen,
    forsorgdeFamiliemedlemer,
    pensjonsretten,
    stonadsretten,
    forbindelsene,
    ektemakeOpplysning,
  )
where

import Data.Function ((&))
import Data.Time.Calendar (fromGregorian)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), Lovhenvisning (..), Rettskilde (..), leddet, normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import Rettskilde.Endringslov (LovId (..), Overgangsbestemmelse, del, iEndringsloven, nr)
import SupplerendeStonad2005.Kapittel2.Personkrets.Resultat (Avslagsgrunn (..), FastBusetjingsvilkaar (..), Pensjonsvilkaar (..), Personkrets (..), Stonadsrett (..), Utelukkelse (..))
import SupplerendeStonad2005.Maaned (Maaned, maanedAv, maanedSomTekst)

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

-- | Om personen fikk oppholdstillatelse fordi hun eller han forsørges av en
-- person som oppholder seg her, avklart av klienten. Spørres bare etter
-- andre ledd slik det lød fra 2006.
data Forsorging = ForsorgdAvPersonHer | IkkeForsorgdAvPersonHer
  deriving stock (Eq, Show)

-- | Om personen har fått løyve til fast busetjing i Noreg, avklart av
-- klienten. Spørres bare etter andre ledd slik det lød fra 2006.
data FastBusetjing = HarLoyveTilFastBusetjing | HarIkkeLoyveTilFastBusetjing
  deriving stock (Eq, Show)

-- | Om retten til pensjon fra folketrygden eller andre norske eller
-- utenlandske ordninger nyttes fullt ut, avklart av klienten.
data Pensjonsrett = NytterFulltUt | NytterIkkeFulltUt
  deriving stock (Eq, Show)

-- | En eventuell ektemake over 67 år etter fjerde ledd. Den som er einsleg,
-- eller har en ektemake som ikke er over 67 år, har ingen.
data Ektemake = EktemakeOver67 | IngenEktemakeOver67
  deriving stock (Eq, Show)

-- | Om stønadsperioden tok til før 2016, så andre ledd slik det lød fra 2006
-- gjelder ut perioden.
data Overgangen = GamleReglar | NyeReglar
  deriving stock (Eq, Show)

data Fakta = Fakta
  { bosettingen :: Faktum Bosetting,
    alderen :: Faktum Alder,
    oppholdsgrunnlaget :: Faktum Oppholdsgrunnlag,
    slektskapet :: Faktum Slektskap,
    underholdskravet :: Faktum Underholdskrav,
    -- | stønadsperiodens første måned: ankeret overgangen velger andre ledd
    -- etter (RB-SU-013)
    stonadsperiodenTokTil :: Faktum Maaned,
    forsorgingen :: Faktum Forsorging,
    fastBusetjing :: Faktum FastBusetjing,
    egenPensjonsrett :: Faktum Pensjonsrett,
    ektemaken :: Faktum Ektemake,
    ektemakensPensjonsrett :: Faktum Pensjonsrett
  }
  deriving stock (Eq, Show)

-- | «… endringene i lov 29. april 2005 nr. 21 om supplerande stønad for
-- personar med kort butid i Noreg trer i kraft 1. januar 2016.» Lest med
-- Prop. 11 L (2015–2016) punkt 5.2.4 (RB-SU-013). Lov 17. juni 2016 nr. 25
-- endret ikke andre ledd, så overgangen består.
lov2015Nr103DelXNr3 :: Overgangsbestemmelse
lov2015Nr103DelXNr3 = iEndringsloven (LovId (fromGregorian 2015 12 18) 103) & del "X" & nr 3

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 3

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 3

-- | En del som står i paragrafen bare etter overgangen.
etterOvergangen :: (Tilleggsbar r) => r -> r
etterOvergangen r = r & etterOvergangsbestemmelse lov2015Nr103DelXNr3 & regelbeslutning "RB-SU-013"

-- | En del etter overgangen, sitert fra andre ledd slik det lød fra 2006.
gammelOrdlyd :: (Tilleggsbar r) => r -> r
gammelOrdlyd r = r & etterOvergangen & medOrdlydFra (fromGregorian 2006 1 1)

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
      begrep
        "busett i Noreg"
        (punktum 2 Forste)
        ( er (punktum 2 Forste) "registrert i folkeregisteret og har norsk statsborgarskap" bosettingOpplysning RegistrertMedNorskStatsborgerskap
            .||. er (punktum 2 Forste) "permanent opphaldsløyve" bosettingOpplysning PermanentOppholdstillatelse
            .||. er (punktum 2 Forste) "mellombels opphaldsløyve som gir grunnlag for permanent opphaldsløyve" bosettingOpplysning MidlertidigOppholdstillatelseSomGirGrunnlagForPermanent
        )
    fylt67 = er (punktum 1 Forste) "har fylt 67 år" alderOpplysning HarFylt67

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

tokTilFoer2016 :: Vilkaar Fakta
tokTilFoer2016 =
  sammenligningI (ledd Andre) "stønadsperioden tok til før 2016" (stonadsperiodenOpplysning `erMindreEnn` konstant maanedSomTekst (maanedAv (fromGregorian 2016 1 1)))
    & tolket Presiserende "RB-SU-013"

-- | Overgangen: om andre ledd slik det lød fra 2006 gjelder for
-- stønadsperioden.
overgangen :: Vilkaarsvurdering Fakta Overgangen
overgangen =
  oppfyltNaar
    "overgangen"
    (ledd Andre)
    (Uttommende (EtterOrdlyden (ledd Andre)))
    GamleReglar
    NyeReglar
    [ staarI (punktum 1 Andre) tokTilFoer2016
        & etterOvergangen
    ]
    & etterOvergangen

-- | Andre ledd slik det lød fra 2006, for en stønadsperiode som tok til før
-- 2016: et forsørget familiemedlem i oppstigende linje kan bare få stønad
-- etter løyve til fast busetjing.
forsorgdeFamiliemedlemer :: Vilkaarsvurdering Fakta FastBusetjingsvilkaar
forsorgdeFamiliemedlemer =
  oppfyltNaar
    "forsørgde familiemedlemmer"
    (ledd Andre)
    (Uttommende (EtterOrdlyden (ledd Andre)))
    AvskaaretForFastBusetjing
    IkkeAvskaaretForFastBusetjing
    [ staarI (punktum 1 Andre) (oppstigande .&&. forsorgd .&&. ikke fastBusetjingen .&&. tokTilFoer2016)
        & gammelOrdlyd
    ]
    & gammelOrdlyd
  where
    oppstigande = er (ledd Andre) "Familiemedlemer i oppstigande linje" slektskapOpplysning OppstigendeLinje
    forsorgd = er (ledd Andre) "har fått opphaldsløyve av di dei er forsørgde av personar som oppheld seg her" forsorgingOpplysning ForsorgdAvPersonHer
    fastBusetjingen = er (ledd Andre) "har fått løyve til fast busetjing i Noreg" fastBusetjingOpplysning HarLoyveTilFastBusetjing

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

-- | Personkretsen først, så andre ledd og vilkåret om pensjonsretten; det
-- spørres ikke om et ledd som ikke kan endre svaret. Stønadsperioden spørres
-- det bare om når andre ledd ellers ville avskåret retten, eller når andre
-- ledd slik det lød fra 2006 kan gjøre det.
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
        IkkeUtelukket -> gammeltAndreLedd
        UtelukketVedFamilieinnvandring ->
          vurder overgangen fakta `gitt` \case
            NyeReglar -> pure (KanIkkeFaaStonad FamilieinnvandringMedUnderholdskrav)
            GamleReglar -> gammeltAndreLedd
  where
    gammeltAndreLedd =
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
      RegistrertMedNorskStatsborgerskap -> "registrert i folkeregisteret med norsk statsborgerskap."
      PermanentOppholdstillatelse -> "permanent oppholdstillatelse."
      MidlertidigOppholdstillatelseSomGirGrunnlagForPermanent -> "midlertidig oppholdstillatelse som gir grunnlag for permanent oppholdstillatelse."
      IkkeBosatt -> "ikke bosatt etter § 3 første ledd andre punktum."

alderOpplysning :: Opplysning Fakta Alder
alderOpplysning = opplysning "Alderen" (\case HarFylt67 -> "har fylt 67 år."; HarIkkeFylt67 -> "har ikke fylt 67 år.") alderen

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

stonadsperiodenOpplysning :: Opplysning Fakta Maaned
stonadsperiodenOpplysning = opplysning "Stønadsperioden tok til" (\m -> maanedSomTekst m ++ ".") stonadsperiodenTokTil

forsorgingOpplysning :: Opplysning Fakta Forsorging
forsorgingOpplysning = opplysning "Forsørgingen" (\case ForsorgdAvPersonHer -> "forsørget av en person som oppholder seg her."; IkkeForsorgdAvPersonHer -> "ikke forsørget av en person som oppholder seg her.") forsorgingen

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
  [ BegrepetTasImot (ledd Fjerde) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som faktum.",
    BegrepetTasImot (punktum 2 Forste) (TilLoven Utlendingsloven) "Om oppholdstillatelsen er gitt med hjemmel i utlendingsloven, avklares utenfor modellen og tas imot som faktum."
  ]
