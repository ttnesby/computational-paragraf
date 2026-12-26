-- | § 3 fra 2016-06-17 som paragraf, revisjon 2: hvem som kan få stønad, og
-- retten til pensjon prøvd for hver ordning fjerde ledd regner opp.
--
-- [Modellbeslutning]: revisjon 1 (@Fra2016_06_17.Paragraf@) tok imot
--   retten til pensjon som én opplysning for alle ordningene. Den står
--   uendret, så et resultat regnet med den kan gjenskapes. Revisjon 2 har én
--   opplysning per ordning (RB-SU-021), og bruker de andre faktatypene fra
--   revisjon 1.
module SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2016_06_17.Revisjon2.Paragraf
  ( Fakta (..),
    Bosetting (..),
    Alder (..),
    Oppholdsgrunnlag (..),
    Slektskap (..),
    Underholdskrav (..),
    Forsorging (..),
    FastBusetjing (..),
    Pensjonsrett (..),
    Pensjonsrettene (..),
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
import SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2016_06_17.Paragraf (Alder (..), Bosetting (..), Ektemake (..), FastBusetjing (..), Forsorging (..), Oppholdsgrunnlag (..), Overgangen (..), Slektskap (..), Underholdskrav (..))
import SupplerendeStonad2005.Maaned (Maaned, maanedAv, maanedSomTekst)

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
    oppholdsgrunnlaget :: Faktum Oppholdsgrunnlag,
    slektskapet :: Faktum Slektskap,
    underholdskravet :: Faktum Underholdskrav,
    -- | stønadsperiodens første måned: ankeret overgangen velger andre ledd
    -- etter (RB-SU-013)
    stonadsperiodenTokTil :: Faktum Maaned,
    forsorgingen :: Faktum Forsorging,
    fastBusetjing :: Faktum FastBusetjing,
    egenPensjonsrett :: Pensjonsrettene,
    ektemaken :: Faktum Ektemake,
    ektemakensPensjonsrett :: Pensjonsrettene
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

ektemakeOpplysning :: Opplysning Fakta Ektemake
ektemakeOpplysning = opplysning "Ektemaken" (\case EktemakeOver67 -> "ektemake over 67 år."; IngenEktemakeOver67 -> "ingen ektemake over 67 år.") ektemaken & medArt (Kvalifisert (tilLovensParagraf 2))

pensjonsrettSomTekst :: Pensjonsrett -> String
pensjonsrettSomTekst = \case
  IngenRett -> "ingen rett."
  NytterFulltUt -> "nyttes fullt ut."
  NytterIkkeFulltUt -> "nyttes ikke fullt ut."

forbindelsene :: [Forbindelse]
forbindelsene =
  [ BegrepetTasImot (ledd Fjerde) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som faktum.",
    BegrepetTasImot (punktum 2 Forste) (TilLoven Utlendingsloven) "Om oppholdstillatelsen er gitt med hjemmel i utlendingsloven, avklares utenfor modellen og tas imot som faktum."
  ]
