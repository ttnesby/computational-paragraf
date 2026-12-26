-- | § 3 fra 2011-01-01 som paragraf, revisjon 2: hvem som kan få stønad, og
-- retten til pensjon prøvd for hver ordning tredje ledd regner opp.
--
-- [Modellbeslutning]: revisjon 1 (@Fra2011_01_01.Paragraf@) tok imot
--   retten til pensjon som én opplysning for alle ordningene. Den står
--   uendret, så et resultat regnet med den kan gjenskapes. Revisjon 2 har én
--   opplysning per ordning (RB-SU-021), og bruker de andre faktatypene fra
--   revisjon 1.
module SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2011_01_01.Revisjon2.Paragraf
  ( Fakta (..),
    Bosetting (..),
    Alder (..),
    Slektskap (..),
    Oppholdsgrunnlag (..),
    FastBusetjing (..),
    Pensjonsrett (..),
    Pensjonsrettene (..),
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
import SupplerendeStonad2005.Kapittel2.Personkrets.Versjoner.Fra2011_01_01.Paragraf (Alder (..), Bosetting (..), Ektemake (..), FastBusetjing (..), Oppholdsgrunnlag (..), Slektskap (..))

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
    slektskapet :: Faktum Slektskap,
    oppholdsgrunnlaget :: Faktum Oppholdsgrunnlag,
    fastBusetjing :: Faktum FastBusetjing,
    egenPensjonsrett :: Pensjonsrettene,
    ektemaken :: Faktum Ektemake,
    ektemakensPensjonsrett :: Pensjonsrettene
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

-- | Retten skal nyttes fullt ut i hver ordning personen har rett i, så lovens
-- «eller» mellom ordningene er «og» mellom vilkårene (RB-SU-021).
pensjonsretten :: Vilkaarsvurdering Fakta Pensjonsvilkaar
pensjonsretten =
  oppfyltNaar
    "vilkåret om pensjonsretten"
    (ledd Tredje)
    (Uttommende (EtterOrdlyden (ledd Tredje)))
    PensjonsvilkaaretOppfylt
    PensjonsvilkaaretIkkeOppfylt
    [ nyttesFulltUt "Stønadstakerens" egenPensjonsrett
        .&&. (ingenEktemakeOver67 .||. nyttesFulltUt "Ektemakens" ektemakensPensjonsrett)
        & regelbeslutning "RB-SU-021"
    ]
  where
    ingenEktemakeOver67 = omskrevet (er (ledd Tredje) "har ingen ektemake over 67 år" ektemakeOpplysning IngenEktemakeOver67)

-- | Retten til pensjon er nyttet fullt ut i folketrygden, i andre norske og
-- i utenlandske ordninger; en ordning uten rett er ikke til hinder.
nyttesFulltUt :: String -> (Fakta -> Pensjonsrettene) -> Vilkaar Fakta
nyttesFulltUt hvem rettene = folketrygden .&&. andreNorske .&&. utenlandske
  where
    folketrygden =
      er (ledd Tredje) "fullt ut nyttar retten sin til pensjon frå folketrygda" iFolketrygden NytterFulltUt
        .||. ingenRett "har ingen rett til pensjon fra folketrygden" iFolketrygden
    andreNorske =
      omskrevet (er (ledd Tredje) "nytter fullt ut retten til pensjon fra andre norske ordninger" iAndreNorske NytterFulltUt)
        .||. ingenRett "har ingen rett til pensjon fra andre norske ordninger" iAndreNorske
    utenlandske =
      omskrevet (er (ledd Tredje) "nytter fullt ut retten til pensjon fra utenlandske ordninger" iUtenlandske NytterFulltUt)
        .||. ingenRett "har ingen rett til pensjon fra utenlandske ordninger" iUtenlandske
    ingenRett tekst o = er (ledd Tredje) tekst o IngenRett & tolket Presiserende "RB-SU-021"
    iFolketrygden = retten "folketrygden" fraFolketrygden
    iAndreNorske = retten "andre norske ordninger" fraAndreNorskeOrdninger
    iUtenlandske = retten "utenlandske ordninger" fraUtenlandskeOrdninger
    retten ordning felt = opplysning (hvem ++ " rett til pensjon fra " ++ ordning) pensjonsrettSomTekst (felt . rettene)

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

ektemakeOpplysning :: Opplysning Fakta Ektemake
ektemakeOpplysning = opplysning "Ektemaken" (\case EktemakeOver67 -> "ektemake over 67 år."; IngenEktemakeOver67 -> "ingen ektemake over 67 år.") ektemaken & medArt (Kvalifisert (tilLovensParagraf 2))

pensjonsrettSomTekst :: Pensjonsrett -> String
pensjonsrettSomTekst = \case
  IngenRett -> "ingen rett."
  NytterFulltUt -> "nyttes fullt ut."
  NytterIkkeFulltUt -> "nyttes ikke fullt ut."

forbindelsene :: [Forbindelse]
forbindelsene =
  [ BegrepetTasImot (ledd Tredje) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som faktum."
  ]
