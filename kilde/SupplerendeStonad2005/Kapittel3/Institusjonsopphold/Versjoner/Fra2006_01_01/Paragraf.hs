-- | § 12 fra 2006-01-01 som paragraf: ingen rett når et opphold i institusjon
-- eller fengsel har vart en kalendermåned utover innleggelsesmåneden.
module SupplerendeStonad2005.Kapittel3.Institusjonsopphold.Versjoner.Fra2006_01_01.Paragraf
  ( Fakta (..),
    Opphold (..),
    Dekning (..),
    Utskrivning (..),
    BortfallVedOpphold (..),
    Oppholdsvurdering (..),
    bortfall,
    oppholdsvurderingen,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd)
import SupplerendeStonad2005.Kapittel3.Institusjonsopphold.Resultat (BortfallVedOpphold (..), Oppholdsvurdering (..))
import SupplerendeStonad2005.Maaned (Maaned, maanedSomTekst, plussMaaneder)

-- | Oppholdet: i institusjon eller i fengsel, med innleggelsesmåneden.
data Opphold = IInstitusjon Maaned | IFengsel Maaned
  deriving stock (Eq, Show)

-- | Om oppholdet i institusjon dekkes av det offentlige, avklart av
-- klienten.
--
-- [Avgrensning]: om et opphold som bare delvis dekkes av det offentlige,
--   var «dekt av det offentlege» før 2016, avgjøres av klienten; lov 18.
--   desember 2015 nr. 103 la til «heilt eller delvis».
data Dekning = DekketAvDetOffentlige | IkkeDekketAvDetOffentlige
  deriving stock (Eq, Show)

-- | Om personen er skrevet ut, og i hvilken måned.
data Utskrivning = IkkeUtskrevet | UtskrevetI Maaned
  deriving stock (Eq, Show)

data Fakta = Fakta
  { oppholdet :: Faktum Opphold,
    dekningen :: Faktum Dekning,
    utskrivningen :: Faktum Utskrivning
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 12

bortfall :: Vilkaarsvurdering Fakta BortfallVedOpphold
bortfall =
  oppfyltNaar
    "bortfall ved opphold"
    (ledd Forste)
    (Uttommende (EtterOrdlyden (ledd Forste)))
    OppholdetGirBortfall
    IkkeBortfallVedOpphold
    [ iInstitusjon .&&. offentligDekket .&&. varerUtover,
      staarI (ledd Andre) (iFengsel .&&. varerUtover)
    ]
    & regelbeslutning "RB-SU-006"
  where
    iInstitusjon = sitert (vilkaarI (ledd Forste) "innlagde i institusjon" oppholdOpplysning (\case IInstitusjon _ -> True; IFengsel _ -> False))
    iFengsel = sitert (vilkaarI (ledd Andre) "opphald i fengsel" oppholdOpplysning (\case IFengsel _ -> True; IInstitusjon _ -> False))
    offentligDekket = er (ledd Forste) "vert dekt av det offentlege" dekningOpplysning DekketAvDetOffentlige
    varerUtover =
      sitert . vilkaarI (ledd Forste) "opphaldet har vara i ein kalendermånad utover den månaden då han eller ho vart innlagt" ((,) <$> oppholdOpplysning <*> utskrivningOpplysning) $ \(opphold, utskrivning) ->
        case utskrivning of
          IkkeUtskrevet -> True
          UtskrevetI m -> m >= bortfallsmaaned opphold

-- | Den første måneden uten rett: måneden etter kalendermåneden utover
-- innleggelsesmåneden.
bortfallsmaaned :: Opphold -> Maaned
bortfallsmaaned = \case
  IInstitusjon m -> plussMaaneder 2 m
  IFengsel m -> plussMaaneder 2 m

-- [Normgrunnlag]: § 12 første ledd
-- [Normgrunnlag]: § 12 andre ledd
oppholdsvurderingen :: Fakta -> Samlet Oppholdsvurdering
oppholdsvurderingen fakta =
  vurder bortfall fakta `gitt` \case
    IkkeBortfallVedOpphold -> pure OppholdetGirIkkeBortfall
    OppholdetGirBortfall -> IngenRettFraOgMed . bortfallsmaaned <$> lesFakta (ledd Forste) "Oppholdet" oppholdOpplysning fakta

oppholdOpplysning :: Opplysning Fakta Opphold
oppholdOpplysning = opplysning "Oppholdet" vis oppholdet
  where
    vis = \case
      IInstitusjon m -> "innlagt i institusjon i " ++ maanedSomTekst m ++ "."
      IFengsel m -> "i fengsel fra " ++ maanedSomTekst m ++ "."

dekningOpplysning :: Opplysning Fakta Dekning
dekningOpplysning = opplysning "Dekningen" (\case DekketAvDetOffentlige -> "dekkes av det offentlige."; IkkeDekketAvDetOffentlige -> "dekkes ikke av det offentlige.") dekningen

utskrivningOpplysning :: Opplysning Fakta Utskrivning
utskrivningOpplysning = opplysning "Utskrivningen" (\case IkkeUtskrevet -> "ikke utskrevet."; UtskrevetI m -> "utskrevet i " ++ maanedSomTekst m ++ ".") utskrivningen

forbindelsene :: [Forbindelse]
forbindelsene = []
