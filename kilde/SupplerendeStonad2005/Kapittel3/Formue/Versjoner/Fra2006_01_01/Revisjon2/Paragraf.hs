-- | § 8 fra 2006-01-01 som paragraf, revisjon 2: avslag kan gis når formuen er
-- så stor at det ville være urimelig å gi stønad, og om avslaget gis, er et
-- valg innenfor den adgangen.
--
-- [Modellbeslutning]: revisjon 1 (@Fra2006_01_01.Paragraf@) ga adgangen og
--   lot valget ligge hos klienten. Den står uendret. Revisjon 2 har samme
--   vilkårsvurdering og tar i tillegg imot valget og prøver det mot rammen
--   ("Regel.Kompetanse"). Ingen svar fra revisjon 1 endres.
module SupplerendeStonad2005.Kapittel3.Formue.Versjoner.Fra2006_01_01.Revisjon2.Paragraf
  ( Fakta (..),
    Formuen (..),
    Avslagsadgang (..),
    Avslagsvalg (..),
    avslag,
    avslagsadgangen,
    adgangen,
    avslaget,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Kompetanse
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), normledd, punktumet, tilLovensParagraf)
import SupplerendeStonad2005.Kapittel3.Formue.Versjoner.Fra2006_01_01.Paragraf (Avslagsadgang (..), Formuen (..))

-- | «kan ein gi avslag»: valget saksbehandleren gjør når adgangen finnes.
data Avslagsvalg = GirAvslag | GirIkkeAvslag
  deriving stock (Eq, Ord, Show)

instance Vis Avslagsvalg where
  visning = \case
    GirAvslag -> "avslag gis"
    GirIkkeAvslag -> "avslag gis ikke"

data Fakta = Fakta
  { formuen :: Faktum Formuen,
    -- | valget, med grunnen saksbehandleren oppga; spørres bare om når
    -- adgangen finnes
    avslagsvalget :: Faktum (Valg Avslagsvalg)
  }
  deriving stock (Eq, Show)

punktum :: Int -> Henvisning
punktum n = punktumet n (normledd 8 Forste)

avslag :: Vilkaarsvurdering Fakta Avslagsadgang
avslag =
  oppfyltNaar
    "avslag for formue"
    (punktum 1)
    (Uttommende (EtterOrdlyden (punktum 1)))
    AvslagKanGis
    AvslagKanIkkjeGis
    [ saaStor
    ]
  where
    -- Andre punktum, hva som ikke er formue, ligger i skjønnet klienten tar
    -- med inn ('Formuen').
    saaStor =
      er (punktum 1) "har så stor formue at det ville vere urimeleg å gi supplerande stønad" formueOpplysning SaaStorAtStonadErUrimeleg

-- [Normgrunnlag]: § 8 første ledd
avslagsadgangen :: Fakta -> Samlet Avslagsadgang
avslagsadgangen = vurder avslag

-- | Adgangen til avslag, og rammen: å gi avslag eller la være.
adgangen :: Fakta -> Samlet (Adgang Avslagsvalg)
adgangen fakta = adgang ((== AvslagKanGis) <$> avslagsadgangen fakta) (pure JaNei)

-- | Valget prøvd mot adgangen. Uten adgang spørres det ikke om valget.
avslaget :: Fakta -> Samlet (Utovelse Avslagsvalg)
avslaget fakta = utoev "avslag for formue" (punktum 1) valgOpplysning (adgangen fakta) fakta

formueOpplysning :: Opplysning Fakta Formuen
formueOpplysning = opplysning "Formuen" vis formuen & medArt (Vurdering (punktum 1) Saksbehandler)
  where
    vis = \case
      SaaStorAtStonadErUrimeleg -> "så stor at det ville være urimelig å gi stønad."
      IkkjeSaaStor -> "ikke så stor at det ville være urimelig å gi stønad."

valgOpplysning :: Opplysning Fakta (Valg Avslagsvalg)
valgOpplysning = opplysning "Avslaget" vis avslagsvalget & medArt (Vurdering (punktum 1) Saksbehandler)
  where
    vis (Valg v grunn) = visning v ++ ": " ++ grunn

forbindelsene :: [Forbindelse]
forbindelsene =
  [ BegrepetTasImot (punktum 1) (tilLovensParagraf 2) "Hvem som er ektemake etter § 2 andre ledd, vurderes der; formuen vurderes for søkeren og ektemaken samlet av klienten."
  ]
