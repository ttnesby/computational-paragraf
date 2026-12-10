-- | § 8 fra 2006-01-01 som paragraf: avslag kan gis når formuen er så stor at
-- det ville være urimelig å gi stønad.
module SupplerendeStonad2005.Kapittel3.Formue.Versjoner.Fra2006_01_01.Paragraf
  ( Fakta (..),
    Formuen (..),
    Avslagsadgang (..),
    avslag,
    avslagsadgangen,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), normledd, punktumet, tilLovensParagraf)

-- | Om søkerens eller ektemakens formue er så stor at det ville være urimelig
-- å gi stønad, når vanlig bolig og vanlige ting til daglig bruk holdes
-- utenfor.
--
-- [Normgrunnlag]: § 8 første ledd andre punktum
-- [Avgrensning]: vurderingen er skjønn, og hvor stor formue som gjør stønad
--   urimelig, avgjøres av klienten; modellen tar imot svaret.
data Formuen = SaaStorAtStonadErUrimeleg | IkkjeSaaStor
  deriving stock (Eq, Show)

-- | «kan ein gi avslag»: adgangen til avslag, ikke avslaget selv.
--
-- [Avgrensning]: om adgangen brukes, er klientens avgjørelse.
data Avslagsadgang = AvslagKanGis | AvslagKanIkkjeGis
  deriving stock (Eq, Show)

newtype Fakta = Fakta
  { formuen :: Faktum Formuen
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

formueOpplysning :: Opplysning Fakta Formuen
formueOpplysning = opplysning "Formuen" vis formuen & medArt (Vurdering (punktum 1) Saksbehandler)
  where
    vis = \case
      SaaStorAtStonadErUrimeleg -> "så stor at det ville være urimelig å gi stønad."
      IkkjeSaaStor -> "ikke så stor at det ville være urimelig å gi stønad."

forbindelsene :: [Forbindelse]
forbindelsene =
  [ BegrepetTasImot (punktum 1) (tilLovensParagraf 2) "Hvem som er ektemake etter § 2 andre ledd, vurderes der; formuen vurderes for søkeren og ektemaken samlet av klienten."
  ]
