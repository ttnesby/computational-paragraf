-- | § 7 fra 2006-01-01 som paragraf: om stønad gis, og stønaden som
-- differansen mellom full stønad og inntektsgrunnlaget.
module SupplerendeStonad2005.Kapittel3.Utmaaling.Versjoner.Fra2006_01_01.Paragraf
  ( Fakta (..),
    Rett (..),
    Supplerendestonad (..),
    rett,
    stonad,
    supplerendeStonad,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), normledd, punktumet, tilLovensParagraf)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadVerdi)
import SupplerendeStonad2005.Kapittel3.Inntekt (Inntektsgrunnlag, inntektsgrunnlagVerdi)
import SupplerendeStonad2005.Kapittel3.Utmaaling.Resultat (Rett (..), Supplerendestonad (..))
import SupplerendeStonad2005.Typer (Kroner (..))

data Fakta = Fakta
  { fullStonaden :: Faktum FullSupplerendeStonad,
    inntektsgrunnlaget :: Faktum Inntektsgrunnlag
  }
  deriving stock (Eq, Show)

punktum :: Int -> Henvisning
punktum n = punktumet n (normledd 7 Forste)

rett :: Vilkaarsvurdering Fakta Rett
rett =
  oppfyltNaar
    "rett"
    (punktum 1)
    (Uttommende (EtterOrdlyden (punktum 1)))
    HarRett
    HarIkkeRett
    [ fullStonadHoyereEnnInntekten
    ]
  where
    fullStonadHoyereEnnInntekten =
      sammenligningI (punktum 1) "full supplerande stønad etter § 5 er høgare enn inntektsgrunnlaget etter § 6" (differansen `erStorreEnn` konstant visning (Kroner 0))
        & sitert

stonad :: Storrelse Fakta Kroner
stonad =
  storrelse "stønad" $
    regelBeregnet (punktum 2) alltid "differansen mellom desse beløpa" differansen

-- [Normgrunnlag]: § 7 første ledd
supplerendeStonad :: Fakta -> Samlet Supplerendestonad
supplerendeStonad fakta =
  vurder rett fakta `gitt` \case
    HarIkkeRett -> pure IkkeGitt
    HarRett ->
      Gitt
        <$> lesFakta (anvendendeBestemmelse fullStonadEtterParagraf5) (anvendtStorrelse fullStonadEtterParagraf5) fullStonadOpplysning fakta
        <*> lesFakta (anvendendeBestemmelse inntektsgrunnlagetEtterParagraf6) (anvendtStorrelse inntektsgrunnlagetEtterParagraf6) inntektOpplysning fakta
        <*> fastsett stonad fakta

differansen :: Opplysning Fakta Kroner
differansen = (-) <$> fullStonadKroner <*> inntektKroner

fullStonadOpplysning :: Opplysning Fakta FullSupplerendeStonad
fullStonadOpplysning = anvendtOpplysning fullStonadEtterParagraf5 ((++ ".") . visning . fullStonadVerdi) fullStonaden

inntektOpplysning :: Opplysning Fakta Inntektsgrunnlag
inntektOpplysning = anvendtOpplysning inntektsgrunnlagetEtterParagraf6 ((++ ".") . visning . inntektsgrunnlagVerdi) inntektsgrunnlaget

fullStonadKroner :: Opplysning Fakta Kroner
fullStonadKroner = fullStonadVerdi <$> fullStonadOpplysning

inntektKroner :: Opplysning Fakta Kroner
inntektKroner = inntektsgrunnlagVerdi <$> inntektOpplysning

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender fullStonadEtterParagraf5,
    Anvender inntektsgrunnlagetEtterParagraf6
  ]

fullStonadEtterParagraf5 :: Anvendelse
fullStonadEtterParagraf5 = Anvendelse (punktum 1) (tilLovensParagraf 5) EtterHenvisningen "full supplerende stønad" "Full supplerende stønad"

inntektsgrunnlagetEtterParagraf6 :: Anvendelse
inntektsgrunnlagetEtterParagraf6 = Anvendelse (punktum 1) (tilLovensParagraf 6) EtterHenvisningen "inntektsgrunnlag" "Inntektsgrunnlaget"
