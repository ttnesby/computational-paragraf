-- | § 6 fra 2006-01-01 som paragraf: inntektsgrunnlaget av stønadstakerens og
-- ektemakens inntekt.
module SupplerendeStonad2005.Kapittel3.Inntekt.Versjoner.Fra2006_01_01.Paragraf
  ( Fakta (..),
    Ektemake (..),
    Inntektsart (..),
    Inntekt (..),
    egenInntekt,
    ektemakensInntekt,
    inntektsgrunnlaget,
    forbindelsene,
    ektemakeOpplysning,
    bokstavC,
  )
where

import Data.Function ((&))
import Data.List (intercalate)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadVerdi)
import SupplerendeStonad2005.Kapittel3.Inntekt (Inntektsbelop, Inntektsgrunnlag, delenSomOverstigerFullStonad, ingenInntekt, inntektsgrunnlagAv, summen)

-- | Ektemaken slik andre ledd skiller dem, avklart av klienten. Stønadstakeren
-- har fylt 67 år (§ 3), så en ektemake over 67 år betyr at begge har fylt 67.
data Ektemake = IngenEktemake | EktemakeUnder67 | EktemakeHarFylt67
  deriving stock (Eq, Show)

-- | Inntektsartene i første ledd, bokstav a til e. Lista er uttømmende: en
-- inntekt som ikke er en av dem, kan ikke oppgis.
--
-- [Normgrunnlag]: § 6 første ledd
-- [Regelbeslutning]: RB-SU-002
data Inntektsart
  = -- | a. arbeidsinntekt
    Arbeidsinntekt
  | -- | b. pensjon fra folketrygden
    PensjonFraFolketrygden
  | -- | c. andre norske offentlige eller private pensjoner
    AnnenNorskPensjon
  | -- | d. utenlandske offentlige eller private pensjoner
    UtenlandskPensjon
  | -- | e. kapitalinntekter
    Kapitalinntekt
  deriving stock (Eq, Show, Enum, Bounded)

-- | Én inntekt: arten og årsbeløpet.
data Inntekt = Inntekt Inntektsart Inntektsbelop
  deriving stock (Eq, Show)

data Fakta = Fakta
  { ektemaken :: Faktum Ektemake,
    stonadstakerensInntekter :: Faktum [Inntekt],
    ektemakensInntekter :: Faktum [Inntekt],
    -- | Full stønad etter § 5 første ledd bokstav c, slik § 5 fastsatte den på
    -- datoen: et antall ganger grunnbeløpet, som endret seg i 2008, 2009,
    -- 2010 og 2011 uten at § 6 gjorde det
    fullStonadBokstavC :: Faktum FullSupplerendeStonad
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 6

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 6

egenInntekt :: Storrelse Fakta Inntektsbelop
egenInntekt =
  storrelse "stønadstakerens inntekt" $
    regelBeregnet (ledd Forste) alltid "inntekt hos stønadstakeren" (summen . map belopet <$> egne)
      & omskrevet

ektemakensInntekt :: Storrelse Fakta Inntektsbelop
ektemakensInntekt =
  storrelse "ektemakens inntekt" $
    regelBeregnet (punktum 1 Andre) alltid "inntekt hos ektemaken" (summen . map belopet <$> ektemakens)
      & omskrevet
      & medUnntak
        [ regel (punktum 1 Andre) utenEktemake "ingen inntekt hos ektemaken" ingenInntekt
            & merket "uten ektemake"
            & omskrevet,
          regelBeregnet (punktum 2 Andre) beggeHarFylt67 "med den delen som overstig full supplerande stønad etter § 5 første leddet bokstav c" (delenSomOverstigerFullStonad <$> bokstavC <*> ektemakensSum)
        ]
  where
    utenEktemake = omskrevet (vilkaar "stønadstakeren har ingen ektemake" ektemakeOpplysning (== IngenEktemake))
    beggeHarFylt67 = er (punktum 2 Andre) "begge ektemakane har fylt 67 år" ektemakeOpplysning EktemakeHarFylt67
    ektemakensSum = summen . map belopet <$> ektemakens

-- [Normgrunnlag]: § 6 første ledd
inntektsgrunnlaget :: Fakta -> Samlet Inntektsgrunnlag
inntektsgrunnlaget fakta =
  (\egen hosEktemaken -> inntektsgrunnlagAv (summen [egen, hosEktemaken]))
    <$> fastsett egenInntekt fakta
    <*> fastsett ektemakensInntekt fakta

belopet :: Inntekt -> Inntektsbelop
belopet (Inntekt _ b) = b

ektemakeOpplysning :: Opplysning Fakta Ektemake
ektemakeOpplysning = opplysning "Ektemaken" visEktemake ektemaken & medArt (Kvalifisert (tilLovensParagraf 2))
  where
    visEktemake = \case
      IngenEktemake -> "ingen."
      EktemakeUnder67 -> "har ikke fylt 67 år."
      EktemakeHarFylt67 -> "har fylt 67 år."

egne :: Opplysning Fakta [Inntekt]
egne = opplysning "Stønadstakerens inntekter" inntekterSomTekst stonadstakerensInntekter

ektemakens :: Opplysning Fakta [Inntekt]
ektemakens = opplysning "Ektemakens inntekter" inntekterSomTekst ektemakensInntekter

bokstavC :: Opplysning Fakta FullSupplerendeStonad
bokstavC = anvendtOpplysning fullStonadBokstavCAnvendt (\f -> kronerSomTekst (fullStonadVerdi f) ++ " kroner.") fullStonadBokstavC

inntekterSomTekst :: [Inntekt] -> String
inntekterSomTekst = \case
  [] -> "ingen."
  inntekter -> intercalate ", " [artSomTekst art ++ " " ++ visning b | Inntekt art b <- inntekter] ++ "."
  where
    artSomTekst = \case
      Arbeidsinntekt -> "arbeidsinntekt"
      PensjonFraFolketrygden -> "pensjon fra folketrygden"
      AnnenNorskPensjon -> "annen norsk pensjon"
      UtenlandskPensjon -> "utenlandsk pensjon"
      Kapitalinntekt -> "kapitalinntekt"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender fullStonadBokstavCAnvendt,
    BegrepetTasImot (punktum 1 Andre) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som faktum."
  ]

-- | Full stønad etter § 5 første ledd bokstav c: beløpet andre ledd andre
-- punktum leser.
fullStonadBokstavCAnvendt :: Anvendelse
fullStonadBokstavCAnvendt = Anvendelse (punktum 2 Andre) (tilLovensParagraf 5) EtterHenvisningen "full stønad etter første ledd bokstav c" "Full stønad etter § 5 første ledd bokstav c"
