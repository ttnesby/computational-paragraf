-- | § 6 fra 2016-06-17 som paragraf: inntektsgrunnlaget av stønadstakerens og
-- ektemakens inntekt.
module SupplerendeStonad2005.Kapittel3.Inntekt.Versjoner.Fra2016_06_17.Paragraf
  ( Fakta (..),
    Ektemake (..),
    Inntektsart (..),
    Inntekt (..),
    egenInntekt,
    ektemakensInntekt,
    inntektsgrunnlaget,
    forbindelsene,
    ektemakeOpplysning,
    bokstavB,
  )
where

import Data.Function ((&))
import Data.List (intercalate)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.Inntekt (Inntektsbelop, Inntektsgrunnlag, delenSomOverstiger, ingenInntekt, inntektsgrunnlagAv, summen)
import SupplerendeStonad2005.Satser (MinstePensjonsnivaa, Satsbelop, minstePensjonsnivaaOrdinaer, satsbelopVerdi)

-- | Ektemaken slik første ledd skiller dem, avklart av klienten.
-- Stønadstakeren har fylt 67 år (§ 3), så en ektemake over 67 år betyr at
-- begge har fylt 67.
data Ektemake = IngenEktemake | EktemakeUnder67 | EktemakeHarFylt67
  deriving stock (Eq, Show)

-- | Inntektsartene i andre ledd, bokstav a til e. Lista er uttømmende: en
-- inntekt som ikke er en av dem, kan ikke oppgis.
--
-- [Normgrunnlag]: § 6 andre ledd
-- [Regelbeslutning]: RB-SU-002
data Inntektsart
  = -- | a. arbeidsinntekt
    Arbeidsinntekt
  | -- | b. pensjon og andre ytelser fra folketrygden til livsopphold
    PensjonOgYtelseFraFolketrygden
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
    minstePensjonsnivaaet :: Faktum MinstePensjonsnivaa
  }
  deriving stock (Eq, Show)

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 6

egenInntekt :: Storrelse Fakta Inntektsbelop
egenInntekt =
  storrelse "stønadstakerens inntekt" $
    regelBeregnet (punktum 1 Forste) alltid "inntekt hos stønadstakaren sjølv" (summen . map belopet <$> egne)

ektemakensInntekt :: Storrelse Fakta Inntektsbelop
ektemakensInntekt =
  storrelse "ektemakens inntekt" $
    regelBeregnet (punktum 1 Forste) alltid "inntekt hos ektemaken" (summen . map belopet <$> ektemakens)
      & omskrevet
      & medUnntak
        [ regel (punktum 1 Forste) utenEktemake "ingen inntekt hos ektemaken" ingenInntekt
            & merket "uten ektemake"
            & omskrevet,
          regelBeregnet (punktum 2 Forste) beggeHarFylt67 "med den delen som overstig full supplerande stønad etter § 5 bokstav b" (delenSomOverstiger <$> bokstavB <*> ektemakensSum)
        ]
  where
    utenEktemake = omskrevet (vilkaar "stønadstakeren har ingen ektemake" ektemakeOpplysning (== IngenEktemake))
    beggeHarFylt67 = er (punktum 2 Forste) "begge ektemakane har fylt 67 år" ektemakeOpplysning EktemakeHarFylt67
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

bokstavB :: Opplysning Fakta Satsbelop
bokstavB = anvendtOpplysning fullStonadBokstavB (\s -> kronerSomTekst (satsbelopVerdi s) ++ " kroner.") (fmap minstePensjonsnivaaOrdinaer . minstePensjonsnivaaet)

inntekterSomTekst :: [Inntekt] -> String
inntekterSomTekst = \case
  [] -> "ingen."
  inntekter -> intercalate ", " [artSomTekst art ++ " " ++ visning b | Inntekt art b <- inntekter] ++ "."
  where
    artSomTekst = \case
      Arbeidsinntekt -> "arbeidsinntekt"
      PensjonOgYtelseFraFolketrygden -> "pensjon eller ytelse fra folketrygden"
      AnnenNorskPensjon -> "annen norsk pensjon"
      UtenlandskPensjon -> "utenlandsk pensjon"
      Kapitalinntekt -> "kapitalinntekt"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender fullStonadBokstavB,
    BegrepetTasImot (punktum 1 Forste) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som faktum."
  ]

-- | Full stønad etter § 5 bokstav b er minste pensjonsnivå med ordinær sats;
-- det er beløpet første ledd andre punktum leser.
fullStonadBokstavB :: Anvendelse
fullStonadBokstavB = Anvendelse (punktum 2 Forste) (tilLovensParagraf 5) EtterHenvisningen "full stønad etter bokstav b" "Full stønad etter § 5 bokstav b"
