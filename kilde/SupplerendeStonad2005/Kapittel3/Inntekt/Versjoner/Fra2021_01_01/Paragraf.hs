-- | § 6 fra 2021-01-01 som paragraf: inntektsgrunnlaget av stønadstakerens og
-- ektemakens inntekt.
module SupplerendeStonad2005.Kapittel3.Inntekt.Versjoner.Fra2021_01_01.Paragraf
  ( Fakta (..),
    Stonadstaker (..),
    Ektemake (..),
    Inntektsart (..),
    Inntekt (..),
    egenInntekt,
    ektemakensInntekt,
    inntektsgrunnlaget,
    forbindelsene,
  )
where

import Data.Function ((&))
import Data.List (intercalate)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), Lovhenvisning (..), Rettskilde (..), bokstaven, leddet, normledd, punktumet, tilFtrlParagraf, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.Inntekt (Inntektsbelop, Inntektsgrunnlag, delenSomOverstiger, hoyesteAv, ingenInntekt, inntektsgrunnlagAv, summen)
import SupplerendeStonad2005.Satser (Garantipensjonsnivaa, MinsteUforetrygd, Satsbelop, garantipensjonOrdinaer, satsbelopVerdi, uforetrygdOrdinaer)

-- | Hvem stønaden er til; fjerde ledd gjelder den uføre flyktningen.
data Stonadstaker = HarFylt67 | UforFlyktning
  deriving stock (Eq, Show)

-- | Ektemaken slik første og andre ledd skiller dem, avklart av klienten.
data Ektemake = IngenEktemake | EktemakeUnder67 | EktemakeHarFylt67 | EktemakeErUforFlyktning
  deriving stock (Eq, Show)

-- | Inntektsartene i tredje ledd, bokstav a til f. Lista er uttømmende: en
-- inntekt som ikke er en av dem, kan ikke oppgis.
--
-- [Normgrunnlag]: § 6 tredje ledd
-- [Regelbeslutning]: RB-SU-002
data Inntektsart
  = -- | a. arbeidsinntekt
    Arbeidsinntekt
  | -- | b. pensjon, uføretrygd og andre ytelser fra folketrygden til livsopphold
    YtelseFraFolketrygden
  | -- | c. introduksjonsstønad, kvalifiseringsstønad, kontantstøtte og bidrag etter ekteskapsloven
    IntroduksjonsstonadMv
  | -- | d. andre norske offentlige eller private pensjoner og ytelser til livsopphold
    AnnenNorskPensjonEllerYtelse
  | -- | e. kapitalinntekter
    Kapitalinntekt
  | -- | f. tilsvarende inntekter eller ytelser fra utlandet
    TilsvarendeFraUtlandet
  deriving stock (Eq, Show, Enum, Bounded)

-- | Én inntekt: arten og årsbeløpet.
data Inntekt = Inntekt Inntektsart Inntektsbelop
  deriving stock (Eq, Show)

data Fakta = Fakta
  { stonadstakeren :: Faktum Stonadstaker,
    ektemaken :: Faktum Ektemake,
    stonadstakerensInntekter :: Faktum [Inntekt],
    ektemakensInntekter :: Faktum [Inntekt],
    -- | Forventet inntekt etter uførhet, folketrygdloven § 12-9 tredje ledd
    forventetInntekt :: Faktum Inntektsbelop,
    garantipensjonsnivaaet :: Faktum Garantipensjonsnivaa,
    minsteUforetrygden :: Faktum MinsteUforetrygd
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 6

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 6

bokstav :: Char -> Ledd -> Henvisning
bokstav b = bokstaven b . normledd 6

egenInntekt :: Storrelse Fakta Inntektsbelop
egenInntekt =
  storrelse "stønadstakerens inntekt" $
    regelBeregnet (ledd Forste) alltid "inntekt hos stønadstakaren sjølv" (summen . map belopet <$> egne)
      & medUnntak
        [ regelBeregnet (ledd Fjerde) erUforFlyktning "arbeidsinntekt ikkje setjast lågare enn forventa inntekt etter uførheit" (medForventetInntekt <$> egne <*> forventetOpplysning)
            & regelbeslutning "RB-SU-001"
        ]
  where
    erUforFlyktning = er (ledd Fjerde) "uføre flyktningar" stonadstakerOpplysning UforFlyktning
    medForventetInntekt inntekter forventet =
      summen (hoyesteAv forventet (summen [b | Inntekt Arbeidsinntekt b <- inntekter]) : [b | Inntekt art b <- inntekter, art /= Arbeidsinntekt])

ektemakensInntekt :: Storrelse Fakta Inntektsbelop
ektemakensInntekt =
  storrelse "ektemakens inntekt" $
    regelBeregnet (ledd Forste) alltid "inntekt hos ektemaken" (summen . map belopet <$> ektemakens)
      & omskrevet
      & medUnntak
        [ regel (ledd Forste) utenEktemake "ingen inntekt hos ektemaken" ingenInntekt
            & merket "uten ektemake"
            & omskrevet,
          regelBeregnet (punktum 1 Andre) (ektemaken' EktemakeHarFylt67 "ektemaken har fylt 67 år") "med den delen som overstig full supplerande stønad etter § 5 første leddet bokstav b" (delenSomOverstiger <$> forsteLeddB <*> ektemakensSum),
          regelBeregnet (punktum 2 Andre) (ektemaken' EktemakeErUforFlyktning "ektemaken er ufør flyktning") "med den delen som overstig full supplerande stønad etter § 5 andre leddet bokstav b" (delenSomOverstiger <$> andreLeddB <*> ektemakensSum)
        ]
  where
    utenEktemake = omskrevet (vilkaar "stønadstakeren har ingen ektemake" ektemakeOpplysning (== IngenEktemake))
    ektemaken' e beskrivelse = er (ledd Andre) beskrivelse ektemakeOpplysning e
    ektemakensSum = summen . map belopet <$> ektemakens

-- [Normgrunnlag]: § 6 første ledd
inntektsgrunnlaget :: Fakta -> Samlet Inntektsgrunnlag
inntektsgrunnlaget fakta =
  (\egen hosEktemaken -> inntektsgrunnlagAv (summen [egen, hosEktemaken]))
    <$> fastsett egenInntekt fakta
    <*> fastsett ektemakensInntekt fakta

belopet :: Inntekt -> Inntektsbelop
belopet (Inntekt _ b) = b

stonadstakerOpplysning :: Opplysning Fakta Stonadstaker
stonadstakerOpplysning = opplysning "Stønadstakeren" (\case HarFylt67 -> "har fylt 67 år."; UforFlyktning -> "er ufør flyktning.") stonadstakeren

ektemakeOpplysning :: Opplysning Fakta Ektemake
ektemakeOpplysning = opplysning "Ektemaken" visEktemake ektemaken & medArt (Kvalifisert (tilLovensParagraf 2))
  where
    visEktemake = \case
      IngenEktemake -> "ingen."
      EktemakeUnder67 -> "har ikke fylt 67 år og er ikke ufør flyktning."
      EktemakeHarFylt67 -> "har fylt 67 år."
      EktemakeErUforFlyktning -> "er ufør flyktning."

egne :: Opplysning Fakta [Inntekt]
egne = opplysning "Stønadstakerens inntekter" inntekterSomTekst stonadstakerensInntekter

ektemakens :: Opplysning Fakta [Inntekt]
ektemakens = opplysning "Ektemakens inntekter" inntekterSomTekst ektemakensInntekter

forventetOpplysning :: Opplysning Fakta Inntektsbelop
forventetOpplysning = opplysning "Forventet inntekt etter uførhet" ((++ ".") . visning) forventetInntekt

forsteLeddB :: Opplysning Fakta Satsbelop
forsteLeddB = anvendtOpplysning fullStonadForsteLeddB ((++ ".") . kroner) (fmap garantipensjonOrdinaer . garantipensjonsnivaaet)

andreLeddB :: Opplysning Fakta Satsbelop
andreLeddB = anvendtOpplysning fullStonadAndreLeddB ((++ ".") . kroner) (fmap uforetrygdOrdinaer . minsteUforetrygden)

kroner :: Satsbelop -> String
kroner s = kronerSomTekst (satsbelopVerdi s) ++ " kroner"

inntekterSomTekst :: [Inntekt] -> String
inntekterSomTekst = \case
  [] -> "ingen."
  inntekter -> intercalate ", " [artSomTekst art ++ " " ++ visning b | Inntekt art b <- inntekter] ++ "."
  where
    artSomTekst = \case
      Arbeidsinntekt -> "arbeidsinntekt"
      YtelseFraFolketrygden -> "ytelse fra folketrygden"
      IntroduksjonsstonadMv -> "introduksjonsstønad, kvalifiseringsstønad, kontantstøtte eller bidrag"
      AnnenNorskPensjonEllerYtelse -> "annen norsk pensjon eller ytelse"
      Kapitalinntekt -> "kapitalinntekt"
      TilsvarendeFraUtlandet -> "tilsvarende fra utlandet"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender fullStonadForsteLeddB,
    Anvender fullStonadAndreLeddB,
    BegrepetTasImot (ledd Fjerde) (tilFtrlParagraf 12 9) "Forventet inntekt etter uførhet fastsettes etter folketrygdloven § 12-9 tredje ledd og tas imot som inndata.",
    BegrepetTasImot (ledd Forste) (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som faktum.",
    BegrepetTasImot (bokstav 'c' Tredje) (TilLoven Ekteskapsloven) "Bidrag etter ekteskapsloven avklares utenfor modellen og tas imot som inntekt.",
    BegrepetTasImot (punktum 2 Andre) (tilLovensBegrep 2 "ufør flyktning") "Om ektemaken er ufør flyktning etter § 2, vurderes der og tas imot som faktum.",
    BegrepetTasImot (ledd Fjerde) (tilLovensBegrep 2 "ufør flyktning") "Om stønadstakeren er ufør flyktning etter § 2, vurderes der og tas imot som faktum."
  ]

-- | Full stønad etter § 5 første ledd bokstav b er garantipensjonsnivået med
-- ordinær sats; det er beløpet andre ledd første punktum leser.
fullStonadForsteLeddB :: Anvendelse
fullStonadForsteLeddB = Anvendelse (punktum 1 Andre) (tilLovensParagraf 5) EtterHenvisningen "full stønad etter første ledd bokstav b" "Full stønad etter § 5 første ledd bokstav b"

-- | Full stønad etter § 5 andre ledd bokstav b er minste årlige uføretrygd
-- med ordinær sats.
fullStonadAndreLeddB :: Anvendelse
fullStonadAndreLeddB = Anvendelse (punktum 2 Andre) (tilLovensParagraf 5) EtterHenvisningen "full stønad etter andre ledd bokstav b" "Full stønad etter § 5 andre ledd bokstav b"
