-- | § 6 fra 2021-01-01 som paragraf, revisjon 2: inntektsgrunnlaget, og § 6
-- slik den lød før 2021 for krav satt fram før 1. januar 2021.
--
-- [Modellbeslutning]: revisjon 1 (@Fra2021_01_01.Paragraf@) modellerte ikke
--   overgangsbestemmelsen i lov 20. desember 2019 nr. 84 del V nr. 6 og står
--   uendret, så et resultat regnet med den kan gjenskapes. Revisjon 2 har
--   kravdatoen som faktum og bruker faktatypene fra revisjon 1.
-- [Avgrensning]: for en ufør flyktning med krav satt fram før 2021 gir § 5
--   ingen full stønad; § 6 regner fribeløpet for ektemaken over 67 år som
--   fra 2021, uten å spørre om kravet.
module SupplerendeStonad2005.Kapittel3.Inntekt.Versjoner.Fra2021_01_01.Revisjon2.Paragraf
  ( Fakta (..),
    Stonadstaker (..),
    Ektemake (..),
    Inntektsart (..),
    Inntekt (..),
    lov2019Nr84DelVNr6AndrePunktum,
    egenInntekt,
    ektemakensInntekt,
    inntektsgrunnlaget,
    forbindelsene,
    stonadstakerOpplysning,
    ektemakeOpplysning,
    forsteLeddB,
  )
where

import Data.Function ((&))
import Data.List (intercalate)
import Data.Time.Calendar (Day, fromGregorian)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), Lovhenvisning (..), Rettskilde (..), bokstaven, leddet, normledd, punktumet, tilFtrlParagraf, tilLovensBegrep, tilLovensParagraf)
import Rettskilde.Endringslov (LovId (..), Overgangsbestemmelse, Punktumsplass (..), datoSomTekst, del, iEndringsloven, medPunktum, nr)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.Inntekt (Inntektsbelop, Inntektsgrunnlag, delenSomOverstiger, hoyesteAv, ingenInntekt, inntektsgrunnlagAv, summen)
import SupplerendeStonad2005.Kapittel3.Inntekt.Versjoner.Fra2021_01_01.Paragraf (Ektemake (..), Inntekt (..), Inntektsart (..), Stonadstaker (..))
import SupplerendeStonad2005.Satser (Garantipensjonsnivaa, MinsteUforetrygd, Satsbelop, garantipensjonOrdinaer, satsbelopVerdi, uforetrygdOrdinaer)

data Fakta = Fakta
  { stonadstakeren :: Faktum Stonadstaker,
    -- | dagen kravet om stønad ble satt fram: ankeret overgangsbestemmelsen
    -- velger reglene etter (RB-SU-012)
    kravetSattFram :: Faktum Day,
    ektemaken :: Faktum Ektemake,
    stonadstakerensInntekter :: Faktum [Inntekt],
    ektemakensInntekter :: Faktum [Inntekt],
    -- | Forventet inntekt etter uførhet, folketrygdloven § 12-9 tredje ledd
    forventetInntekt :: Faktum Inntektsbelop,
    garantipensjonsnivaaet :: Faktum Garantipensjonsnivaa,
    minsteUforetrygden :: Faktum MinsteUforetrygd
  }
  deriving stock (Eq, Show)

-- | «Endringene i lov om supplerande stønad gis virkning for krav om ytelser
-- som settes frem etter lovens ikrafttredelse.»
lov2019Nr84DelVNr6AndrePunktum :: Overgangsbestemmelse
lov2019Nr84DelVNr6AndrePunktum = iEndringsloven (LovId (fromGregorian 2019 12 20) 84) & del "V" & nr 6 & medPunktum (PunktumNr 2)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 6

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 6

bokstav :: Char -> Ledd -> Henvisning
bokstav b = bokstaven b . normledd 6

-- | En regel fra § 6 slik den lød fra 17. juni 2016, for et krav satt fram
-- før 1. januar 2021.
somFoer2021 :: Regel Fakta a -> Regel Fakta a
somFoer2021 r =
  r
    & etterOvergangsbestemmelse lov2019Nr84DelVNr6AndrePunktum
    & medOrdlydFra (fromGregorian 2016 6 17)
    & regelbeslutning "RB-SU-012"

egenInntekt :: Storrelse Fakta Inntektsbelop
egenInntekt =
  storrelse "stønadstakerens inntekt" $
    regelBeregnet (ledd Forste) alltid "inntekt hos stønadstakaren sjølv" (summen . map belopet <$> egne)
      & medUnntak
        [ regelBeregnet
            (ledd Fjerde)
            (erUforFlyktning .&&. ikke fjerdeLeddGjelderIkke)
            "arbeidsinntekt ikkje setjast lågare enn forventa inntekt etter uførheit"
            (medForventetInntekt <$> egne <*> forventetOpplysning)
            & regelbeslutning "RB-SU-001",
          regelBeregnet (ledd Andre) (harInntektEtterBokstavC "stønadstakeren" egne .&&. kravetFoer2021) utenBokstavCBeskrivelse (utenBokstavC <$> egne)
            & somFoer2021
            & tolket Presiserende "RB-SU-012"
        ]
  where
    erUforFlyktning = er (ledd Fjerde) "uføre flyktningar" stonadstakerOpplysning UforFlyktning
    fjerdeLeddGjelderIkke = gjelderIkke
    medForventetInntekt inntekter forventet =
      summen (hoyesteAv forventet (summen [b | Inntekt Arbeidsinntekt b <- inntekter]) : [b | Inntekt art b <- inntekter, art /= Arbeidsinntekt])

ektemakensInntekt :: Storrelse Fakta Inntektsbelop
ektemakensInntekt =
  storrelse "ektemakens inntekt" $
    regelBeregnet (ledd Forste) alltid "inntekt hos ektemaken" ektemakensSum
      & omskrevet
      & medUnntak
        [ regel (ledd Forste) utenEktemake "ingen inntekt hos ektemaken" ingenInntekt
            & merket "uten ektemake"
            & omskrevet,
          regelBeregnet
            (punktum 1 Andre)
            (ektemaken' EktemakeHarFylt67 "ektemaken har fylt 67 år")
            "med den delen som overstig full supplerande stønad etter § 5 første leddet bokstav b"
            (delenSomOverstiger <$> forsteLeddB <*> ektemakensSum)
            & medUnntak
              [ regelBeregnet
                  (punktum 2 Forste)
                  (begge67 .&&. harInntektEtterBokstavC "ektemaken" ektemakens .&&. kravetFoer2021)
                  "med den delen som overstig full supplerande stønad etter § 5 bokstav b"
                  (delenSomOverstiger <$> forsteLeddB <*> (utenBokstavC <$> ektemakens))
                  & somFoer2021
              ],
          regelBeregnet
            (punktum 2 Andre)
            (ektemaken' EktemakeErUforFlyktning "ektemaken er ufør flyktning" .&&. ikke andrePunktumGjelderIkke)
            "med den delen som overstig full supplerande stønad etter § 5 andre leddet bokstav b"
            (delenSomOverstiger <$> andreLeddB <*> ektemakensSum),
          regelBeregnet (ledd Andre) (ektemakenUnder67 .&&. harInntektEtterBokstavC "ektemaken" ektemakens .&&. kravetFoer2021) utenBokstavCBeskrivelse (utenBokstavC <$> ektemakens)
            & somFoer2021
            & tolket Presiserende "RB-SU-012"
        ]
  where
    utenEktemake = omskrevet (vilkaar "stønadstakeren har ingen ektemake" ektemakeOpplysning (== IngenEktemake))
    ektemaken' e beskrivelse = er (ledd Andre) beskrivelse ektemakeOpplysning e
    ektemakensSum = summen . map belopet <$> ektemakens
    andrePunktumGjelderIkke = gjelderIkke
    -- Første ledd slik det lød før 2021: ektemaken under 67 år, også den som
    -- er ufør flyktning, og begge over 67 år.
    ektemakenUnder67 = omskrevet (vilkaarI (punktum 1 Forste) "ektemaken har ikke fylt 67 år" ektemakeOpplysning (`elem` [EktemakeUnder67, EktemakeErUforFlyktning]))
    begge67 = er (punktum 2 Forste) "begge ektemakane har fylt 67 år" ektemakeOpplysning EktemakeHarFylt67

-- | Bokstav c i tredje ledd kom med lov 2019 nr. 84; lista i andre ledd slik
-- den lød før 2021 har den ikke.
utenBokstavC :: [Inntekt] -> Inntektsbelop
utenBokstavC inntekter = summen [b | Inntekt art b <- inntekter, art /= IntroduksjonsstonadMv]

-- | Inntekten etter lista i andre ledd slik den lød før 2021.
utenBokstavCBeskrivelse :: String
utenBokstavCBeskrivelse = "inntekt uten introduksjonsstønad, kvalifiseringsstønad, kontantstøtte og bidrag (tredje ledd bokstav c)"

harInntektEtterBokstavC :: String -> Opplysning Fakta [Inntekt] -> Vilkaar Fakta
harInntektEtterBokstavC hvem inntekter =
  omskrevet (vilkaar (hvem ++ " har introduksjonsstønad, kvalifiseringsstønad, kontantstøtte eller bidrag (tredje ledd bokstav c)") inntekter (any (\(Inntekt art _) -> art == IntroduksjonsstonadMv)))

-- | Kravet er satt fram før lov 2019 nr. 84 trådte i kraft, 1. januar 2021.
kravetFoer2021 :: Vilkaar Fakta
kravetFoer2021 =
  sammenligning "kravet er satt fram før 1. januar 2021" (kravOpplysning `erMindreEnn` konstant datoSomTekst (fromGregorian 2021 1 1))
    & tolket Presiserende "RB-SU-012"

-- | Bestemmelsen kom med lov 2019 nr. 84, og gjelder ikke et krav satt fram
-- før 1. januar 2021.
gjelderIkke :: Vilkaar Fakta
gjelderIkke = kravetFoer2021 & etterOvergangsbestemmelse lov2019Nr84DelVNr6AndrePunktum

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

kravOpplysning :: Opplysning Fakta Day
kravOpplysning = opplysning "Kravet satt fram" (\d -> datoSomTekst d ++ ".") kravetSattFram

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
-- ordinær sats; det er beløpet andre ledd første punktum leser. For et krav
-- satt fram før 2021 er det § 5 bokstav b slik den lød fra 2016, med
-- garantipensjonsnivået fra lov 18. desember 2020 nr. 138 (RB-SU-012).
fullStonadForsteLeddB :: Anvendelse
fullStonadForsteLeddB = Anvendelse (punktum 1 Andre) (tilLovensParagraf 5) EtterHenvisningen "full stønad etter første ledd bokstav b" "Full stønad etter § 5 første ledd bokstav b"

-- | Full stønad etter § 5 andre ledd bokstav b er minste årlige uføretrygd
-- med ordinær sats.
fullStonadAndreLeddB :: Anvendelse
fullStonadAndreLeddB = Anvendelse (punktum 2 Andre) (tilLovensParagraf 5) EtterHenvisningen "full stønad etter andre ledd bokstav b" "Full stønad etter § 5 andre ledd bokstav b"
