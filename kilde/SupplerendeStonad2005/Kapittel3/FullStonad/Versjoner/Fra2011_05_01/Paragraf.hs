-- | § 5 fra 2011-05-01 som paragraf: full supplerende stønad av minste
-- pensjonsnivå, med tillegg for forsørgde barn.
module SupplerendeStonad2005.Kapittel3.FullStonad.Versjoner.Fra2011_05_01.Paragraf
  ( Fakta (..),
    Samliv (..),
    Ektemake (..),
    Utenlandsopphold (..),
    Inntektsforhold (..),
    Barn (..),
    Barnealder (..),
    Hushald (..),
    Barnefakta (..),
    Forsorging (..),
    Auken (..),
    Satsen (..),
    satsen,
    tilleggssatsen,
    forsorgdBarn,
    auken,
    fullStonad,
    forbindelsene,
    samlivOpplysning,
    minstePensjonsnivaaOpplysning,
    grunnbelopForBarnetOpplysning,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), bokstaven, leddet, normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (desimalSomTekst, kronerSomTekst, prosentSomTekst)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadMedTillegg)
import SupplerendeStonad2005.Satser (Grunnbelop, MinstePensjonsnivaa, Satsbelop, grunnbelopVerdi, minstePensjonsnivaaHoy, minstePensjonsnivaaOrdinaer, prosentAvSats, satsbelopVerdi)
import SupplerendeStonad2005.Typer (Kroner (..), Prosent (..))

-- | Ektemaken slik bokstav b og c skiller dem.
data Ektemake = EktemakeUnder67 | EktemakeHarFylt67
  deriving stock (Eq, Show)

-- | Einsleg eller med ektemake etter § 2 tredje ledd, avklart av klienten.
data Samliv = Einsleg | MedEktemake Ektemake
  deriving stock (Eq, Show)

-- | Om et opphold i utlandet er lengre enn fastsatt i § 4, avklart av
-- klienten (fjerde ledd).
data Utenlandsopphold = IUtlandetLengerEnnParagraf4 | IkkjeIUtlandetLengerEnnParagraf4
  deriving stock (Eq, Show)

-- | Hvem av ektemakene som har lavest inntekt etter § 6 første ledd, avklart
-- av klienten (andre ledd andre punktum).
--
-- [Avgrensning]: lik inntekt avgjøres av klienten; modellen tar imot svaret.
data Inntektsforhold = StonadstakarenHarLagastInntekt | EktemakenHarLagastInntekt
  deriving stock (Eq, Show)

data Barnealder = Under18 | HarFylt18
  deriving stock (Eq, Show)

-- | Om personen forsørger barnet og bor sammen med det i ett husstand,
-- avklart av klienten. Når barnet forsørger seg selv etter tredje ledd,
-- prøves for seg.
data Hushald = ForsorgjerOgBurSaman | ForsorgjerIkkjeEllerBurIkkjeSaman
  deriving stock (Eq, Show)

-- | Ett barn, med det andre, tredje og fjerde ledd spør om.
data Barn = Barn
  { barnealderen :: Faktum Barnealder,
    hushaldet :: Faktum Hushald,
    -- | inntekt som nevnt i § 6 første ledd, som årsbeløp
    barnetsInntekt :: Faktum Kroner,
    barnetsOpphold :: Faktum Utenlandsopphold
  }
  deriving stock (Eq, Show)

data Fakta = Fakta
  { samlivet :: Faktum Samliv,
    ektemakensOpphold :: Faktum Utenlandsopphold,
    barna :: Faktum [Barn],
    inntektsforholdet :: Faktum Inntektsforhold,
    minstePensjonsnivaaet :: Faktum MinstePensjonsnivaa,
    -- | grunnbeløpet tredje ledd regner barnets inntekt mot
    grunnbelopet :: Faktum Grunnbelop
  }
  deriving stock (Eq, Show)

-- | Ett barn i saken, med grunnbeløpet tredje ledd regner mot.
data Barnefakta = Barnefakta
  { barnet :: Barn,
    grunnbelopetForBarnet :: Faktum Grunnbelop
  }
  deriving stock (Eq, Show)

data Forsorging = ForsorgdBarn | IkkjeForsorgdBarn
  deriving stock (Eq, Show)

data Auken = AukenGaarTilStonadstakaren | AukenGaarIkkjeTilStonadstakaren
  deriving stock (Eq, Show)

-- | Satsen full stønad svarer til: en prosent av minste pensjonsnivå med høy
-- eller ordinær sats.
data Satsen = AvHoySats Prosent | AvOrdinaerSats Prosent
  deriving stock (Eq, Show)

instance Vis Satsen where
  visning = satsenSomTekst

bokstav :: Char -> Henvisning
bokstav b = bokstaven b (normledd 5 Forste)

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 5

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 5

-- | Første ledd, med fjerde ledd første punktum som vilkår på bokstav a: hvilken
-- sats av minste pensjonsnivå full stønad svarer til.
satsen :: Storrelse Fakta Satsen
satsen =
  storrelse "satsen" $
    regel (bokstav 'a') (einsleg .||. ektemakenIUtlandet) "minste pensjonsnivå med høg sats" (AvHoySats (Prosent (100 / 100)))
      & medUnntak
        [ regel (bokstav 'b') (ektemakeUnder67 .&&. ikke ektemakenIUtlandet) "125 prosent av minste pensjonsnivå med høg sats" (AvHoySats (Prosent (125 / 100))),
          regel (bokstav 'c') beggeHarFylt67 "minste pensjonsnivå med ordinær sats" (AvOrdinaerSats (Prosent (100 / 100)))
        ]
  where
    einsleg = er (bokstav 'a') "einslege stønadstakarar" samlivOpplysning Einsleg
    ektemakeUnder67 = er (bokstav 'b') "med ektemake under 67 år" samlivOpplysning (MedEktemake EktemakeUnder67)
    beggeHarFylt67 = er (bokstav 'c') "begge har fylt 67 år" samlivOpplysning (MedEktemake EktemakeHarFylt67)
    -- Fjerde ledd første punktum: ytelsen fastsettes etter bokstav a. Det er
    -- et vilkår på bokstav a og ikke en regel med egen sats.
    ektemakenIUtlandet =
      er (punktum 1 Fjerde) "ektemake under 67 år" samlivOpplysning (MedEktemake EktemakeUnder67)
        .&&. er (punktum 1 Fjerde) "oppheld seg i utlandet i lengre tid enn fastsett i § 4" ektemakensOppholdOpplysning IUtlandetLengerEnnParagraf4

-- | Andre ledd første punktum: tillegget per barn, som prosent av minste
-- pensjonsnivå med høy sats.
tilleggssatsen :: Storrelse Fakta Prosent
tilleggssatsen =
  storrelse "tilleggssatsen" $
    regel (punktum 1 Andre) alltid "20 prosent av minste pensjonsnivå med høg sats" (Prosent (20 / 100))

-- | Andre ledd første punktum, tredje ledd og fjerde ledd andre punktum: om
-- barnet gir tillegg.
--
-- [Normgrunnlag]: § 5 tredje ledd
-- [Normgrunnlag]: § 5 fjerde ledd
forsorgdBarn :: Vilkaarsvurdering Barnefakta Forsorging
forsorgdBarn =
  oppfyltNaar
    "forsørget barn"
    (punktum 1 Andre)
    (Uttommende (EtterOrdlyden (punktum 1 Andre)))
    ForsorgdBarn
    IkkjeForsorgdBarn
    [ under18 .&&. burSaman .&&. ikke forsorgjerSegSjolv .&&. ikke iUtlandet
    ]
  where
    under18 = er (punktum 1 Andre) "barn under 18 år" barnealderOpplysning Under18
    burSaman = er (punktum 1 Andre) "personen forsørgjer og bur saman med i eitt hushald" hushaldOpplysning ForsorgjerOgBurSaman
    forsorgjerSegSjolv =
      sitert (sammenligningI (ledd Tredje) "inntekta er høgare enn grunnbeløpet" (barnetsInntektIG `erStorreEnn` konstant visG 1))
    iUtlandet = er (punktum 2 Fjerde) "barnet har utanlandsopphald som nemnd" barnetsOppholdOpplysning IUtlandetLengerEnnParagraf4
    visG r = desimalSomTekst 4 r ++ " G"

-- | Andre ledd: om tillegget går til stønadstakeren. Er begge ektemakene over
-- 67 år, går det til den med lavest inntekt.
auken :: Vilkaarsvurdering Fakta Auken
auken =
  oppfyltNaar
    "auken"
    (punktum 1 Andre)
    (Uttommende (EtterOrdlyden (punktum 1 Andre)))
    AukenGaarTilStonadstakaren
    AukenGaarIkkjeTilStonadstakaren
    [ ikkjeBeggeOver67,
      staarI (punktum 2 Andre) (beggeHarFylt67 .&&. lagastInntekt)
    ]
  where
    ikkjeBeggeOver67 = omskrevet (vilkaarI (punktum 1 Andre) "er einsleg eller har ektemake under 67 år" samlivOpplysning (/= MedEktemake EktemakeHarFylt67))
    beggeHarFylt67 = er (punktum 2 Andre) "begge ektemakane har fylt 67 år" samlivOpplysning (MedEktemake EktemakeHarFylt67)
    lagastInntekt = er (punktum 2 Andre) "lågast inntekt" inntektsforholdOpplysning StonadstakarenHarLagastInntekt

-- [Normgrunnlag]: § 5 første ledd
-- [Normgrunnlag]: § 5 andre ledd
fullStonad :: Fakta -> Samlet FullSupplerendeStonad
fullStonad fakta =
  fullStonadMedTillegg
    <$> (satsbelopet <$> fastsett satsen fakta <*> lesFakta (ledd Forste) "Minste pensjonsnivå" minstePensjonsnivaaOpplysning fakta)
    <*> tilleggene fakta
  where
    satsbelopet = \case
      AvHoySats p -> prosentAvSats p . minstePensjonsnivaaHoy
      AvOrdinaerSats p -> prosentAvSats p . minstePensjonsnivaaOrdinaer

-- | Ett tillegg per forsørget barn, når tillegget går til stønadstakeren.
-- Uten barn spørres det ikke om fordelingen.
tilleggene :: Fakta -> Samlet [Satsbelop]
tilleggene fakta =
  lesFakta (punktum 1 Andre) "Barna" barnaOpplysning fakta `gitt` \barnelista ->
    traverse (\b -> vurder forsorgdBarn (Barnefakta b (grunnbelopet fakta))) barnelista `gitt` \vurderingene ->
      case length (filter (== ForsorgdBarn) vurderingene) of
        0 -> pure []
        antall ->
          vurder auken fakta `gitt` \case
            AukenGaarIkkjeTilStonadstakaren -> pure []
            AukenGaarTilStonadstakaren ->
              (\p m -> replicate antall (prosentAvSats p (minstePensjonsnivaaHoy m)))
                <$> fastsett tilleggssatsen fakta
                <*> lesFakta (punktum 1 Andre) "Minste pensjonsnivå" minstePensjonsnivaaOpplysning fakta

samlivOpplysning :: Opplysning Fakta Samliv
samlivOpplysning = opplysning "Samlivet" vis samlivet
  where
    vis = \case
      Einsleg -> "einsleg."
      MedEktemake EktemakeUnder67 -> "med ektemake under 67 år."
      MedEktemake EktemakeHarFylt67 -> "med ektemake som har fylt 67 år."

ektemakensOppholdOpplysning :: Opplysning Fakta Utenlandsopphold
ektemakensOppholdOpplysning = opplysning "Ektemakens opphold i utlandet" oppholdSomTekst ektemakensOpphold

inntektsforholdOpplysning :: Opplysning Fakta Inntektsforhold
inntektsforholdOpplysning = opplysning "Inntektsforholdet" vis inntektsforholdet
  where
    vis = \case
      StonadstakarenHarLagastInntekt -> "stønadstakeren har lavest inntekt."
      EktemakenHarLagastInntekt -> "ektemaken har lavest inntekt."

barnaOpplysning :: Opplysning Fakta [Barn]
barnaOpplysning = opplysning "Barna" (\bs -> show (length bs) ++ " oppgitt.") barna

minstePensjonsnivaaOpplysning :: Opplysning Fakta MinstePensjonsnivaa
minstePensjonsnivaaOpplysning =
  anvendtOpplysning minstePensjonsnivaaetEtterParagraf2 (\m -> "høy sats " ++ kroner (minstePensjonsnivaaHoy m) ++ ", ordinær sats " ++ kroner (minstePensjonsnivaaOrdinaer m) ++ ".") minstePensjonsnivaaet
  where
    kroner s = kronerSomTekst (satsbelopVerdi s) ++ " kroner"

barnealderOpplysning :: Opplysning Barnefakta Barnealder
barnealderOpplysning = opplysning "Barnets alder" (\case Under18 -> "under 18 år."; HarFylt18 -> "har fylt 18 år.") (barnealderen . barnet)

hushaldOpplysning :: Opplysning Barnefakta Hushald
hushaldOpplysning = opplysning "Husstanden" vis (hushaldet . barnet)
  where
    vis = \case
      ForsorgjerOgBurSaman -> "personen forsørger barnet og bor sammen med det."
      ForsorgjerIkkjeEllerBurIkkjeSaman -> "personen forsørger ikke barnet eller bor ikke sammen med det."

barnetsOppholdOpplysning :: Opplysning Barnefakta Utenlandsopphold
barnetsOppholdOpplysning = opplysning "Barnets opphold i utlandet" oppholdSomTekst (barnetsOpphold . barnet)

barnetsInntektIG :: Opplysning Barnefakta Rational
barnetsInntektIG = (\(Kroner k) g -> let Kroner gk = grunnbelopVerdi g in k / gk) <$> inntekt <*> grunnbelopForBarnetOpplysning
  where
    inntekt = opplysning "Barnets inntekt" (\k -> kronerSomTekst k ++ " kroner.") (barnetsInntekt . barnet)

grunnbelopForBarnetOpplysning :: Opplysning Barnefakta Grunnbelop
grunnbelopForBarnetOpplysning = anvendtOpplysning grunnbelopetForBarnetEtterParagraf2 (\g -> kronerSomTekst (grunnbelopVerdi g) ++ " kroner.") grunnbelopetForBarnet

oppholdSomTekst :: Utenlandsopphold -> String
oppholdSomTekst = \case
  IUtlandetLengerEnnParagraf4 -> "lenger enn fastsatt i § 4."
  IkkjeIUtlandetLengerEnnParagraf4 -> "ikke lenger enn fastsatt i § 4."

satsenSomTekst :: Satsen -> String
satsenSomTekst = \case
  AvHoySats (Prosent 1) -> "minste pensjonsnivå med høy sats"
  AvHoySats p -> prosentSomTekst p ++ " av minste pensjonsnivå med høy sats"
  AvOrdinaerSats (Prosent 1) -> "minste pensjonsnivå med ordinær sats"
  AvOrdinaerSats p -> prosentSomTekst p ++ " av minste pensjonsnivå med ordinær sats"

-- [Avgrensning]: tidspunktet for omregning etter fjerde ledd tredje punktum
--   følger § 4 og er klientens; modellen fastsetter stønaden for en måned.
forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender minstePensjonsnivaaetEtterParagraf2,
    Anvender grunnbelopetForBarnetEtterParagraf2,
    BegrepetTasImot (bokstav 'a') (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som samliv.",
    BegrepetTasImot (punktum 2 Andre) (tilLovensParagraf 6) "Hvem av ektemakene som har lavest inntekt etter § 6 første ledd, avklares utenfor modellen og tas imot som inntektsforhold.",
    BegrepetTasImot (ledd Tredje) (tilLovensParagraf 6) "Barnets inntekt som nevnt i § 6 første ledd tas imot som ett årsbeløp.",
    BegrepetTasImot (punktum 1 Fjerde) (tilLovensParagraf 4) "Om et opphold i utlandet er lengre enn fastsatt i § 4, avklares utenfor modellen og tas imot som faktum.",
    IkkeModellert (punktum 3 Fjerde) (tilLovensParagraf 4) "Tidspunktet for omregning etter § 4 er klientens."
  ]

-- | Satsene i første ledd er minste pensjonsnivå, størrelsen § 2 andre ledd fastsetter.
minstePensjonsnivaaetEtterParagraf2 :: Anvendelse
minstePensjonsnivaaetEtterParagraf2 = Anvendelse (bokstav 'a') (tilLovensBegrep 2 "minste pensjonsnivå") (BrukerBegrepet "minste pensjonsnivå") "minste pensjonsnivå" "Minste pensjonsnivå"

-- | Tredje ledd regner barnets inntekt mot grunnbeløpet etter § 2 første ledd.
grunnbelopetForBarnetEtterParagraf2 :: Anvendelse
grunnbelopetForBarnetEtterParagraf2 = Anvendelse (ledd Tredje) (tilLovensBegrep 2 "grunnbeløpet") (BrukerBegrepet "grunnbeløpet") "grunnbeløpet" "Grunnbeløpet"
