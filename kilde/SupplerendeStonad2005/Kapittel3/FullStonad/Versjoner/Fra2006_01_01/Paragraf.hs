-- | § 5 fra 2006-01-01 som paragraf: full supplerende stønad som et antall
-- ganger grunnbeløpet, med tillegg for forsørgde barn.
module SupplerendeStonad2005.Kapittel3.FullStonad.Versjoner.Fra2006_01_01.Paragraf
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
    satsen,
    tilleggssatsen,
    forsorgdBarn,
    auken,
    fullStonad,
    forbindelsene,
    samlivOpplysning,
    grunnbelopOpplysning,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), bokstaven, leddet, normledd, punktumet, tilLovensBegrep, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (desimalSomTekst, kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadMedTillegg)
import SupplerendeStonad2005.Satser (Grunnbelop, Satsbelop, gangerGrunnbelopet, grunnbelopVerdi, prosentAvGrunnbelopet)
import SupplerendeStonad2005.Typer (Faktor (..), Kroner (..), Prosent (..))

-- | Ektemaken slik bokstav b og c skiller dem.
data Ektemake = EktemakeUnder67 | EktemakeHarFylt67
  deriving stock (Eq, Show)

-- | Einsleg eller med ektemake etter § 2 andre ledd, avklart av klienten.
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

bokstav :: Char -> Henvisning
bokstav b = bokstaven b (normledd 5 Forste)

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 5

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 5

-- | Første ledd, med fjerde ledd første punktum som vilkår på bokstav a: hvor
-- mange ganger grunnbeløpet full stønad er.
satsen :: Storrelse Fakta Faktor
satsen =
  storrelse "satsen" $
    regel (bokstav 'a') (einsleg .||. ektemakenIUtlandet) "1,7933 gonger grunnbeløpet" (Faktor (17933 / 10000))
      & medUnntak
        [ regel (bokstav 'b') (ektemakeUnder67 .&&. ikke ektemakenIUtlandet) "2,2933 gonger grunnbeløpet" (Faktor (22933 / 10000)),
          regel (bokstav 'c') beggeHarFylt67 "1,6433 gonger grunnbeløpet" (Faktor (16433 / 10000))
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

-- | Andre ledd første punktum: tillegget per barn, som prosent av
-- grunnbeløpet.
tilleggssatsen :: Storrelse Fakta Prosent
tilleggssatsen =
  storrelse "tilleggssatsen" $
    regel (punktum 1 Andre) alltid "40 prosent av grunnbeløpet" (Prosent (40 / 100))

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
    <$> (gangerGrunnbelopet <$> fastsett satsen fakta <*> lesFakta (ledd Forste) "Grunnbeløpet" grunnbelopOpplysning fakta)
    <*> tilleggene fakta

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
              (\p g -> replicate antall (prosentAvGrunnbelopet p g))
                <$> fastsett tilleggssatsen fakta
                <*> lesFakta (punktum 1 Andre) "Grunnbeløpet" grunnbelopOpplysning fakta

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

grunnbelopOpplysning :: Opplysning Fakta Grunnbelop
grunnbelopOpplysning = anvendtOpplysning grunnbelopetEtterParagraf2 (\g -> kronerSomTekst (grunnbelopVerdi g) ++ " kroner.") grunnbelopet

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
barnetsInntektIG = (\(Kroner k) g -> let Kroner gk = grunnbelopVerdi g in k / gk) <$> inntekt <*> grunnbelop
  where
    inntekt = opplysning "Barnets inntekt" (\k -> kronerSomTekst k ++ " kroner.") (barnetsInntekt . barnet)
    grunnbelop = anvendtOpplysning grunnbelopetForBarnetEtterParagraf2 (\g -> kronerSomTekst (grunnbelopVerdi g) ++ " kroner.") grunnbelopetForBarnet

oppholdSomTekst :: Utenlandsopphold -> String
oppholdSomTekst = \case
  IUtlandetLengerEnnParagraf4 -> "lenger enn fastsatt i § 4."
  IkkjeIUtlandetLengerEnnParagraf4 -> "ikke lenger enn fastsatt i § 4."

-- [Avgrensning]: tidspunktet for omregning etter fjerde ledd tredje punktum
--   følger § 4 og er klientens; modellen fastsetter stønaden for en måned.
forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender grunnbelopetForBarnetEtterParagraf2,
    Anvender grunnbelopetEtterParagraf2,
    BegrepetTasImot (bokstav 'a') (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som samliv.",
    BegrepetTasImot (punktum 2 Andre) (tilLovensParagraf 6) "Hvem av ektemakene som har lavest inntekt etter § 6 første ledd, avklares utenfor modellen og tas imot som inntektsforhold.",
    BegrepetTasImot (ledd Tredje) (tilLovensParagraf 6) "Barnets inntekt som nevnt i § 6 første ledd tas imot som ett årsbeløp.",
    BegrepetTasImot (punktum 1 Fjerde) (tilLovensParagraf 4) "Om et opphold i utlandet er lengre enn fastsatt i § 4, avklares utenfor modellen og tas imot som faktum.",
    IkkeModellert (punktum 3 Fjerde) (tilLovensParagraf 4) "Tidspunktet for omregning etter § 4 er klientens."
  ]

-- | Satsene i første ledd er gonger grunnbeløpet, størrelsen § 2 første ledd fastsetter.
grunnbelopetEtterParagraf2 :: Anvendelse
grunnbelopetEtterParagraf2 = Anvendelse (bokstav 'a') (tilLovensBegrep 2 "grunnbeløpet") (BrukerBegrepet "grunnbeløpet") "grunnbeløpet" "Grunnbeløpet"

-- | Tredje ledd regner barnets inntekt mot grunnbeløpet etter § 2 første ledd.
grunnbelopetForBarnetEtterParagraf2 :: Anvendelse
grunnbelopetForBarnetEtterParagraf2 = Anvendelse (ledd Tredje) (tilLovensBegrep 2 "grunnbeløpet") (BrukerBegrepet "grunnbeløpet") "grunnbeløpet" "Grunnbeløpet"
