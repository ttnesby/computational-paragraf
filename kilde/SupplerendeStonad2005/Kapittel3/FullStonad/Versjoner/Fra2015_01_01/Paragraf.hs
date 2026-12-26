-- | § 5 fra 2015-01-01 som paragraf: full supplerende stønad av minste
-- pensjonsnivå, og de gamle reglene for stønadsperioder som tok til før 2015.
module SupplerendeStonad2005.Kapittel3.FullStonad.Versjoner.Fra2015_01_01.Paragraf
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
    Overgangen (..),
    lov2014Nr74DelIXNr5,
    satsen,
    overgangen,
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
import Data.Time.Calendar (fromGregorian)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), bokstaven, leddet, normledd, punktumet, tilLovensBegrep)
import Rettskilde.Endringslov (LovId (..), Overgangsbestemmelse, del, iEndringsloven, nr)
import SupplerendeStonad2005.Forklaring (desimalSomTekst, kronerSomTekst, prosentSomTekst)
import SupplerendeStonad2005.Kapittel3.FullStonad (FullSupplerendeStonad, fullStonadMedTillegg)
import SupplerendeStonad2005.Maaned (Maaned, maanedAv, maanedSomTekst)
import SupplerendeStonad2005.Satser (Grunnbelop, MinstePensjonsnivaa, Satsbelop, grunnbelopVerdi, minstePensjonsnivaaHoy, minstePensjonsnivaaOrdinaer, prosentAvSats, satsbelopVerdi)
import SupplerendeStonad2005.Typer (Kroner (..), Prosent (..))

-- | Ektemaken slik bokstav a og b skiller dem.
data Ektemake = EktemakeUnder67 | EktemakeHarFylt67
  deriving stock (Eq, Show)

-- | Einsleg eller med ektemake etter § 2 tredje ledd, avklart av klienten.
data Samliv = Einsleg | MedEktemake Ektemake
  deriving stock (Eq, Show)

-- | Om et opphold i utlandet er lengre enn fastsatt i § 4, avklart av
-- klienten. Spørres bare etter de gamle reglene (fjerde ledd i § 5 slik den
-- lød fra 1. mai 2011).
data Utenlandsopphold = IUtlandetLengerEnnParagraf4 | IkkjeIUtlandetLengerEnnParagraf4
  deriving stock (Eq, Show)

-- | Hvem av ektemakene som har lavest inntekt etter § 6, avklart av
-- klienten. Spørres bare etter de gamle reglene.
--
-- [Avgrensning]: lik inntekt avgjøres av klienten; modellen tar imot svaret.
data Inntektsforhold = StonadstakarenHarLagastInntekt | EktemakenHarLagastInntekt
  deriving stock (Eq, Show)

data Barnealder = Under18 | HarFylt18
  deriving stock (Eq, Show)

-- | Om personen forsørger barnet og bor sammen med det i ett husstand,
-- avklart av klienten.
data Hushald = ForsorgjerOgBurSaman | ForsorgjerIkkjeEllerBurIkkjeSaman
  deriving stock (Eq, Show)

-- | Ett barn, med det de gamle reglene spør om.
data Barn = Barn
  { barnealderen :: Faktum Barnealder,
    hushaldet :: Faktum Hushald,
    -- | inntekt som nevnt i § 6, som årsbeløp
    barnetsInntekt :: Faktum Kroner,
    barnetsOpphold :: Faktum Utenlandsopphold
  }
  deriving stock (Eq, Show)

data Fakta = Fakta
  { samlivet :: Faktum Samliv,
    -- | stønadsperiodens første måned: ankeret overgangsbestemmelsen velger
    -- reglene etter (RB-SU-011)
    stonadsperiodenTokTil :: Faktum Maaned,
    ektemakensOpphold :: Faktum Utenlandsopphold,
    barna :: Faktum [Barn],
    inntektsforholdet :: Faktum Inntektsforhold,
    minstePensjonsnivaaet :: Faktum MinstePensjonsnivaa,
    -- | grunnbeløpet barnets inntekt regnes mot etter de gamle reglene
    grunnbelopet :: Faktum Grunnbelop
  }
  deriving stock (Eq, Show)

-- | Ett barn i saken, med grunnbeløpet barnets inntekt regnes mot.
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

-- | Om stønadsperioden tok til før 2015, så de gamle reglene gjelder ut
-- perioden.
data Overgangen = GamleReglar | NyeReglar
  deriving stock (Eq, Show)

-- | «Endringane gjeld for stønadsperiodar som tar til i 2015 eller seinare.»
lov2014Nr74DelIXNr5 :: Overgangsbestemmelse
lov2014Nr74DelIXNr5 = iEndringsloven (LovId (fromGregorian 2014 12 19) 74) & del "IX" & nr 5

bokstav :: Char -> Henvisning
bokstav b = bokstaven b (normledd 5 Forste)

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 5

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 5

-- | En regel etter overgangsbestemmelsen, sitert fra § 5 slik den lød fra 1.
-- mai 2011.
gammelOrdlyd :: (Tilleggsbar r) => r -> r
gammelOrdlyd r = r & etterOvergangsbestemmelse lov2014Nr74DelIXNr5 & sitertFra2011

-- | Sitert fra § 5 slik den lød fra 1. mai 2011, uten overgangsmerket: for
-- vilkårsvurderingen selv, som beholder sitt «uten oppfylt vilkår».
sitertFra2011 :: (Tilleggsbar r) => r -> r
sitertFra2011 r = r & medOrdlydFra (fromGregorian 2011 5 1) & regelbeslutning "RB-SU-011"

-- | Bokstav a og b, og satsen på 125 prosent for den med ektemake under 67 år
-- når stønadsperioden tok til før 2015.
satsen :: Storrelse Fakta Satsen
satsen =
  storrelse "satsen" $
    regel (bokstav 'a') (einsleg .||. ektemakeUnder67) "minste pensjonsnivå med høg sats" (AvHoySats (Prosent (100 / 100)))
      & medUnntak
        [ regel (bokstav 'b') (gammelEktemakeUnder67 .&&. tokTilFoer2015 .&&. ikke ektemakenIUtlandet) "125 prosent av minste pensjonsnivå med høg sats" (AvHoySats (Prosent (125 / 100)))
            & gammelOrdlyd,
          regel (bokstav 'b') beggeHarFylt67 "minste pensjonsnivå med ordinær sats" (AvOrdinaerSats (Prosent (100 / 100)))
        ]
  where
    einsleg = er (bokstav 'a') "einslege stønadstakarar" samlivOpplysning Einsleg
    ektemakeUnder67 = er (bokstav 'a') "ektemake som ikkje har fylt 67 år" samlivOpplysning (MedEktemake EktemakeUnder67)
    gammelEktemakeUnder67 = er (bokstav 'b') "med ektemake under 67 år" samlivOpplysning (MedEktemake EktemakeUnder67)
    beggeHarFylt67 = er (bokstav 'b') "begge har fylt 67 år" samlivOpplysning (MedEktemake EktemakeHarFylt67)
    -- Fjerde ledd første punktum i § 5 slik den lød fra 1. mai 2011:
    -- ytelsen fastsettes etter bokstav a.
    ektemakenIUtlandet =
      er (punktum 1 Fjerde) "ein ektemake under 67 år oppheld seg i utlandet i lengre tid enn fastsett i § 4" ektemakensOppholdOpplysning IUtlandetLengerEnnParagraf4

tokTilFoer2015 :: Vilkaar Fakta
tokTilFoer2015 =
  sammenligningI (ledd Forste) "stønadsperioden tok til før 2015" (stonadsperiodenOpplysning `erMindreEnn` konstant maanedSomTekst (maanedAv (fromGregorian 2015 1 1)))
    & tolket Presiserende "RB-SU-011"

-- | Overgangsbestemmelsen: om de gamle reglene gjelder for stønadsperioden.
overgangen :: Vilkaarsvurdering Fakta Overgangen
overgangen =
  oppfyltNaar
    "overgangen"
    (ledd Forste)
    (Uttommende (EtterOrdlyden (ledd Forste)))
    GamleReglar
    NyeReglar
    [ tokTilFoer2015
        & etterOvergangsbestemmelse lov2014Nr74DelIXNr5
        & regelbeslutning "RB-SU-011"
    ]
    & regelbeslutning "RB-SU-011"

-- | Andre ledd første punktum slik § 5 lød fra 1. mai 2011: tillegget per
-- barn, som prosent av minste pensjonsnivå med høy sats.
tilleggssatsen :: Storrelse Fakta Prosent
tilleggssatsen =
  storrelse "tilleggssatsen" $
    regel (punktum 1 Andre) alltid "20 prosent av minste pensjonsnivå med høg sats" (Prosent (20 / 100))
      & gammelOrdlyd

-- | Andre ledd første punktum, tredje ledd og fjerde ledd andre punktum slik
-- § 5 lød fra 1. mai 2011: om barnet gir tillegg.
forsorgdBarn :: Vilkaarsvurdering Barnefakta Forsorging
forsorgdBarn =
  oppfyltNaar
    "forsørget barn"
    (punktum 1 Andre)
    (Uttommende (EtterOrdlyden (punktum 1 Andre)))
    ForsorgdBarn
    IkkjeForsorgdBarn
    [ under18 .&&. burSaman .&&. ikke forsorgjerSegSjolv .&&. ikke iUtlandet
        & gammelOrdlyd
    ]
    & sitertFra2011
  where
    under18 = er (punktum 1 Andre) "barn under 18 år" barnealderOpplysning Under18
    burSaman = er (punktum 1 Andre) "personen forsørgjer og bur saman med i eitt hushald" hushaldOpplysning ForsorgjerOgBurSaman
    forsorgjerSegSjolv =
      sitert (sammenligningI (ledd Tredje) "inntekta er høgare enn grunnbeløpet" (barnetsInntektIG `erStorreEnn` konstant visG 1))
    iUtlandet = er (punktum 2 Fjerde) "barnet har utanlandsopphald som nemnd" barnetsOppholdOpplysning IUtlandetLengerEnnParagraf4
    visG r = desimalSomTekst 4 r ++ " G"

-- | Andre ledd slik § 5 lød fra 1. mai 2011: om tillegget går til
-- stønadstakeren. Er begge ektemakene over 67 år, går det til den med
-- lavest inntekt.
auken :: Vilkaarsvurdering Fakta Auken
auken =
  oppfyltNaar
    "auken"
    (punktum 1 Andre)
    (Uttommende (EtterOrdlyden (punktum 1 Andre)))
    AukenGaarTilStonadstakaren
    AukenGaarIkkjeTilStonadstakaren
    [ ikkjeBeggeOver67
        & gammelOrdlyd,
      staarI (punktum 2 Andre) (beggeHarFylt67 .&&. lagastInntekt)
        & gammelOrdlyd
    ]
    & sitertFra2011
  where
    ikkjeBeggeOver67 = omskrevet (vilkaarI (punktum 1 Andre) "er einsleg eller har ektemake under 67 år" samlivOpplysning (/= MedEktemake EktemakeHarFylt67))
    beggeHarFylt67 = er (punktum 2 Andre) "begge ektemakane har fylt 67 år" samlivOpplysning (MedEktemake EktemakeHarFylt67)
    lagastInntekt = er (punktum 2 Andre) "lågast inntekt" inntektsforholdOpplysning StonadstakarenHarLagastInntekt

-- [Normgrunnlag]: § 5 første ledd
fullStonad :: Fakta -> Samlet FullSupplerendeStonad
fullStonad fakta =
  fullStonadMedTillegg
    <$> (satsbelopet <$> fastsett satsen fakta <*> lesFakta (ledd Forste) "Minste pensjonsnivå" minstePensjonsnivaaOpplysning fakta)
    <*> tilleggene fakta
  where
    satsbelopet = \case
      AvHoySats p -> prosentAvSats p . minstePensjonsnivaaHoy
      AvOrdinaerSats p -> prosentAvSats p . minstePensjonsnivaaOrdinaer

-- | Barnetillegget etter de gamle reglene: ett tillegg per forsørget barn,
-- når stønadsperioden tok til før 2015 og tillegget går til stønadstakeren.
-- Etter de nye reglene spørres det ikke om barna.
tilleggene :: Fakta -> Samlet [Satsbelop]
tilleggene fakta =
  vurder overgangen fakta `gitt` \case
    NyeReglar -> pure []
    GamleReglar ->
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

stonadsperiodenOpplysning :: Opplysning Fakta Maaned
stonadsperiodenOpplysning = opplysning "Stønadsperioden tok til" (\m -> maanedSomTekst m ++ ".") stonadsperiodenTokTil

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
grunnbelopForBarnetOpplysning = opplysning "Grunnbeløpet" (\g -> kronerSomTekst (grunnbelopVerdi g) ++ " kroner.") grunnbelopetForBarnet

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

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender minstePensjonsnivaaetEtterParagraf2,
    BegrepetTasImot (bokstav 'a') (tilLovensBegrep 2 "ektemake") "Hvem som er ektemake etter § 2, vurderes der og tas imot som samliv."
  ]

-- | Satsene i bokstav a og b er minste pensjonsnivå, størrelsen § 2 andre ledd fastsetter.
minstePensjonsnivaaetEtterParagraf2 :: Anvendelse
minstePensjonsnivaaetEtterParagraf2 = Anvendelse (bokstav 'a') (tilLovensBegrep 2 "minste pensjonsnivå") (BrukerBegrepet "minste pensjonsnivå") "minste pensjonsnivå" "Minste pensjonsnivå"
