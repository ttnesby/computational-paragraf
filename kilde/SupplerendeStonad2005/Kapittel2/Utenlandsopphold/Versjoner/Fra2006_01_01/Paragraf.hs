-- | § 4 fra 2006-01-01 som paragraf: bortfall ved opphold i utlandet i mer
-- enn 90 dager i sammenheng eller i alt i stønadsperioden.
--
-- [Avgrensning]: modellen vurderer oppholdene klienten gir for én
--   stønadsperiode, slik de er eller er planlagt. At et bortfall etter andre
--   ledd andre punktum alt har inntrådt før utreisen til et opphold som er
--   ment å vare mer enn 90 dager i sammenheng, avgjøres ikke her (RB-SU-008).
module SupplerendeStonad2005.Kapittel2.Utenlandsopphold.Versjoner.Fra2006_01_01.Paragraf
  ( Fakta (..),
    Hjemkomst (..),
    Opphold,
    opphold,
    Oppholdene,
    oppholdene,
    Mening (..),
    Sykdom (..),
    Stonadsperiode (..),
    BortfallVedUtenlandsopphold (..),
    Utenlandsvurdering (..),
    dagerIUtlandet,
    bortfall,
    bortfallsmaaneden,
    utenlandsvurderingen,
    forbindelsene,
  )
where

import Data.Function ((&))
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day, addDays)
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, punktumet, tilLovensParagraf)
import SupplerendeStonad2005.Kapittel2.Utenlandsopphold.Resultat (BortfallVedUtenlandsopphold (..), Utenlandsvurdering (..))
import SupplerendeStonad2005.Kapittel3.Stonadsperiode.Resultat (Stonadsperiode (..))
import SupplerendeStonad2005.Maaned (Maaned, maanedAv, maanedSomTekst, maanedenEtter)

-- | Hvordan oppholdet slutter: innreisedagen, faktisk eller planlagt («har
-- tenkt å opphalde seg»), eller at personen fortsatt er i utlandet til og
-- med en dag.
data Hjemkomst = InnreistDen Day | IUtlandetTilOgMed Day
  deriving stock (Eq, Show)

-- | Ett opphold i utlandet: utreisedagen og hjemkomsten.
data Opphold = Opphold Day Hjemkomst
  deriving stock (Eq, Show)

-- | Oppholdet, eller 'Nothing' når hjemkomsten er før utreisen.
opphold :: Day -> Hjemkomst -> Maybe Opphold
opphold utreise hjemkomst
  | slutt >= utreise = Just (Opphold utreise hjemkomst)
  | otherwise = Nothing
  where
    slutt = case hjemkomst of
      InnreistDen d -> d
      IUtlandetTilOgMed d -> d

-- | Oppholdene i tidsrekkefølge.
newtype Oppholdene = Oppholdene [Opphold]
  deriving stock (Eq, Show)

-- | Oppholdene, eller 'Nothing' når de ikke står i tidsrekkefølge uten
-- overlapp: to opphold som overlapper, ville talt de samme dagene to ganger.
-- Bare det siste oppholdet kan pågå.
oppholdene :: [Opphold] -> Maybe Oppholdene
oppholdene os
  | and (zipWith foerNeste os (drop 1 os)) = Just (Oppholdene os)
  | otherwise = Nothing
  where
    foerNeste (Opphold _ hjemkomst) (Opphold nesteUtreise _) = case hjemkomst of
      InnreistDen d -> d <= nesteUtreise
      IUtlandetTilOgMed _ -> False

-- | Om oppholdet som varer mer enn 90 dager i sammenheng, var ment å gjøre
-- det (andre ledd første punktum), avklart av klienten.
data Mening = MentAaVareMerEnn90Dager | IkkeMentAaVareMerEnn90Dager
  deriving stock (Eq, Show)

-- | Om stønadstakeren har lagt fram dokumentasjon på at hun eller han ikke
-- kunne vende tilbake til Norge på grunn av egen sykdom (tredje ledd),
-- avklart av klienten.
data Sykdom = DokumentertEgenSykdom | IkkeDokumentertEgenSykdom
  deriving stock (Eq, Show)

data Fakta = Fakta
  { -- | Stønadsperioden etter § 11
    stonadsperioden :: Faktum Stonadsperiode,
    oppholdeneIUtlandet :: Faktum Oppholdene,
    meningen :: Faktum Mening,
    sykdommen :: Faktum Sykdom
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 4

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 4

-- | Dagene i utlandet under et opphold: utreisedagen og innreisedagen
-- regnes som dager i Norge.
--
-- [Regelbeslutning]: RB-SU-007
dagerIUtlandet :: Opphold -> [Day]
dagerIUtlandet (Opphold utreise hjemkomst) = case hjemkomst of
  InnreistDen d -> [addDays 1 utreise .. addDays (-1) d]
  IUtlandetTilOgMed d -> [addDays 1 utreise .. d]

-- | Dagene i utlandet i stønadsperioden, i tidsrekkefølge.
dagerIPerioden :: Stonadsperiode -> Oppholdene -> [Day]
dagerIPerioden (Stonadsperiode forste siste) (Oppholdene os) =
  [d | d <- concatMap dagerIUtlandet os, let m = maanedAv d, forste <= m, m <= siste]

-- | Det lengste oppholdet i sammenheng, i dager. Et opphold telles helt,
-- også dager før stønadsperioden (RB-SU-007).
lengsteISammenheng :: Oppholdene -> Int
lengsteISammenheng (Oppholdene os) = maximum (0 : map (length . dagerIUtlandet) os)

-- | Oppholdene i alt i stønadsperioden, i dager.
iAltIPerioden :: Stonadsperiode -> Oppholdene -> Int
iAltIPerioden p = length . dagerIPerioden p

-- | Det første oppholdet som varer mer enn 90 dager i sammenheng.
forsteOver90 :: Oppholdene -> Maybe Opphold
forsteOver90 (Oppholdene os) = listToMaybe [o | o <- os, length (dagerIUtlandet o) > 90]

-- | Den første dagen personen hadde vært i utlandet i 90 dager i
-- sammenheng, eller summen i stønadsperioden utgjorde 90 dager, regnet bare
-- der grensen er overskredet.
nittiendeDag :: Stonadsperiode -> Oppholdene -> Maybe Day
nittiendeDag p (Oppholdene os) = case kandidatene of
  [] -> Nothing
  ds -> Just (minimum ds)
  where
    kandidatene = concatMap dag90 (map dagerIUtlandet os ++ [dagerIPerioden p (Oppholdene os)])
    dag90 ds = [d | length ds > 90, d <- take 1 (drop 89 ds)]

bortfall :: Vilkaarsvurdering Fakta BortfallVedUtenlandsopphold
bortfall =
  oppfyltNaar
    "bortfall ved opphold i utlandet"
    (ledd Forste)
    (Uttommende (EtterOrdlyden (ledd Forste)))
    UtenlandsoppholdetGirBortfall
    IkkeBortfallVedUtenlandsopphold
    [ merEnn90ISammenheng .&&. ikke sykdom
        & regelbeslutning "RB-SU-009",
      merEnn90ISammenheng .&&. ment
        & regelbeslutning "RB-SU-007",
      merEnn90IAlt .&&. ikke sykdom
        & regelbeslutning "RB-SU-009"
    ]
    & regelbeslutning "RB-SU-008"

-- | Andre ledd: måneden etter den måneden personen hadde vært i utlandet i
-- 90 dager, eller summen utgjorde 90 dager; for et opphold ment å vare mer
-- enn 90 dager i sammenheng, måneden etter utreisemåneden.
bortfallsmaaneden :: Storrelse Fakta Maaned
bortfallsmaaneden =
  storrelse "bortfallsmåneden" $
    regelBeregnet
      (punktum 2 Andre)
      (merEnn90ISammenheng .||. merEnn90IAlt)
      "frå og med månaden etter den månaden då vedkomande hadde vore i utlandet i 90 dagar eller summen av utanlandsopphalda i ein stønadsperiode utgjer 90 dagar"
      (etterNittiendeDag <$> periodeOpplysning <*> oppholdOpplysning)
      & regelbeslutning "RB-SU-008"
      & medUnntak
        [ regelBeregnet
            (punktum 1 Andre)
            (merEnn90ISammenheng .&&. ment)
            "frå og med månaden etter den månaden då opphaldet i utlandet tok til"
            (etterUtreisen <$> periodeOpplysning <*> oppholdOpplysning)
            & regelbeslutning "RB-SU-008"
        ]
  where
    -- Uten en 90. dag eller et opphold over 90 dager gjelder ikke regelen
    -- (vilkårene over), og verdien leses aldri; da er den måneden etter
    -- stønadsperioden.
    etterNittiendeDag p os = maybe (utenBortfall p) (maanedenEtter . maanedAv) (nittiendeDag p os)
    etterUtreisen p os = maybe (utenBortfall p) (\(Opphold utreise _) -> maanedenEtter (maanedAv utreise)) (forsteOver90 os)
    utenBortfall (Stonadsperiode _ siste) = maanedenEtter siste

-- | Bortfallet etter første og tredje ledd, og måneden etter andre ledd.
--
-- [Normgrunnlag]: § 4 første ledd
-- [Normgrunnlag]: § 4 andre ledd
utenlandsvurderingen :: Fakta -> Samlet Utenlandsvurdering
utenlandsvurderingen fakta =
  vurder bortfall fakta `gitt` \case
    IkkeBortfallVedUtenlandsopphold -> pure IngenBortfallEtterParagraf4
    UtenlandsoppholdetGirBortfall -> YtelseneFallerBortFraOgMed <$> fastsett bortfallsmaaneden fakta

merEnn90ISammenheng :: Vilkaar Fakta
merEnn90ISammenheng =
  sammenligningI (ledd Forste) "i meir enn 90 dagar i samanheng" ((lengsteISammenheng <$> oppholdOpplysning) `erStorreEnn` konstant visDager 90)
    & sitert

merEnn90IAlt :: Vilkaar Fakta
merEnn90IAlt =
  sammenligningI (ledd Forste) "i meir enn 90 dagar i alt i ein stønadsperiode" ((iAltIPerioden <$> periodeOpplysning <*> oppholdOpplysning) `erStorreEnn` konstant visDager 90)
    & sitert

ment :: Vilkaar Fakta
ment = er (punktum 1 Andre) "opphaldet i utlandet er meint å vare i meir enn 90 dagar i samanheng" meningOpplysning MentAaVareMerEnn90Dager

-- | Tredje ledd gjelder bare tilfellene etter andre ledd andre punktum; et
-- vern uten egen konsekvens, og derfor et vilkår.
--
-- [Normgrunnlag]: § 4 tredje ledd
-- [Regelbeslutning]: RB-SU-009
sykdom :: Vilkaar Fakta
sykdom = er (ledd Tredje) "legg fram dokumentasjon på at han eller ho ikkje kunne vende attende til Noreg på grunn av eigen sjukdom" sykdomOpplysning DokumentertEgenSykdom

visDager :: Int -> String
visDager n = show n ++ " dager"

periodeOpplysning :: Opplysning Fakta Stonadsperiode
periodeOpplysning =
  anvendtOpplysning stonadsperiodenEtterParagraf11 (\(Stonadsperiode f s) -> "fra og med " ++ maanedSomTekst f ++ " til og med " ++ maanedSomTekst s ++ ".") stonadsperioden

oppholdOpplysning :: Opplysning Fakta Oppholdene
oppholdOpplysning = opplysning "Oppholdene i utlandet" vis oppholdeneIUtlandet
  where
    vis (Oppholdene []) = "ingen."
    vis (Oppholdene os) = unwords (map visOpphold os)
    visOpphold o@(Opphold utreise hjemkomst) =
      "Ut " ++ show utreise ++ ", " ++ hjem hjemkomst ++ ": " ++ visDager (length (dagerIUtlandet o)) ++ " i utlandet."
    hjem = \case
      InnreistDen d -> "inn " ++ show d
      IUtlandetTilOgMed d -> "i utlandet til og med " ++ show d

meningOpplysning :: Opplysning Fakta Mening
meningOpplysning = opplysning "Meningen med oppholdet" (\case MentAaVareMerEnn90Dager -> "ment å vare mer enn 90 dager i sammenheng."; IkkeMentAaVareMerEnn90Dager -> "ikke ment å vare mer enn 90 dager i sammenheng.") meningen & medArt (Vurdering (punktum 1 Andre) Saksbehandler)

sykdomOpplysning :: Opplysning Fakta Sykdom
sykdomOpplysning = opplysning "Sykdommen" (\case DokumentertEgenSykdom -> "dokumentert at egen sykdom hindret hjemreisen."; IkkeDokumentertEgenSykdom -> "ikke dokumentert at egen sykdom hindret hjemreisen.") sykdommen

stonadsperiodenEtterParagraf11 :: Anvendelse
stonadsperiodenEtterParagraf11 = Anvendelse (ledd Forste) (tilLovensParagraf 11) (BrukerBegrepet "stønadsperiode") "stønadsperioden" "Stønadsperioden"

forbindelsene :: [Forbindelse]
forbindelsene =
  [ Anvender stonadsperiodenEtterParagraf11
  ]
