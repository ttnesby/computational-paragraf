-- | § 11 fra 2016-01-01 som paragraf: stønadsperioden, månedene stønaden gis
-- for, virkningen av en endring, fradraget i etterbetalingen og
-- månedsbeløpet.
--
-- [Avgrensning]: renter og erstatning (fjerde ledd andre og tredje
--   punktum) og utbetalingstidspunktet (sjette ledd første punktum) er ingen
--   regel for beløpet eller perioden.
module SupplerendeStonad2005.Kapittel3.Stonadsperiode.Versjoner.Fra2016_01_01.Paragraf
  ( Fakta (..),
    Soknad (..),
    Bortfall (..),
    Endring (..),
    Stonadsperiode (..),
    forsteMaaned,
    tidligsteMaaned,
    sisteMaaned,
    endringensVirkning,
    etterbetalingen,
    maanedsbelopet,
    stonadsperioden,
    forbindelsene,
  )
where

import Data.Function ((&))
import Regel
import Regel.Samlet
import Rettskilde (Henvisning, Ledd (..), leddet, normledd, punktumet, tilLovensParagraf)
import SupplerendeStonad2005.Forklaring (kronerSomTekst)
import SupplerendeStonad2005.Kapittel3.Stonadsperiode.Resultat (Stonadsperiode (..))
import SupplerendeStonad2005.Maaned (Maaned, maanedSomTekst, maanedenEtter, plussMaaneder)
import SupplerendeStonad2005.Typer (Kroner (..))

-- | Søknaden: første gang, eller om forlengelse etter en stønadsperiode som
-- sluttet i en gitt måned.
--
-- [Normgrunnlag]: § 11 første ledd andre punktum
data Soknad = ForsteSoknad | Forlengelse Maaned
  deriving stock (Eq, Show)

-- | Om retten falt bort av andre grunner enn at perioden løp ut, og i hvilken
-- måned.
data Bortfall = IngenBortfall | FallerBortI Maaned
  deriving stock (Eq, Show)

-- | En endring etter § 10 som setter stønaden opp eller ned, i måneden
-- endringen skjedde.
data Endring = SattOpp Maaned | SattNed Maaned
  deriving stock (Eq, Show)

data Fakta = Fakta
  { soknaden :: Faktum Soknad,
    -- | Måneden vilkårene for ytelsen var oppfylt
    vilkaaraOppfylt :: Faktum Maaned,
    soknadsmaaneden :: Faktum Maaned,
    bortfallet :: Faktum Bortfall,
    endringen :: Faktum Endring,
    -- | Supplerende stønad som etterbetales, før fradraget
    etterbetaling :: Faktum Kroner,
    -- | Økonomisk stønad etter sosialtjenesteloven kapittel 4, utbetalt for
    -- månedene det etterbetales for og måneden stønaden kommer til utbetaling
    okonomiskStonad :: Faktum Kroner,
    -- | Stønaden i året etter § 7
    aarsbelopet :: Faktum Kroner
  }
  deriving stock (Eq, Show)

ledd :: Ledd -> Henvisning
ledd = leddet . normledd 11

punktum :: Int -> Ledd -> Henvisning
punktum n = punktumet n . normledd 11

-- | Andre ledd første punktum: måneden etter at vilkårene var oppfylt, og
-- ved forlengelse tidligst måneden etter at forrige periode løp ut.
forsteMaaned :: Storrelse Fakta Maaned
forsteMaaned =
  storrelse "første måned" $
    regelBeregnet (punktum 1 Andre) alltid "frå og med månaden etter den månaden då vilkåra for ytinga var oppfylte" (maanedenEtter <$> oppfyltOpplysning)
      & medUnntak
        [ regelBeregnet (punktum 1 Andre) forlengelse "tidlegast frå og med månaden etter utløpet av den siste stønadsperioden" (tidligstEtterForrige <$> oppfyltOpplysning <*> soknadOpplysning)
            & merket "ved forlengelse"
        ]
  where
    forlengelse = sitert (vilkaarI (punktum 1 Andre) "ved forlenging av stønadsperioden" soknadOpplysning erForlengelse)
    erForlengelse = \case Forlengelse _ -> True; ForsteSoknad -> False
    tidligstEtterForrige oppfylt = \case
      Forlengelse slutt -> max (maanedenEtter oppfylt) (maanedenEtter slutt)
      ForsteSoknad -> maanedenEtter oppfylt

-- | Fjerde ledd første punktum: ikke lenger tilbake enn tre måneder før
-- søknadsmåneden.
tidligsteMaaned :: Storrelse Fakta Maaned
tidligsteMaaned =
  storrelse "tidligste måned" $
    regelBeregnet (punktum 1 Fjerde) alltid "tre månader før den månaden då søknaden om ytingar vart sett fram" (plussMaaneder (-3) <$> soknadsmaanedOpplysning)

-- | Første ledd første punktum: perioden er tolv måneder; andre ledd andre
-- punktum: faller retten bort før, gis stønaden til og med måneden den
-- falt bort.
sisteMaaned :: Maaned -> Storrelse Fakta Maaned
sisteMaaned forste =
  storrelse "siste måned" $
    regel (punktum 1 Forste) alltid "ein periode på 12 månader" (plussMaaneder 11 forste)
      & medUnntak
        [ regelBeregnet (punktum 2 Andre) falterBortIPerioden "til og med den månaden då retten fall bort" (bortfallsmaaned <$> bortfallOpplysning)
        ]
  where
    falterBortIPerioden = sitert (vilkaarI (punktum 2 Andre) "retten til ytingar fell bort av andre grunnar enn at stønadsperioden løper ut" bortfallOpplysning (\case FallerBortI m -> m <= plussMaaneder 11 forste; IngenBortfall -> False))
    bortfallsmaaned = \case FallerBortI m -> m; IngenBortfall -> plussMaaneder 11 forste

-- | Tredje ledd: settes stønaden opp, gjelder det fra og med måneden
-- endringen skjedde; settes den ned, fra og med måneden etter.
endringensVirkning :: Storrelse Fakta Maaned
endringensVirkning =
  storrelse "virkning av endring" $
    regelBeregnet (punktum 1 Tredje) (sitert (vilkaarI (punktum 1 Tredje) "stønaden vert sett opp" endringOpplysning erOpp)) "frå og med den månaden då endringa skjedde" (endringsmaaned <$> endringOpplysning)
      & medUnntak
        [ regelBeregnet (punktum 2 Tredje) (sitert (vilkaarI (punktum 2 Tredje) "ytinga vert sett ned" endringOpplysning (not . erOpp))) "frå og med månaden etter den månaden då endringa skjedde" (maanedenEtter . endringsmaaned <$> endringOpplysning)
        ]
  where
    erOpp = \case SattOpp _ -> True; SattNed _ -> False
    endringsmaaned = \case SattOpp m -> m; SattNed m -> m

-- | Femte ledd: økonomisk stønad for de samme månedene trekkes fra i
-- etterbetalingen, så etterbetalingen aldri blir negativ.
etterbetalingen :: Storrelse Fakta Kroner
etterbetalingen =
  storrelse "etterbetaling" $
    regelBeregnet (ledd Femte) alltid "etterbetalingen etter fradrag tilsvarende den økonomiske stønaden" ((\e s -> max (Kroner 0) (e - s)) <$> etterbetalingOpplysning <*> okonomiskOpplysning)
      & omskrevet

-- | Sjette ledd andre punktum: månedsbeløpet avrundes til nærmeste hele
-- krone, halve kroner opp.
--
-- [Regelbeslutning]: RB-SU-005
maanedsbelopet :: Storrelse Fakta Kroner
maanedsbelopet =
  storrelse "månedsbeløp" $
    regelBeregnet (punktum 2 Sjette) alltid "avrunda til den næraste heile krona" (avrund <$> aarsbelopOpplysning)
      & regelbeslutning "RB-SU-005"
  where
    avrund (Kroner k) = Kroner (fromInteger (floor (k / 12 + 1 / 2)))

-- | Stønadsperioden: første måned er den seneste av måneden etter at
-- vilkårene var oppfylt og tre måneder før søknadsmåneden, og siste måned
-- følger av den.
--
-- [Normgrunnlag]: § 11 første ledd
-- [Normgrunnlag]: § 11 fjerde ledd
stonadsperioden :: Fakta -> Samlet Stonadsperiode
stonadsperioden fakta =
  (max <$> fastsett forsteMaaned fakta <*> fastsett tidligsteMaaned fakta) `gitt` \forste ->
    Stonadsperiode forste <$> fastsett (sisteMaaned forste) fakta

soknadOpplysning :: Opplysning Fakta Soknad
soknadOpplysning = opplysning "Søknaden" (\case ForsteSoknad -> "første søknad."; Forlengelse m -> "forlengelse etter perioden som løp ut i " ++ maanedSomTekst m ++ ".") soknaden

oppfyltOpplysning :: Opplysning Fakta Maaned
oppfyltOpplysning = opplysning "Måneden vilkårene var oppfylt" ((++ ".") . maanedSomTekst) vilkaaraOppfylt

soknadsmaanedOpplysning :: Opplysning Fakta Maaned
soknadsmaanedOpplysning = opplysning "Søknadsmåneden" ((++ ".") . maanedSomTekst) soknadsmaaneden

bortfallOpplysning :: Opplysning Fakta Bortfall
bortfallOpplysning = opplysning "Bortfallet" (\case IngenBortfall -> "retten har ikke falt bort."; FallerBortI m -> "retten falt bort i " ++ maanedSomTekst m ++ ".") bortfallet

endringOpplysning :: Opplysning Fakta Endring
endringOpplysning = opplysning "Endringen" (\case SattOpp m -> "satt opp i " ++ maanedSomTekst m ++ "."; SattNed m -> "satt ned i " ++ maanedSomTekst m ++ ".") endringen

etterbetalingOpplysning :: Opplysning Fakta Kroner
etterbetalingOpplysning = opplysning "Etterbetalingen" (\k -> kronerSomTekst k ++ " kroner.") etterbetaling

okonomiskOpplysning :: Opplysning Fakta Kroner
okonomiskOpplysning = opplysning "Økonomisk stønad i de samme månedene" (\k -> kronerSomTekst k ++ " kroner.") okonomiskStonad

aarsbelopOpplysning :: Opplysning Fakta Kroner
aarsbelopOpplysning = opplysning "Årsbeløpet" (\k -> kronerSomTekst k ++ " kroner.") aarsbelopet

forbindelsene :: [Forbindelse]
forbindelsene =
  [ BegrepetTasImot (punktum 1 Tredje) (tilLovensParagraf 10) "Om en endring etter § 10 setter stønaden opp eller ned, avgjøres av § 10 og tas imot som endringen."
  ]
