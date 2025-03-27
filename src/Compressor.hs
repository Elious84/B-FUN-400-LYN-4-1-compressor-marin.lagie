{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Compressor
-}

module Compressor (
    changedCluster,
    assignToNewClusters, 
    runIteration, 
    hasConverged,
    fillEmptyClusters
) where

import ImageParser (distance)
import Lib (Clusters, Cluster(..), Pixels, Pixel(..), Color(..))
import Data.List (minimumBy, partition)
import System.Random (Random(randomR), mkStdGen, StdGen)
import Data.Maybe (fromMaybe)

-- Fonction existante
closestCluster :: Clusters -> Color -> Maybe Cluster
closestCluster [] _ = Nothing
closestCluster clusters color =
    Just $ minimumBy (\c1 c2 -> compare (distance (cColor c1) color)
                                         (distance (cColor c2) color)) clusters

-- Fonction existante
addPixelToCluster :: Cluster -> Pixel -> Cluster
addPixelToCluster (Cluster color pixels) pixel =
    Cluster color (pixel : pixels)

-- Fonction existante
assignPixelToCluster :: Clusters -> Pixel -> Clusters
assignPixelToCluster currentClusters pixel =
    case closestCluster (filter (\c -> cColor c /= Color 0 0 0)
                         currentClusters) (pColor pixel) of
        Nothing -> currentClusters
        Just nearestCluster ->
            map (\c -> if cColor c == cColor nearestCluster
                       then addPixelToCluster c pixel
                       else c) currentClusters

-- Fonction existante
computeAverageColor :: [Pixel] -> Color
computeAverageColor [] = Color 0 0 0
computeAverageColor pxs =
    let (rs, gs, bs) = unzip3 [(r c, g c, b c) | Pixel c _ <- pxs]
        len = fromIntegral (length pxs) :: Float
    in Color (round (fromIntegral (sum rs) / len))
             (round (fromIntegral (sum gs) / len))
             (round (fromIntegral (sum bs) / len))

-- Fonction existante
changedCluster :: Clusters -> Clusters
changedCluster = map updateCluster
    where
        updateCluster (Cluster color []) = Cluster color []
        updateCluster (Cluster _ pixels) =
            let avgColor = computeAverageColor pixels
            in Cluster avgColor pixels

-- Fonction existante

assignToNewClusters :: Clusters -> Pixels -> Clusters
assignToNewClusters oldClusters pixels =
    let newClusterColors = map cColor (changedCluster oldClusters)
        emptyNewClusters = map (\c -> Cluster c []) newClusterColors
    in foldl assignPixelToCluster emptyNewClusters pixels

-- Fonction pour remplir les clusters vides

fillEmptyClusters :: Clusters -> Pixels -> Clusters
fillEmptyClusters clusters pixels =
    let (nonEmptyClusters, emptyClusters) =
            partition (not . null . cPixels) clusters
    in distributePixels nonEmptyClusters emptyClusters pixels 0


-- Fonction auxiliaire pour répartir les pixels

distributePixels :: Clusters -> Clusters -> Pixels -> Int -> Clusters
distributePixels nonEmpty [] _ _ = nonEmpty
distributePixels nonEmpty (empty:empties) pixels seed =
    case pickPixel nonEmpty seed of
        Nothing -> nonEmpty ++ (empty : empties)
        Just (pixel, updatedClusters, newSeed) ->
            let newCluster = createCluster empty pixel
            in distributePixels (newCluster : updatedClusters)
                empties pixels newSeed

pickPixel :: Clusters -> Int -> Maybe (Pixel, Clusters, Int)
pickPixel clusters seed =
    let nonEmpty = filter (\c -> length (cPixels c) > 1) clusters
    in if null nonEmpty then Nothing
       else Just (extractPixel clusters nonEmpty seed)

extractPixel :: Clusters -> Clusters -> Int -> (Pixel, Clusters, Int)
extractPixel clusters nonEmpty seed =
    let (cluster, gen1) = randomChoice nonEmpty seed
        (pixel, gen2) = randomChoice (cPixels cluster) (seed + 1)
        updatedClusters = removePixel clusters cluster pixel
    in (pixel, updatedClusters, seed + 2)

createCluster :: Cluster -> Pixel -> Cluster
createCluster (Cluster color _) pixel = Cluster color [pixel]

removePixel :: Clusters -> Cluster -> Pixel -> Clusters
removePixel clusters cluster pixel =
    map (\c -> if cColor c == cColor cluster
               then Cluster (cColor c) (filter (/= pixel) (cPixels c))
               else c) clusters

randomChoice :: [a] -> Int -> (a, StdGen)
randomChoice list seed =
    let gen = mkStdGen seed
        (idx, _) = randomR (0, length list - 1) gen
    in (list !! idx, gen)

runIteration :: Clusters -> Clusters
runIteration clusters =
    let allPixels = concatMap cPixels clusters
        assignedClusters = assignToNewClusters clusters allPixels
    in fillEmptyClusters assignedClusters allPixels

hasConverged :: Clusters -> Clusters -> Double -> Bool
hasConverged oldClusters newClusters limit =
    if length oldClusters /= length newClusters
    then False
    else maxDistance <= limit
    where
        maxDistance = maximum $ zipWith distance
                      (map cColor oldClusters)
                      (map cColor newClusters)