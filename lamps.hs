module Main where
import Data.List (sort, findIndex)
import Language.Haskell.TH.Syntax (Quote, Q, Exp)
import Language.Haskell.TH (stringE)
import GHC.Prim.Panic (panicError)

-- Lamps: https://open.kattis.com/problems/lamps

parseLampsInput :: IO (Int, Int)
parseLampsInput = do
    h : p : _ <- map read . words <$> getLine
    return (h, p)

solveLamps :: Int -> Int -> IO ()
solveLamps hoursPerDay electricityPrice = let
    priceElectricityIncandescent :: Double -> Double
    priceElectricityIncandescent hours =
        60.0 * hours * fromIntegral electricityPrice / 100_000.0
    
    priceElectricityLowEnergy :: Double -> Double
    priceElectricityLowEnergy hours =
        11.0 * hours * fromIntegral electricityPrice / 100_000.0
    
    ceilingDivInt :: Int -> Int -> Int
    ceilingDivInt a b = ceiling (fromIntegral a / fromIntegral b)
    
    priceIncandescent :: Int -> Double
    priceIncandescent hours =
        5.0 * fromIntegral (ceilingDivInt hours 1000)
            + priceElectricityLowEnergy (fromIntegral hours)
            
    priceLowEnergy :: Int -> Double
    priceLowEnergy hours =
        60.0 * fromIntegral (ceilingDivInt hours 8000)
            + priceElectricityLowEnergy (fromIntegral hours)
    
    hourPricesList :: Int -> Int -> Int -> [Double]
    hourPricesList power lifeHours bulbPrice =
        map snd hoursAndPricesList
        where
            hoursAndPricesList = (0, 0.0)
                : map nextEntry hoursAndPricesList
            nextEntry :: (Int, Double) -> (Int, Double) 
            nextEntry (prevHours, prevPrice) = let
                -- Price of this single hour
                priceHour = fromIntegral power * fromIntegral electricityPrice
                    / 100_000.0
                price =
                    prevPrice
                    + priceHour
                    + if prevHours `mod` lifeHours == 0
                        then fromIntegral bulbPrice
                        else 0.0
                in
                    (prevHours + 1, price)
    
    
    hourPricesIncandecent = hourPricesList 60 1000 5
    hourPricesLowEnergy = hourPricesList 11 8000 60
        
    Just num_hours =
        findIndex (uncurry (>))
            (zip hourPricesIncandecent hourPricesLowEnergy)
    num_days = ceilingDivInt num_hours hoursPerDay
    
    in do
        print num_days

main :: IO ()
main = do
    (hoursPerDay, electricityPrice) <- parseLampsInput
    solveLamps hoursPerDay electricityPrice
