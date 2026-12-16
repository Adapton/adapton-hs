module Symbol where
import Data.Bits
import Data.Word
import Data.List (foldl')
import qualified Data.ByteString as B
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)

-- SipHash-1-3, both key words zero, little-endian input.
hash :: String -> Word64
hash s = a `xor` b `xor` c `xor` d where
  bytes = encodeUtf8 (T.pack s)
  pack = B.foldr (\x w -> shiftL w 8 .|. fromIntegral x) 0
  blocks bs | B.length bs < 8 = [pack bs .|. shiftL (fromIntegral (B.length bytes)) 56]
            | otherwise = pack (B.take 8 bs) : blocks (B.drop 8 bs)
  mix (v,w,x,y) = (j,k `xor` l,rotateL l 32,rotateL h 21 `xor` j) where
    f = v+w
    g = x+y
    h = rotateL y 16 `xor` g
    i = rotateL w 13 `xor` f
    j = rotateL f 32 + h
    k = rotateL i 17
    l = g+i
  compress (v,w,x,y) m = let (p,q,r,t) = mix (v,w,x,y `xor` m) in (p `xor` m,q,r,t)
  initial = (0x736f6d6570736575,0x646f72616e646f6d,0x6c7967656e657261,0x7465646279746573)
  (u0,v0,w0,x0) = foldl' compress initial (blocks bytes)
  (a,b,c,d) = iterate mix (u0,v0,w0 `xor` 255,x0) !! 3

level :: String -> Int
level s = sum [shiftL (countTrailingZeros (fromIntegral (shiftR h (16*i)) :: Word16)) (6*i) | i <- [0..3]]
  where h = hash s
boundary :: Int -> String -> Bool
boundary k s = level s >= k * 262144
randomInput :: Int -> Int -> [(String,Int)]
randomInput n seed = zip (map show [1..n]) (map (\x -> mod x (n*137)) (tail (iterate step seed)))
  where step x = ((x*48271) .&. 0xffffffff) `mod` 0x7fffffff
