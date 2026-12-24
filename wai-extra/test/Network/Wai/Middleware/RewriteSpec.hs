{-# LANGUAGE OverloadedStrings #-}

module Network.Wai.Middleware.RewriteSpec (
    main,
    spec,
) where

import Data.IORef (newIORef, readIORef, writeIORef)
import Network.HTTP.Types (status200)
import Network.Wai
import Network.Wai.Test (request, runSession)
import Test.Hspec

import Network.Wai.Middleware.Rewrite (
    PathsAndQueries,
    rewritePureWithQueries,
    rewriteWithQueries,
 )

main :: IO ()
main = hspec spec

spec :: Spec
spec = describe "rewrite middleware" $ do
    it "rewriteWithQueries does not modify rawPathInfo" $ do
        req <- seenBy $ rewriteWithQueries (\pq -> pure . addFoo pq)
        pathInfo req `shouldBe` ["foo", "test"]
        queryString req `shouldBe` [("bar", Just "baz")]
        rawPathInfo req `shouldBe` "/test"

    it "rewritePureWithQueries does not modify rawPathInfo" $ do
        req <- seenBy $ rewritePureWithQueries addFoo
        pathInfo req `shouldBe` ["foo", "test"]
        queryString req `shouldBe` [("bar", Just "baz")]
        rawPathInfo req `shouldBe` "/test"
  where
    addFoo :: PathsAndQueries -> a -> PathsAndQueries
    addFoo (ps, qs) _ = ("foo" : ps, ("bar", Just "baz") : qs)

    seenBy :: Middleware -> IO Request
    seenBy mw = do
        ref <- newIORef defaultRequest
        let app req respond = do
                writeIORef ref req
                respond $ responseLBS status200 [] ""
            original = defaultRequest{rawPathInfo = "/test", pathInfo = ["test"]}
        _ <- runSession (request original) (mw app)
        readIORef ref
