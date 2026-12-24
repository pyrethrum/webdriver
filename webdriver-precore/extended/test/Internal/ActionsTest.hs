module Internal.ActionsTest (tests) where

import Data.Aeson qualified as A
import Data.Aeson (toJSON)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import WebDriverPreCore.Extended.HTTP.Actions (ElementValue (..), setElementValueWith)
import WebDriverPreCore.Extended.HTTP.Base.Protocol (ElementId (..), Script (..))

tests :: TestTree
tests =
  testGroup
    "HTTP Actions"
    [ testCase "assignScript text sets value" $
        assignScript ("Ada" :: Text)
          @?= MkScript "arguments[0].value = arguments[1];" [A.String "Ada"],
      testCase "assignScript bool sets checked" $
        assignScript True
          @?= MkScript "arguments[0].checked = arguments[1];" [A.Bool True],
      testCase "setElementValueWith prepends element reference" $ do
        ref <- newIORef $ MkScript "" []
        setElementValueWith (\s -> writeIORef ref s >> pure A.Null) (MkElement "el-1") True
        readIORef ref
          >>= (@?= MkScript "arguments[0].checked = arguments[1];" [toJSON (MkElement "el-1"), A.Bool True])
    ]
