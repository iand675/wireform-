module Main (main) where

import HTML.Encode (encodeHTML)
import HTML.Parse (parseHTML)
import Test.HTML.Derive qualified
import Test.HTML.Entities qualified
import Test.Syd


main :: IO ()
main =
  sydTest $
    describe "wireform-html-derive" $
      sequence_
        [ Test.HTML.Entities.tests
        , Test.HTML.Derive.tests
        , it "keeps bulk text after an element inside template contents" $ do
            encodeHTML (parseHTML "<template><form></form>x")
              `shouldBe` "<html><head><template><form></form>x</template></head><body></body></html>"
            encodeHTML (parseHTML "<template><div></div>ordinary &amp; text</template>")
              `shouldBe` "<html><head><template><div></div>ordinary &amp; text</template></head><body></body></html>"
        ]
