module Main (main) where

import HTML.Encode (encodeHTML)
import HTML.Parse (parseHTML, parseHTMLFragment, parseHTMLNodes)
import HTML.Value (HTMLDocument (..))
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
        , describe "selectedcontent" $ do
            it "copies every option for a multiple select in source order" $ do
              let input = "<select multiple><button><selectedcontent></selectedcontent></button><option selected value=a>A</option><optgroup label=g><option>B</option></optgroup></select>"
                  expected = "<select multiple><button><selectedcontent><option selected value=\"a\">A</option><option>B</option></selectedcontent></button><option selected value=\"a\">A</option><optgroup label=\"g\"><option>B</option></optgroup></select>"
                  doc = parseHTML input
              encodeHTML doc `shouldBe` ("<html><head></head><body>" <> expected <> "</body></html>")
              parseHTMLNodes input `shouldBe` [htmlRoot doc]
              map (encodeHTML . HTMLDocument Nothing) (parseHTMLFragment "div" Nothing input)
                `shouldBe` [expected]
            it "keeps the single-select projection as the chosen option's children" $ do
              let input = "<select><button><selectedcontent></selectedcontent></button><option>A</option><option selected><b>B</b></option></select>"
                  doc = parseHTML input
              encodeHTML doc
                `shouldBe` "<html><head></head><body><select><button><selectedcontent><b>B</b></selectedcontent></button><option>A</option><option selected><b>B</b></option></select></body></html>"
              parseHTMLNodes input `shouldBe` [htmlRoot doc]
        ]
