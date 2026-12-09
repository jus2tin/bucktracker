-- | Track Settings Step SET-1 (docs\/phases\/track-settings-and-budget-algebra-spec.md
-- §2, §6.1.1): concrete 'formatMoney' assertions for both locales,
-- QuickCheck round-trip law coverage for the 6 new plain enum codecs
-- (CLAUDE.md "QuickCheck Lawfulness"), and 'mkSurplusPolicy''s
-- positive\/negative cases.
module Domain.SettingsSpec (spec) where

import Domain.Error (DomainError (InvalidSurplusPolicy, SurplusCapMustBeNonNegative))
import Domain.Gen ()
import Domain.Settings
import Domain.Types (cents)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "formatMoney LocaleNl" $ do
    it "renders a 4-digit euro amount with '.' thousands and ',' decimal" $
      formatMoney LocaleNl (cents 123456) `shouldBe` "1.234,56"

    it "renders a negative amount with a leading '-' before the grouped digits" $
      formatMoney LocaleNl (cents (-123456)) `shouldBe` "-1.234,56"

    it "renders an amount under 10 euro with a zero-padded cents part" $
      formatMoney LocaleNl (cents 950) `shouldBe` "9,50"

    it "renders zero as 0,00" $
      formatMoney LocaleNl (cents 0) `shouldBe` "0,00"

  describe "formatMoney LocaleEnUs" $ do
    it "renders a 4-digit euro amount with ',' thousands and '.' decimal" $
      formatMoney LocaleEnUs (cents 123456) `shouldBe` "1,234.56"

    it "renders a negative amount with a leading '-' before the grouped digits" $
      formatMoney LocaleEnUs (cents (-123456)) `shouldBe` "-1,234.56"

    it "renders an amount under 10 euro with a zero-padded cents part" $
      formatMoney LocaleEnUs (cents 950) `shouldBe` "9.50"

  describe "enum TextEnum codec round-trips (CLAUDE.md QuickCheck Lawfulness)" $ do
    it "themeModeFromText . themeModeToText == Just, for every mode" $
      property $ \m -> themeModeFromText (themeModeToText m) == Just m
    it "themeModeFromText rejects unknown text" $
      themeModeFromText "neon" `shouldBe` Nothing

    it "accentPaletteFromText . accentPaletteToText == Just, for every palette" $
      property $ \p -> accentPaletteFromText (accentPaletteToText p) == Just p
    it "accentPaletteFromText rejects unknown text" $
      accentPaletteFromText "bogus" `shouldBe` Nothing

    it "uiDensityFromText . uiDensityToText == Just, for every density" $
      property $ \d -> uiDensityFromText (uiDensityToText d) == Just d
    it "uiDensityFromText rejects unknown text" $
      uiDensityFromText "bogus" `shouldBe` Nothing

    it "numberLocaleFromText . numberLocaleToText == Just, for every locale" $
      property $ \l -> numberLocaleFromText (numberLocaleToText l) == Just l
    it "numberLocaleFromText rejects unknown text" $
      numberLocaleFromText "bogus" `shouldBe` Nothing

    it "defaultLandingFromText . defaultLandingToText == Just, for every landing page" $
      property $ \l -> defaultLandingFromText (defaultLandingToText l) == Just l
    it "defaultLandingFromText rejects an unknown path (never a //evil.com open redirect)" $
      defaultLandingFromText "//evil.com" `shouldBe` Nothing

    it "overspendPolicyFromText . overspendPolicyToText == Just, for every policy" $
      property $ \p -> overspendPolicyFromText (overspendPolicyToText p) == Just p
    it "overspendPolicyFromText rejects unknown text" $
      overspendPolicyFromText "bogus" `shouldBe` Nothing

  describe "mkSurplusPolicy" $ do
    it "accepts keep_in_category with no cap" $
      mkSurplusPolicy "keep_in_category" Nothing `shouldBe` Right KeepInCategory

    it "accepts sweep_to_rta with no cap" $
      mkSurplusPolicy "sweep_to_rta" Nothing `shouldBe` Right SweepToRta

    it "accepts cap_carry_at with a non-negative cap" $
      case mkSurplusPolicy "cap_carry_at" (Just (cents 5000)) of
        Right (CapCarryAt c) -> c `shouldBe` cents 5000
        other -> expectationFailure ("expected Right (CapCarryAt (cents 5000)), got " <> show other)

    it "accepts cap_carry_at with a cap of exactly zero" $
      case mkSurplusPolicy "cap_carry_at" (Just (cents 0)) of
        Right (CapCarryAt c) -> c `shouldBe` cents 0
        other -> expectationFailure ("expected Right (CapCarryAt (cents 0)), got " <> show other)

    it "rejects cap_carry_at with a negative cap" $
      mkSurplusPolicy "cap_carry_at" (Just (cents (-1))) `shouldBe` Left SurplusCapMustBeNonNegative

    it "rejects cap_carry_at with no cap at all" $
      mkSurplusPolicy "cap_carry_at" Nothing `shouldBe` Left InvalidSurplusPolicy

    it "rejects keep_in_category carrying a stray cap" $
      mkSurplusPolicy "keep_in_category" (Just (cents 100)) `shouldBe` Left InvalidSurplusPolicy

    it "rejects sweep_to_rta carrying a stray cap" $
      mkSurplusPolicy "sweep_to_rta" (Just (cents 100)) `shouldBe` Left InvalidSurplusPolicy

    it "rejects an unknown tag" $
      mkSurplusPolicy "bogus_policy" Nothing `shouldBe` Left InvalidSurplusPolicy

    it "surplusPolicyTag/surplusPolicyCap round-trip through mkSurplusPolicy, for every variant" $
      property $ \p ->
        mkSurplusPolicy (surplusPolicyTag p) (surplusPolicyCap p) == Right p
