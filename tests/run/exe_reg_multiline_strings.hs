{-# LANGUAGE MultilineStrings #-}
-- Regression test for GHC 9.12 MultilineStrings (GHC Proposal #569, tui-launcher pattern).
module Main where

defaultConfigText :: String
defaultConfigText =
    """
    [layout]
    tile-width = 20
    """

main :: IO ()
main = do
  let showCase name s = putStrLn (name ++ " = " ++ show s)
  showCase "tui_launcher" defaultConfigText
  showCase "empty" """"""
  showCase "single" """hello"""
  showCase "closing_col0" """
    [layout]
    tile-width = 20
"""
  showCase "closing_deeper" """
    [layout]
    tile-width = 20
        """
  showCase "closing_same_line" """
    line1
    line2"""
  showCase "first_nonempty" """first
    second
      third
    """
  showCase "first_spaces_nl" """   
    hello
    """
  showCase "blank_between" """
    a

    b
    """
  showCase "ws_only_lines" """
    a
        
  
    b
    """
  showCase "trailing_blank" """
    a

    """
  showCase "quotes_inside" """
    "one" and ""two"" and \"\"\"three\"\"\"
    """
  showCase "escaped_empty_indent" """
    \&  indented
    normal
    """
  showCase "escaped_nl_in_line" """
    a\nb
    c
    """
  showCase "string_gap_indent" """
    hello \
      \world
      next
    """
  showCase "only_nl_1" """
"""
  showCase "only_nl_2" """

"""
  showCase "only_nl_3" """


"""
  showCase "only_spaces" """   """
  showCase "mixed_tab_space" """
	a
    b
    """
  showCase "tab_after_2" """
  	a
    b
    """
  showCase "quotes_before_close_esc" """foo\""""
  showCase "raw_empty_escape_line" """
    a
      \&
    b
    """
  showCase "closing_with_empty_escape" """
    a
    \&"""
  showCase "layout_after_multiline" (do
    let x = """
            hello
            world
""" ++ "!"
    x)
