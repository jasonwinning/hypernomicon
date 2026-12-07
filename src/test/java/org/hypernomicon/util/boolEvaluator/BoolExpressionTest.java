/*
 * Copyright 2015-2026 Jason Winning
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 */

package org.hypernomicon.util.boolEvaluator;

import static org.hypernomicon.util.boolEvaluator.BoolExpression.*;
import static org.hypernomicon.util.boolEvaluator.BoolExpressionToken.TokenType.*;

import static org.junit.jupiter.api.Assertions.*;

import java.text.ParseException;
import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.Test;

//---------------------------------------------------------------------------

/**
 * How an expression's variables are read: the tokenizer reads a run of digits starting with 1 to 9 as one
 * number, and the two text helpers find the same numbers in any text, valid expression or not, keeping the
 * rest of the text as it is. The Queries tab uses the helpers to keep a custom expression's row numbers in
 * step when a row is removed.
 */
class BoolExpressionTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** The variables the tokenizer reads in the text, in order */
  private static List<Integer> tokenizerVars(String text) throws ParseException
  {
    List<Integer> vars = new ArrayList<>();

    create(text).iterator().forEachRemaining(token ->
    {
      if (token.type == VAR)
        vars.add(token.varNum);
    });

    return vars;
  }

//---------------------------------------------------------------------------

  @Test
  void refersToVarFindsWholeNumbersOnly()
  {
    assertTrue (refersToVar("1 or 3"             , 3 ));
    assertTrue (refersToVar("(1 or 2)and not(3)" , 3 ));
    assertTrue (refersToVar("1 or 12"            , 12));
    assertFalse(refersToVar("1 or 12"            , 2 ));
    assertFalse(refersToVar("21"                 , 1 ));
    assertFalse(refersToVar(""                   , 1 ));
  }

//---------------------------------------------------------------------------

  @Test
  void aNumberStartingWithZeroIsNotAVariable()
  {
    // The tokenizer rejects a 0, so "03" refers to no row and is left as it is

    assertFalse(refersToVar("03 or 1", 3));
    assertEquals("03 or 1", renumberAfterRemovingVar("03 or 1", 2));
  }

//---------------------------------------------------------------------------

  @Test
  void numbersAboveTheRemovedOneMoveDown()
  {
    assertEquals("1 or 2"                 , renumberAfterRemovingVar("1 or 3"                 , 2));
    assertEquals("(1 or 11) and not 2"    , renumberAfterRemovingVar("(1 or 12) and not 3"    , 2));
    assertEquals("9 or 1"                 , renumberAfterRemovingVar("10 or 2"                , 1));
    assertEquals("1and(2or3)"             , renumberAfterRemovingVar("1and(3or4)"             , 2));
  }

//---------------------------------------------------------------------------

  @Test
  void numbersBelowTheRemovedOneAndTheRestOfTheTextAreKept()
  {
    assertEquals("1 and 2"                , renumberAfterRemovingVar("1 and 2"                , 3));
    assertEquals("  1   AND  Not 2 "      , renumberAfterRemovingVar("  1   AND  Not 3 "      , 2));
    assertEquals("1 or x2"                , renumberAfterRemovingVar("1 or x3"                , 2));  // Not a valid expression; its numbers are rewritten all the same
    assertEquals(""                       , renumberAfterRemovingVar(""                       , 1));
  }

//---------------------------------------------------------------------------

  @Test
  void aNumberTooLargeToReadIsKept()
  {
    assertFalse(refersToVar("99999999999", 9));
    assertEquals("99999999999 or 2", renumberAfterRemovingVar("99999999999 or 3", 1));
  }

//---------------------------------------------------------------------------

  @Test
  void aNumberTooLargeToReadIsAParseError()
  {
    ParseException e = assertThrows(ParseException.class, () -> create("1 or 99999999999"));

    assertEquals(5, e.getErrorOffset(), "The error should point at the number");
    assertDoesNotThrow(() -> create("1 or 2147483647"));
  }

//---------------------------------------------------------------------------

  @Test
  void aDigitOtherThan0To9ContinuesANumber() throws ParseException
  {
    // The tokenizer takes any kind of digit after the first, so a 1 followed by an Arabic-Indic two is 12

    String text = "1٢ or 13";

    assertEquals(List.of(12, 13), tokenizerVars(text));
    assertTrue (refersToVar(text, 12));
    assertFalse(refersToVar(text, 1 ));
    assertEquals("11 or 12", renumberAfterRemovingVar(text, 1));
  }

//---------------------------------------------------------------------------

  @Test
  void theHelpersAgreeWithTheTokenizer() throws ParseException
  {
    for (String text : List.of("1", "12", "1 or 12", "(3 and not 21)", "10and2", "9 OR (19 or 109)", "not(4)or 44", "1٢ or 2"))
    {
      List<Integer> vars = tokenizerVars(text);

      for (int num = 1; num <= 150; num++)
      {
        assertEquals(vars.contains(num), refersToVar(text, num), "Does \"" + text + "\" refer to " + num + '?');

        if (vars.contains(num)) continue;

        // Removing a variable the text does not use moves each variable above it one lower

        int removed = num;
        List<Integer> expected = vars.stream().map(varNum -> varNum > removed ? varNum - 1 : varNum).toList();

        assertEquals(expected, tokenizerVars(renumberAfterRemovingVar(text, removed)), "\"" + text + "\" after removing " + removed);
      }
    }
  }

//---------------------------------------------------------------------------

}
