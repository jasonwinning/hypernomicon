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

import java.text.ParseException;
import java.util.*;

import static org.hypernomicon.util.Util.*;
import static org.hypernomicon.util.boolEvaluator.BoolExpressionToken.TokenType.*;

//---------------------------------------------------------------------------

public final class BoolExpression
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** A variable in an expression's text: where it starts and ends, and its number, or -1 if it is too large to read */
  private record VarSpan(int start, int end, int num) { }

//---------------------------------------------------------------------------

  private final String input;
  private final Queue<BoolExpressionToken> tokens;
  private int pos = 0;

  Iterator<BoolExpressionToken> iterator() { return tokens.iterator(); }  // This class doesn't implement Iterable because the iterator doesn't need to be publicly accessible

  public static BoolExpression create(String string) throws ParseException  { return new BoolExpression(string); }

  /** Whether the expression text refers to the variable with the given number; the text need not be a valid expression */
  public static boolean refersToVar(String input, int varNum) { return varSpans(input).stream().anyMatch(span -> span.num() == varNum); }

  /** The number of the variable between the given indexes of the text, or -1 if it is too large to read */
  private static int readVarNum(String text, int start, int end) { return parseInt(text.substring(start, end), -1); }

//---------------------------------------------------------------------------

  private BoolExpression(String input) throws ParseException
  {
    this.input = input.toLowerCase();

    tokens = new LinkedList<>();
    BoolExpressionToken token;

    do
    {
      token = getNext();
      tokens.add(token);
    }
    while (token.type != END);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private BoolExpressionToken getNext() throws ParseException
  {
    while (pos < input.length() && Character.isWhitespace(input.charAt(pos)))
      ++pos;

    if (pos >= input.length())
      return new BoolExpressionToken(END, pos);

    int start = pos++,
        varEndNdx = varEnd(input, start);

    if (varEndNdx > 0)
    {
      int varNum = readVarNum(input, start, varEndNdx);

      if (varNum < 0)
        throw new ParseException("Number too large", start);

      pos = varEndNdx;
      return new BoolExpressionToken(varNum, start);
    }

    switch (input.charAt(start))
    {
      case '(' :

        return new BoolExpressionToken(LP, start);

      case ')' :

        return new BoolExpressionToken(RP, start);

      case 'n' :

        if (input.startsWith("ot", pos))
        {
          pos += 2;
          return new BoolExpressionToken(NOT, start);
        }

        break;

      case 'a' :

        if (input.startsWith("nd", pos))
        {
          pos += 2;
          return new BoolExpressionToken(AND, start);
        }

        break;

      case 'o' :

        if (input.startsWith("r", pos))
        {
          pos += 1;
          return new BoolExpressionToken(OR, start);
        }

        break;
    }

    throw new ParseException("Invalid character(s)", start);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The expression text with each variable numbered above the given number renumbered one lower, as when
   * the variable with that number is removed and those after it move up. The rest of the text is kept as
   * it is, and it need not be a valid expression.
   */
  public static String renumberAfterRemovingVar(String input, int varNum)
  {
    StringBuilder result = new StringBuilder();
    int copiedNdx = 0;

    for (VarSpan span : varSpans(input))
    {
      if (span.num() > varNum)
      {
        result.append(input, copiedNdx, span.start()).append(span.num() - 1);
        copiedNdx = span.end();
      }
    }

    return result.append(input, copiedNdx, input.length()).toString();
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Where the variable that starts at the given index of the text ends, or -1 if no variable starts there. A
   * variable is a digit from 1 to 9 and every digit after it, of any kind, but not a digit that continues a
   * run of digits, so the 3 of "03" is not one. The tokenizer and the text helpers both find variables this
   * way, so they always agree on which numbers a text holds.
   */
  private static int varEnd(String text, int start)
  {
    char firstDigit = text.charAt(start);

    if ((firstDigit < '1') || (firstDigit > '9') || ((start > 0) && Character.isDigit(text.charAt(start - 1))))
      return -1;

    int endNdx = start + 1;

    while ((endNdx < text.length()) && Character.isDigit(text.charAt(endNdx)))
      endNdx++;

    return endNdx;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** The variables in the text, found the way the tokenizer finds them; the text need not be a valid expression */
  private static List<VarSpan> varSpans(String text)
  {
    List<VarSpan> spans = new ArrayList<>();
    int ndx = 0;

    while (ndx < text.length())
    {
      int endNdx = varEnd(text, ndx);

      if (endNdx < 0)
        ndx++;
      else
      {
        spans.add(new VarSpan(ndx, endNdx, readVarNum(text, ndx, endNdx)));
        ndx = endNdx;
      }
    }

    return spans;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}
