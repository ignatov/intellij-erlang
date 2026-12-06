/*
 * Copyright 2012-2014 Sergey Ignatov
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.intellij.erlang;

import com.intellij.openapi.util.TextRange;
import com.intellij.psi.LiteralTextEscaper;
import org.intellij.erlang.psi.ErlangStringLiteral;
import org.jetbrains.annotations.NotNull;

import java.util.Arrays;

public class ErlangStringLiteralEscaper extends LiteralTextEscaper<ErlangStringLiteral> {
  private int[] outSourceOffsets;

  public ErlangStringLiteralEscaper(ErlangStringLiteral element) {
    super(element);
  }

  @Override
  public boolean decode(@NotNull TextRange rangeInsideHost, @NotNull StringBuilder outChars) {
    TextRange.assertProperRange(rangeInsideHost);
    String text = myHost.getText();
    if (!isPlainString(text)) {
      // todo implement escapes of sigils
      outSourceOffsets = null;
      outChars.append(text, rangeInsideHost.getStartOffset(), rangeInsideHost.getEndOffset());
      return true;
    }
    String chars = rangeInsideHost.substring(text);
    outSourceOffsets = new int[chars.length() + 1];
    return parseStringCharacters(chars, outChars, outSourceOffsets);
  }

  @Override
  public int getOffsetInHost(int offsetInDecoded, @NotNull TextRange rangeInsideHost) {
    TextRange.assertProperRange(rangeInsideHost);
    if (outSourceOffsets != null) {
      int result = offsetInDecoded < outSourceOffsets.length ? outSourceOffsets[offsetInDecoded] : -1;
      if (result == -1) return -1;
      return Math.min(result, rangeInsideHost.getLength()) + rangeInsideHost.getStartOffset();
    }
    int offset = offsetInDecoded;
    offset += rangeInsideHost.getStartOffset();
    if (offset < rangeInsideHost.getStartOffset()) offset = rangeInsideHost.getStartOffset();
    if (offset > rangeInsideHost.getEndOffset()) offset = rangeInsideHost.getEndOffset();
    return offset;
  }

  @Override
  public boolean isOneLine() {
    String text = myHost.getText();
    if (text.startsWith("\"\"\"") || text.startsWith("~")) {
      return false;
    }
    return true;
  }

  /**
   * Whether the text is a plain {@code "..."} string, the only kind of literal whose escapes are decoded
   * for an injected language. Triple-quoted strings take no escapes; sigils are not handled yet.
   */
  public static boolean isPlainString(@NotNull String literalText) {
    return literalText.startsWith("\"") && !literalText.startsWith("\"\"\"");
  }

  /**
   * Erlang escape sequences, as erl_scan reads them. Fills {@code sourceOffsets[i]} with the offset in {@code chars}
   * where the decoded character {@code i} starts and returns false at the first malformed escape.
   */
  static boolean parseStringCharacters(@NotNull String chars, @NotNull StringBuilder outChars, int[] sourceOffsets) {
    Arrays.fill(sourceOffsets, -1);
    int outOffset = outChars.length();
    int index = 0;
    while (index < chars.length()) {
      sourceOffsets[outChars.length() - outOffset] = index;
      char c = chars.charAt(index++);
      if (c != '\\') {
        outChars.append(c);
        continue;
      }
      if (index == chars.length()) return false;
      c = chars.charAt(index++);
      if (isOctalDigit(c)) {
        int code = c - '0';
        for (int i = 0; i < 2 && index < chars.length() && isOctalDigit(chars.charAt(index)); i++) {
          code = code * 8 + chars.charAt(index++) - '0';
        }
        outChars.append((char)code);
      }
      else if (c == 'x') {
        int start;
        int end;
        if (index < chars.length() && chars.charAt(index) == '{') {
          start = index + 1;
          end = chars.indexOf('}', start);
          if (end < 0) return false;
          index = end + 1;
        }
        else {
          start = index;
          end = index + 2;
          index = end;
        }
        if (end > chars.length() || start == end) return false;
        int code = 0;
        for (int i = start; i < end; i++) {
          int digit = Character.digit(chars.charAt(i), 16);
          if (digit < 0 || code > Character.MAX_CODE_POINT) return false;
          code = code * 16 + digit;
        }
        if (!Character.isValidCodePoint(code)) return false;
        outChars.appendCodePoint(code);
      }
      else if (c == '^') {
        if (index == chars.length()) return false;
        char control = chars.charAt(index++);
        outChars.append(control == '?' ? '\u007f' : (char)(control & 31));
      }
      else {
        outChars.append(switch (c) {
          case 'b' -> '\b';
          case 'd' -> '\u007f';
          case 'e' -> '\u001b';
          case 'f' -> '\f';
          case 'n' -> '\n';
          case 'r' -> '\r';
          case 's' -> ' ';
          case 't' -> '\t';
          case 'v' -> '\u000b';
          default -> c;
        });
      }
    }
    sourceOffsets[outChars.length() - outOffset] = index;
    return true;
  }

  /**
   * The text of a plain {@code "..."} string that holds {@code value}, without the quotes, written over {@code oldContent}.
   * The source of the unchanged start and end of the value is kept as it is; only the changed middle is escaped.
   * In it, line breaks and tabs stay unescaped when {@code oldContent} holds them unescaped.
   */
  @NotNull
  public static String escapeStringCharacters(@NotNull String value, @NotNull String oldContent) {
    StringBuilder oldValue = new StringBuilder();
    int[] offsets = new int[oldContent.length() + 1];
    if (parseStringCharacters(oldContent, oldValue, offsets)) {
      int prefix = 0;
      int max = Math.min(oldValue.length(), value.length());
      while (prefix < max && oldValue.charAt(prefix) == value.charAt(prefix)) prefix++;
      int suffix = 0;
      while (suffix < max - prefix &&
             oldValue.charAt(oldValue.length() - 1 - suffix) == value.charAt(value.length() - 1 - suffix)) {
        suffix++;
      }
      String result = oldContent.substring(0, offsets[prefix]) +
                      escape(value.substring(prefix, value.length() - suffix), oldContent) +
                      oldContent.substring(offsets[oldValue.length() - suffix]);
      StringBuilder decoded = new StringBuilder();
      if (parseStringCharacters(result, decoded, new int[result.length() + 1]) && decoded.toString().equals(value)) {
        return result;
      }
    }
    return escape(value, oldContent);
  }

  @NotNull
  private static String escape(@NotNull String value, @NotNull String oldContent) {
    boolean rawLineBreaks = oldContent.indexOf('\n') >= 0;
    boolean rawTabs = oldContent.indexOf('\t') >= 0;
    StringBuilder result = new StringBuilder(value.length());
    for (int i = 0; i < value.length(); i++) {
      char c = value.charAt(i);
      switch (c) {
        case '\\' -> result.append("\\\\");
        case '"' -> result.append("\\\"");
        case '\b' -> result.append("\\b");
        case '\u007f' -> result.append("\\d");
        case '\u001b' -> result.append("\\e");
        case '\f' -> result.append("\\f");
        case '\n' -> result.append(rawLineBreaks ? "\n" : "\\n");
        case '\r' -> result.append("\\r");
        case '\t' -> result.append(rawTabs ? "\t" : "\\t");
        case '\u000b' -> result.append("\\v");
        default -> {
          if (c < ' ') result.append('\\').append(String.format("%03o", (int)c));
          else result.append(c);
        }
      }
    }
    return result.toString();
  }

  private static boolean isOctalDigit(char c) {
    return c >= '0' && c <= '7';
  }
}
