/*
 * Copyright 2012-2015 Sergey Ignatov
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

package org.intellij.erlang.editor;

import com.intellij.openapi.util.TextRange;
import com.intellij.psi.AbstractElementManipulator;
import com.intellij.util.IncorrectOperationException;
import org.intellij.erlang.psi.ErlangStringLiteral;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

public class ErlangStringManipulator extends AbstractElementManipulator<ErlangStringLiteral> {
  @Override
  public ErlangStringLiteral handleContentChange(@NotNull ErlangStringLiteral psi, @NotNull TextRange range, String newContent) throws IncorrectOperationException {
    String oldText = psi.getText();
    TripleQuotedInfo info = parseTripleQuoted(oldText);
    String replacement = newContent;
    if (info != null) {
      String indent = info.indent();
      if (!indent.isEmpty()) {
        int start = range.getStartOffset();
        int end = range.getEndOffset();
        int startCol = startIndentColumn(oldText, start, indent);
        int endNeed = trailingIndentNeed(oldText, end, info.contentRange().getEndOffset(), indent);
        replacement = indentLines(newContent, indent, startCol, endNeed);
      }
      if (info.emptyWithoutClosingNewline() &&
          range.equals(info.contentRange()) &&
          !newContent.isEmpty()) {
        int start = range.getStartOffset();
        String lineSep = start >= 2 && oldText.charAt(start - 2) == '\r' ? "\r\n" : "\n";
        replacement = replacement + lineSep;
      }
    }
    String newText = oldText.substring(0, range.getStartOffset()) + replacement + oldText.substring(range.getEndOffset());
    return psi.updateText(newText);
  }

  @NotNull
  @Override
  public TextRange getRangeInElement(@NotNull ErlangStringLiteral element) {
    return getStringTokenRange(element);
  }

  public static @NotNull String getTripleQuotedIndent(@NotNull String text) {
    TripleQuotedInfo info = parseTripleQuoted(text);
    return info != null ? info.indent() : "";
  }

  private static TextRange getStringTokenRange(ErlangStringLiteral element) {
    String text = element.getText();
    TripleQuotedInfo tripleQuoted = parseTripleQuoted(text);
    if (tripleQuoted != null) return tripleQuoted.contentRange();

    int length = text.length();
    int start = skipSigilPrefix(text);
    if (start >= length) return TextRange.create(length, length);
    char open = text.charAt(start);
    int contentStart = start + 1;
    int end = length > contentStart && text.charAt(length - 1) == closingDelimiter(open) ? length - 1 : length;
    return TextRange.create(contentStart, end);
  }

  private static int skipSigilPrefix(@NotNull String text) {
    int length = text.length();
    int start = 0;
    if (start < length && text.charAt(start) == '~') {
      start++;
      if (start < length && "bBsS".indexOf(text.charAt(start)) >= 0) start++;
    }
    return start;
  }

  // The rest of the opening line and the line of the closing quotes are not part of the string (EEP 64)
  private static @Nullable TripleQuotedInfo parseTripleQuoted(@NotNull String text) {
    int length = text.length();
    int start = skipSigilPrefix(text);
    int quotes = 0;
    while (start + quotes < length && text.charAt(start + quotes) == '"') quotes++;
    if (quotes < 3) return null;

    int contentStart = start + quotes;
    boolean hasClosingQuotes = length >= contentStart + quotes && endsWithQuotes(text, quotes);
    int end = hasClosingQuotes ? length - quotes : length;

    String indent = "";
    int contentEnd = end;
    if (hasClosingQuotes) {
      int lastLineStart = end;
      while (lastLineStart > contentStart && isHorizontalIndent(text.charAt(lastLineStart - 1))) lastLineStart--;
      if (lastLineStart > contentStart && text.charAt(lastLineStart - 1) == '\n') {
        indent = text.substring(lastLineStart, end);
        contentEnd = lastLineStart - 1;
        if (contentEnd > contentStart && text.charAt(contentEnd - 1) == '\r') contentEnd--;
      }
    }

    int lineBreak = contentStart;
    while (lineBreak < end && isBlank(text.charAt(lineBreak))) lineBreak++;
    if (lineBreak < end && text.charAt(lineBreak) == '\n') contentStart = lineBreak + 1;

    boolean emptyWithoutClosingNewline = hasClosingQuotes && contentStart > contentEnd;
    return new TripleQuotedInfo(TextRange.create(contentStart, Math.max(contentStart, contentEnd)), indent, emptyWithoutClosingNewline);
  }

  private static int indentPrefixOffset(@NotNull String text, int offset, @NotNull String indent) {
    if (offset <= 0) return -1;
    int lineStart = text.lastIndexOf('\n', offset - 1) + 1;
    if (lineStart <= 0) return -1;
    int rel = offset - lineStart;
    return rel < indent.length() && text.regionMatches(lineStart, indent, 0, indent.length()) ? rel : -1;
  }

  private static int startIndentColumn(@NotNull String text, int start, @NotNull String indent) {
    if (start > 0 && text.charAt(start - 1) == '\n') return 0;
    int rel = indentPrefixOffset(text, start, indent);
    return rel >= 0 ? rel : indent.length();
  }

  private static int trailingIndentNeed(@NotNull String text, int end, int contentEnd, @NotNull String indent) {
    if (end >= contentEnd || text.charAt(end) == '\n' || text.charAt(end) == '\r') return 0;
    if (end > 0 && text.charAt(end - 1) == '\n') return 0;
    int rel = indentPrefixOffset(text, end, indent);
    return rel >= 0 ? rel : indent.length();
  }

  private static @NotNull String indentLines(@NotNull String content, @NotNull String indent,
                                             int startCol, int endNeed) {
    StringBuilder result = new StringBuilder(content.length() + indent.length() * 4);
    int len = content.length();
    int lineStart = 0;
    int prefixStart = startCol;
    while (lineStart <= len) {
      int newline = content.indexOf('\n', lineStart);
      boolean isLast = newline < 0;
      int lineEnd = isLast ? len : newline;
      int textEnd = lineEnd > lineStart && content.charAt(lineEnd - 1) == '\r' ? lineEnd - 1 : lineEnd;
      if (textEnd > lineStart) {
        if (prefixStart < indent.length()) result.append(indent, prefixStart, indent.length());
      }
      else if (isLast && prefixStart < endNeed) {
        result.append(indent, prefixStart, endNeed);
      }
      result.append(content, lineStart, lineEnd);
      if (isLast) break;
      result.append('\n');
      lineStart = newline + 1;
      prefixStart = 0;
    }
    return result.toString();
  }

  private static boolean endsWithQuotes(String text, int quotes) {
    for (int i = text.length() - quotes; i < text.length(); i++) {
      if (text.charAt(i) != '"') return false;
    }
    return true;
  }

  private static boolean isHorizontalIndent(char c) {
    return c == ' ' || c == '\t';
  }

  private static boolean isBlank(char c) {
    return c == ' ' || c == '\t' || c == '\r';
  }

  private static char closingDelimiter(char open) {
    return switch (open) {
      case '(' -> ')';
      case '[' -> ']';
      case '{' -> '}';
      case '<' -> '>';
      default -> open;
    };
  }

  private record TripleQuotedInfo(@NotNull TextRange contentRange,
                                  @NotNull String indent,
                                  boolean emptyWithoutClosingNewline) {
  }
}
