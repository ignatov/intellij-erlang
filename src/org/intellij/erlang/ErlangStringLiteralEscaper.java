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
import org.intellij.erlang.editor.ErlangStringManipulator;
import org.intellij.erlang.psi.ErlangStringLiteral;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import java.util.Arrays;

public class ErlangStringLiteralEscaper extends LiteralTextEscaper<ErlangStringLiteral> {
  private String myLastText;
  private TextRange myLastRange;
  private int[] mySourceOffsets;

  public ErlangStringLiteralEscaper(ErlangStringLiteral element) {
    super(element);
  }

  @Override
  public boolean decode(@NotNull TextRange rangeInsideHost, @NotNull StringBuilder outChars) {
    // todo implement proper java-like string escapes support
    TextRange.assertProperRange(rangeInsideHost);
    String text = myHost.getText();
    String indent = ErlangStringManipulator.getTripleQuotedIndent(text);
    if (indent.isEmpty()) {
      myLastText = null;
      myLastRange = null;
      mySourceOffsets = null;
      outChars.append(text, rangeInsideHost.getStartOffset(), rangeInsideHost.getEndOffset());
      return true;
    }
    myLastText = text;
    myLastRange = rangeInsideHost;
    mySourceOffsets = decodeStrippingIndent(text, rangeInsideHost, indent, outChars);
    return true;
  }

  @Override
  public int getOffsetInHost(int offsetInDecoded, @NotNull TextRange rangeInsideHost) {
    TextRange.assertProperRange(rangeInsideHost);
    String text = myHost.getText();
    String indent = ErlangStringManipulator.getTripleQuotedIndent(text);
    if (indent.isEmpty()) {
      int offset = offsetInDecoded + rangeInsideHost.getStartOffset();
      if (offset < rangeInsideHost.getStartOffset()) offset = rangeInsideHost.getStartOffset();
      if (offset > rangeInsideHost.getEndOffset()) offset = rangeInsideHost.getEndOffset();
      return offset;
    }
    int[] offsets = text.equals(myLastText) && rangeInsideHost.equals(myLastRange) && mySourceOffsets != null
                    ? mySourceOffsets
                    : decodeStrippingIndent(text, rangeInsideHost, indent, null);
    if (offsetInDecoded < 0) return offsets[0];
    if (offsetInDecoded >= offsets.length) return offsets[offsets.length - 1];
    return offsets[offsetInDecoded];
  }

  private static int @NotNull [] decodeStrippingIndent(@NotNull String text,
                                                       @NotNull TextRange rangeInsideHost,
                                                       @NotNull String indent,
                                                       @Nullable StringBuilder outChars) {
    int start = rangeInsideHost.getStartOffset();
    int end = rangeInsideHost.getEndOffset();
    int indentLength = indent.length();
    int[] offsets = new int[end - start + 1];
    int decodedLen = 0;
    int i = start;
    if (start > 0) {
      int lineStart = text.lastIndexOf('\n', start - 1) + 1;
      if (lineStart > 0 && start < lineStart + indentLength && text.regionMatches(lineStart, indent, 0, indentLength)) {
        i = Math.min(end, lineStart + indentLength);
      }
    }
    while (i < end) {
      if (i > 0 && text.charAt(i - 1) == '\n' && text.regionMatches(i, indent, 0, indentLength)) {
        i = Math.min(end, i + indentLength);
        continue;
      }
      offsets[decodedLen++] = i;
      if (outChars != null) {
        outChars.append(text.charAt(i));
      }
      i++;
    }
    offsets[decodedLen] = end;
    return Arrays.copyOf(offsets, decodedLen + 1);
  }

  @Override
  public boolean isOneLine() {
    String text = myHost.getText();
    if (text.startsWith("\"\"\"") || text.startsWith("~")) {
      return false;
    }
    return true;
  }
}

