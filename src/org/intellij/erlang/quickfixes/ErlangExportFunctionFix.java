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

package org.intellij.erlang.quickfixes;

import com.intellij.codeInsight.intention.preview.IntentionPreviewInfo;
import com.intellij.codeInspection.LocalQuickFixAndIntentionActionOnPsiElement;
import com.intellij.openapi.application.ApplicationManager;
import com.intellij.openapi.application.ReadAction;
import com.intellij.openapi.command.WriteCommandAction;
import com.intellij.openapi.editor.Editor;
import com.intellij.openapi.editor.colors.EditorColors;
import com.intellij.openapi.editor.markup.HighlighterLayer;
import com.intellij.openapi.editor.markup.HighlighterTargetArea;
import com.intellij.openapi.editor.markup.RangeHighlighter;
import com.intellij.openapi.project.Project;
import com.intellij.openapi.ui.popup.JBPopupFactory;
import com.intellij.openapi.util.Ref;
import com.intellij.openapi.util.TextRange;
import com.intellij.psi.PsiAnchor;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiWhiteSpace;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.util.Consumer;
import com.intellij.util.containers.ContainerUtil;
import org.intellij.erlang.psi.ErlangAttribute;
import org.intellij.erlang.psi.ErlangExport;
import org.intellij.erlang.psi.ErlangExportFunctions;
import org.intellij.erlang.psi.ErlangFile;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.ErlangQAtom;
import org.intellij.erlang.psi.impl.ErlangElementFactory;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.statistics.ErlangUsageCounters;
import org.jetbrains.annotations.NotNull;
import org.jetbrains.annotations.Nullable;

import javax.swing.*;
import java.awt.*;
import java.util.ArrayList;
import java.util.List;
import java.util.stream.Collectors;

public class ErlangExportFunctionFix extends LocalQuickFixAndIntentionActionOnPsiElement {
  private static final int MAX_EXPORT_STRING_LENGTH = 80;

  public ErlangExportFunctionFix(ErlangFunction function) {
    super(function);
  }

  @NotNull
  @Override
  public String getFamilyName() {
    return "Export function";
  }

  @NotNull
  @Override
  public String getText() {
    return getFamilyName();
  }

  @Override
  public void invoke(@NotNull Project project,
                     @NotNull PsiFile file,
                     @Nullable Editor editor,
                     @NotNull PsiElement startElement,
                     @Nullable PsiElement endElement) {
    ErlangUsageCounters.countQuickFix(project, getClass());
    if (startElement instanceof ErlangFunction) {
      processFunction(project, (ErlangFunction) startElement, editor);
    }
  }

  @Override
  public boolean isAvailable(@NotNull Project project,
                             @NotNull PsiFile file,
                             @NotNull PsiElement startElement,
                             @NotNull PsiElement endElement) {
    return !(startElement instanceof ErlangFunction function) ||
           !(file instanceof ErlangFile erlangFile) ||
           canBeExported(erlangFile, function);
  }

  @Override
  public @NotNull IntentionPreviewInfo generatePreview(@NotNull Project project,
                                                       @NotNull Editor editor,
                                                       @NotNull PsiFile file) {
    return IntentionPreviewInfo.EMPTY;
  }

  private static void processFunction(@NotNull final Project project,
                                      @NotNull final ErlangFunction function,
                                      @Nullable Editor editor) {
    if (!(function.getContainingFile() instanceof ErlangFile file)) return;

    if (!canBeExported(file, function)) return;

    var macroAnchor = getMacroExportAnchor(file, function);
    var exports = getExportsBelow(file, getExportPsiElements(file), macroAnchor);

    if (exports.isEmpty()) {
      createNewExport(project, file, function, macroAnchor);
      return;
    }

    if (editor == null || ApplicationManager.getApplication().isUnitTestMode() || ApplicationManager.getApplication().isHeadlessEnvironment()) {
      var first = ContainerUtil.getFirstItem(exports);
      assert first != null;
      updateExport(project, function, first);
      return;
    }

    var notEmptyExports = getNotEmptyExports(exports);
    var exportsShow = new ArrayList<PsiElement>(exports);

    if (exports.size() == notEmptyExports.size()) {
      exportsShow.add(createExport(project, ""));
    }

    Consumer<PsiAnchor> onClick = anchor ->
      WriteCommandAction.writeCommandAction(project, file)
        .withName("Export Function")
        .run(() -> {
          PsiElement erlangExport = anchor.retrieve();
          PsiDocumentManager.getInstance(project).commitAllDocuments();

          if (erlangExport instanceof ErlangExport erlangExportTyped) {
            updateExport(project, function, erlangExportTyped);
          }
          else {
            createNewExport(project, file, function, exports.isEmpty() ? null : exports.get(exports.size() - 1).getParent());
          }
        });

    // Variable to store the current highlighter
    Ref<RangeHighlighter> currentHighlighter = new Ref<>();

    List<PsiAnchor> collect = exportsShow.stream().map(PsiAnchor::create).collect(Collectors.toList());
    JBPopupFactory.getInstance().createPopupChooserBuilder(collect)
                  .setTitle("Choose Export")
                  .setMovable(false)
                  .setResizable(false)
                  .setItemChosenCallback(onClick)
                  .setItemSelectedCallback(anchor -> {
                    removeHighlighter(editor, currentHighlighter);

                    PsiElement element = anchor == null ? null : anchor.retrieve();
                    if (element instanceof ErlangExport export && export.getExportFunctions() != null) {
                      TextRange range = export.getExportFunctions().getTextRange();
                      currentHighlighter.set(editor.getMarkupModel().addRangeHighlighter(
                        range.getStartOffset(), range.getEndOffset(),
                        HighlighterLayer.SELECTION, EditorColors.SEARCH_RESULT_ATTRIBUTES.getDefaultAttributes(),
                        HighlighterTargetArea.EXACT_RANGE));
                    }
                  })

                  .setRequestFocus(true)
                  .setRenderer(getRenderer())
                  .setCancelCallback(() -> {
                    removeHighlighter(editor, currentHighlighter);
                    return true;
                  })
                  .createPopup()
                  .showInBestPositionFor(editor);
  }

  private static void removeHighlighter(@NotNull Editor editor, @NotNull Ref<RangeHighlighter> currentHighlighter) {
    // Remove previous highlighter
    RangeHighlighter highlighter = currentHighlighter.get();
    if (highlighter != null) {
      editor.getMarkupModel().removeHighlighter(highlighter);
      currentHighlighter.set(null);
    }
  }

  @NotNull
  private static DefaultListCellRenderer getRenderer() {
    return new DefaultListCellRenderer() {
      @NotNull
      @Override
      public Component getListCellRendererComponent(@NotNull JList list,
                                                    Object value,
                                                    int index,
                                                    boolean isSelected,
                                                    boolean cellHasFocus) {
        var rendererComponent = super.getListCellRendererComponent(list, value, index, isSelected, cellHasFocus);

        String text = ReadAction.computeBlocking(() -> {
          PsiElement e = ((PsiAnchor) value).retrieve();
          if (e instanceof ErlangExport export && export.getExportFunctions() != null) {
            // Replace consecutive whitespace outside quoted atoms with one space
            var trimmedText = formatExportLabel(export.getExportFunctions());
            return getPrettyPrefix(trimmedText);
          }
          return "Add a new -export() attribute";
        });

        setText(text);

        return rendererComponent;
      }

      @NotNull
      private static String formatExportLabel(@NotNull ErlangExportFunctions exportFunctions) {
        var result = new StringBuilder();
        var lastLeaf = PsiTreeUtil.getDeepestLast(exportFunctions);
        var pendingSpace = false;
        for (PsiElement leaf = PsiTreeUtil.getDeepestFirst(exportFunctions); leaf != null; leaf = PsiTreeUtil.nextLeaf(leaf)) {
          if (leaf instanceof PsiWhiteSpace) {
            pendingSpace = true;
          }
          else if (!(leaf instanceof PsiComment)) {
            if (pendingSpace && !result.isEmpty()) {
              result.append(' ');
            }
            pendingSpace = false;
            result.append(leaf.getText());
          }
          if (leaf == lastLeaf) break;
        }
        return result.toString();
      }

      @NotNull
      private static String getPrettyPrefix(@NotNull String s) {
        if (s.length() > MAX_EXPORT_STRING_LENGTH) {
          return s.substring(0, MAX_EXPORT_STRING_LENGTH - 2) + "...";
        }

        return s;
      }
    };
  }

  private static void updateExport(@NotNull Project project,
                                   @NotNull ErlangFunction function,
                                   @Nullable ErlangExport oldExport) {
    if (oldExport == null) return;
    addToExport(project, oldExport, List.of(getExportText(function)));
  }

  /**
   * Adds the entries at the end of the list, after any comment that follows the last entry, in the layout of the list.
   */
  public static void addToExport(@NotNull Project project,
                                 @NotNull ErlangExport export,
                                 @NotNull List<String> functionPresentations) {
    var exportFunctions = export.getExportFunctions();
    if (exportFunctions == null || functionPresentations.isEmpty()) return;

    var documentManager = PsiDocumentManager.getInstance(project);
    var document = documentManager.getDocument(export.getContainingFile());
    if (document == null) return;
    documentManager.doPostponedOperationsAndUnblockDocument(document);
    CharSequence text = document.getCharsSequence();

    var last = ContainerUtil.getLastItem(exportFunctions.getExportFunctionList());
    int tailStart = last != null ? last.getTextRange().getEndOffset() : exportFunctions.getTextRange().getStartOffset() + 1;

    // Between the last entry and ']' there can be only whitespace, commas and comments. The commas are dropped
    // and written again; the comments stay where they are, and the new entries go after the last of them.
    StringBuilder tail = new StringBuilder();
    int lastCommentEnd = -1;
    int tailEnd = tailStart;
    while (tailEnd < text.length()) {
      char c = text.charAt(tailEnd);
      if (c == '%') {
        while (tailEnd < text.length() && text.charAt(tailEnd) != '\n') tail.append(text.charAt(tailEnd++));
        lastCommentEnd = tail.length();
      }
      else if (c == ',' || Character.isWhitespace(c)) {
        if (c != ',') tail.append(c);
        tailEnd++;
      }
      else {
        break;
      }
    }
    if (tailEnd >= text.length() || text.charAt(tailEnd) != ']') {
      document.insertString(tailStart, (last != null ? ", " : "") + String.join(", ", functionPresentations));
      documentManager.commitDocument(document);
      return;
    }

    String kept = lastCommentEnd >= 0 ? tail.substring(0, lastCommentEnd) : "";
    String rest = tail.substring(Math.max(lastCommentEnd, 0));
    String closing = rest.contains("\n") ? rest.substring(rest.lastIndexOf('\n')) : "";

    StringBuilder result = new StringBuilder();
    if (last == null) {
      result.append(String.join(", ", functionPresentations)).append(kept);
    }
    else {
      // The text before the last entry on its line tells the layout: one entry per line, comma first, or several per line
      int lastStart = last.getTextRange().getStartOffset();
      int lineStart = lastStart;
      while (lineStart > 0 && text.charAt(lineStart - 1) != '\n') lineStart--;
      String before = text.subSequence(lineStart, lastStart).toString();
      boolean commaFirst = before.strip().equals(",");
      String prefix = before.isBlank() || commaFirst ? "\n" + before : lastCommentEnd >= 0 ? "\n" + " ".repeat(before.length()) : " ";
      String comma = commaFirst ? "" : ",";

      result.append(comma).append(kept);
      for (int i = 0; i < functionPresentations.size(); i++) {
        if (i > 0) result.append(comma);
        result.append(prefix).append(functionPresentations.get(i));
      }
    }
    document.replaceString(tailStart, tailEnd, result.append(closing));
    documentManager.commitDocument(document);
  }

  private static void createNewExport(@NotNull Project project,
                                      @NotNull ErlangFile file,
                                      @NotNull ErlangFunction function,
                                      @Nullable PsiElement elementAfter) {
    if (elementAfter != null) {
      file.addAfter(createExport(project, getExportText(function)),
                    elementAfter);
      file.addAfter(ErlangElementFactory.createLeafFromText(project, "\n"), elementAfter);
      return;
    }

    var elementBefore = ErlangQuickFixBase.getAnchorElement(file);

    if (elementBefore != null) {
      ErlangQuickFixBase.addFormBefore(file, createExport(project, getExportText(function)), "\n\n", elementBefore);
    }
  }

  @NotNull
  public static String getExportText(@NotNull ErlangFunction function) {
    return function.getAtomName().getText() + "/" + function.getArity();
  }

  private static PsiElement createExport(Project project, String text) {
    return ErlangElementFactory.createExportFromText(project, text);
  }

  /**
   * For a function whose name is a macro whose {@code -define}s are all at the top level of this file, returns the last
   * such {@code -define} above the function: the export entry must go below it. Returns {@code null} when the usual
   * placement applies: the macro has no {@code -define} above the function, or the function or any {@code -define}
   * of the macro is inside {@code -ifdef}/{@code -ifndef}/{@code -if}, whose active branch the plugin does not know.
   */
  @Nullable
  static PsiElement getMacroExportAnchor(@NotNull ErlangFile file, @NotNull ErlangFunction function) {
    return getMacroExportAnchor(file, function.getAtomName(), function);
  }

  /**
   * The same as {@link #getMacroExportAnchor(ErlangFile, ErlangFunction)} for any element named by {@code nameAtom},
   * for example a type definition, whose {@code -export_type} has the same constraints.
   */
  @Nullable
  static PsiElement getMacroExportAnchor(@NotNull ErlangFile file, @Nullable ErlangQAtom nameAtom, @NotNull PsiElement element) {
    var macros = nameAtom != null ? nameAtom.getMacros() : null;
    var macrosName = macros != null ? macros.getMacrosName() : null;
    if (macrosName == null) return null;

    var name = ErlangPsiImplUtil.getNameIdentifier(macrosName).getText();
    var definitions = ContainerUtil.filter(file.getMacroses(), d -> name.equals(d.getName()));
    if (definitions.isEmpty()) return null;

    var elementOffset = element.getTextRange().getStartOffset();
    if (isInConditionalBlock(file, elementOffset)) return null;
    for (var definition : definitions) {
      if (isInConditionalBlock(file, definition.getTextRange().getStartOffset())) return null;
    }

    return ContainerUtil.findLast(definitions, d -> d.getTextRange().getEndOffset() <= elementOffset);
  }

  /**
   * erlc rejects an {@code -export} below a function definition, so a macro-named function whose macro is defined
   * below the first function of the file cannot be exported.
   */
  public static boolean canBeExported(@NotNull ErlangFile file, @NotNull ErlangFunction function) {
    return canBeExported(file, function.getAtomName(), function);
  }

  /**
   * The same as {@link #canBeExported(ErlangFile, ErlangFunction)} for any element named by {@code nameAtom}:
   * erlc rejects an {@code -export_type} below a function definition too.
   */
  public static boolean canBeExported(@NotNull ErlangFile file, @Nullable ErlangQAtom nameAtom, @NotNull PsiElement element) {
    var anchor = getMacroExportAnchor(file, nameAtom, element);
    return anchor == null || anchor.getTextRange().getEndOffset() <= getFirstFunctionOffset(file);
  }

  @NotNull
  static <T extends PsiElement> List<T> getExportsBelow(@NotNull ErlangFile file,
                                                        @NotNull List<T> exports,
                                                        @Nullable PsiElement anchor) {
    if (anchor == null) return exports;
    var anchorOffset = anchor.getTextRange().getEndOffset();
    var firstFunctionOffset = getFirstFunctionOffset(file);
    return ContainerUtil.filter(exports, export -> {
      var offset = export.getTextRange().getStartOffset();
      return offset >= anchorOffset && offset < firstFunctionOffset;
    });
  }

  private static int getFirstFunctionOffset(@NotNull ErlangFile file) {
    var first = ContainerUtil.getFirstItem(file.getFunctions());
    return first != null ? first.getTextRange().getStartOffset() : Integer.MAX_VALUE;
  }

  static boolean isInConditionalBlock(@NotNull ErlangFile file, int offset) {
    var depth = 0;
    for (ErlangAttribute attribute : file.getAttributes()) {
      if (attribute.getTextRange().getStartOffset() >= offset) break;
      depth += getConditionalDepthChange(attribute);
    }
    return depth > 0;
  }

  private static int getConditionalDepthChange(@NotNull ErlangAttribute attribute) {
    var directive = PsiTreeUtil.nextVisibleLeaf(attribute.getOpMinus());
    var text = directive != null ? directive.getText() : "";
    return switch (text) {
      case "ifdef", "ifndef", "if" -> 1;
      case "endif" -> -1;
      default -> 0;
    };
  }

  @NotNull
  public static List<ErlangExport> getExportPsiElements(@NotNull ErlangFile file) {
    var exports = new ArrayList<ErlangExport>(); // todo: move to erlang file

    for (ErlangAttribute attribute : file.getAttributes()) {
      var export = attribute.getExport();
      if (export != null && export.getExportFunctions() != null) {
        exports.add(export);
      }
    }
    return exports;
  }

  @NotNull
  public static List<ErlangExport> getNotEmptyExports(@NotNull List<ErlangExport> exports) {
    return ContainerUtil.filter(
      exports,
      export -> {
        var functions = export.getExportFunctions();

        return functions != null && !functions.getExportFunctionList().isEmpty();
      });
  }

}
