package org.intellij.erlang.editor;

import com.intellij.codeInsight.editorActions.smartEnter.SmartEnterProcessor;
import com.intellij.codeInsight.lookup.LookupElement;
import com.intellij.codeInsight.lookup.LookupElementBuilder;
import com.intellij.codeInsight.template.*;
import com.intellij.openapi.editor.Editor;
import com.intellij.openapi.editor.LogicalPosition;
import com.intellij.openapi.project.Project;
import com.intellij.psi.PsiComment;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.psi.PsiWhiteSpace;
import com.intellij.psi.tree.IElementType;
import com.intellij.psi.util.PsiTreeUtil;
import com.intellij.psi.util.PsiUtilCore;
import org.intellij.erlang.ErlangTypes;
import org.intellij.erlang.psi.ErlangClauseBody;
import org.jetbrains.annotations.NotNull;

public class ErlangTerminatorSmartEnterProcessor extends SmartEnterProcessor {
  @Override
  public boolean process(@NotNull Project project, @NotNull Editor editor, @NotNull PsiFile psiFile) {
    int offset = editor.getCaretModel().getOffset();
    
    // Check file boundaries
    if (offset <= 0 || offset > psiFile.getTextLength()) {
      return false;
    }

    PsiElement element = psiFile.findElementAt(offset);

    // If element is null or whitespace, check the element at position -1
    if (element == null || element instanceof PsiWhiteSpace) {
      element = psiFile.findElementAt(offset - 1);
    }

    // If still null after checking previous element, return false
    if (element == null) {
      return false;
    }

    ErlangClauseBody clauseBody = PsiTreeUtil.getParentOfType(element, ErlangClauseBody.class, false);

    if (clauseBody == null) return false;

    if (lineEndsWithTerminator(editor, psiFile)) {
      // Returning false lets the platform fall back to a plain Enter at the end of the line.
      moveCaretToEndOfLine(editor);
      return false;
    }

    TemplateManager templateManager = TemplateManager.getInstance(project);
    Template template = createTerminatorTemplate(templateManager);

    moveCaretToEndOfLine(editor);
    templateManager.startTemplate(editor, template);

    return true;
  }

  private static boolean lineEndsWithTerminator(Editor editor, PsiFile psiFile) {
    int lineNumber = editor.getCaretModel().getLogicalPosition().line;
    int lineStartOffset = editor.getDocument().getLineStartOffset(lineNumber);
    int lineEndOffset = editor.getDocument().getLineEndOffset(lineNumber);
    if (lineEndOffset <= lineStartOffset) return false;
    PsiElement leaf = psiFile.findElementAt(lineEndOffset - 1);
    while (leaf instanceof PsiWhiteSpace || leaf instanceof PsiComment) {
      leaf = PsiTreeUtil.prevLeaf(leaf);
    }
    if (leaf == null || leaf.getTextRange().getStartOffset() < lineStartOffset) return false;
    IElementType type = PsiUtilCore.getElementType(leaf);
    return type == ErlangTypes.ERL_COMMA || type == ErlangTypes.ERL_SEMI || type == ErlangTypes.ERL_DOT;
  }

  private static void moveCaretToEndOfLine(Editor editor) {
    LogicalPosition logicalPosition = editor.getCaretModel().getLogicalPosition();
    int lineNumber = logicalPosition.line;
    int lineEndOffset = editor.getDocument().getLineEndOffset(lineNumber);
    editor.getCaretModel().moveToOffset(lineEndOffset);
  }

  private static Template createTerminatorTemplate(TemplateManager templateManager) {
    Template template = templateManager.createTemplate("", "");
    template.addVariable("terminator", new TerminatorExpressionNode(), true);
    return template;
  }

  private static class TerminatorExpressionNode extends Expression {
    @Override
    public Result calculateResult(ExpressionContext context) {
      return new TextResult(",");
    }

    @Override
    public Result calculateQuickResult(ExpressionContext context) {
      return calculateResult(context);
    }

    @Override
    public LookupElement[] calculateLookupItems(ExpressionContext context) {
      return new LookupElement[]{
        LookupElementBuilder.create(","),
        LookupElementBuilder.create(";"),
        LookupElementBuilder.create("."),
      };
    }
  }
}