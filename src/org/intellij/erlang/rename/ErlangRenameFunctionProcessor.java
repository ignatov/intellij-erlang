package org.intellij.erlang.rename;

import com.intellij.codeInsight.TargetElementUtil;
import com.intellij.openapi.editor.Editor;
import com.intellij.openapi.util.Pass;
import com.intellij.psi.PsiDocumentManager;
import com.intellij.psi.PsiElement;
import com.intellij.psi.PsiFile;
import com.intellij.refactoring.rename.PsiElementRenameHandler;
import com.intellij.refactoring.rename.RenamePsiElementProcessor;
import com.intellij.refactoring.rename.inplace.MemberInplaceRenamer;
import org.intellij.erlang.psi.ErlangFunction;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.jetbrains.annotations.NotNull;

/** A function when the macro layer is off; with it on, {@link ErlangMacroLayerRenameProcessor} takes functions. */
public class ErlangRenameFunctionProcessor extends RenamePsiElementProcessor {
  @Override
  public boolean canProcessElement(@NotNull PsiElement element) {
    return element instanceof ErlangFunction;
  }

  @Override
  public void substituteElementToRename(@NotNull PsiElement element, @NotNull Editor editor, @NotNull Pass<? super PsiElement> renameCallback) {
    if (!renameInplaceFromLaterClause(element, editor)) renameCallback.pass(element);
  }

  /**
   * With the caret on the name of a second or later clause of the function, starts the in-place rename there: the stock
   * one edits only the function's name identifier, the name of its first clause, and refuses the caret anywhere else (#2094).
   * The rename itself renames every clause. Returns false when the caret is not on such a name.
   */
  static boolean renameInplaceFromLaterClause(@NotNull PsiElement element, @NotNull Editor editor) {
    if (!(element instanceof ErlangFunction function)) return false;
    PsiFile file = PsiDocumentManager.getInstance(function.getProject()).getPsiFile(editor.getDocument());
    if (file == null || file != function.getContainingFile()) return false;
    int offset = TargetElementUtil.adjustOffset(file, editor.getDocument(), editor.getCaretModel().getOffset());
    PsiElement leaf = file.findElementAt(offset);
    if (ErlangPsiImplUtil.getFunctionOfLaterClauseName(leaf) != function) return false;
    MemberInplaceRenamer renamer = new MemberInplaceRenamer(function, function, editor) {
      @Override
      protected PsiElement getNameIdentifier() {
        return leaf;
      }
    };
    if (!renamer.performInplaceRename()) PsiElementRenameHandler.invoke(function, function.getProject(), function, editor);
    return true;
  }
}
