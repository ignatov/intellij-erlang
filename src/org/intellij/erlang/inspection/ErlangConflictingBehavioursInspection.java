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

package org.intellij.erlang.inspection;

import com.intellij.codeInspection.ProblemsHolder;
import com.intellij.openapi.util.Pair;
import com.intellij.util.SmartList;
import com.intellij.util.containers.ContainerUtil;
import com.intellij.util.containers.MultiMap;
import org.intellij.erlang.psi.*;
import org.intellij.erlang.psi.impl.ErlangPsiImplUtil;
import org.intellij.erlang.sdk.ErlangSdkRelease;
import org.intellij.erlang.sdk.ErlangSdkType;
import org.jetbrains.annotations.NotNull;

import java.util.*;

public class ErlangConflictingBehavioursInspection extends ErlangInspectionBase {
  @Override
  protected void checkFile(@NotNull ErlangFile file, @NotNull ProblemsHolder holder) {
    ErlangModule module = file.getModule();
    if (module == null) return;

    List<Pair<String, List<String>>> duplicates = computeCallbacksRequiredByMultipleModules(file);
    if (!duplicates.isEmpty()) {
      reportProblem(module, holder, duplicates);
    }
  }

  private static void reportProblem(@NotNull ErlangModule module,
                                    @NotNull ProblemsHolder problemsHolder,
                                    @NotNull List<Pair<String, List<String>>> callbacksAndRequiringModules) {
    assert !callbacksAndRequiringModules.isEmpty();

    StringBuilder builder = new StringBuilder("Conflicting behaviours - ");
    String semicolon = "; ";
    String comma = ", ";
    for (Pair<String, List<String>> callbackAndRequiringModules : callbacksAndRequiringModules) {
      String callback = callbackAndRequiringModules.first;
      List<String> requiringModules = callbackAndRequiringModules.second;

      assert !requiringModules.isEmpty();

      builder.append("callback ").append(callback).append(" required by ");
      for (String requiringModule : requiringModules) {
        builder.append("'").append(requiringModule).append("'").append(comma);
      }
      builder.setLength(builder.length() - comma.length());

      builder.append(semicolon);
    }
    String message = builder.substring(0, builder.length() - semicolon.length());
    registerProblem(problemsHolder, module, message);
  }

  @NotNull
  private static List<Pair<String, List<String>>> computeCallbacksRequiredByMultipleModules(@NotNull ErlangFile file) {
    List<String> orderedCallbacks = new SmartList<>();
    final MultiMap<String, String> callbacksToOwners = MultiMap.create();
    ErlangSdkRelease release = ErlangSdkType.getRelease(file);
    boolean supportOptionalCallbacks = release == null || !ErlangSdkRelease.V_18_0.isNewerThan(release);

    Set<String> distinctBehaviours = new HashSet<>();
    for (ErlangBehaviour behaviour : file.getBehaviours()) {
      String behaviourName = behaviour.getName();
      if (!distinctBehaviours.add(behaviourName)) continue;

      ErlangFile behaviourModule = ErlangPsiImplUtil.resolveToFile(behaviour.getModuleRef());
      if (behaviourModule == null) continue;

      for (Map.Entry<String, ErlangCallbackSpec> entry : behaviourModule.getCallbackMap().entrySet()) {
        String callback = entry.getKey();
        ErlangCallbackSpec spec = entry.getValue();
        if (supportOptionalCallbacks && spec.isOptional() && !isExported(file, spec)) continue;
        if (!callbacksToOwners.containsKey(callback)) {
          orderedCallbacks.add(callback);
        }
        callbacksToOwners.putValue(callback, behaviourName);
      }
    }

    return ContainerUtil.mapNotNull(orderedCallbacks, callback -> {
      Collection<String> callbackOwners = callbacksToOwners.get(callback);
      return callbackOwners.size() < 2 ? null :
             Pair.create(callback, new ArrayList<>(callbackOwners));
    });
  }

  private static boolean isExported(@NotNull ErlangFile file, @NotNull ErlangCallbackSpec spec) {
    String name = ErlangPsiImplUtil.getCallbackSpecName(spec);
    ErlangFunction function = name != null ? file.getFunction(name, ErlangPsiImplUtil.getCallbackSpecArity(spec)) : null;
    return function != null && function.isExported();
  }
}
