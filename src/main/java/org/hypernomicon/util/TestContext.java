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

package org.hypernomicon.util;

import java.util.List;

//---------------------------------------------------------------------------

/**
 * Detects whether the current thread is running under a unit test, for
 * production code that relaxes or asserts a rule in that context (test-only
 * setters, registry and session guards), and names the folders the in-app test
 * runners create their files in, for production code that leaves those alone.
 * Deliberately dependency-free: it is called from core classes whose own
 * initialization must not pull anything else in.
 */
public final class TestContext
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  // The folders, directly under the database root, that the in-app test runners create their files in. The runners
  // are started from the Test Console, which only a debugging session offers, and only in the transient test database.

  public static final String FILE_MANAGER_TEST_FOLDER_NAME  = "_test_fm",
                             FILE_DELETION_TEST_FOLDER_NAME = "_test_deletion";

  /** All of the folders the in-app test runners create their files in; the full-text indexer never indexes them in a debugging session */
  public static final List<String> IN_APP_TEST_FOLDER_NAMES = List.of(FILE_MANAGER_TEST_FOLDER_NAME, FILE_DELETION_TEST_FOLDER_NAME);

//---------------------------------------------------------------------------

  private TestContext() { throw new UnsupportedOperationException("Instantiation of utility class is not allowed."); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Returns true if the current thread is running in a JUnit test context.
   */
  public static boolean isUnitTestThread()
  {
    return StackWalker.getInstance().walk(frames -> frames.anyMatch(frame ->
      frame.getClassName().startsWith("org.junit.") || frame.getClassName().startsWith("junit.")));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Use this in functions that are only supposed to run in a unit test.
   */
  public static void assertThatThisIsUnitTestThread()
  {
    if (isUnitTestThread() == false)
      throw new AssertionError("Can only run in unit test.");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}
