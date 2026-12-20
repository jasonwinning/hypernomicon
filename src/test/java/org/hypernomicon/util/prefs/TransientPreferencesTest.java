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

package org.hypernomicon.util.prefs;

import static org.hypernomicon.model.HyperDB.*;

import static org.junit.jupiter.api.Assertions.*;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.util.prefs.Preferences;

import org.hypernomicon.model.TestHyperDB;

import org.junit.jupiter.api.Test;

//---------------------------------------------------------------------------

/**
 * The database's settings are saved as XML, so a value holding a character XML 1.0 does not allow is
 * stored with U+FFFD in its place (which characters those are is tested in StringUtilTest), and a value
 * is not limited in length.
 */
class TransientPreferencesTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Values that held such characters are stored, saved to XML and read back, with U+FFFD in their
   * place. Without the replacement, Preferences refuses a value holding U+0000, the export fails on
   * another control character or an unpaired surrogate, and the file it writes for U+FFFE or U+FFFF
   * cannot be read back.
   */
  @Test
  void valuesWithCharsXmlDisallowsSurviveSavingAndReading()
  {
    TransientPreferences root = new TransientPreferences();
    Preferences node = root.node("favorites").node("queries").node("query0");

    node.put   ("name"    , "Alpha\u000BBravo"   );
    node.put   ("text"    , "Charlie\uFFFEDelta" );
    node.put   ("other"   , "Echo\uD800Foxtrot"  );
    node.put   ("nul"     , "Golf\u0000Hotel"    );
    node.putInt("rowCount", 2                    );

    assertEquals("Golf\uFFFDHotel", node.get("nul", null));

    ByteArrayOutputStream os = new ByteArrayOutputStream();

    assertDoesNotThrow(() -> root.exportSubtree(os));

    Preferences readBack = assertDoesNotThrow(() -> XmlSupport.importPreferences(new ByteArrayInputStream(os.toByteArray()), XML_FILES_CHARSET))
      .node("favorites").node("queries").node("query0");

    assertEquals("Alpha\uFFFDBravo"  , readBack.get("name" , null));
    assertEquals("Charlie\uFFFDDelta", readBack.get("text" , null));
    assertEquals("Echo\uFFFDFoxtrot" , readBack.get("other", null));
    assertEquals("Golf\uFFFDHotel"   , readBack.get("nul"  , null));
    assertEquals(2, readBack.getInt("rowCount", -1));
  }

//---------------------------------------------------------------------------

  /**
   * A value is not limited to Preferences.MAX_VALUE_LENGTH characters, a limit the settings, saved as
   * XML, do not need: a longer one is stored, saved and read back whole.
   */
  @Test
  void longValueIsStoredSavedAndReadBack()
  {
    String longValue = "Alpha Bravo ".repeat(2000);

    assertTrue(longValue.length() > Preferences.MAX_VALUE_LENGTH);

    TransientPreferences root = new TransientPreferences();

    root.node("favorites").put("text", longValue);

    assertEquals(longValue, root.node("favorites").get("text", null));

    ByteArrayOutputStream os = new ByteArrayOutputStream();

    assertDoesNotThrow(() -> root.exportSubtree(os));

    Preferences readBack = assertDoesNotThrow(() -> XmlSupport.importPreferences(new ByteArrayInputStream(os.toByteArray()), XML_FILES_CHARSET));

    assertEquals(longValue, readBack.node("favorites").get("text", null));
  }

//---------------------------------------------------------------------------

  /**
   * Storing a value keeps the other checks Preferences makes: a null key or value, a key longer than
   * Preferences.MAX_KEY_LENGTH, a key holding U+0000 and a removed node are refused. A listener for
   * changes is refused too, since storing a value reports no change.
   */
  @Test
  void otherChecksAreKept()
  {
    Preferences node = new TransientPreferences().node("test");

    assertThrows(NullPointerException.class    , () -> node.put(null, "value"));
    assertThrows(NullPointerException.class    , () -> node.put("key", null));
    assertThrows(IllegalArgumentException.class, () -> node.put("k".repeat(Preferences.MAX_KEY_LENGTH + 1), "value"));
    assertThrows(IllegalArgumentException.class, () -> node.put("a\u0000b", "value"));

    assertThrows(UnsupportedOperationException.class, () -> node.addPreferenceChangeListener(_ -> { }));

    assertDoesNotThrow(node::removeNode);

    assertThrows(IllegalStateException.class, () -> node.put("key", "value"));
  }

//---------------------------------------------------------------------------

  /**
   * The database's own settings store values this way, which is what keeps a query favorite holding
   * such a character from failing every later save.
   */
  @Test
  void databaseSettingsReplaceCharsXmlDisallows()
  {
    Preferences node = TestHyperDB.instance().prefs.node("transientPreferencesTest");

    try
    {
      node.put("name", "Golf\u0002Hotel");

      assertEquals("Golf\uFFFDHotel", node.get("name", null));
    }
    finally
    {
      assertDoesNotThrow(node::removeNode);
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}
