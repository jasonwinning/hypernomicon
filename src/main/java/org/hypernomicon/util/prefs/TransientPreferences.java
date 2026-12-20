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

import static org.hypernomicon.util.StringUtil.*;

import java.util.*;
import java.util.prefs.AbstractPreferences;
import java.util.prefs.PreferenceChangeListener;

//---------------------------------------------------------------------------

class TransientPreferences extends AbstractPreferences
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final Map<String, TransientPreferences> children = new LinkedHashMap<>();
  private final Map<String, String>               values   = new LinkedHashMap<>();

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  TransientPreferences()                                                 { super(null, ""); }

  private TransientPreferences(TransientPreferences parent, String name) { super(parent, name); }

  @Override public boolean isUserNode()                     { return true; }
  @Override protected boolean isRemoved()                   { return super.isRemoved(); } // Increase visibility
  @Override protected void putSpi(String key, String value) { values.put(key, value); }
  @Override protected String getSpi(String key)             { return values.get(key); } // returning null is okay because that can trigger a default value being used instead
  @Override protected void removeSpi(String key)            { values.remove(key); }

  @Override protected void removeNodeSpi       () { values.clear(); }
  @Override protected String[] keysSpi         () { return values  .keySet().toArray(new String[0]); }
  @Override protected String[] childrenNamesSpi() { return children.keySet().toArray(new String[0]); }

  @Override protected void syncSpi             () { /* not used */ }
  @Override protected void flushSpi            () { /* not used */ }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Stores the value with each character that XML 1.0 does not allow replaced by U+FFFD, the
   * replacement character ({@code StringUtil.replaceCharsXmlDisallows}). The settings are saved as XML,
   * where such a character makes the save fail (a control character other than tab, line feed and
   * carriage return, or an unpaired surrogate) or the saved file unreadable (U+FFFE and U+FFFF). Not
   * every value comes from a text field, which drops control characters: a query favorite's record
   * operand is saved with the record's name, and a name can come from an imported file or bibliographic
   * entry.
   * <p>
   * The value's length is not limited. {@link AbstractPreferences#put} refuses a value longer than
   * {@link #MAX_VALUE_LENGTH} characters, a limit for stores such as the Windows registry, but these
   * settings are saved as XML, which has none, and a favorite's text operand is as long as whatever was
   * pasted into it. So this stores the value itself, after the key checks AbstractPreferences makes,
   * and fires no preference change events; {@link #addPreferenceChangeListener} is refused for that
   * reason. Every other put method stores its value through this one.
   */
  @Override public void put(String key, String value)
  {
    Objects.requireNonNull(key);
    Objects.requireNonNull(value);

    if (key.length() > MAX_KEY_LENGTH)
      throw new IllegalArgumentException("Key too long: " + key);

    if (key.indexOf('\u0000') >= 0)
      throw new IllegalArgumentException("Key contains code point U+0000");

    synchronized (lock)
    {
      if (isRemoved())
        throw new IllegalStateException("Node has been removed.");

      putSpi(key, replaceCharsXmlDisallows(value));
    }
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Refused, because {@link #put} fires no preference change events.
   */
  @Override public void addPreferenceChangeListener(PreferenceChangeListener pcl)
  {
    throw new UnsupportedOperationException("The database's settings do not report changes to listeners.");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  @Override protected AbstractPreferences childSpi(String name)
  {
    return children.compute(name, (key, child) -> ((child == null) || child.isRemoved()) ? new TransientPreferences(this, key) : child);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}
