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

package org.hypernomicon;

import static org.junit.jupiter.api.Assertions.*;

import java.util.HashMap;
import java.util.Map;

import org.junit.jupiter.api.*;

//---------------------------------------------------------------------------

/**
 * At startup the JDK's XML parser limits are set to their Java 17 to 23 defaults, so that Tika
 * can extract the text of large office documents, unless a limit was already given as a system
 * property. The JDK reads the limits once per process, so these tests check only the properties;
 * they cannot change how XML is parsed in the test JVM.
 */
class MainTest
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /** The values Tika's documentation of XML parser limits gives as the Java 17 to 23 defaults. */
  private static final Map<String, String> EXPECTED = Map.of
  (
    "jdk.xml.entityExpansionLimit"       , "64000"   ,
    "jdk.xml.elementAttributeLimit"      , "10000"   ,
    "jdk.xml.maxGeneralEntitySizeLimit"  , "0"       ,
    "jdk.xml.totalEntitySizeLimit"       , "50000000",
    "jdk.xml.maxElementDepth"            , "0"       ,
    "jdk.xml.entityReplacementLimit"     , "3000000" ,
    "jdk.xml.maxParameterEntitySizeLimit", "1000000"
  );

  private final Map<String, String> savedProperties = new HashMap<>();

//---------------------------------------------------------------------------

  @BeforeEach void clearLimits()
  {
    EXPECTED.keySet().forEach(key ->
    {
      String value = System.getProperty(key);

      if (value != null)
      {
        savedProperties.put(key, value);
        System.clearProperty(key);
      }
    });
  }

//---------------------------------------------------------------------------

  @AfterEach void restoreLimits()
  {
    EXPECTED.keySet().forEach(key ->
    {
      if (savedProperties.containsKey(key))
        System.setProperty(key, savedProperties.get(key));
      else
        System.clearProperty(key);
    });
  }

//---------------------------------------------------------------------------

  @Test void everyLimitNotAlreadySetGetsItsJava23Default()
  {
    Main.useJava23XmlLimits();

    EXPECTED.forEach((key, value) -> assertEquals(value, System.getProperty(key), key));
  }

//---------------------------------------------------------------------------

  @Test void aLimitAlreadySetKeepsItsValue()
  {
    System.setProperty("jdk.xml.totalEntitySizeLimit", "12345");

    Main.useJava23XmlLimits();

    assertEquals("12345", System.getProperty("jdk.xml.totalEntitySizeLimit"), "a limit given on the command line wins");
    assertEquals("0", System.getProperty("jdk.xml.maxGeneralEntitySizeLimit"), "the other limits are still set");
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}
