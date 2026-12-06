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

package org.hypernomicon.model.records;

import java.util.*;

import static org.hypernomicon.model.Tag.*;

import org.hypernomicon.model.Tag;
import org.hypernomicon.model.records.HDT_Verdict.HDT_ArgumentVerdict;
import org.hypernomicon.model.records.HDT_Verdict.HDT_PositionVerdict;
import org.hypernomicon.model.records.SimpleRecordTypes.*;
import org.hypernomicon.model.unities.HDT_Hub;
import org.hypernomicon.model.unities.HDT_RecordWithMainText;

//---------------------------------------------------------------------------

public enum RecordType
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  hdtNone           (HDT_Record         .class),

  hdtFolder         (HDT_Folder         .class),  // Folders must be brought online first. See HyperPath.registerCurrentPath
  hdtPerson         (HDT_Person         .class),
  hdtPersonStatus   (HDT_PersonStatus   .class),
  hdtPersonGroup    (HDT_PersonGroup    .class),
  hdtRank           (HDT_Rank           .class),
  hdtInstitution    (HDT_Institution    .class),
  hdtInstitutionType(HDT_InstitutionType.class),
  hdtInvestigation  (HDT_Investigation  .class),
  hdtDebate         (HDT_Debate         .class),
  hdtArgument       (HDT_Argument       .class),
  hdtPosition       (HDT_Position       .class),
  hdtTerm           (HDT_Term           .class),
  hdtConcept        (HDT_Concept        .class),
  hdtField          (HDT_Field          .class),
  hdtSubfield       (HDT_Subfield       .class),
  hdtWorkFile       (HDT_WorkFile       .class),
  hdtWork           (HDT_Work           .class),
  hdtMiscFile       (HDT_MiscFile       .class),
  hdtWorkType       (HDT_WorkType       .class),
  hdtWorkLabel      (HDT_WorkLabel      .class),
  hdtRegion         (HDT_Region         .class),
  hdtCountry        (HDT_Country        .class),
  hdtPositionVerdict(HDT_PositionVerdict.class),
  hdtArgumentVerdict(HDT_ArgumentVerdict.class),
  hdtFileType       (HDT_FileType       .class),
  hdtNote           (HDT_Note           .class),
  hdtGlossary       (HDT_Glossary       .class),
  hdtConceptSense   (HDT_ConceptSense   .class),

  /**
   * Not a type that a record can be: a stand-in where a record type is required but no one
   * type applies.
   * <ul>
   *   <li>As the object type of a {@link Tag} whose objects can be records of several types
   *       ({@code spoke}, {@code key_work} and {@code display_item}). Each such XML element
   *       names its record's type in a {@code type} attribute, which {@code HDX_Element} reads
   *       in place of a type fixed by the tag.</li>
   *   <li>As the type of the table cell that stands for the "Show more" button at the bottom of
   *       an incremental column ({@code HyperTable.newShowMoreRow}, the finder's results), which
   *       {@code ReadOnlyCell} renders as the button and which never equals a cell of another
   *       type.</li>
   * </ul>
   * No record is of this type, so {@link #allRealRecordTypes()} leaves it out.
   */
  hdtAuxiliary      (HDT_Record         .class),

  hdtHub            (HDT_Hub            .class);

//---------------------------------------------------------------------------

  private final Class<? extends HDT_Record> klass;
  private final boolean simple, gotMainText, disregardDates;

  private static final Map<Class<? extends HDT_Record>, RecordType> classToType;

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  <T extends HDT_Record> RecordType(Class<T> klass)
  {
    this.klass = klass;
    simple = HDT_SimpleRecord.class.isAssignableFrom(klass);
    gotMainText = HDT_RecordWithMainText.class.isAssignableFrom(klass);
    disregardDates = simple || Set.of(HDT_Subfield.class, HDT_Region.class, HDT_Hub.class, HDT_PositionVerdict.class, HDT_ArgumentVerdict.class).contains(klass);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  static
  {
    classToType = new HashMap<>();
    EnumSet.allOf(RecordType.class).forEach(type -> classToType.put(type.klass, type));
    classToType.put(HDT_Record.class, hdtNone);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public Class<? extends HDT_Record> getRecordClass() { return klass; }
  public boolean isSimple()                           { return simple; }
  public boolean hasMainText()                        { return gotMainText; }
  public boolean getDisregardDates()                  { return disregardDates; }

  public static RecordType typeByRecordClass(Class<? extends HDT_Record> klass) { return classToType.getOrDefault(klass, hdtNone); }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Every type that a record can be: all the types but {@link #hdtNone}, which stands for no
   * type or for any type, and {@link #hdtAuxiliary}, a stand-in where no one record type
   * applies. No record is of either, so the database keeps no records under them.
   *
   * @return a new set, which the caller may change
   */
  public static EnumSet<RecordType> allRealRecordTypes()
  {
    return EnumSet.complementOf(EnumSet.of(hdtNone, hdtAuxiliary));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * {@link #allRealRecordTypes()} without {@link #hdtHub}. A hub only ties together the records
   * that share one main text, so it is not a type of record to be chosen, queried or indexed
   * on its own.
   *
   * @return a new set, which the caller may change
   */
  public static EnumSet<RecordType> allRealRecordTypesExceptHubs()
  {
    EnumSet<RecordType> types = allRealRecordTypes();
    types.remove(hdtHub);
    return types;
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  public Tag getNameTag()
  {
    return simple ? tagNone : switch (this)
    {
      case hdtPerson    -> tagNone;
      case hdtWork      -> tagTitle;
      case hdtTerm      -> tagTerm;
      case hdtWorkLabel -> tagText;

      default           -> tagName;
    };
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}

