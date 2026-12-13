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

package org.hypernomicon.view.cellValues;

import static org.hypernomicon.model.records.RecordType.*;

import org.hypernomicon.model.items.PersonName;

//---------------------------------------------------------------------------

/**
 * The cell of an author who is only a name, with no person record. It shows the name as its text
 * ({@link PersonName#getLastFirst}) and holds the name itself, so that the name can be read from the
 * cell as it is ({@link #nameOf}). Reading the text as a typed name instead could divide or recase it.
 */
public class PersonNameHTC extends GenericNonRecordHTC
{

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  private final PersonName name;

//---------------------------------------------------------------------------

  public PersonNameHTC(PersonName name)
  {
    super(name.getLastFirst(), hdtPerson);

    this.name = name;
  }

//---------------------------------------------------------------------------

  public PersonName getName()     { return name; }

  @Override public int hashCode() { return super.hashCode(); }  // Names that are the same as written show the same text

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * Cells are equal when their names are the same as written. The text does not decide: a name with
   * both parts shows "Last, First", and a name whose only part contains a comma can show the same.
   */
  @Override public boolean equals(Object obj)
  {
    if (this == obj) return true;
    if ((obj == null) || (getClass() != obj.getClass())) return false;

    return name.sameAsWritten(((PersonNameHTC) obj).name);
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

  /**
   * The name of an author who is only a name, given the author's cell: the name the cell holds, or
   * for a cell of any other kind, its text read as a typed name.
   */
  public static PersonName nameOf(HyperTableCell cell)
  {
    return cell instanceof PersonNameHTC nameCell ? nameCell.name : new PersonName(HyperTableCell.getCellText(cell));
  }

//---------------------------------------------------------------------------
//---------------------------------------------------------------------------

}
