      *> =================================================================
      *> Copyright 2026 - Present, Carmen Alvarez
      *>
      *> This file is part of Advent of code - @caarmen.
      *>
      *> Advent of code - @caarmen is free software: you can redistribute
      *> it and/or modify it under the terms of the GNU General Public
      *> License as published by the Free Software Foundation, either
      *> version 3 of the License, or (at your option) any later version.
      *>
      *> Advent of code - @caarmen is distributed in the hope that it will
      *> be useful, but WITHOUT ANY WARRANTY; without even the implied
      *> warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
      *> See the GNU General Public License for more details.
      *>
      *> You should have received a copy of the GNU General Public License
      *> along with Advent of code - @caarmen. If not, see
      *> <https://www.gnu.org/licenses/>.
      *> =================================================================
       identification division.
       program-id. day01.

       data division.

       local-storage section.
       01  ls-file-path              pic x(30).
       01  ls-most-common            pic z(12).
       01  ls-least-common           pic z(12).

       procedure division.

           accept ls-file-path from command-line

           call "parse-file" using
               by reference ls-file-path
                   ls-most-common
                   ls-least-common

           display "most common: " function trim(ls-most-common)
           display "least common: " function trim(ls-least-common)
           .

       end program day01.

      *> ===============================================================
      *> parse-file.
      *> ===============================================================
       identification division.
       program-id. parse-file.

       environment division.
       input-output section.
       file-control.
           select fd-data assign to in-file-path
               organization is line sequential.

       data division.
       file section.
       fd  fd-data.
       01  f-file-record             pic x(47).

       local-storage section.
       01  ls-line                   pic x(47).
       01  ls-id-grp.
           05  ls-ids-size              pic 9(8) value 0.
           05  ls-ids occurs 1 to 9999999 times
               depending on ls-ids-size
               indexed by ls-ids-index.
               10  ls-id-value          pic x(47).
               10  ls-id-count          pic 9(8) value 0.

       linkage section.
       01  in-file-path                 pic x(30).
       01  out-most-common              pic z(12) value 0.
       01  out-least-common             pic z(12) value 0.

       procedure division using
           by reference in-file-path
               out-most-common
               out-least-common.

           open input fd-data
           perform until exit
               read fd-data into f-file-record
                   at end
                       exit perform
                   not at end
                       move f-file-record to ls-line
                       set ls-ids-index to 0
                       search ls-ids varying ls-ids-index
                           at end
                               add 1 to ls-ids-size
                               set ls-id-value(ls-ids-size) to ls-line
                               set ls-id-count(ls-ids-size) to 1
                           when ls-id-value(ls-ids-index) = ls-line
                               add 1 to ls-id-count(ls-ids-index)
                       end-search
                       
           end-perform
           close fd-data
           sort ls-ids on ascending key ls-id-count

           compute out-least-common =
               function numval(ls-id-value(1)) *
               function numval(ls-id-value(2)) * 
               function numval(ls-id-value(3))

           compute out-most-common =
               function numval(ls-id-value(ls-ids-size)) *
               function numval(ls-id-value(ls-ids-size - 1)) * 
               function numval(ls-id-value(ls-ids-size - 2))

           .
       end program parse-file.
