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
       program-id. day02.

       data division.

       local-storage section.
       01  ls-file-path              pic x(30).
       01  ls-line                   pic x(1000).
       01  ls-idx                    pic 9(8).
       01  ls-cycle-count            pic 9(8) value 0.
       01  ls-result                 pic 9(8).
       01  ls-part                   pic 9(1).

       procedure division.

           accept ls-file-path from command-line
           display "Part [1] or [2]? " with no advancing
           accept ls-part from console


           call "parse-file" using
               by reference ls-file-path
               by reference ls-part
               by reference ls-line.

           perform varying ls-idx from 1 by 1 until ls-idx >
               function length(function trim(ls-line))
      *> First step is to jump one cycle:
               if (ls-idx = 1 and ls-line(1:1) = "0")
      *> A subsequent step has a lower numberthan the current step
                  or (ls-idx > 1 and 
                      ls-line(ls-idx:1) <= ls-line(ls-idx - 1:1)
                  ) 
               then
                 add 1 to ls-cycle-count
               end-if
           end-perform
           compute ls-result = (ls-cycle-count * 6)
               + function numval(
                   ls-line(function length(function trim(ls-line)):1)
                 )
           display ls-result
           .
       end program day02.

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
       01  f-file-record             pic x(1000).

       local-storage section.
       01  ls-line                   pic x(1000).
       01  ls-idx                    pic 9(8).
       01  ls-num-value              pic 9(1).
       01  ls-colors-grp.
           05 ls-colors-size         pic 9(4) value 0.
           05 ls-colors occurs 1 to 1000 times
              depending on ls-colors-size
              indexed by ls-colors-idx.
              10 ls-color-name        pic x(1).
              10 ls-color-sort-weight pic 9(1).
              10 ls-color-value       pic 9(1).

       linkage section.
       01  in-file-path              pic x(30).
       01  in-part                   pic 9(1).
       01  out-line                  pic x(1000).


       procedure division using
           by reference in-file-path
           by reference in-part
           by reference out-line.

           open input fd-data
           perform until exit
               read fd-data into f-file-record
                   at end
                       exit perform
                   not at end
                       move f-file-record to ls-line
           end-perform
           close fd-data
            
           perform varying ls-idx from 1 by 1
             until ls-idx > function length(function trim(ls-line))
             add 1 to ls-colors-size
             set ls-color-name(ls-idx) to ls-line(ls-idx:1)
             evaluate ls-line(ls-idx:1)
               when "r"
                 set ls-color-sort-weight(ls-idx) to 6
                 set ls-color-value(ls-idx) to 0
               when "o"
                 set ls-color-sort-weight(ls-idx) to 1
                 set ls-color-value(ls-idx) to 1
               when "y"
                 set ls-color-sort-weight(ls-idx) to 2
                 set ls-color-value(ls-idx) to 2
               when "g"
                 set ls-color-sort-weight(ls-idx) to 3
                 set ls-color-value(ls-idx) to 3
               when "b"
                 set ls-color-sort-weight(ls-idx) to 4
                 set ls-color-value(ls-idx) to 4
               when other
                 set ls-color-sort-weight(ls-idx) to 5
                 set ls-color-value(ls-idx) to 5
             end-evaluate
           end-perform

           if in-part = 2
             sort ls-colors on descending key ls-color-sort-weight
           end-if

           perform varying ls-colors-idx from 1 by 1
             until ls-colors-idx > ls-colors-size
             move ls-color-value(ls-colors-idx)
                 to out-line(ls-colors-idx:1)
           end-perform

           .
       end program parse-file.
