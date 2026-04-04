#!/usr/bin/env -S python3 -Werror
# -*- coding: utf-8 -*-

# Run tests with `python3 -m unittest pretoolpack.py`.

from enum import Enum
import re
import unittest

# TODO: `<` to `.lt.`, etc.
# TODO: Make this handle spaces in the variable names, etc.

class line_status(Enum):
    SAME    = 0
    CHANGED = 1
    CHECK   = 2

def is_line_a_comment(line):
    if (line[0] == "C") or (line[0] == "*"):
        return True
    else:
        return False

def get_indentation(line):
    # <https://stackoverflow.com/a/2268559/1124489>
    return re.match(r"\s*", line).group()

def convert_implicit_none(line):
    indentation = get_indentation(line)
    
    if line.strip() == "IMPLICIT NONE":
        return indentation+"IMPLICIT LOGICAL (A-Z)"
    else:
        return line

def convert_double_quotes(line):
    if '"' in line:
        if (line.count('"') % 2 == 0):
            # Only replace if likely both open and close double quotes are present.
            # I'd want to inspect what's happening otherwise.
            line = line.replace('"', "'")
            rc_line = line_status.CHANGED
        else:
            rc_line = line_status.CHECK
    else:
        rc_line = line_status.SAME
    
    return line, rc_line

def convert_star_types(line):
    line_stripped = line.strip()
    indentation = get_indentation(line)
    
    if line_stripped.startswith("REAL*8"):
        line = indentation+"DOUBLE PRECISION"+line_stripped[6:]
        rc_line = line_status.CHANGED
    elif line_stripped.startswith("REAL*4"):
        line = indentation+"REAL"+line_stripped[6:]
        rc_line = line_status.CHANGED
    elif line_stripped.startswith("INTEGER*4"):
        line = indentation+"INTEGER"+line_stripped[9:]
        rc_line = line_status.CHANGED
    elif line_stripped.startswith("REAL*") or line.startswith("INTEGER*"):
        rc_line = line_status.CHECK
    else:
        rc_line = line_status.SAME
    
    return line, rc_line

def convert_implicit_star_types(line):
    line_stripped = line.strip()
    indentation = get_indentation(line)
    
    if line_stripped.startswith("IMPLICIT REAL*8"):
        line = indentation+"IMPLICIT DOUBLE PRECISION"+line_stripped[15:]
        rc_line = line_status.CHANGED
    elif line_stripped.startswith("IMPLICIT REAL*4"):
        line = indentation+"IMPLICIT REAL"+line_stripped[15:]
        rc_line = line_status.CHANGED
    elif line_stripped.startswith("IMPLICIT INTEGER*4"):
        line = indentation+"IMPLICIT INTEGER"+line_stripped[18:]
        rc_line = line_status.CHANGED
    elif line_stripped.startswith("IMPLICIT REAL*") or line_stripped.startswith("IMPLICIT INTEGER*"):
        rc_line = line_status.CHECK
    else:
        rc_line = line_status.SAME
    
    return line, rc_line

def main():
    import argparse
    import tempfile
    
    parser = argparse.ArgumentParser(description="standardizes FORTRAN 77 source code to improve compatibility with Toolpack")
    parser.add_argument("file", nargs='+', help="file(s) to process")
    args = parser.parse_args()
    
    for current_file in args.file:
        # `newline='\n'`: Force Unix line endings even on Windows as Toolpack won't work with anything else.
        with tempfile.NamedTemporaryFile(mode="r+", newline='\n') as temp_file:
            with open(current_file, "r") as input_file:
                line_no = 0
                write_file_out = True
                for line in input_file:
                    line_no += 1
                    
                    line = line.rstrip()
                    
                    original_line = line
                    
                    if len(line) > 0:
                        # If line starts with a tab, replace that with 6 spaces.
                        if line.startswith('\t'):
                            line = "      "+line[1:]
                        
                        # Convert `!` comments to `C`
                        if line[0] == "!":
                            line = "C" + line[1:]
                        
                        # Capitalize all code, leave comments alone
                        if not is_line_a_comment(line):
                            line = line.upper()
                            rc_line = line_status.CHANGED
                            
                            # Check that this is actually fixed format.
                            
                            if not line.startswith(" "):
                                print("Not fixed format? Non-comment line doesn't start with a space:")
                                print("{}:{} {}\n".format(current_file, line_no, original_line))
                                write_file_out = False
                            
                            if len(line) >= 6:
                                statement_number_string = line[0:5].strip()
                                if len(statement_number_string) > 0:
                                    if not statement_number_string.isdigit():
                                        print("Not fixed format? Statement number is strange:")
                                        print("{}:{} {}\n".format(current_file, line_no, original_line))
                                        write_file_out = False
                                
                                if len(line) > 72:
                                    print("Line longer than 72 characters:")
                                    print("{}:{} {}\n".format(current_file, line_no, original_line))
                                    write_file_out = False
                                
                                if line[5] == "0":
                                    print("Not fixed format? Continuation character can not be 0:")
                                    print("{}:{} {}\n".format(current_file, line_no, original_line))
                                    write_file_out = False
                            elif len(line.strip()) > 0:
                                print("Not fixed format? Line is short and not empty:")
                                print("{}:{} {}\n".format(current_file, line_no, original_line))
                                write_file_out = False
                        
                        # Replace non-F77 `IMPLICIT NONE` with `IMPLICIT LOGICAL (A-Z)`
                        line = convert_implicit_none(line)
                        
                        # Convert `"`  to `'` as `"` is not part of the FORTRAN 77 character set.
                        # This could be buggy, so I check that an even number are replaced in an attempt to limit this to lines with opening and closing quotes.
                        line, rc_line = convert_double_quotes(line)
                        if rc_line == line_status.CHECK:
                            print("Odd number of double quotes, did not convert to single quotes:")
                            print("{}:{} {}\n".format(current_file, line_no, original_line))
                            write_file_out = False
                        
                        # Convert `REAL*8` to `DOUBLE PRECISION`, etc.
                        line, rc_line = convert_star_types(line)
                        if rc_line == line_status.CHECK:
                            print("WARNING: TYPE*N detected in declaration which does not map to standard types:")
                            print("{}:{} {}\n".format(current_file, line_no, original_line))
                            #write_file_out = False
                            
                        line, rc_line = convert_implicit_star_types(line)
                        if rc_line == line_status.CHECK:
                            print("WARNING: TYPE*N detected in IMPLICIT statement which does not map to standard types:")
                            print("{}:{} {}\n".format(current_file, line_no, original_line))
                            #write_file_out = False
                        
                        # TODO: Handle `INCLUDE`.
                        # For now just quit if this is encountered.
                        if line.lstrip().startswith("INCLUDE'") and (line_no_spaces.count("'") == 2):
                            print("WARNING: INCLUDE is not handled at the moment:")
                            print("{}:{} {}\n".format(current_file, line_no, original_line))
                            #write_file_out = False
                        
                        # TODO: Handle `DO ... END DO` type loops.
                        # For now just quit if this is encountered.
                        if line.lstrip() == "ENDDO":
                            print("WARNING: DO ... END DO type loops are not handled at the moment:")
                            print("{}:{} {}\n".format(current_file, line_no, original_line))
                            #write_file_out = False
                        
                        # TODO: Handle inline comments with `!`
                        # TODO: Change inline comments to be on an adjacent line (configurable if before or after?)
                        if "!" in line:
                            print("WARNING: Inline comments using ! are not handled at the moment:")
                            print("{}:{} {}\n".format(current_file, line_no, original_line))
                            #write_file_out = False
                    
                    #print(line)
                    temp_file.write(line+"\n")
            
            if not write_file_out:
                print("Stopping due to errors. {} is unmodified.".format(current_file))
                exit(1)
            
            temp_file.seek(0)
            # `newline='\n'`: Force Unix line endings even on Windows as Toolpack won't work with anything else.
            with open(current_file, "w", newline='\n') as output_file:
                for line in temp_file:
                    #print(line.rstrip())
                    output_file.write(line)
            
            print("Overwrote {}.".format(current_file))

if __name__ == "__main__":
    main()

class Tests(unittest.TestCase):
    # <https://docs.python.org/3/library/unittest.html>
    
    def test_is_line_a_comment(self):
        self.assertEqual(is_line_a_comment("      IMPLICIT NONE"), False)
        self.assertEqual(is_line_a_comment("C comment"), True)
        self.assertEqual(is_line_a_comment("C! comment"), True)
    
    def test_convert_implicit_none(self):
        self.assertEqual(convert_implicit_none("      IMPLICIT NONE"), "      IMPLICIT LOGICAL (A-Z)")
    
    def test_convert_star_types(self):
        line, rc_line = convert_star_types("      REAL*8 X")
        self.assertEqual(line, "      DOUBLE PRECISION X")
        self.assertEqual(rc_line, line_status.CHANGED)
        
        line, rc_line = convert_star_types("      REAL*4 X")
        self.assertEqual(line, "      REAL X")
        self.assertEqual(rc_line, line_status.CHANGED)
        
        line, rc_line = convert_star_types("      INTEGER*4 I")
        self.assertEqual(line, "      INTEGER I")
        self.assertEqual(rc_line, line_status.CHANGED)
        
        line, rc_line = convert_star_types("      REAL X")
        self.assertEqual(line, "      REAL X")
        self.assertEqual(rc_line, line_status.SAME)
        
        line, rc_line = convert_star_types("      REAL*16 X")
        self.assertEqual(line, "      REAL*16 X")
        self.assertEqual(rc_line, line_status.CHECK)
    
    def test_convert_implicit_star_types(self):
        line, rc_line = convert_implicit_star_types("      IMPLICIT REAL*8 (A-Z)")
        self.assertEqual(line, "      IMPLICIT DOUBLE PRECISION (A-Z)")
        self.assertEqual(rc_line, line_status.CHANGED)
        
        line, rc_line = convert_implicit_star_types("      IMPLICIT REAL*4 (A-Z)")
        self.assertEqual(line, "      IMPLICIT REAL (A-Z)")
        self.assertEqual(rc_line, line_status.CHANGED)
        
        line, rc_line = convert_implicit_star_types("      IMPLICIT INTEGER*4 (A-Z)")
        self.assertEqual(line, "      IMPLICIT INTEGER (A-Z)")
        self.assertEqual(rc_line, line_status.CHANGED)
        
        line, rc_line = convert_implicit_star_types("      IMPLICIT REAL (A-Z)")
        self.assertEqual(line, "      IMPLICIT REAL (A-Z)")
        self.assertEqual(rc_line, line_status.SAME)
        
        line, rc_line = convert_implicit_star_types("      IMPLICIT REAL*16 (A-Z)")
        self.assertEqual(line, "      IMPLICIT REAL*16 (A-Z)")
        self.assertEqual(rc_line, line_status.CHECK)
