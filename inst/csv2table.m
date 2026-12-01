## Copyright (C) 2025-2026 Andreas Bertsatos <abertsatos@biol.uoa.gr>
##
## This file is part of the datatypes package for GNU Octave.
##
## This program is free software; you can redistribute it and/or modify it under
## the terms of the GNU General Public License as published by the Free Software
## Foundation; either version 3 of the License, or (at your option) any later
## version.
##
## This program is distributed in the hope that it will be useful, but WITHOUT
## ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
## FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
## details.
##
## You should have received a copy of the GNU General Public License along with
## this program; if not, see <http://www.gnu.org/licenses/>.

## -*- texinfo -*-
## @deftypefn  {datatypes} {@var{tbl} =} csv2table (@var{filename})
## @deftypefnx {datatypes} {@var{tbl} =} csv2table (@var{filename}, @var{Name}, @var{Value})
##
## Load a CSV file into a table.
##
## @code{@var{tbl} = csv2table (@var{filename})} creates a table @var{tbl} by
## reading the data in CSV file specified by @var{filename}, which can be either
## character vector or a string scalar.  If the CSV file was saved by the
## @code{table2csv} method, then it reads the custom comment line in the first
## element of the CSV file and reconstructs the table as specified including
## variable types, variable names, and possibly any nested tables or structures
## it may contain.  If no such special comment is found, then it treats the CSV
## file as simple columnar data and loads with the following default options.
##
## @enumerate
## @item The first column is considered as @qcode{RowNames} and it is converted
## to cell array of character vectors and it is subsequently removed from the
## remaining data contained in the CSV file.  To change the default behavior,
## you need to specify the @qcode{ReadRowNames} and @qcode{RowNamesColumn}
## paired arguments accordingly.
## @item The first line is treated as a header containing the variable names of
## the table.  Any numeric values in the header line are converted to character
## vectors and all variable names are automatically modified to valid Octave
## variable names.  To change the default behavior, you need to specify the
## @qcode{ReadVariableNames}, @qcode{VariableNamingRule}, and
## @qcode{VariableNamesRow} paired arguments accordingly.
## @item The data type of each column in the remaining data is automatically
## detected according to its contents.  Consequently, text is converted to
## character vectors, datetime and duration strings are converted to datetime
## and duration arrays, respectively, and hexadecimal strings are converted to
## the smallest integer type that can represent all variable values.  To change
## the default behavior, you need to specify the @qcode{TextType},
## @qcode{DatetimeType}, @qcode{DurationType}, and @qcode{HexType} accordingly.
## @end enumerate
##
## Spaces and tabs around an unquoted field are removed, while a quoted field
## keeps them; a variable name loses them in either case.  An empty variable
## name takes the default name @qcode{VarN} of its column.  A field that a
## short line does not reach is empty.  A last column that is empty on every
## line, as a delimiter ending the names line or every line leaves, is dropped.
## A rule line directly under the variable names whose fields are three or more
## hyphens, optionally with a colon at either end, as in a Markdown table, is
## skipped; MATLAB keeps such a line as data when the data are text.
##
## @code{@var{tbl} = csv2table (@var{filename}, @var{Name}, @var{Value})}
## specifies optional parameters for creating the table @var{tbl} with the
## following Name-Value paired arguments.
##
## @multitable @columnfractions 0.33 0.65
## @headitem @var{Name} @tab @var{Value}
##
## @item @qcode{'NumHeaderLines'} @tab A non-negative integer scalar value
## specifying the number of rows to omit reading from the CSV file.  If the CSV
## contains the custom comment line in its first element, then the
## @qcode{'NumHeaderLines'} applies to the top number of rows to remove from the
## created table.  If CSV is a generic case, then @qcode{'NumHeaderLines'}
## specifies the number of lines to omit parsing from the CSV file itself.
##
## @item @qcode{'VariableNames'} @tab A cell array of character vectors or
## a string array specifying the names of the variables of the created table.
## The names must be unique but not necessarily valid variable names.  If not
## empty, it overrides any variable names extracted from the CSV file.  This
## applies both to custom and generic CSV files.
##
## @item @qcode{'ReadVariableNames'} @tab A logical scalar specifying
## whether to parse or not the CSV files for variable names.  If your CSV file
## only contains data, set @qcode{'ReadVariableNames'} to @qcode{false} so that
## @code{csv2table} parses all lines as data rows in the returned table.
## Variable names will be automatically generated to the default style as done
## by @code{table}, unless otherwise specified by the @qcode{'VariableNames'}
## paired argument.  The default value is @qcode{true}.
##
## @item @qcode{'VariableNamingRule'} @tab A character vector or a string
## scalar specifying whether the variable names should be modified to valid
## Octave variable names or the original names should be preserved.  Valid
## options are @qcode{"modify"} and @qcode{"preserve"}.  By default,
## @code{csv2table} modifies the parsed variable names.
##
## @item @qcode{'VariableNamesRow'} @tab A nonnegative integer scalar
## value specifying the line number in the CSV file, which should be parsed for
## variable names.  This only applies if the @qcode{'ReadVariableNames'} option
## is @qcode{true}.  The specified line is subsequently removed from the
## remaining data contained in the CSV file.  If @qcode{'VariableNamesRow'} is
## set to zero, then it is equivalent to setting @qcode{'ReadVariableNames'} to
## @qcode{false}.
##
## @item @qcode{'VariableNamesLine'} @tab MATLAB's spelling of
## @qcode{'VariableNamesRow'} for a text file, and an exact alias of it.
## Passing both names raises an error rather than one silently winning.
##
## @item @qcode{'VariableTypes'} @tab A cell array of character vectors or
## a string array specifying the data type of the variables of the created
## table.  The number of elements must much the number of variable in the table.
## This optional argument only has an effect on generic CSV files.  When
## specified, it overrides any other data type specification or automatic
## detection by the @code{csv2table} function.
##
## @item @qcode{'VariableUnitsLine'} @tab A nonnegative integer scalar
## value specifying the line number in the CSV file, which should be parsed for
## variable units.  The specified line is subsequently removed from the
## remaining data contained in the CSV file.
##
## @item @qcode{'VariableDescriptionsLine'} @tab A nonnegative integer
## scalar value specifying the line number in the CSV file, which should be
## parsed for variable descriptions.  The specified line is subsequently removed
## from the remaining data contained in the CSV file.
##
## @item @qcode{'ReadRowNames'} @tab A logical scalar specifying whether to
## parse or not the CSV files for row names.  If your CSV file only contains
## data, set @qcode{'ReadRowNames'} to @qcode{false} so that @code{csv2table}
## parses all columns as data columms in the returned table.  The default value
## is @qcode{true}.
##
## @item @qcode{'RowNamesColumn'} @tab A nonnegative integer scalar value
## specifying the column number in the CSV file, which should be parsed for
## row names.  This only applies if the @qcode{'ReadRowNames'} option is
## @qcode{true}.  The specified column is subsequently removed from the
## remaining data contained in the CSV file.  If @qcode{'RowNamesColumn'} is set
## to zero, then it is equivalent to setting @qcode{'ReadRowNames'} to
## @qcode{false}.  Note that the values in the column specified by
## @qcode{'RowNamesColumn'} must be unique, otherwise @code{csv2table} will
## return an error.  The default value is @qcode{0}: a file that does not say
## which column holds its row names is read as data throughout, and a file
## written by @code{table2csv} records the column itself.  A leading column
## headed @qcode{Row}, which is what @code{writetable} writes for the row
## names, is taken as the row names without being named here.
##
## @item @qcode{'TextType'} @tab A character vector or a string scalar
## specifying whether the text data in the CSV file should be stored in the
## table as character vectors or string arrays.  Valid options are
## @qcode{"char"} and @qcode{"string"}.  By default, @code{csv2table} stores
## text data as character vectors.
##
## @item @qcode{'DatetimeType'} @tab A character vector or a string scalar
## specifying whether the datetime strings found in the CSV file should be
## stored in the table as datetime arrays or as text data.  Valid options are
## @qcode{"datetime"} and @qcode{"text"}.  By default, @code{csv2table} stores
## datetime strings as datetime arrays.  If @qcode{"text"} is specified, then
## the data type depends on the @qcode{'TextType'} option.
##
## @item @qcode{'DurationType'} @tab A character vector or a string scalar
## specifying whether the duration strings found in the CSV file should be
## stored in the table as duration arrays or as text data.  Valid options are
## @qcode{"duration"} and @qcode{"text"}.  By default, @code{csv2table} stores
## duration strings as duration arrays.  If @qcode{"text"} is specified, then
## the data type depends on the @qcode{'TextType'} option.
##
## @item @qcode{'HexType'} @tab A character vector or a string scalar specifying
## whether the hexadecimal text found in the CSV file should be stored as a
## suitable integer type, @qcode{"auto"}, as unaltered input text,
## @qcode{"text"} (the default, in which case the data type depends on the
## @qcode{'TextType'} option), or as any of the integer types supported by
## Octave.  Valid options are @qcode{"auto"}, @qcode{"text"}, @qcode{"int8"},
## @qcode{"int16"}, @qcode{"int32"}, @qcode{"int64"}, @qcode{"uint8"},
## @qcode{"uint16"}, @qcode{"uint32"}, and @qcode{"uint64"}.  Detection is off
## by default because MATLAB does not perform it, so a file carrying no header
## of ours is read the way MATLAB reads it.  It never applies to a file written
## by @code{table2csv}, which declares every variable's type.
## @end multitable
##
## A @code{datetime} or @code{duration} variable written by @code{table2csv} is
## restored exactly, along with its @qcode{Format} and, for a zone-aware
## @code{datetime}, its @qcode{TimeZone}.  Where the column's type is declared,
## either by the file or by @qcode{"VariableTypes"}, a field that is empty and
## unquoted carries no value and is read as a missing entry, where an empty
## quoted field (@qcode{""}) is read as an empty string; a column whose type is
## guessed is unaffected.  The following round-trip limitation applies when
## reading a file written by @code{table2csv}: @code{calendarDuration} and
## @code{categorical} variables are returned as cell arrays of character vectors
## and their values are not reconstructed.
##
## @seealso{array2table, struct2table, table}
## @end deftypefn
function tbl = csv2table (name, varargin)

  if (mod (numel (varargin), 2) != 0)
    error ("csv2table: name-value arguments must be in pairs.");
  endif

  ## The options are read before the file, both because the field delimiter is
  ## needed to read it and because whether the names and row names are wanted
  ## decides how its header block is used.
  optNames = {'NumHeaderLines', 'VariableNames', 'ReadVariableNames', ...
              'VariableNamingRule', 'VariableNamesRow', 'VariableTypes', ...
              'VariableUnitsLine', 'VariableDescriptionsLine', ...
              'ReadRowNames', 'RowNamesColumn', 'TextType', ...
              'DatetimeType', 'DurationType', 'HexType', 'Delimiter', ...
              'VariableNamesLine'};
  ## A file that carries no header of ours is read the way MATLAB reads it, so
  ## hexadecimal detection, which MATLAB does not perform, is off unless it is
  ## asked for.  It applies only to such a file: a file with a vartype header
  ## declares every type.
  dfValues = {0, {}, true, 'modify', [], {}, 0, 0, true, 0, 'char', ...
              'datetime', 'duration', 'text', ',', []};
  [numHeaderLines, varNames, readVarNames, varNamingRule, varNamesRow, ...
   varTypes, varUnitsLine, varDescrLine, readRowNames, rowNamesColumn, ...
   textType, datetimeType, durationTypes, hexType, delim, ...
   varNamesLine, args] = ...
             parsePairedArguments (optNames, dfValues, varargin(:));
  if (! isempty (args))
    error ("csv2table: invalid optional paired argument.");
  endif
  varNamesRow = __namesrow__ (varNamesRow, varNamesLine, 'csv2table');
  if (isa (delim, 'string'))
    delim = char (delim);
  endif
  if (! (ischar (delim) && isscalar (delim)))
    error ("csv2table: 'Delimiter' must be a single character.");
  endif
  if (! (islogical (readVarNames) && isscalar (readVarNames)))
    error ("csv2table: 'ReadVariableNames' must be a logical scalar.");
  endif
  if (! (islogical (readRowNames) && isscalar (readRowNames)))
    error ("csv2table: 'ReadRowNames' must be a logical scalar.");
  endif
  if (! (isnumeric (rowNamesColumn) && isscalar (rowNamesColumn)
         && rowNamesColumn == fix (rowNamesColumn) && rowNamesColumn >= 0))
    error (strcat ("csv2table: 'RowNamesColumn' must be a non-negative", ...
                   " integer."));
  endif
  if (! (isnumeric (numHeaderLines) && isscalar (numHeaderLines)
         && numHeaderLines == fix (numHeaderLines) && numHeaderLines >= 0))
    error (strcat ("csv2table: 'NumHeaderLines' must be a non-negative", ...
                   " integer."));
  endif

  ## The number of columns is taken from the names line, so that a header line
  ## skipped by 'NumHeaderLines' does not set it
  namesLine = numHeaderLines + 1;
  if (readVarNames && varNamesRow > 0)
    namesLine = numHeaderLines + varNamesRow;
  endif

  ## Check first input is a character vector or a string scalar
  if (ischar (name) && isvector (name))
    C = __csv2table__ (name, delim, namesLine);
  elseif (isa (name, 'string') && isscalar (name))
    C = __csv2table__ (char (name), delim, namesLine);
  else
    error ("csv2table: NAME must be a character vector or a string scalar.");
  endif
  if (ischar (C))
    error ("csv2table: %s", C);
  endif

  ## Get first comment line (as saved by 'table2csv' method).  A generic CSV
  ## may carry a number in its first cell, so only attempt to split a string.
  if (ischar (C{1,1}))
    H_key = strsplit (C{1,1});
  else
    H_key = {};
  endif
  if (numel (H_key) == 13)
    H_txt = strjoin (H_key([1,2,4,5,7,8,10,11,13]));
  else
    H_txt = '';
  endif
  txt = '# varTypes rows; varNames rows; varDescriptions rows; varUnits rows.';
  if (strcmpi (H_txt, txt))
    Trows = str2num (H_key{3});
    Nrows = str2num (H_key{6});
    Drows = str2num (H_key{9});
    Urows = str2num (H_key{12});
    C(1,:) = [];  # remove comment line
  else
    Trows = 0;
    Nrows = 0;
    Drows = 0;
    Urows = 0;
  endif

  ## Handle CSV file with vartype header (as saved by table2csv method)
  if (Trows > 0)
    Hrows = Trows + Nrows + Drows + Urows;

    ## A leading column of row times is tagged 'RowTimes' ahead of its own
    ## type.  A table has no row times, so the column is kept as an ordinary
    ## leading variable under the row dimension name written beside it, which
    ## is what MATLAB's 'readtable' does with a file holding a timetable;
    ## 'csv2timetable' reads the same file as the timetable it came from.
    if (strncmp (C{1,1}, 'RowTimes|', 9))
      C{1,1} = C{1,1}(10:end);
    endif

    ## Check for RowNames.  The column is consumed either way and kept only
    ## when the caller asked for it.
    RowNames = {};
    if (strcmp (C{1,1}, 'RowNames'))
      if (readRowNames)
        RowNames = C([Hrows+1:end],1);
      endif
      C(:,1) = [];        # remove row names
    endif

    ## Split cell into headers and data
    T = C(1:Trows,:);     # variable types
    C(1:Trows,:) = [];
    N = C(1:Nrows,:);     # variable names
    C(1:Nrows,:) = [];
    if (Drows)
      D = C(1:Drows,:);   # variable descriptions
      C(1:Drows,:) = [];
    else
      D = {};
    endif
    if (Urows)
      U = C(1:Urows,:);   # variable units
      C(1:Urows,:) = [];
    else
      U = {};
    endif
    ## After this point C contains only data

    ## Construct table.  Without a name block there is nothing to group the
    ## columns by, so each column is one variable, numbered, and carries the
    ## innermost type it was written with; a nested table cannot be rebuilt
    ## without the names that tagged its columns.
    if (Nrows == 0 || ! readVarNames)
      ncol = size (T, 2);
      names = arrayfun (@(c) sprintf ("Var%d", c), 1:ncol, ...
                        'UniformOutput', false);
      vals = cell (1, ncol);
      for c = 1:ncol
        col = T(:,c);
        col = col(! cellfun (@isempty, col));
        vals{c} = cell2var (C(:,c), col{end});
      endfor
      if (isempty (RowNames))
        tbl = table (vals{:}, 'VariableNames', names);
      else
        tbl = table (vals{:}, 'VariableNames', names, 'RowNames', RowNames);
      endif
    else
      tbl = __cell2tbl__ (C, T, N, D, U, RowNames, ...
                          @(varC, varA, typestr) cell2var (varC, typestr));
    endif
  endif

  ## Apply the remaining options to a file that carried a vartype header
  if (Trows > 0)
    if (numHeaderLines)
      tbl(1:numHeaderLines,:) = [];
    endif
    if (! isempty (varNames))
      tbl = tbl(:,varNames);
    endif
    return
  endif

  ## After this point handle generic CSV file

  ## Remove unnecessary header lines
  if (numHeaderLines)
    C(1:numHeaderLines,:) = [];
  endif

  ## A last column that is blank on every line, names included, comes from a
  ## delimiter ending each line and holds no variable
  blank = cellfun (@(x) isnumeric (x) && isempty (x), C);
  if (size (C, 2) > 1 && all (blank(:,end)))
    C(:,end) = [];
    blank(:,end) = [];
  endif

  ## A Markdown rule line under the names, such as |---|:---:|, is not data
  if (readVarNames && varNamesRow > 0 && size (C, 1) > varNamesRow)
    isrule = cellfun (@(x) ischar (x) && ! isempty (regexp (x, ...
                      '^:?-{3,}:?$', 'once')), C(varNamesRow+1,:));
    if (any (isrule) && all (isrule | blank(varNamesRow+1,:)))
      C(varNamesRow+1,:) = [];
    endif
  endif

  ## A leading column headed with the row-labels dimension name is what
  ## 'writetable' writes for the row names, so the header declares the column
  ## rather than the caller having to guess at it.
  if (readRowNames && ! rowNamesColumn && varNamesRow > 0
      && size (C, 1) >= varNamesRow && ischar (C{varNamesRow,1})
      && strcmp (C{varNamesRow,1}, 'Row'))
    rowNamesColumn = 1;
  endif

  ## Read row names
  has_RowNames = false;
  if (readRowNames && rowNamesColumn)
    has_RowNames = true;
    RowNames = C(:,rowNamesColumn);
    ## Force RowNames into cellstr
    if (! iscellstr (RowNames))
      RowNames = cellstr (string (RowNames));
    endif
    ## Remove RowNames column from data
    C(:,rowNamesColumn) = [];
  endif

  ## Read variable names, descriptions, and units from their respective lines.
  ## All line numbers refer to the same frame, so the values are read first and
  ## the consumed header rows are removed together below -- removing them one at
  ## a time would shift the indices of the lines still to be read.
  cols = size (C, 2);
  if (readVarNames && varNamesRow)
    N = C(varNamesRow,:);
    isnum = cellfun ('isnumeric', N);
    N(isnum) = cellfun ('num2str', N(isnum), "UniformOutput", false);
    N = strtrim (N);
    ## An empty name takes the default name of its column
    blank = cellfun ('isempty', N);
    N(blank) = arrayfun (@(x) sprintf ("Var%d", x), find (blank), ...
                         "UniformOutput", false);
    ## Force to valid variable names
    if (strcmpi (varNamingRule, 'modify'))
      N = matlab.lang.makeValidName (N);
    endif
  else  # Generate default variable names
    N = arrayfun (@(x) sprintf ("Var%d", x), [1:cols], "UniformOutput", false);
  endif

  ## Override variable names with user supplied
  if (! isempty (varNames))
    N = varNames;
  endif
  ## A table refuses a variable named after one of its dimensions, so a column
  ## of a foreign file headed 'Row' takes a suffix rather than being refused.
  N = __undimname__ (N, {'Row', 'Variables'});

  ## Read variable descriptions and units
  if (varDescrLine)
    D = C(varDescrLine,:);
    ## Force variable descriptions into cellstr
    if (! iscellstr (D))
      D = cellstr (string (D));
    endif
  endif
  if (varUnitsLine)
    U = C(varUnitsLine,:);
    ## Force variable units into cellstr
    if (! iscellstr (U))
      U = cellstr (string (U));
    endif
  endif

  ## Remove all consumed header rows from data and RowNames at once
  droprows = [];
  if (readVarNames && varNamesRow)
    droprows = [droprows, varNamesRow];
  endif
  if (varDescrLine)
    droprows = [droprows, varDescrLine];
  endif
  if (varUnitsLine)
    droprows = [droprows, varUnitsLine];
  endif
  droprows = unique (droprows);
  if (! isempty (droprows))
    C(droprows,:) = [];
    if (has_RowNames)
      RowNames(droprows,:) = [];
    endif
  endif

  ## Check that RowNames are unique
  if (has_RowNames)
    if (numel (unique (RowNames)) != numel (RowNames))
      error ("csv2table: 'RowNames' must be unique.");
    endif
  endif

  ## Parse columns into variables with user defined variable types
  varValues = cell (1, cols);
  if (! isempty (varTypes))
    if (numel (varTypes) != cols)
      error ("csv2table: 'VariableTypes' do not match columns in CSV.");
    endif
    for ix = 1:cols
      varValues{ix} = cell2var (C(:,ix), varTypes{ix});
    endfor
  ## Parse columns into variables by identifying the variable type
  else
    for ix = 1:cols
      varValues{ix} = cell2auto (C(:,ix), textType, datetimeType, ...
                                 durationTypes, hexType);
    endfor
  endif

  ## Create table
  if (has_RowNames)
    tbl = table (varValues{:}, 'VariableNames', N, 'RowNames', RowNames);
  else
    tbl = table (varValues{:}, 'VariableNames', N);
  endif

  ## Add variable descriptions and units
  if (varDescrLine)
    tbl.Properties.VariableDescriptions = D;
  endif
  if (varUnitsLine)
    tbl.Properties.VariableUnits = U;
  endif

endfunction

function varValue = cell2var (C, T)
  ## Numeric vartypes
  numvartype = {'double', 'single', 'int8', 'uint8', 'int16', ...
                'uint16', 'int32', 'uint32', 'int64', 'uint64'};
  ## A field that was empty and unquoted holds no value: the reader returns []
  ## for it, where an empty quoted field ("") returns an empty character
  ## vector.  With the column's type declared, the first is a missing entry.
  blank = cellfun (@(x) isnumeric (x) && isempty (x), C);
  if (strcmp (T, "cell"))
    varValue = C;
  elseif (strcmp (T, "char"))
    C(blank) = {''};
    varValue = char (C);
  elseif (strcmp (T, "missing"))
    varValue = repmat (missing, size (C, 1), size (C, 2));
  elseif (strcmp (T, "logical"))
    varValue = logical (cell2mat (C));
  elseif (ismember (T, numvartype))
    C(blank) = {NaN};
    ## Cast each element to the declared type directly.  Large integers may
    ## have been read as int64/uint64 (to avoid double precision loss); casting
    ## the whole cell2mat result would let a mixed signed/unsigned column be
    ## promoted to a type that drops some values, so cast element-wise instead.
    if (all (cellfun (@(x) isa (x, 'double'), C(:))))
      varValue = cast (cell2mat (C), T);
    else
      varValue = cellfun (@(x) cast (x, T), C);
    endif
  elseif (strcmp (T, "calendarDuration"))
    warning ("csv2table: 'calendarDuration' strings are not converted.");
    varValue = C;
  elseif (strcmp (T, "categorical"))
    warning ("csv2table: 'categorical' strings are not converted.");
    varValue = C;
  elseif (strncmp (T, "datetime", 8))
    ## A zone-aware datetime carries its TimeZone after 'datetime ' and its
    ## display format after a '|'; the date strings are the wall-clock time in
    ## that zone.
    [T, dispfmt] = __typefmt__ (T);
    tz = '';
    tzargs = {};
    if (numel (T) > 9)
      tz = T(10:end);
      tzargs = {'TimeZone', tz};
    endif
    ## 'table2csv' writes ISO 8601; a file written by another program carries
    ## whatever date strings it chose, which are parsed as they always were.
    [varValue, isISO] = __iso2dt__ (C, tz);
    if (! isISO)
      ## A 'NaT' token cannot be parsed alongside date strings (the format
      ## cannot be inferred), so reconstruct missing entries explicitly.  This
      ## mirrors how a 'NaN' token round-trips for a duration variable.
      isNaT = strcmp (strtrim (C), 'NaT');
      if (any (isNaT(:)))
        varValue = NaT (size (C, 1), size (C, 2), tzargs{:});
        if (! all (isNaT(:)))
          varValue(! isNaT) = datetime (C(! isNaT), tzargs{:});
        endif
      else
        varValue = datetime (C, tzargs{:});
      endif
    endif
    if (! isempty (dispfmt))
      varValue.Format = dispfmt;
    endif
  elseif (strncmp (T, "duration", 8))
    [~, dispfmt] = __typefmt__ (T);
    [varValue, isISO] = __iso2dur__ (C);
    if (! isISO)
      varValue = duration (C);
    endif
    if (! isempty (dispfmt))
      varValue.Format = dispfmt;
    endif
  elseif (strcmp (T, "string"))
    C(blank) = {''};
    varValue = string (C);
    varValue(blank) = string (missing);
  endif
endfunction


function varValue = cell2auto (C, textType, datetimeType, durationTypes, ...
                               hexType)
  ## Index empty cells
  idx = cellfun ('isempty', C);
  ## Numeric columns are returned as doubles, unless they hold large integers
  ## that were read as int64/uint64 to avoid double precision loss.
  if (all (cellfun ('isnumeric', C)))
    if (all (cellfun (@(x) isa (x, 'double'), C)))
      C(idx) = {NaN};
      varValue = cell2mat (C);
    elseif (any (idx))
      warning (strcat ("csv2table: large integers in a column with blank", ...
                       " fields are read as double and may lose precision."));
      C(idx) = {NaN};
      varValue = cellfun (@double, C);
    elseif (any (cellfun (@(x) isa (x, 'int64'), C)))
      ## a negative large integer present
      varValue = cellfun (@(x) int64 (x), C);
    else
      varValue = cellfun (@(x) uint64 (x), C);
    endif
  elseif (all (cellfun ('isnumeric', C(! idx))))
    C(idx) = NaN;
    varValue = cell2mat (C);
  ## Mixed cells are forced to text
  elseif (! iscellstr (C))
    if (strcmpi (textType, 'char'))
      varValue = cellstr (C);
    else
      varValue = string (C);
    endif
  else  # cellstr
    ## Each detection is attempted in turn and stops at the first success, so a
    ## later attempt never clobbers an already-recognised datetime or duration.
    is_datetime = false;
    is_duration = false;
    is_hex = false;
    ## Check for datetime strings.  The RFC 9557 form 'writetimetable' uses
    ## for a zoned datetime carries the zone name in brackets, which no
    ## ordinary parse accepts and which a duration parse would otherwise
    ## claim, so it is tested for first.
    ## A bare clock with no date is a duration, not a time of day today.  It
    ## is what a duration is written as, by this package and by MATLAB alike,
    ## and both read it back as one, so the datetime parse must not claim it
    ## first.
    isclock = all (cellfun (@(x) ! isempty (regexp (x, ...
                   '^\s*-?\d+:\d{2}(:\d{2}(\.\d+)?)?\s*$', 'once')), ...
                   C(! idx)));
    if (strcmpi (datetimeType, 'datetime') && ! isclock)
      [dtv, okv] = __rfc95572dt__ (C);
      if (okv)
        varValue = dtv;
        is_datetime = true;
      else
        try
          varValue = datetime (C);
          is_datetime = true;
        catch
          is_datetime = false;
        end_try_catch
      endif
    endif
    ## Check for duration strings
    if (! is_datetime && strcmpi (durationTypes, 'duration'))
      try
        varValue = duration (C);
        is_duration = true;
      catch
        is_duration = false;
      end_try_catch
    endif
    ## Check for hexadecimal strings (convert to integers)
    if (! is_datetime && ! is_duration && ! strcmpi (hexType, 'text'))
      hexval = hex2dec (C);
      if (any (isnan (hexval)))
        is_hex = false;
      else
        is_hex = true;
        varValue = hexval;
        ## Detect smallest integer type or cast user defined
        if (strcmpi (hexType, 'auto'))
          minval = min (varValue);
          maxval = max (varValue);
          if (minval < 0) # signed integers
            if (minval >= intmin ('int8') && maxval <= intmax ('int8'))
              varValue = cast (varValue, 'int8');
            elseif (minval >= intmin ('int16') && maxval <= intmax ('int16'))
              varValue = cast (varValue, 'int16');
            elseif (minval >= intmin ('int32') && maxval <= intmax ('int32'))
              varValue = cast (varValue, 'int32');
            elseif (minval >= intmin ('int64') && maxval <= intmax ('int64'))
              varValue = cast (varValue, 'int64');
            endif
          else            # unsigned integers
            if (maxval <= intmax ('uint8'))
              varValue = cast (varValue, 'uint8');
            elseif (maxval <= intmax ('uint16'))
              varValue = cast (varValue, 'uint16');
            elseif (maxval <= intmax ('uint32'))
              varValue = cast (varValue, 'uint32');
            elseif (maxval <= intmax ('uint64'))
              varValue = cast (varValue, 'uint64');
            endif
          endif
        else
          varValue = cast (varValue, hexType);
        endif
      endif
    endif
    ## Leave it unaltered as cellstr or convert to strings
    if (! is_datetime && ! is_duration && ! is_hex)
      varValue = C;
      if (strcmpi (textType, 'string'))
        varValue = string (varValue);
      endif
    endif
  endif
endfunction

%!demo
%! ## `csv2table` reads a CSV back into a table.  When the file was written by
%! ## `table2csv`, the typed header lets it restore each variable's type
%! ## exactly.
%!
%! T = table ([38; 43], [71.5; 69.0], 'VariableNames', {'Age', 'Height'});
%! filename = fullfile (tempdir (), 'patients.csv');
%! table2csv (T, filename);
%! csv2table (filename)

%!demo
%! ## For a plain CSV that has no type header, the first line is taken as the
%! ## variable names and each column's type is detected automatically.  Use
%! ## `'ReadRowNames'` to turn the first column into row names instead of data.
%!
%! filename = fullfile (tempdir (), 'plain.csv');
%! fid = fopen (filename, 'w');
%! fputs (fid, "Patient,Age,Height\nLi,38,64\nDiaz,40,67\n");
%! fclose (fid);
%! csv2table (filename, 'ReadRowNames', true)
%!
%! delete (filename);

## Test user-defined 'VariableTypes' are applied per column
## Hexadecimal text is left alone unless the detection is asked for
%!test
%! fn = [tempname() '.csv'];
%! unwind_protect
%!   fid = fopen (fn, 'w');
%!   fputs (fid, "h\nFF\n0A\n");
%!   fclose (fid);
%!   t = csv2table (fn);
%!   assert_equal (class (t.h), 'cell');
%!   assert_equal (t.h, {'FF'; '0A'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A column named after a dimension is kept under a suffixed name
%!test
%! fn = [tempname() '.csv'];
%! T = table ([1; 2], {'a'; 'b'}, 'VariableNames', {'n', 's'});
%! T.Properties.RowNames = {'r1', 'r2'};
%! unwind_protect
%!   writetable (T, fn, 'WriteRowNames', true);
%!   R = csv2table (fn, 'ReadRowNames', false);
%!   assert_equal (R.Properties.VariableNames, {'Row_1', 'n', 's'});
%!   assert_equal (R.Row_1, {'r1'; 'r2'});
%!   assert_equal (R.Properties.RowNames, {});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A file written by 'writetable' round-trips, names and values
%!test
%! fn = [tempname() '.csv'];
%! T = table ([1; 2], {'a'; 'b'}, 'VariableNames', {'n', 's'});
%! unwind_protect
%!   writetable (T, fn);
%!   R = csv2table (fn);
%!   assert_equal (isequaln (R, T), true);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A 'writetable' file keeps its row names, the header naming the column
%!test
%! fn = [tempname() '.csv'];
%! T = table ([1; 2], {'a'; 'b'}, 'VariableNames', {'n', 's'});
%! T.Properties.RowNames = {'r1', 'r2'};
%! unwind_protect
%!   writetable (T, fn, 'WriteRowNames', true);
%!   R = csv2table (fn);
%!   assert_equal (isequaln (R, T), true);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## 'VariableNamesLine' is MATLAB's spelling of the same option
%!test
%! fn = [tempname() '.csv'];
%! unwind_protect
%!   fid = fopen (fn, 'w');
%!   fputs (fid, "skip,me\nn,s\n1,a\n2,b\n");
%!   fclose (fid);
%!   R = csv2table (fn, 'VariableNamesLine', 2);
%!   assert_equal (R.Properties.VariableNames, {'n', 's'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

%!error <csv2table: 'VariableNamesRow' and 'VariableNamesLine' name the same thing; pass one of them.> ...
%! csv2table ([tempname() '.csv'], 'VariableNamesRow', 1, ...
%!            'VariableNamesLine', 1);

## 'VariableNamesRow' names the line of a plain CSV that holds the names
%!test
%! fn = [tempname() '.csv'];
%! unwind_protect
%!   fid = fopen (fn, 'w');
%!   fputs (fid, "skip,me\nn,s\n1,a\n2,b\n");
%!   fclose (fid);
%!   R = csv2table (fn, 'VariableNamesRow', 2);
%!   assert_equal (R.Properties.VariableNames, {'n', 's'});
%!   assert_equal (height (R), 3);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## 'RowNamesColumn' names the column of a plain CSV that holds the row names
%!test
%! fn = [tempname() '.csv'];
%! unwind_protect
%!   fid = fopen (fn, 'w');
%!   fputs (fid, "n,s\n1,a\n2,b\n");
%!   fclose (fid);
%!   R = csv2table (fn, 'RowNamesColumn', 2);
%!   assert_equal (R.Properties.RowNames, {'a'; 'b'});
%!   assert_equal (R.Properties.VariableNames, {'n'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A plain CSV keeps every column when no row-names column is named
%!test
%! fn = [tempname() '.csv'];
%! unwind_protect
%!   fid = fopen (fn, 'w');
%!   fputs (fid, "n,s\n1,a\n2,b\n");
%!   fclose (fid);
%!   R = csv2table (fn);
%!   assert_equal (R.Properties.VariableNames, {'n', 's'});
%!   assert_equal (R.Properties.RowNames, {});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "A,B,C\n1,2.5,10\n3,4.5,20\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadRowNames', false, ...
%!                  'VariableTypes', {'double', 'single', 'int32'});
%!   assert_equal (class (t{:, 1}), 'double');
%!   assert_equal (class (t{:, 2}), 'single');
%!   assert_equal (class (t{:, 3}), 'int32');
%!   assert_equal (t{:, 3}, int32 ([10; 20]));
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

%!error <csv2table: 'VariableTypes' do not match columns in CSV.> ...
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "A,B,C\n1,2,3\n");
%! fclose (fid);
%! unwind_protect
%!   csv2table (fn, 'ReadRowNames', false, 'VariableTypes', {'double', ...
%!              'double'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test a generic CSV (no vartype header) reads names and auto-detects types
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "A,B,C\n1,2.5,foo\n3,4.5,bar\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadRowNames', false);
%!   assert_equal (t.Properties.VariableNames, {'A', 'B', 'C'});
%!   assert_equal (t.A, [1; 3]);
%!   assert_equal (t.B, [2.5; 4.5]);
%!   assert_equal (t.C, {'foo'; 'bar'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test 'ReadVariableNames' false generates default Var1, Var2, ... names
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "1,2\n3,4\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadVariableNames', false, 'ReadRowNames', false);
%!   assert_equal (t.Properties.VariableNames, {'Var1', 'Var2'});
%!   assert_equal (height (t), 2);
%!   assert_equal (t.Var1, [1; 3]);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test 'VariableNames' overrides the names read from the header line
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "A,B\n1,2\n3,4\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'VariableNames', {'x', 'y'}, 'ReadRowNames', false);
%!   assert_equal (t.Properties.VariableNames, {'x', 'y'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test 'NumHeaderLines' skips leading lines before the header row
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "junk,more\nA,B\n1,2\n3,4\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'NumHeaderLines', 1, 'ReadRowNames', false);
%!   assert_equal (t.Properties.VariableNames, {'A', 'B'});
%!   assert_equal (t.A, [1; 3]);
%!   assert_equal (t.B, [2; 4]);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A line skipped by 'NumHeaderLines' does not set the number of columns
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "title\nA,B\n1,2\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'NumHeaderLines', 1);
%!   assert_equal (t.Properties.VariableNames, {'A', 'B'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test 'RowNamesColumn' reads a column as the table row names
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "id,v\nr1,10\nr2,20\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadRowNames', true, 'RowNamesColumn', 1);
%!   assert_equal (t.Properties.RowNames, {'r1'; 'r2'});
%!   assert_equal (t.v, [10; 20]);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test 'TextType' string returns text columns as a string array
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "A,B\nfoo,bar\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'TextType', 'string', 'ReadRowNames', false);
%!   assert_equal (class (t.A), 'string');
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test 'VariableUnitsLine' and 'VariableDescriptionsLine' read the right lines
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "A,B\nkg,m\nd1,d2\n1,2\n3,4\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'VariableUnitsLine', 2, 'VariableDescriptionsLine', ...
%!                  3, 'ReadRowNames', false);
%!   assert_equal (t.Properties.VariableUnits, {'kg', 'm'});
%!   assert_equal (t.Properties.VariableDescriptions, {'d1', 'd2'});
%!   assert_equal (t.A, [1; 3]);
%!   assert_equal (t.B, [2; 4]);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test hexadecimal columns auto-detect to the smallest integer type
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "h\nFF\n0A\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadRowNames', false, 'HexType', 'auto');
%!   assert_equal (class (t.h), 'uint8');
%!   assert_equal (t.h, uint8 ([255; 10]));
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test header names with spaces are made into valid variable names
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "my col,other one\n1,2\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadRowNames', false);
%!   assert_equal (t.Properties.VariableNames, {'myCol', 'otherOne'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test a generic CSV whose first cell is numeric does not error on read
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "10,20\n30,40\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadVariableNames', false, 'ReadRowNames', false);
%!   assert_equal (height (t), 2);
%!   assert_equal (t.Var1, [10; 30]);
%!   assert_equal (t.Var2, [20; 40]);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test duplicate row names are rejected
%!error <csv2table: 'RowNames' must be unique.> ...
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "id,v\nr1,10\nr1,20\n");
%! fclose (fid);
%! unwind_protect
%!   csv2table (fn, 'ReadRowNames', true, 'RowNamesColumn', 1);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test a large integer column is read exactly as a 64-bit integer
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "v\n18446744073709551615\n18446744073709551614\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadRowNames', false);
%!   assert_equal (class (t.v), 'uint64');
%!   assert_equal (t.v, [intmax('uint64'); intmax('uint64') - uint64(1)]);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test NAME input validation
%!error <csv2table: NAME must be a character vector or a string scalar.> ...
%! csv2table (42);

## Test reading a non-existent file reports a clear error
%!error <csv2table: cannot open file '.*' for reading\.$> ...
%! csv2table (fullfile (tempname (), 'no_such_file.csv'));

## Test an unknown option, and one without a value
%!error <csv2table: invalid optional paired argument.> ...
%! csv2table ('no_such_file.csv', 'Bogus', 1);
%!error <csv2table: name-value arguments must be in pairs.> ...
%! csv2table ('no_such_file.csv', 'Bogus');

## Test the 'Delimiter' option selects the field separator
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "A;B;C\n1;2.5;foo\n3;4.5;bar\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'Delimiter', ';', 'ReadRowNames', false);
%!   assert_equal (t.Properties.VariableNames, {'A', 'B', 'C'});
%!   assert_equal (t.A, [1; 3]);
%!   assert_equal (t.C, {'foo'; 'bar'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A datetime column is not clobbered by the later duration/hex detection
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "id,d\n1,2024-01-15\n2,2024-02-20\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadRowNames', false);
%!   assert_equal (class (t.d), 'datetime');
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A zoned column whose text carries an offset is read as instants in that zone
%!test
%! fn = [tempname() '.csv'];
%! dt = datetime (2024, 6, [15; 16], 10, 30, 0, 'TimeZone', 'UTC');
%! T = table (dt, 'VariableNames', {'t'});
%! unwind_protect
%!   table2csv (T, fn);
%!   txt = fileread (fn);
%!   txt = regexprep (txt, '(\d{4}-\d{2}-\d{2}T[\d:.]+)', '$1-05:00');
%!   fid = fopen (fn, 'w');
%!   fputs (fid, txt);
%!   fclose (fid);
%!   R = csv2table (fn);
%!   assert_equal (R.t.TimeZone, 'UTC');
%!   assert_equal (hour (R.t), [15; 15]);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Round-trip: a fixed-offset zone keeps its TimeZone
%!test
%! fn = [tempname() '.csv'];
%! dt = datetime (2024, 6, [15; 16], 10, 30, 0, 'TimeZone', '+05:30');
%! T = table (dt, 'VariableNames', {'t'});
%! unwind_protect
%!   table2csv (T, fn);
%!   R = csv2table (fn);
%!   assert_equal (R.t.TimeZone, '+05:30');
%!   assert_equal (cellstr (char (R.t)), cellstr (char (dt)));
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Hexadecimal auto-detection still works after the detection-order fix
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "h\nFF\n0A\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'ReadRowNames', false, 'HexType', 'auto');
%!   assert_equal (t.h, uint8 ([255; 10]));
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## An empty variable name takes the default name of its column
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, ",b\n1,2\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn);
%!   assert_equal (t.Properties.VariableNames, {'Var1', 'b'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## An empty variable name takes the default name under 'preserve' too
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, ",b\n1,2\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'VariableNamingRule', 'preserve');
%!   assert_equal (t.Properties.VariableNames, {'Var1', 'b'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A blank field in a numeric column reads as NaN
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "a,b\n1,1\n,2\n3,3\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn);
%!   assert_equal (t.a, [1; NaN; 3]);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A column of blank fields reads as NaN
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "a,b\n,1\n,2\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn);
%!   assert_equal (t.a, [NaN; NaN]);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A blank field beside a large integer makes the column double
%!warning <csv2table: large integers in a column with blank fields are read as double and may lose precision.>
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "a,b\n12345678901234567,1\n,2\n");
%! fclose (fid);
%! unwind_protect
%!   csv2table (fn);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## An unquoted field loses the spaces around it
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "a, b\n1, x \n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn);
%!   assert_equal (t.b, {'x'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A quoted field keeps the spaces inside its quotes
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "a,b\n\" x \",2\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn);
%!   assert_equal (t.a, {' x '});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A variable name loses the spaces around it under 'preserve' too
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "\" a \",b\n1,2\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn, 'VariableNamingRule', 'preserve');
%!   assert_equal (t.Properties.VariableNames, {'a', 'b'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A delimiter ending every line adds no variable
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "a,b,\n1,2,\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn);
%!   assert_equal (t.Properties.VariableNames, {'a', 'b'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A delimiter ending the names line only adds no variable
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "a,b,\n1,2\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn);
%!   assert_equal (t.Properties.VariableNames, {'a', 'b'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A rule line under the names is not data
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "id,label\n---,:---:\n1,ab\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn);
%!   assert_equal (t.id, 1);
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## A rule line above text data is not data either
%!test
%! fn = tempname ();
%! fid = fopen (fn, "w");
%! fputs (fid, "id,label\n---,---\na,b\n");
%! fclose (fid);
%! unwind_protect
%!   t = csv2table (fn);
%!   assert_equal (t.id, {'a'});
%! unwind_protect_cleanup
%!   delete (fn);
%! end_unwind_protect

## Test 'NumHeaderLines' is refused unless a non-negative integer
%!error <csv2table: 'NumHeaderLines' must be a non-negative integer.> ...
%! csv2table (fullfile (tempname (), 'x.csv'), 'NumHeaderLines', -1);
%!error <csv2table: 'NumHeaderLines' must be a non-negative integer.> ...
%! csv2table (fullfile (tempname (), 'x.csv'), 'NumHeaderLines', 1.5);
%!error <csv2table: 'NumHeaderLines' must be a non-negative integer.> ...
%! csv2table (fullfile (tempname (), 'x.csv'), 'NumHeaderLines', [1, 2]);

## Test a multi-character 'Delimiter' is refused before the file is opened
%!error <csv2table: 'Delimiter' must be a single character.> ...
%! csv2table (fullfile (tempname (), 'x.csv'), 'Delimiter', 'ab');
