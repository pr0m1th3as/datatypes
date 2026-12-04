## Copyright (C) 2024-2026 Andreas Bertsatos <abertsatos@biol.uoa.gr>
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
## @deftypefn  {datatypes} {@var{tbl} =} struct2table (@var{S})
## @deftypefnx {datatypes} {@var{tbl} =} struct2table (@var{S}, @var{Name}, @var{Value})
##
## Convert a structure array to a table.
##
## @code{@var{tbl} = struct2table (@var{S})} converts a structure array @var{S}
## to the table @var{tbl}, where each field of the input structure becomes a
## variable in the output table.  For a scalar structure with @math{N} fields,
## all of which have @math{M} rows, or an @math{M*1} or @math{1*M} structure
## array with @math{N} fields, the output is an @math{M*N} table.  A field of
## function handles, @code{dictionary}, @code{timeseries} or @code{tscollection}
## objects becomes a cell variable, since no other variable can hold one.
##
## @code{@var{tbl} = struct2table (@var{S}, @var{Name}, @var{Value})} specifies
## optional parameters for creating the table @var{tbl} with the following
## Name-Value paired arguments.
##
## @multitable @columnfractions 0.23 0.75
## @headitem @var{Name} @tab @var{Value}
##
## @item @qcode{'AsArray'} @tab A logical scalar specifying whether to
## treat @var{S} as a structure array, so that each element becomes a row and
## fields may hold data of different sizes.  It defaults to @qcode{true} for a
## structure array, which cannot be read with @qcode{false}, and to
## @qcode{false} for a scalar structure.
##
## @item @qcode{'RowNames'} @tab A cell array of character vectors or
## a string array defining the row names of @var{tbl}.  The names must be unique
## but not necessarily valid variable names.
##
## @item @qcode{'DimensionNames'} @tab A cell array of character vectors or
## a string array defining the dimension names of @var{tbl}.  The names must be
## unique and not in conflict with variable names.  By default, dimension names
## are @qcode{'Row', 'Variables'}.
## @end multitable
##
## @seealso{array2table, cell2table, table}
## @end deftypefn
function tbl = struct2table (S, varargin)

  ## Check input is a struct scalar or vector
  if (! isstruct (S))
    error ("struct2table: input array must be a structure.");
  endif
  if (ndims (S) > 2 || (rows (S) > 1 && columns (S) > 1))
    error (strcat ("struct2table: S must be a scalar structure", ...
                   " or a structure vector."));
  endif
  if (mod (numel (varargin), 2) != 0)
    error ("struct2table: name-value arguments must be in pairs.");
  endif

  ## Handle default value for AsArray
  if (isscalar (S))
    default = false;
  else
    default = true;
  endif

  ## Parse optional paired arguments; 'AsArray' defaults to true for a
  ## structure array and to false for a scalar structure
  optNames = {'AsArray', 'RowNames', 'DimensionNames'};
  dfValues = {default, {}, {"Row", "Variables"}};
  [AsArray, rowNames, dimNames, args] = ...
                      parsePairedArguments (optNames, dfValues, varargin(:));

  ## Do some input validation
  if (! isempty (args))
    error ("struct2table: invalid optional paired argument.");
  endif
  if (! ((islogical (AsArray) || isnumeric (AsArray)) && isscalar (AsArray)))
    error ("struct2table: 'AsArray' must be a logical or numeric scalar.");
  endif
  if (! AsArray && ! isscalar (S))
    error (strcat ("struct2table: S must be a scalar structure", ...
                   " when 'AsArray' is false."));
  endif

  ## Get variable names from structure fields
  varNames = fieldnames (S);
  optArgs = {'VariableNames', varNames};

  ## Get variable data from structure
  varN = numel (varNames);
  varValues = cell (varN, 1);
  if (AsArray)
    ## A number beside a char becomes its character, silently as in MATLAB.
    warning ('off', 'Octave:num-to-str', 'local');
    for i = 1:varN
      ## A field of what only a cell can hold, of values other than one row
      ## each, or of text alone becomes a cell variable
      if (any (cellfun (@cellOnly, {S(:).(varNames{i})})) ||
          any (cellfun (@rows, {S(:).(varNames{i})}) != 1) ||
          (! isempty (S) && all (cellfun (@ischar, {S(:).(varNames{i})}))))
        varValues{i} = {S(:).(varNames{i})}';
      else
        try
          varValues{i} = cat (1, S(:).(varNames{i}));
        catch
          varValues{i} = {S(:).(varNames{i})}';
        end_try_catch
      endif
    endfor
    nrows = cellfun (@rows, varValues);
  else
    vals = struct2cell (S);
    for i = 1:varN
      if (cellOnly (vals{i}))
        varValues{i} = vals(i);
      else
        varValues{i} = vals{i};
      endif
    endfor
    nrows = cellfun (@rows, varValues);
    if (any (diff (nrows)))
      error ("struct2table: fields have different rows. Use 'AsArray' option.");
    endif
  endif

  ## Handle remaining paired arguments
  if (! isempty (rowNames))
    if (numel (rowNames) != nrows)
      error (strcat ("struct2table: 'RowNames' must match the rows", ...
                     " in input structure."));
    endif
    optArgs = [optArgs {'RowNames', rowNames}];
  endif
  if (! isempty (dimNames))
    if (numel (dimNames) != 2)
      error ("struct2table: 'DimensionNames' must be a two-element vector.");
    endif
    optArgs = [optArgs {'DimensionNames', dimNames}];
  endif

  ## Construct table
  tbl = table (varValues{:}, optArgs{:});

endfunction

## True for a value only a cell variable can hold
function tf = cellOnly (x)
  tf = (is_function_handle (x) || isa (x, 'dictionary')
        || isa (x, 'timeseries') || isa (x, 'tscollection'));
endfunction

%!demo
%! ## `struct2table` maps a struct to a table.  A struct *array* becomes one row
%! ## per element; a *scalar* struct whose fields are equal-length columns
%! ## becomes one row per element of those columns.  Both give the same table
%! ## here.
%!
%! S = struct ('Name', {'Li'; 'Diaz'; 'Brown'}, 'Age', {38; 40; 49});
%! struct2table (S)

%!demo
%! ## When a scalar struct holds fields of *unequal* length, use `'AsArray',
%! ## true` to wrap the whole struct as a single table row, each field one
%! ## variable.
%!
%! S.Values = [1, 2, 3];
%! S.Label = 'demo';
%! struct2table (S, 'AsArray', true)

%!test
%! S(1).A = [1, 2];
%! S(2).A = [3, 4];
%! S(1).B = 5;
%! S(2).B = 6;
%! tbl = struct2table (S);
%! assert_equal (tbl.A, [1, 2; 3, 4]);
%! assert_equal (tbl.B, [5; 6]);
%! assert_equal (numel (S), rows (tbl));
%!test
%! S(1).A = [1, 2];
%! S(2).A = [3, 4, 5, 6];
%! S(1).B = 7;
%! S(2).B = 8;
%! tbl = struct2table (S);
%! assert_equal (isa (tbl.A, 'cell'), true);
%! assert_equal (isa (tbl.B, 'double'), true);
%! assert_equal (numel (S), rows (tbl));
%! assert_equal (tbl.A(1){1}, [1, 2]);
%! assert_equal (tbl.A(2){1}, [3, 4, 5, 6]);
%! assert_equal (tbl.B, [7; 8]);
%!test
%! S.A = [1; 2; 3];
%! S.B = [4, 5; 6, 7; 8, 9];
%! tbl = struct2table (S);
%! assert_equal (isa (tbl.A, 'double'), true);
%! assert_equal (isa (tbl.B, 'double'), true);
%! assert_equal (tbl.A, [1; 2; 3]);
%! assert_equal (tbl.B, [4, 5; 6, 7; 8, 9]);
%!test
%! tbl = struct2table (struct ('A', 1, 'B', [1; 2]), 'AsArray', true);
%! assert_equal (tbl.A, 1);
%! assert_equal (tbl.B, {[1; 2]});
%!test
%! tbl = struct2table (struct ('a', 'xyz', 'b', 1), 'AsArray', true);
%! assert_equal (tbl.a, {'xyz'});
%! assert_equal (tbl.b, 1);
%!test  # a numeric 'AsArray' other than 0 counts as true
%! tbl = struct2table (struct ('a', 'xyz'), 'AsArray', 2);
%! assert_equal (tbl.a, {'xyz'});
%!test  # a field with an empty value leaves the other fields alone
%! S = struct ('Id', {1, 2, 3}, 'FirstName', {'a', 'b', 'c'}, ...
%!             'MiddleName', {'1a', [], '1c'});
%! tbl = struct2table (S);
%! assert_equal (tbl.Id, [1; 2; 3]);
%! assert_equal (tbl.FirstName, {'a'; 'b'; 'c'});
%! assert_equal (tbl.MiddleName, {'1a'; []; '1c'});
%!test  # text of equal length becomes a cellstr, not a char matrix
%! tbl = struct2table (struct ('v', {'ab', 'cd'}));
%! assert_equal (tbl.v, {'ab'; 'cd'});
%!test  # a value of other than one row makes a cell variable
%! tbl = struct2table (struct ('v', {[1; 2], [], 3}));
%! assert_equal (tbl.v, {[1; 2]; []; 3});
%!test
%! tbl = struct2table (struct ('v', {[1, 2; 3, 4], [5, 6]}));
%! assert_equal (tbl.v, {[1, 2; 3, 4]; [5, 6]});
%!test  # values of one row each join as vertcat joins them
%! tbl = struct2table (struct ('v', {1, 'a'}));
%! assert_equal (tbl.v, [char(1); 'a']);
%!test
%! tbl = struct2table (struct ('v', {true, 2}));
%! assert_equal (tbl.v, [1; 2]);
%!test
%! tbl = struct2table (struct ('v', {int8(1), 2.5}));
%! assert_equal (tbl.v, int8 ([1; 3]));
%!test
%! tbl = struct2table (struct ('v', {string('a'), string('bc')}));
%! assert_equal (tbl.v, string ({'a'; 'bc'}));
%!test
%! tbl = struct2table (struct ('v', {{1}, {2}}));
%! assert_equal (tbl.v, {1; 2});
%!test  # an empty structure array gives an empty double variable
%! tbl = struct2table (struct ('a', {}));
%! assert_equal (size (tbl), [0, 1]);
%! assert_equal (tbl.a, []);
%!test  # a structure without fields gives an empty table
%! tbl = struct2table (struct ());
%! assert_equal (size (tbl), [0, 0]);
%!test  # without fields, the row names set the rows
%! tbl = struct2table (struct (), 'RowNames', {'x'});
%! assert_equal (size (tbl), [1, 0]);
%! assert_equal (tbl.Properties.RowNames, {'x'});
%!test  # a field of function handles becomes a cell variable
%! tbl = struct2table (struct ('a', @sin, 'b', 1));
%! assert_equal (class (tbl.a), 'cell');
%! assert_equal (func2str (tbl.a{1}), 'sin');
%!test
%! tbl = struct2table (struct ('a', {@sin; @cos}));
%! assert_equal (class (tbl.a), 'cell');
%! assert_equal (func2str (tbl.a{2}), 'cos');
%!test  # a field of time series becomes a cell variable, never one series
%! tbl = struct2table (struct ('t', {timeseries([1; 2]); timeseries([3; 4])}));
%! assert_equal (class (tbl.t), 'cell');
%! assert_equal (size (tbl.t), [2, 1]);
%! assert_equal (tbl.t{2}.Data, [3; 4]);
%!test
%! tbl = struct2table (struct ('t', timeseries (5)));
%! assert_equal (class (tbl.t), 'cell');
%!test
%! tbl = struct2table (struct ('d', dictionary (1, 2)));
%! assert_equal (class (tbl.d), 'cell');
%!test
%! tbl = struct2table (struct ('c', tscollection ([0; 1])));
%! assert_equal (class (tbl.c), 'cell');

%!error<struct2table: input array must be a structure.> struct2table ({1});
%!error<struct2table: name-value arguments must be in pairs.> ...
%! struct2table (struct ('a', 1), 'AsArray')
%!error<struct2table: invalid optional paired argument.> ...
%! struct2table (struct ('a', 1), 'Bogus', 1)
%!error<struct2table: S must be a scalar structure or a structure vector.> ...
%! struct2table (struct ('a', {1, 2, 3; 4, 5, 6}))
%!error<struct2table: 'AsArray' must be a logical or numeric scalar.> ...
%! struct2table (struct ('a', 1), 'AsArray', 'false')
%!error<struct2table: 'AsArray' must be a logical or numeric scalar.> ...
%! struct2table (struct ('a', {1; 2}), 'AsArray', [])
%!error<struct2table: 'AsArray' must be a logical or numeric scalar.> ...
%! struct2table (struct ('a', {1; 2}), 'AsArray', [true, false])
%!error<struct2table: S must be a scalar structure when 'AsArray' is false.> ...
%! struct2table (struct ('a', {1; 2}), 'AsArray', false)
%!error<struct2table: fields have different rows. Use 'AsArray' option.> ...
%! struct2table (struct ('A', 1, 'B', [1; 2]));
%!error<struct2table: 'RowNames' must match the rows in input structure.> ...
%! struct2table (struct ('A', {'a';, 'b'}, 'B', [1; 2]), 'RowNames', 'q');
%!error<struct2table: 'DimensionNames' must be a two-element vector.> ...
%! struct2table (struct ('A', {'a';, 'b'}, 'B', [1; 2]), 'DimensionNames', 'q');
