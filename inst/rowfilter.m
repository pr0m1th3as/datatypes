## Copyright (C) 2026 Andreas Bertsatos <abertsatos@biol.uoa.gr>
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

classdef rowfilter
  ## -*- texinfo -*-
  ## @deftp {datatypes} rowfilter
  ##
  ## Subscript into a table or timetable by a condition on its variables.
  ##
  ## A utility class that builds a condition out of comparisons written
  ## against variable names, and selects the rows satisfying it.  The
  ## condition is written before the rows are looked at, so the same filter
  ## may be used on any table naming the same variables.  Its condition may
  ## also be read as a tree with @code{expressionTree}, to translate it into
  ## another language such as SQL.
  ##
  ## @example
  ## @group
  ## rf = rowfilter (tbl);
  ## tbl(rf.Height > 180 & rf.Age < 40, :)
  ## @end group
  ## @end example
  ##
  ## A filter of this package is a @code{rowfilter}, a class of its own beside
  ## @code{vartype}, @code{timerange} and @code{withtol}, where MATLAB's is a
  ## @code{matlab.io.RowFilter}.  Only the class name differs: nothing here
  ## calls itself @code{matlab.*}, and no behaviour follows from it.
  ##
  ## @seealso{timerange, withtol, table, timetable}
  ## @end deftp

  properties (SetAccess = private, Hidden)
    ## The names a condition may be written against
    varNames
    ## The variable a comparison is waiting for, empty once one is made
    pending
    ## The condition as a tree, the filter's only record of it
    expression
  endproperties

  methods (Hidden)

    ## Custom display
    function display (this)
      in_name = inputname (1);
      if (! isempty (in_name))
        fprintf ("%s =\n", in_name);
      endif
      disp (this);
    endfunction

    ## Custom display
    function str = disp (this)
      ## With an output, the text it would print, as Octave's disp gives
      if (nargout > 0)
        str = evalc ('disp (this)');
        return;
      endif
      if (isempty (this.expression))
        fprintf ("  rowfilter with no constraint\n\n");
      else
        fprintf ("  rowfilter with constraint:\n\n    %s\n\n", ...
                 nodetext (this.expression));
      endif
      fprintf ("  VariableNames: %s\n\n", strjoin (this.varNames, ", "));
    endfunction

    ## Class specific subscripted reference.  Every '.' name is a variable of
    ## the table the filter will be applied to, as in MATLAB, so the filter
    ## has no readable properties of its own.
    function varargout = subsref (this, s)
      chain_s = s(2:end);
      s = s(1);
      if (! strcmp (s.type, '.'))
        error ("rowfilter.subsref: only '.' indexing is supported.");
      endif
      name = s.subs;
      if (isstring (name) && isscalar (name))
        name = char (name);
      endif
      if (! (ischar (name) && isrow (name)))
        error (strcat ("rowfilter.subsref: '.' index argument must be a", ...
                       " character vector or a string scalar."));
      endif
      if (! any (strcmp (this.varNames, name)))
        error (strcat ("rowfilter: no variable named '%s' to filter on;", ...
                       " use one of: %s"), name, ...
               strjoin (this.varNames, ", "));
      endif
      out = this;
      out.pending = name;
      if (! isempty (chain_s))
        out = subsref (out, chain_s);
      endif
      varargout{1} = out;
    endfunction

  endmethods

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {rowfilter} {@var{rf} =} rowfilter (@var{tbl})
    ## @deftypefnx {rowfilter} {@var{rf} =} rowfilter (@var{varNames})
    ## @deftypefnx {rowfilter} {@var{rf} =} rowfilter (@var{src})
    ##
    ## Create a row filter.
    ##
    ## @code{@var{rf} = rowfilter (@var{tbl})} creates a filter that may be
    ## written against the variables of @var{tbl}, a table or a timetable.
    ## For a timetable the row times may be filtered on too, under the name
    ## of the row dimension.
    ##
    ## @code{@var{rf} = rowfilter (@var{varNames})} creates one against the
    ## named variables without a table to take them from, so that a filter
    ## may be written before the data it will be applied to exists.
    ##
    ## @code{@var{rf} = rowfilter (@var{src})} takes the names from the
    ## @qcode{VariableNames} field of a scalar struct @var{src}, or from the
    ## public @qcode{VariableNames} property of an object @var{src}, such as the
    ## @code{Properties} of a table.  MATLAB takes them the same way from its
    ## @code{ParquetInfo} and @code{ParquetDatastore} objects; here any struct
    ## or object holding variable names will do.  Row times may be filtered on
    ## only by a filter created from the timetable itself.
    ##
    ## A filter carries no condition until one is written against it, and a
    ## condition is a comparison of a variable with a value, optionally
    ## combined with @code{&}, @code{|} and @code{!} (or @code{~}).
    ##
    ## Conditions cannot be combined with @code{&&} or @code{||}.  Octave
    ## counts a filter as false under them, without an error, so
    ## @code{@var{tbl}(@var{rf}.A > 1 && @var{rf}.B > 2, :)} selects no rows
    ## at all.  Use @code{&} and @code{|} instead.
    ##
    ## @seealso{timerange, withtol, table, timetable}
    ## @end deftypefn
    function this = rowfilter (arg)

      if (nargin != 1)
        print_usage ();
      endif
      if (istabular (arg))
        props = arg.Properties;
        names = props.VariableNames;
        if (istimetable (arg))
          names = [props.DimensionNames(1), names];
        endif
      else
        names = arg;
        if ((isstruct (arg) && isscalar (arg) && isfield (arg, 'VariableNames'))
            || (isobject (arg) && isprop (arg, 'VariableNames')))
          ## 'isprop' reports a property that cannot be read from here
          if (isobject (arg))
            mc = metaclass (arg);
            plist = mc.PropertyList;
            k = find (cellfun (@(p) strcmp (p.Name, 'VariableNames'), ...
                               plist), 1);
            if (! strcmp (plist{k}.GetAccess, 'public'))
              error (strcat ("rowfilter: the 'VariableNames' property of", ...
                             " class '%s' is not public."), class (arg));
            endif
          endif
          names = arg.VariableNames;
          if (! (ischar (names) || iscellstr (names) || isa (names, 'string')))
            error (strcat ("rowfilter: 'VariableNames' must be a list of", ...
                           " variable names."));
          endif
        elseif (! (ischar (arg) || iscellstr (arg) || isa (arg, 'string')))
          error (strcat ("rowfilter: input must be a table, a timetable, a", ...
                         " list of variable names, or a scalar struct or", ...
                         " object with 'VariableNames'."));
        endif
        names = cellstr (names);
        names = names(:)';
        if (any (cellfun (@isempty, names)))
          error ("rowfilter: variable names must be nonempty.");
        endif
      endif
      this.varNames = names;
      this.pending = '';
      this.expression = [];
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {rowfilter} {@var{ix} =} rowIndices (@var{rf}, @var{tbl})
    ##
    ## Return the positions of the rows of @var{tbl} the filter selects.
    ##
    ## @end deftypefn
    function ix = rowIndices (this, tbl)
      if (isempty (this.expression))
        error (strcat ("rowfilter: the filter carries no condition;", ...
                       " compare one of its variables with a value first."));
      endif
      mask = evalnode (this.expression, tbl);
      if (! (islogical (mask) && numel (mask) == height (tbl)))
        error (strcat ("rowfilter: the condition did not yield one true", ...
                       " or false value for each row."));
      endif
      ix = find (mask(:));
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {rowfilter} {@var{tree} =} expressionTree (@var{rf})
    ##
    ## Return the condition of a row filter as a tree.
    ##
    ## @code{@var{tree} = expressionTree (@var{rf})} returns the condition
    ## that the filter @var{rf} carries as a tree of nested scalar structs,
    ## for code that translates a filter into another language, such as the
    ## @code{WHERE} clause of an SQL query.  A filter with no condition
    ## returns @code{[]}.
    ##
    ## Every node has the three fields @qcode{type}, @qcode{left} and
    ## @qcode{right}:
    ##
    ## @itemize
    ## @item
    ## A comparison has @qcode{type} @qcode{'=='}, @qcode{'!='},
    ## @qcode{'<'}, @qcode{'<='}, @qcode{'>'} or @qcode{'>='}.  Its
    ## @qcode{left} is always the name of the variable compared, and its
    ## @qcode{right} is always the value compared with, stored as given,
    ## whatever its class.  A filter never compares two variables, so
    ## @qcode{left} names a variable even when @qcode{right} is text.  A
    ## comparison written with the value first is stored mirrored:
    ## @code{2 < @var{rf}.A} gives the node of @code{@var{rf}.A > 2}.  The row
    ## times of a timetable are named by its row dimension.
    ##
    ## @item
    ## A node of @qcode{type} @qcode{'&'} or @qcode{'|'} combines two
    ## conditions, whose nodes are its @qcode{left} and @qcode{right}.
    ##
    ## @item
    ## A node of @qcode{type} @qcode{'!'}@: negates the condition whose node is
    ## its @qcode{left}; its @qcode{right} is @code{[]}.
    ## @end itemize
    ##
    ## A condition written with @code{~=} or @code{~} is stored with
    ## @qcode{'!='} or @qcode{'!'}.
    ##
    ## @example
    ## @group
    ## rf = rowfilter (@{'Name', 'A'@});
    ## tree = expressionTree ('ColName' == rf.Name & rf.A != 2)
    ## @result{} tree =
    ##
    ##   scalar structure containing the fields:
    ##
    ##     type = &
    ##     left =
    ##
    ##       scalar structure containing the fields:
    ##
    ##         type = ==
    ##         left = Name
    ##         right = ColName
    ##
    ##     right =
    ##
    ##       scalar structure containing the fields:
    ##
    ##         type = !=
    ##         left = A
    ##         right = 2
    ## @end group
    ## @end example
    ##
    ## On a filter every name after a @code{.} is a variable, so the method
    ## is called as @code{expressionTree (@var{rf})}, never as
    ## @code{@var{rf}.expressionTree}.
    ##
    ## @end deftypefn
    function tree = expressionTree (this)
      tree = this.expression;
    endfunction

  endmethods

  methods (Static, Hidden)

    ## Build the node for one comparison.  Only one side may be the filter:
    ## comparing two of them says nothing.  A value on the left is the same
    ## condition read the other way round, so the operator is mirrored and
    ## the variable is always the node's left side.
    ##
    ## This lives in the class because the filter overloads '.', so reading
    ## its own fields is direct only inside a method.
    function out = compare (a, b, sym, mirror)
      if (isa (a, 'rowfilter') && isa (b, 'rowfilter'))
        error (strcat ("rowfilter: '%s' compares a variable with a", ...
                       " value, not two filters."), sym);
      endif
      swapped = ! isa (a, 'rowfilter');
      if (swapped)
        rf = b;
        val = a;
      else
        rf = a;
        val = b;
      endif
      if (isempty (rf.pending))
        error (strcat ("rowfilter: '%s' needs a variable to compare; name", ...
                       " one with '.' first."), sym);
      endif
      ## Fields are assigned one by one, since 'struct' would spread a cell
      ## value into a struct array
      node.type = sym;
      if (swapped)
        node.type = mirror;
      endif
      node.left = rf.pending;
      node.right = val;
      out = rf;
      out.pending = '';
      out.expression = node;
    endfunction

    function out = combination (a, b, op)
      if (! (isa (a, 'rowfilter') && isa (b, 'rowfilter')))
        error (strcat ("rowfilter: '%s' combines two filters."), op);
      endif
      if (isempty (a.expression) || isempty (b.expression))
        error (strcat ("rowfilter: '%s' combines two conditions; compare a", ...
                       " variable with a value on both sides first."), op);
      endif
      node.type = op;
      node.left = a.expression;
      node.right = b.expression;
      out = a;
      out.varNames = unique ([a.varNames, b.varNames], 'stable');
      out.expression = node;
    endfunction

  endmethods

  methods (Hidden)

    function out = eq (a, b)
      out = rowfilter.compare (a, b, '==', '==');
    endfunction

    function out = ne (a, b)
      out = rowfilter.compare (a, b, '!=', '!=');
    endfunction

    function out = lt (a, b)
      out = rowfilter.compare (a, b, '<', '>');
    endfunction

    function out = le (a, b)
      out = rowfilter.compare (a, b, '<=', '>=');
    endfunction

    function out = gt (a, b)
      out = rowfilter.compare (a, b, '>', '<');
    endfunction

    function out = ge (a, b)
      out = rowfilter.compare (a, b, '>=', '<=');
    endfunction

    function out = and (a, b)
      out = rowfilter.combination (a, b, '&');
    endfunction

    function out = or (a, b)
      out = rowfilter.combination (a, b, '|');
    endfunction

    function out = not (a)
      if (isempty (a.expression))
        error (strcat ("rowfilter: '!' needs a condition to negate;", ...
                       " compare a variable with a value first."));
      endif
      node.type = '!';
      node.left = a.expression;
      node.right = [];
      out = a;
      out.expression = node;
    endfunction

  endmethods

endclassdef

## The rows of table T a condition tree selects.
function mask = evalnode (node, t)
  switch (node.type)
    case '&'
      mask = evalnode (node.left, t) & evalnode (node.right, t);
    case '|'
      mask = evalnode (node.left, t) | evalnode (node.right, t);
    case '!'
      mask = ! evalnode (node.left, t);
    otherwise
      fcns = {@eq, @ne, @lt, @le, @gt, @ge};
      fcn = fcns{strcmp ({'==', '!=', '<', '<=', '>', '>='}, node.type)};
      mask = fcn (t.(node.left), node.right);
  endswitch
endfunction

## A condition tree as text, for the display.
function s = nodetext (node)
  switch (node.type)
    case {'&', '|'}
      s = sprintf ("(%s) %s (%s)", nodetext (node.left), node.type, ...
                   nodetext (node.right));
    case '!'
      s = sprintf ("!(%s)", nodetext (node.left));
    otherwise
      s = sprintf ("%s %s %s", node.left, node.type, valuestr (node.right));
  endswitch
endfunction

## A compared-against value as text, for the display.
function s = valuestr (val)
  if (ischar (val))
    s = sprintf ("'%s'", val);
  elseif (isnumeric (val) && isscalar (val))
    s = num2str (val);
  elseif (islogical (val) && isscalar (val))
    s = mat2str (val);
  else
    s = sprintf ("<%s>", class (val));
  endif
endfunction

## Test a comparison selects the rows satisfying it
%!test
%! T = table ((1:6)', 'VariableNames', {'A'});
%! assert_equal (T(rowfilter (T).A > 2, :).A, [3; 4; 5; 6]);
%! assert_equal (T(rowfilter (T).A == 3, :).A, 3);
%! assert_equal (T(rowfilter (T).A ~= 3, :).A, [1; 2; 4; 5; 6]);
%! assert_equal (T(rowfilter (T).A <= 2, :).A, [1; 2]);

## Test the conditions combine
%!test
%! T = table ((1:6)', 'VariableNames', {'A'});
%! rf = rowfilter (T);
%! assert_equal (T(rf.A > 2 & rf.A < 5, :).A, [3; 4]);
%! assert_equal (T(rf.A < 2 | rf.A > 5, :).A, [1; 6]);
%! assert_equal (T(~ (rf.A > 2), :).A, [1; 2]);

## Test a value on the left of the comparison
%!test
%! T = table ((1:6)', 'VariableNames', {'A'});
%! assert_equal (T(2 < rowfilter (T).A, :).A, [3; 4; 5; 6]);

## Test a categorical variable compares against a category name
%!test
%! T = table ((1:6)', categorical ({'x';'y';'x';'y';'x';'y'}), ...
%!            'VariableNames', {'A', 'G'});
%! assert_equal (T(rowfilter (T).G == 'x', :).A, [1; 3; 5]);

## Test a timetable filters on its row times by the row dimension name
%!test
%! tv = datetime (2024, 1, 1) + hours (0:5)';
%! V = timetable (tv, (1:6)', 'VariableNames', {'A'});
%! assert_equal (V(rowfilter (V).tv > tv(3), :).A, [4; 5; 6]);

## Test a filter built from names alone
%!test
%! T = table ((1:6)', 'VariableNames', {'A'});
%! rf = rowfilter ({'A'});
%! assert_equal (T(rf.A > 4, :).A, [5; 6]);

## Test a filter built from a string array of names
%!test
%! T = table ((1:6)', (6:-1:1)', 'VariableNames', {'A', 'G'});
%! rf = rowfilter (string ({'A', 'G'}));
%! assert_equal (T(rf.G > 4, :).A, [1; 2]);

## Test a filter takes its names from a string array in 'VariableNames'
%!test
%! T = table ((1:6)', (6:-1:1)', 'VariableNames', {'A', 'G'});
%! rf = rowfilter (struct ('VariableNames', string ({'A', 'G'})));
%! assert_equal (T(rf.G > 4, :).A, [1; 2]);

## Test a filter takes its names from a struct's 'VariableNames' field
%!test
%! T = table ((1:6)', 'VariableNames', {'A'});
%! rf = rowfilter (struct ('VariableNames', {{'A'}}));
%! assert_equal (T(rf.A > 4, :).A, [5; 6]);

## Test a filter takes its names from an object's 'VariableNames' property
%!test
%! T = table ((1:6)', 'VariableNames', {'A'});
%! rf = rowfilter (T.Properties);
%! assert_equal (T(rf.A > 4, :).A, [5; 6]);

## Test a hidden 'VariableNames' property is public, so it is read
%!test
%! fixdir = tempname ();
%! mkdir (fixdir);
%! fixfile = fullfile (fixdir, 'rowfilterHiddenNames.m');
%! fid = fopen (fixfile, 'w');
%! fputs (fid, sprintf (["classdef rowfilterHiddenNames\n", ...
%!                       "  properties (Hidden)\n", ...
%!                       "    VariableNames = {'A'};\n", ...
%!                       "  endproperties\n", ...
%!                       "endclassdef\n"]));
%! fclose (fid);
%! addpath (fixdir);
%! unwind_protect
%!   T = table ((1:6)', 'VariableNames', {'A'});
%!   rf = rowfilter (rowfilterHiddenNames ());
%!   assert_equal (T(rf.A > 4, :).A, [5; 6]);
%! unwind_protect_cleanup
%!   rmpath (fixdir);
%!   delete (fixfile);
%!   rmdir (fixdir);
%! end_unwind_protect

## Test a partly written filter is still a filter
%!test
%! T = table ((1:6)', 'VariableNames', {'A'});
%! assert_equal (class (rowfilter (T)), 'rowfilter');
%! assert_equal (class (rowfilter (T).A), 'rowfilter');
%! assert_equal (class (rowfilter (T).A > 2), 'rowfilter');

## Test a comparison is a node of its variable and its value
%!test
%! rf = rowfilter ({'A'});
%! assert_equal (expressionTree (rf.A > 2), ...
%!               struct ('type', '>', 'left', 'A', 'right', 2));

## Test a comparison written with the value first is stored mirrored
%!test
%! rf = rowfilter ({'A'});
%! assert_equal (expressionTree (2 < rf.A), ...
%!               struct ('type', '>', 'left', 'A', 'right', 2));

## Test a text value stays on the right of the variable it is compared with
%!test
%! rf = rowfilter ({'Name'});
%! assert_equal (expressionTree ('ColName' == rf.Name), ...
%!               struct ('type', '==', 'left', 'Name', 'right', 'ColName'));

## Test an inequality written with '~=' is stored as '!='
%!test
%! rf = rowfilter ({'A'});
%! assert_equal (expressionTree (rf.A ~= 2), ...
%!               struct ('type', '!=', 'left', 'A', 'right', 2));

## Test a cell value is stored whole
%!test
%! rf = rowfilter ({'S'});
%! node.type = '==';
%! node.left = 'S';
%! node.right = {'a', 'b'};
%! assert_equal (expressionTree (rf.S == {'a', 'b'}), node);

## Test a timetable's row times are compared under the row dimension name
%!test
%! tv = datetime (2024, 1, 1) + hours (0:5)';
%! V = timetable (tv, (1:6)', 'VariableNames', {'A'});
%! assert_equal (expressionTree (rowfilter (V).tv > tv(3)), ...
%!               struct ('type', '>', 'left', 'tv', 'right', tv(3)));

## Test '&' is a node of the two conditions it combines
%!test
%! rf = rowfilter ({'A', 'B'});
%! above = struct ('type', '>', 'left', 'A', 'right', 2);
%! below = struct ('type', '<', 'left', 'B', 'right', 5);
%! assert_equal (expressionTree (rf.A > 2 & rf.B < 5), ...
%!               struct ('type', '&', 'left', above, 'right', below));

## Test '|' is a node of the two conditions it combines
%!test
%! rf = rowfilter ({'A', 'B'});
%! above = struct ('type', '>', 'left', 'A', 'right', 2);
%! below = struct ('type', '<', 'left', 'B', 'right', 5);
%! assert_equal (expressionTree (rf.A > 2 | rf.B < 5), ...
%!               struct ('type', '|', 'left', above, 'right', below));

## Test '!' is a node of the condition it negates, with no right side
%!test
%! rf = rowfilter ({'A'});
%! above = struct ('type', '>', 'left', 'A', 'right', 2);
%! assert_equal (expressionTree (! (rf.A > 2)), ...
%!               struct ('type', '!', 'left', above, 'right', []));

## Test a negation written with '~' is stored as '!'
%!test
%! rf = rowfilter ({'A'});
%! above = struct ('type', '>', 'left', 'A', 'right', 2);
%! assert_equal (expressionTree (~ (rf.A > 2)), ...
%!               struct ('type', '!', 'left', above, 'right', []));

## Test a chain of '&' nests to the left
%!test
%! rf = rowfilter ({'A', 'B', 'C'});
%! a = struct ('type', '>', 'left', 'A', 'right', 1);
%! b = struct ('type', '>', 'left', 'B', 'right', 2);
%! c = struct ('type', '>', 'left', 'C', 'right', 3);
%! ab = struct ('type', '&', 'left', a, 'right', b);
%! assert_equal (expressionTree (rf.A > 1 & rf.B > 2 & rf.C > 3), ...
%!               struct ('type', '&', 'left', ab, 'right', c));

## Test nested conditions are nested nodes
%!test
%! rf = rowfilter ({'A', 'B'});
%! above = struct ('type', '>', 'left', 'A', 'right', 2);
%! below = struct ('type', '<', 'left', 'B', 'right', 5);
%! equal = struct ('type', '==', 'left', 'A', 'right', 4);
%! inner = struct ('type', '&', 'left', above, 'right', below);
%! negated = struct ('type', '!', 'left', equal, 'right', []);
%! assert_equal (expressionTree ((rf.A > 2 & rf.B < 5) | ! (rf.A == 4)), ...
%!               struct ('type', '|', 'left', inner, 'right', negated));

## Test a filter with no condition has no tree
%!test
%! assert_equal (expressionTree (rowfilter ({'A'})), []);

## Test a filter selects the rows its tree describes
%!test
%! T = table ((1:6)', (6:-1:1)', 'VariableNames', {'A', 'B'});
%! rf = rowfilter (T);
%! assert_equal (T((rf.A > 2 & rf.B < 3) | ! (rf.A ~= 1), :).A, [1; 5; 6]);

%!error <rowfilter: no variable named 'Nope' to filter on; use one of: A> ...
%! rowfilter (table ((1:3)', 'VariableNames', {'A'})).Nope;
%!error <rowfilter: input must be a table, a timetable, a list of variable names, or a scalar struct or object with 'VariableNames'.> ...
%! rowfilter (5);
%!error <rowfilter: input must be a table, a timetable, a list of variable names, or a scalar struct or object with 'VariableNames'.> ...
%! rowfilter (struct ('Names', {{'A'}}));
%!error <rowfilter: input must be a table, a timetable, a list of variable names, or a scalar struct or object with 'VariableNames'.> ...
%! rowfilter (struct ('VariableNames', {{'A'}, {'G'}}));
%!error <rowfilter: the 'VariableNames' property of class 'rowfilterPrivNames' is not public.> ...
%! fixdir = tempname ();
%! mkdir (fixdir);
%! fixfile = fullfile (fixdir, 'rowfilterPrivNames.m');
%! fid = fopen (fixfile, 'w');
%! fputs (fid, sprintf (["classdef rowfilterPrivNames\n", ...
%!                       "  properties (Access = private)\n", ...
%!                       "    VariableNames = {'A'};\n", ...
%!                       "  endproperties\n", ...
%!                       "endclassdef\n"]));
%! fclose (fid);
%! addpath (fixdir);
%! unwind_protect
%!   rowfilter (rowfilterPrivNames ());
%! unwind_protect_cleanup
%!   rmpath (fixdir);
%!   delete (fixfile);
%!   rmdir (fixdir);
%! end_unwind_protect
%!error <rowfilter: 'VariableNames' must be a list of variable names.> ...
%! rowfilter (struct ('VariableNames', 5));
%!error <rowfilter: variable names must be nonempty.> ...
%! rowfilter (struct ('VariableNames', {{'A', ''}}));
%!error <rowfilter: variable names must be nonempty.> rowfilter ({''});
## The message of a comparison naming no variable, tested through '==' since
## a '%!error' pattern ends at the first '>' and cannot carry one.
%!error <rowfilter: '==' needs a variable to compare; name one with '.' first.> ...
%! rowfilter (table ((1:3)', 'VariableNames', {'A'})) == 2;
%!error <rowfilter: '==' compares a variable with a value, not two filters.> ...
%! rf = rowfilter (table ((1:3)', 'VariableNames', {'A'})); rf.A == rf.A;
%!error <rowfilter: '&' combines two conditions; compare a variable with a value on both sides first.> ...
%! rf = rowfilter (table ((1:3)', 'VariableNames', {'A'})); rf.A & rf.A;
%!error <rowfilter: '!' needs a condition to negate; compare a variable with a value first.> ...
%! ! rowfilter (table ((1:3)', 'VariableNames', {'A'}));
%!error <rowfilter: the filter carries no condition; compare one of its variables with a value first.> ...
%! T = table ((1:3)', 'VariableNames', {'A'}); T(rowfilter (T), :);
%!error <rowfilter.subsref: only '.' indexing is supported.> ...
%! rf = rowfilter (table ((1:3)', 'VariableNames', {'A'})); rf(1);
