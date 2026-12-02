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
## @deftypefn  {datatypes} {@var{TF} =} contains (@var{str}, @var{pattern})
## @deftypefnx {datatypes} {@var{TF} =} contains (@var{str}, @var{pattern}, @qcode{'IgnoreCase'}, @qcode{true})
##
## Test whether text contains a specified pattern.
##
## @var{str} may be a character vector, a cell array of character vectors,
## or a string array.  @var{TF} is a logical scalar for a character vector
## and a logical array of the same size as a cell or string array.
## If @var{pattern} contains several patterns, any matching pattern is
## sufficient.  The optional @qcode{'IgnoreCase'} argument ignores case.
##
## @seealso{string.contains, startsWith, endsWith, strfind}
## @end deftypefn
function TF = contains (str, pattern, varargin)
  if (nargin < 2)
    print_usage ();
  endif
  if (! (ischar (str) || iscellstr (str)))
    error ("contains: STR must be a character vector, string array, or cell array of character vectors.");
  endif
  TF = contains (string (str), pattern, varargin{:});
endfunction

%!assert (contains ('WG-C ARAIM ADD 4.2', 'ARAIM ADD'), true)
%!assert (contains ('GPS', 'Galileo'), false)
%!assert (contains ({'GPS', 'Galileo'}, 'GPS'), [true, false])
%!assert (contains ({'GPS'; 'Galileo'}, 'GPS'), [true; false])
%!assert (contains ({'GPS', 'Galileo'; 'GPS', 'Other'}, {'GPS', 'Other'}), [true, false; true, true])
%!assert (contains ('GPS', 'gps', 'IgnoreCase', true), true)
%!assert (contains ({'GPS', 'Galileo'}, 'gps', 'IgnoreCase', true), [true, false])
%!assert (contains ('GPS', string ('GPS')), true)
%!assert (contains ({'GPS', 'Galileo'}, string ('GPS')), [true, false])
%!assert (contains (string ({'GPS', 'Galileo'}), 'GPS'), [true, false])
%!assert (contains ('GPS', ''), true)
%!assert (contains ('', ''), true)
%!assert (contains ({'GPS', ''}, ''), [true, true])
%!assert (contains (cell (0, 2), 'GPS'), false (0, 2))
%!error <STR must be> contains (123, '1')
%!error <STR must be> contains (123, string ('1'))
%!error <PATTERN must be> contains ('GPS', 123)
%!error <IgnoreCase> contains ('GPS', 'gps', 'IgnoreCase', 1)
