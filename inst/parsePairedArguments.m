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

## -*- texinfo -*-
## @deftypefn  {datatypes} {[@var{optarg_1}, @dots{}, @var{optarg_N}] =} @
## parsePairedArguments (@var{optarg_names}, @var{default_values}, @var{arg_list})
## @deftypefnx {datatypes} {[@var{optarg_1}, @dots{}, @var{optarg_N}, @var{rem_args}] =} @
## parsePairedArguments (@var{optarg_names}, @var{default_values}, @var{arg_list})
##
## Parse optional paired arguments from variable argument list.
##
## @code{parsePairedArguments} parses the optional paired arguments specified
## by @var{optarg_names} from the variable input argument list, @var{arg_list}.
## Any @var{optarg_names} that are not found in @var{arg_list} are returned with
## their default value specified by @var{default_values}, which must be a cell
## array with the same number of elements as @var{optarg_names}.
##
## @var{optarg_names} must be a cell array of character vectors or a string
## array with the same number of elements as the number of output arguments
## specified as @code{[@var{optarg_1}, @dots{}, @var{optarg_N}]}, while an extra
## output argument, @var{rem_args}, may be specified for the remaining input
## arguments in @var{arg_list} that were not specified by @var{optarg_names}.
##
## Each property name specified by @var{optarg_names} is case insensitive.
##
## A property specified more than once in @var{arg_list} takes the value of its
## last occurrence, as in MATLAB.  Every occurrence is consumed, so none of them
## is returned in @var{rem_args}.
##
## @var{arg_list} is read from its first element to its last, and the element
## after a property name is always its value.  Any other text that matches a
## property name is taken as that name, even a positional argument or the value
## of an option not in @var{optarg_names}.  A property name in the last element
## has no value and is returned in @var{rem_args}.
##
## The following example illustrates how to use @code{parsePairedArguments}
## inside a function to parse optional paired arguments for three properties,
## namely @qcode{'A'}, @qcode{'B'}, and @qcode{'C'}.
##
## @example
## ## Declare optional property Names and their default Values
## optNames = @{'A', 'B', 'C'@};
## dfValues = @{1, 2, 3@};
##
## ## Parse optional Name-Value paired arguments
## [var_A, var_B, var_C, args] = ...
##              parsePairedArguments (optNames, dfValues, args);
## @end example
##
## @end deftypefn

function [varargout] = parsePairedArguments (optNames, dfValues, args)

  ## Input validation
  if (nargin != 3)
    error ("parsePairedArguments: invalid number of input arguments.");
  endif
  if (isa (optNames, 'string'))
    optNames = cellstr (optNames);
  endif
  if (! iscellstr (optNames))
    error (strcat ("parsePairedArguments: OPTARG_NAMES must be a cell", ...
                   " array of character vectors or a string array."));
  endif
  if (! iscell (dfValues))
    error ("parsePairedArguments: DFVALUES must be a cell array.");
  endif
  optN = numel (optNames);
  if (optN != numel (dfValues))
    error ("parsePairedArguments: OPTARG_NAMES mismatches DFVALUES.");
  endif
  if (nargout < optN || nargout > optN + 1)
    error ("parsePairedArguments: inconsistent number of output arguments.");
  endif
  if (! iscell (args))
    error ("parsePairedArguments: ARG_LIST must be a cell array.");
  endif

  ## Scan the arguments from first to last for known property names.  The
  ## argument after a name is its value, so the scan moves by two past a pair
  ## and by one past anything else, which is left in ARGS.  A property given
  ## more than once takes its last value, as each one overwrites the previous.
  varargout = dfValues(:).';
  found = false (size (args));
  ii = 1;
  while (ii < numel (args))
    name = args{ii};
    if (isstring (name) && isscalar (name))
      name = char (name);
    endif
    idx = [];
    if (ischar (name) && isrow (name))
      idx = find (strcmpi (name, optNames));
    endif
    if (isempty (idx))
      ii += 1;
    else
      varargout{idx} = args{ii+1};
      found(ii:ii+1) = true;
      ii += 2;
    endif
  endwhile
  args(found) = [];

  ## Append remaining input arguments in varargout
  if (nargout > optN)
    varargout{optN+1} = args(:);
  endif

endfunction

%!shared optNames, dfValues
%! optNames = {'A', 'B', 'C'};
%! dfValues = {{3}, [1, 2], 'text'};
%!test
%! [a, b, c] = parsePairedArguments (optNames, dfValues, {'A', 5});
%! assert_equal (a, 5);
%! assert_equal (b, [1, 2]);
%! assert_equal (c, 'text');
%!test
%! [a, b, c, args] = parsePairedArguments (optNames, dfValues, {4, 'D', 5});
%! assert_equal (numel (args), 3);
%! assert_equal (args{2}, 'D');
%! assert_equal (a, {3});
%! assert_equal (b, [1, 2]);
%! assert_equal (c, 'text');
%!test
%! [a, b, c] = parsePairedArguments (optNames, dfValues, ...
%!                                   {'A', 5, 'b', 1, 'C', 'test'});
%! assert_equal (a, 5);
%! assert_equal (b, 1);
%! assert_equal (c, 'test');
%!test
%! [a, b, c, args] = parsePairedArguments (optNames, dfValues, {1});
%! assert_equal (args, {1});
%! assert_equal (a, {3});
%! assert_equal (b, [1, 2]);
%! assert_equal (c, 'text');
%!test
%! [a, b, c, args] = parsePairedArguments (optNames, dfValues, {'A', 5, 'A', ...
%!   9});
%! assert_equal (a, 9);
%! assert_equal (numel (args), 0);
%!test
%! [a, b, c] = parsePairedArguments (optNames, dfValues, {'A', 5, 'A', 9, ...
%!                                   'A', 7});
%! assert_equal (a, 7);
%!test
%! [a, b, c] = parsePairedArguments (optNames, dfValues, {'A', 5, 'a', 9});
%! assert_equal (a, 9);
%!test
%! [a, b, c, args] = parsePairedArguments (optNames, dfValues, ...
%!                                         {7, 'c', 4, 'B', 1, 'C', 9});
%! assert_equal (a, {3});
%! assert_equal (b, 1);
%! assert_equal (c, 9);
%! assert_equal (args, {7});
%!test
%! [a, b, c, args] = parsePairedArguments (optNames, dfValues, ...
%!                                         {'A', 'B', 'C', 6});
%! assert_equal (a, 'B');
%! assert_equal (b, [1, 2]);
%! assert_equal (c, 6);
%! assert_equal (numel (args), 0);
%!test
%! [a, b, c, args] = parsePairedArguments (optNames, dfValues, ...
%!                                         {'A', 'B', 'D', 6});
%! assert_equal (a, 'B');
%! assert_equal (b, [1, 2]);
%! assert_equal (c, 'text');
%! assert_equal (args, {'D'; 6});
%!test
%! [a, b, c, args] = parsePairedArguments (optNames, dfValues, ...
%!                                         {'A', 'some', 10});
%! assert_equal (a, 'some');
%! assert_equal (args, {10});
%!test
%! [a, b, c, args] = parsePairedArguments (optNames, dfValues, ...
%!                                         {'D', 'A'});
%! assert_equal (a, {3});
%! assert_equal (args, {'D'; 'A'});

%!error <parsePairedArguments: invalid number of input arguments.> ...
%! parsePairedArguments (optNames, dfValues)
%!error <parsePairedArguments: OPTARG_NAMES must be a cell array of character vectors or a string array.> ...
%! parsePairedArguments ([1, 2, 3], dfValues, {1})
%!error <parsePairedArguments: DFVALUES must be a cell array.> ...
%! parsePairedArguments (optNames, [1, 2, 3], {1})
%!error <parsePairedArguments: OPTARG_NAMES mismatches DFVALUES.> ...
%! parsePairedArguments (optNames(1:2), dfValues, {1})
%!error <parsePairedArguments: inconsistent number of output arguments.> ...
%! [a, b] = parsePairedArguments (optNames, dfValues, {1})
%!error <parsePairedArguments: inconsistent number of output arguments.> ...
%! [a, b, c, d, e] = parsePairedArguments (optNames, dfValues, {1})
%!error <parsePairedArguments: ARG_LIST must be a cell array.> ...
%! [a, b, c, e] = parsePairedArguments (optNames, dfValues, 1)
