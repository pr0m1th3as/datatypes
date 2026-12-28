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
## @deftypefn {private} {[@var{B}, @var{TF}, @var{errmsg}] =} __fillmissing__ (@var{A}, @dots{})
##
## Fill the missing elements of an array with core's @code{fillmissing}, where
## the array is a categorical, datetime, duration, or calendarDuration array, or
## the sample points are a datetime or duration array, or both.
##
## The elements of @var{A} are numbered and core fills the numbers, so that a
## filled element is a copy of the element it takes its number from.  Fill
## values are numbered after the elements of @var{A}, and so are the values a
## fill function returns.  To interpolate, the numbers are milliseconds, from
## the first finite element of a datetime array, and only the filled elements
## are converted back.  Sample points are always converted to milliseconds.  An
## error is returned as text in @var{errmsg}, for the calling method to raise
## under its own name.
##
## @end deftypefn

function [B, TF, errmsg] = __fillmissing__ (A, varargin)

  B = A;
  TF = [];
  errmsg = '';

  ## Method and window or fill value
  if (isempty (varargin))
    errmsg = "METHOD is required.";
    return;
  endif
  method = varargin{1};
  args = varargin(2:end);
  if (isstring (method) && isscalar (method))
    method = char (method);
  endif
  by_function = is_function_handle (method);
  if (! (by_function || (ischar (method) && isrow (method))))
    errmsg = "METHOD must be a character vector or a function handle.";
    return;
  endif
  if (! by_function)
    method = lower (method);
  endif
  has_window = by_function || any (strcmp (method, {'movmean', 'movmedian'}));
  has_value = strcmp (method, 'constant');
  if ((has_window || has_value) && isempty (args))
    errmsg = ifelse (has_value,
                     "the 'constant' method must be followed by a fill value.",
                     "METHOD must be followed by a window size.");
    return;
  endif

  ## Names of the paired arguments, after an optional dimension
  first = 1 + (has_window || has_value);
  if (first <= numel (args) && isnumeric (args{first}))
    first += 1;
  endif
  for k = first:2:numel (args) - 1
    if (isstring (args{k}) && isscalar (args{k}))
      args{k} = char (args{k});
    endif
  endfor
  is_name = @(k, name) ischar (args{k}) && strcmpi (args{k}, name);
  names = first:2:numel (args) - 1;
  at_points = names(arrayfun (@(k) is_name (k, 'SamplePoints'), names)) + 1;
  at_ends = names(arrayfun (@(k) is_name (k, 'EndValues'), names)) + 1;
  at_gap = names(arrayfun (@(k) is_name (k, 'MaxGap'), names)) + 1;
  at_locs = names(arrayfun (@(k) is_name (k, 'MissingLocations'), names)) + 1;

  ## Sample points in milliseconds from the first
  points = [];
  span = [];
  if (! isempty (at_points))
    points = args{at_points(end)};
  endif
  is_time = isa (points, 'datetime') || isa (points, 'duration');
  if (isobject (points) && ! is_time)
    errmsg = "'SamplePoints' must be a numeric, datetime, or duration vector.";
    return;
  endif
  if (is_time)
    if (isempty (points) || ! all (isfinite (points(:))))
      errmsg = "'SamplePoints' must not contain missing or infinite values.";
      return;
    endif
    args{at_points(end)} = milliseconds (points - points(1));
    if (has_window)
      if (! isa (args{1}, 'duration'))
        errmsg = sprintf (strcat ("the window size must be a duration when", ...
                                  " 'SamplePoints' is a %s array."), ...
                          class (points));
        return;
      endif
      args{1} = milliseconds (args{1});
    endif
    if (! isempty (at_gap))
      k = at_gap(end);
      if (isa (args{k}, 'duration'))
        args{k} = milliseconds (args{k});
      elseif (isa (args{k}, 'calendarDuration') && isscalar (args{k})
              && isa (points, 'datetime'))
        if (! isempty (at_locs))
          errmsg = strcat ("'MissingLocations' and 'MaxGap' cannot be used", ...
                           " together.");
          return;
        endif
        ## Its length depends on where a gap is, so the gaps are left out after
        ## they are filled
        span = args{k};
        args([k-1, k]) = [];
        at_ends(at_ends > k) -= 2;
      else
        errmsg = sprintf (strcat ("'MaxGap' must be a duration when", ...
                                  " 'SamplePoints' is a %s array."), ...
                          class (points));
        return;
      endif
    endif
  elseif (has_window && isobject (args{1}))
    errmsg = strcat ("the window size must be numeric unless", ...
                     " 'SamplePoints' is a datetime or duration array.");
    return;
  elseif (! isempty (at_gap) && isobject (args{at_gap(end)}))
    errmsg = strcat ("'MaxGap' must be numeric unless 'SamplePoints' is a", ...
                     " datetime or duration array.");
    return;
  endif

  if (by_function)
    try
      n_in = nargin (method);
    catch
      n_in = Inf;
    end_try_catch
    if (n_in < 3)
      errmsg = "the fill function must accept at least three inputs.";
      return;
    endif
  endif

  cls = class (A);
  if (any (strcmp (cls, {'categorical', 'datetime', 'duration', ...
                         'calendarDuration'})))
    fill_array ();
  else
    if (by_function && is_time)
      method_in = @(x, t, q) method (x, points(1) + milliseconds (t), ...
                                     points(1) + milliseconds (q));
    else
      method_in = method;
    endif
    [B, TF] = call_core (A);
  endif
  if (isempty (errmsg) && ! isempty (span))
    drop_long_gaps ();
  endif

  ## Call core's function and turn its own errors into ERRMSG
  function [out, idx] = call_core (in)
    out = idx = [];
    ## An array of a class that is left here would call its method again
    k = find (cellfun (@isobject, args), 1);
    if (! isempty (k))
      errmsg = sprintf ("invalid argument of class '%s' for a %s array.", ...
                        class (args{k}), cls);
      return;
    endif
    try
      [out, idx] = fillmissing (in, method_in, args{:});
    catch err
      if (! strncmp (err.message, "fillmissing: ", 13))
        rethrow (err);
      endif
      errmsg = [err.message(14:end), "."];
    end_try_catch
  endfunction

  ## Fill an array of one of the four classes
  function fill_array ()

    copying = {'constant', 'previous', 'next', 'nearest'};
    interpolating = {};
    if (any (strcmp (cls, {'datetime', 'duration'})))
      interpolating = {'linear', 'spline', 'pchip', 'makima'};
    endif
    if (! (by_function || any (strcmp (method, [copying, interpolating]))))
      errmsg = sprintf ("the '%s' method is not supported for %s arrays.", ...
                        method, cls);
      return;
    endif
    interpolate = any (strcmp (method, interpolating));

    ## Fill values, as rows of {values, their place in ARGS, their numbers}
    fills = cell (0, 3);
    if (has_value)
      [v, errmsg] = fill_value (args{1}, cls, "the fill value");
      if (! isempty (errmsg))
        return;
      endif
      fills(end+1,:) = {v, 1, []};
    endif
    for k = at_ends
      v = args{k};
      if (isstring (v) && isscalar (v))
        v = char (v);
      endif
      if (ischar (v))
        v = lower (v);
        if (any (strcmp (v, interpolating)))
          interpolate = true;
        elseif (! any (strcmp (v, {'extrap', 'none', copying{2:4}})))
          errmsg = strcat ("'EndValues' must be 'extrap', 'none', the name", ...
                           " of a fill method, or a constant of the class", ...
                           " of the array.");
          return;
        endif
        args{k} = v;
      else
        [v, errmsg] = fill_value (v, cls, "'EndValues'");
        if (! isempty (errmsg))
          return;
        endif
        fills(end+1,:) = {v, k, []};
      endif
    endfor

    ## Number the elements and the fill values
    gaps = ismissing (A);
    ref = [];
    if (interpolate)
      if (isa (A, 'datetime'))
        ref = first_finite (A);
      endif
      own = to_number (A, ref);
      for i = 1:rows (fills)
        args{fills{i,2}} = fills{i,3} = to_number (fills{i,1}, ref);
      endfor
    else
      own = reshape (1:numel (A), size (A));
      last = numel (A);
      for i = 1:rows (fills)
        nums = last + reshape (1:numel (fills{i,1}), size (fills{i,1}));
        nums(is_missing (fills{i,1})) = NaN;
        args{fills{i,2}} = fills{i,3} = nums;
        last += numel (nums);
      endfor
    endif
    nums = own;
    nums(gaps) = NaN;

    ## The values a fill function returns are numbered as they come
    made = {};
    n_made = 0;
    if (by_function)
      base = max ([0; own(isfinite (own))(:); vertcat(cellfun (@(c) c(:), ...
                                    fills(:,3), "UniformOutput", false){:})]);
      base = ceil (base) + 1;
      if (interpolate)
        ## Beyond any number that core extrapolates
        base = max (base, 2 ^ 52);
      endif
      a_gap = find (gaps(:), 1);
      method_in = @fill_gap;
    else
      method_in = method;
    endif

    [nums, TF] = call_core (nums);
    if (! isempty (errmsg))
      return;
    endif

    ## Take the element or the value a number stands for, or convert it
    todo = nums != own & ! isnan (nums);
    if (n_made > 0)
      idx = todo & nums > base & nums <= base + n_made;
      if (any (idx(:)))
        v = join_values (made);
        B(idx) = v(nums(idx) - base);
        todo &= ! idx;
      endif
    endif
    [idx, loc] = ismember (nums, own(! gaps));
    idx &= todo;
    if (any (idx(:)))
      v = A(! gaps);
      B(idx) = v(loc(idx));
      todo &= ! idx;
    endif
    for i = 1:rows (fills)
      [idx, loc] = ismember (nums, fills{i,3});
      idx &= todo;
      if (any (idx(:)))
        B(idx) = fills{i,1}(loc(idx));
        todo &= ! idx;
      endif
    endfor
    if (any (todo(:)))
      B(todo) = from_number (nums(todo), ref);
    endif

    ## A number that is NaN stands for a missing element, which
    ## 'MissingLocations' can put in place of another
    idx = isnan (nums) & ! gaps;
    if (any (idx(:)))
      B(idx) = missing;
    endif

    ## Call the user's fill function with the elements the numbers X stand for
    function nums = fill_gap (x, t, q)
      if (interpolate)
        x = from_number (x, ref);
      else
        x(isnan (x)) = a_gap;
        x = reshape (A(x), [], 1);
      endif
      if (is_time)
        t = points(1) + milliseconds (t);
        q = points(1) + milliseconds (q);
      endif
      [v, msg] = fill_value (method (x, t, q), cls,
                             "the value of the fill function");
      if (! isempty (msg))
        error ("fillmissing: %s", msg(1:end-1));
      endif
      v = reshape (v, [], 1);
      nums = base + n_made + (1:numel (v)).';
      nums(is_missing (v)) = NaN;
      made{end+1} = v;
      n_made += numel (v);
    endfunction

  endfunction

  ## Make the gaps longer than SPAN missing again.  A gap reaches from the
  ## element before it to the one after it, or to the first or last element.
  function drop_long_gaps ()
    dim = 0;
    if (1 + (has_window || has_value) <= numel (args)
        && isnumeric (args{1 + (has_window || has_value)}))
      dim = args{1 + (has_window || has_value)};
    endif
    if (! dim)
      (dim = find (size (A) != 1, 1)) || (dim = 1);
    endif
    order = [dim, setdiff(1:max (ndims (A), dim), dim)];
    gaps = permute (__varmissing__ (A), order);
    n = rows (gaps);
    edge = false (1, columns (gaps(:,:)));
    step = diff ([edge; gaps(:,:); edge]);
    [from, col] = find (step == 1);
    [to, ~] = find (step == -1);
    low = points(max (from - 1, 1));
    high = points(min (to, n));
    long = find (reshape (low, [], 1) + span < reshape (high, [], 1));
    drop = false (size (gaps));
    for i = long.'
      drop(from(i):to(i)-1,col(i)) = true;
    endfor
    drop = ipermute (drop, order);
    if (iscellstr (B))
      B(drop) = {''};
    elseif (isobject (B))
      B(drop) = missing;
    else
      B(drop) = NaN;
    endif
    TF(drop) = false;
  endfunction

endfunction

## Check the fill value V, called NAME in an error, against the class CLS.
function [v, errmsg] = fill_value (v, cls, name)
  errmsg = '';
  if (strcmp (cls, 'categorical'))
    ## Text stays text, since an ordinal array takes no categorical array
    ## without an order.
    if (ischar (v) && (isrow (v) || isempty (v)))
      v = {v};
    elseif (isstring (v))
      v = cellstr (v);
    elseif (! (iscellstr (v) || isa (v, 'categorical')))
      errmsg = strcat (name, " must be a text representation of", ...
                       " categories or categorical.");
    endif
  elseif (! isa (v, cls))
    errmsg = sprintf ("%s must be a '%s' array.", name, cls);
  endif
  if (isempty (errmsg) && isempty (v))
    errmsg = [name, " cannot be empty."];
  endif
endfunction

## Missing elements of V, blank text included
function TF = is_missing (v)
  if (iscellstr (v))
    TF = cellfun (@(c) all (isspace (c)), v);
  else
    TF = ismissing (v);
  endif
endfunction

## Join the cells of C, columns of text or of one class, into one column.
## Categorical columns become text beside text.
function v = join_values (c)
  text = cellfun (@iscellstr, c);
  if (any (text) && ! all (text))
    for i = find (! text)
      gone = ismissing (c{i});
      c{i} = cellstr (c{i});
      c{i}(gone) = {''};
    endfor
  endif
  v = vertcat (c{:});
endfunction

## The numbers to interpolate between, in milliseconds
function nums = to_number (v, ref)
  if (isa (v, 'datetime'))
    nums = milliseconds (v - ref);
  else
    nums = milliseconds (v);
  endif
endfunction

function v = from_number (nums, ref)
  v = milliseconds (nums);
  if (! isempty (ref))
    v = ref + v;
  endif
endfunction

## The first finite element of the datetime array V, or NaT if there is none
function ref = first_finite (v)
  ref = NaT ('TimeZone', v.TimeZone);
  k = find (isfinite (v), 1);
  if (! isempty (k))
    ref = v(k);
  endif
endfunction
