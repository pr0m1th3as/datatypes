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

classdef timetable < tabular
  ## -*- texinfo -*-
  ## @deftp {datatypes} timetable
  ##
  ## Array of tabular data whose rows are labelled by time.
  ##
  ## A timetable collects heterogeneous data into columnar variables exactly
  ## as a @code{table} does, but labels each of its rows with a time instead
  ## of a name.  The row times are a @code{datetime} or a @code{duration}
  ## vector, one element per row, and they are what the type exists for: rows
  ## can be selected, aligned and resampled by when they happened.
  ##
  ## Unlike the row names of a @code{table}, the row times need not be unique,
  ## sorted, or present; duplicates, a descending order and missing times are
  ## all accepted and merely make the timetable irregular.
  ##
  ## A timetable is @emph{regular} when its rows are evenly spaced.  The
  ## spacing is reported by the @qcode{TimeStep} property and its reciprocal
  ## @qcode{SampleRate}, and a timetable that is not evenly spaced reports a
  ## @qcode{NaN} time step.  A timetable told its step at construction, by
  ## @qcode{'TimeStep'} or @qcode{'SampleRate'}, remembers it even where a
  ## subset is too short to imply one, so a single row taken out of it is
  ## still hourly; one that read its step off the row times it was given has
  ## nothing to fall back on and reports @qcode{NaN} there.
  ##
  ## A timetable is not a @code{table} and neither is a subclass of the
  ## other; both derive from the same abstract class, so @code{istabular} is
  ## true for either while @code{istable} and @code{istimetable} each single
  ## one of them out.
  ##
  ## Assigning an empty matrix to a subscripted timetable deletes rows or
  ## variables exactly as it does for a @code{table}, and the row times go
  ## with the rows they label.  The row times themselves cannot be deleted.
  ##
  ## Assigning to a subscripted timetable with parentheses or curly
  ## brackets, or to its variable dimension name, writes values and
  ## creates variables and rows as it does for a @code{table}; a row added
  ## this way has a missing row time, or the next one along a step given
  ## when the timetable was created.  A timetable assigned with parentheses
  ## must carry the row times of the rows it is assigned to, and is refused
  ## otherwise, where MATLAB pastes its rows by position and ignores their
  ## times; @code{synchronize} aligns two timetables first.
  ##
  ## Besides the @code{timetable} constructor, you can also use
  ## @code{table2timetable} and @code{array2timetable} to create timetables
  ## from the respective data types.
  ##
  ## @code{eventtable} derives from this class and inherits every method
  ## documented here; where one of them behaves differently for an event
  ## table, its own documentation says so.
  ##
  ## @seealso{table, eventtable, istimetable, istabular, timetable.isregular,
  ## datetime, duration}
  ## @end deftp

  properties

    ## -*- texinfo -*-
    ## @deftp {timetable} {property} RowTimes
    ##
    ## Row times
    ##
    ## Row times, specified as a @code{datetime} or @code{duration} vector
    ## with one element for each row of the timetable.  They are stored as a
    ## column vector whatever shape they are given in.  Unlike the row names
    ## of a table they need not be unique, sorted or present: duplicate
    ## times, a descending order and missing times are all accepted, and each
    ## of them merely makes the timetable irregular.  You can access them
    ## with @qcode{@var{tt}.Properties.RowTimes} and assign them the same
    ## way, which recomputes @qcode{TimeStep}.
    ##
    ## @end deftp
    RowTimes = []

    ## -*- texinfo -*-
    ## @deftp {timetable} {property} StartTime
    ##
    ## Time of the first row
    ##
    ## Time of the first row, of the same type as @qcode{RowTimes}.  It
    ## follows the first row: deleting the first row leaves @qcode{StartTime}
    ## naming the row that is now first.  A timetable left with no rows keeps
    ## the value it had.  Assigning it shifts every row time by the same
    ## amount and preserves @qcode{TimeStep}.
    ##
    ## @end deftp
    StartTime = []

    ## -*- texinfo -*-
    ## @deftp {timetable} {property} SampleRate
    ##
    ## Sampling rate in hertz
    ##
    ## Sampling rate, specified as a positive numeric scalar, being the
    ## reciprocal of @qcode{TimeStep} measured in seconds.  It is
    ## @qcode{NaN} whenever the time step is a @code{calendarDuration},
    ## a calendar step having no fixed length in seconds, and whenever the
    ## timetable is irregular.  Assigning it regenerates the row times from
    ## @qcode{StartTime}, as assigning @qcode{TimeStep} does.
    ##
    ## @end deftp
    SampleRate = []

    ## -*- texinfo -*-
    ## @deftp {timetable} {property} TimeStep
    ##
    ## Spacing between row times
    ##
    ## Spacing between consecutive row times, specified as a @code{duration}
    ## or @code{calendarDuration} scalar, or a @qcode{NaN} duration when the
    ## timetable is irregular.  Two rows or more always imply a step of their
    ## own and it is read off them afresh, so a subset with a gap in it steps
    ## by nothing and a reversed one steps backwards.  Fewer than two rows
    ## imply nothing, and there it matters how the step was arrived at: one
    ## given by @qcode{'TimeStep'} or @qcode{'SampleRate'} is remembered,
    ## while one read off the row times is not and becomes @qcode{NaN}, its
    ## class resetting to @code{duration} with it.  A freshly built one-row
    ## timetable has no step either way.  A negative step is as regular as a
    ## positive one.  Assigning it regenerates the row times from
    ## @qcode{StartTime}, even when the timetable was irregular.
    ##
    ## @end deftp
    TimeStep = []

    ## -*- texinfo -*-
    ## @deftp {timetable} {property} Events
    ##
    ## Event table attached to this timetable
    ##
    ## Event table attached to this timetable, specified as an
    ## @code{eventtable}, or empty when no events are attached.  A plain
    ## @code{timetable} may be assigned and is converted, though no variable
    ## of it is guessed to hold the event labels; assigning @code{[]} detaches
    ## whatever was there.  The event table's row times must be of the same
    ## type as this timetable's, so a duration-keyed timetable takes a
    ## duration-keyed event table and a datetime-keyed one takes a
    ## datetime-keyed event table.  Nothing requires the events to lie within
    ## the span of the row times, and events entirely outside it are accepted.
    ##
    ## An operation that preserves the rows carries the event table through
    ## unchanged: it is never subsetted, filtered, re-timed or reordered along
    ## with them.
    ##
    ## An @code{eventtable} inherits this property but cannot read or assign
    ## it, an event table not being something that can itself carry events.
    ##
    ## @end deftp
    Events = []

  endproperties

  properties (Access = protected)

    ## Whether the time step was declared rather than inferred.  It is set
    ## when a step is given, by 'TimeStep' or by 'SampleRate', and cleared
    ## when the row times are given instead and the step read off them.  It
    ## decides one thing only: what becomes of the step when a result is left
    ## with fewer than two rows and there is no spacing left to read.  A
    ## declared step is remembered there, an inferred one is not.
    StepDeclared = false

  endproperties

################################################################################
##                         **    Subclass hooks    **                         ##
################################################################################
##                                                                            ##
## The eleven hooks 'tabular' declares, implemented for a timetable, whose   ##
## rows are labelled by 'RowTimes' and always carry labels.                   ##
##                                                                            ##
################################################################################

  methods (Access = protected)

    ## Always true.  A timetable's row times are not optional the way a
    ## table's row names are: every row has one, even if it is missing.
    function tf = hasRowLabels (this)
      tf = true;
    endfunction

    ## The 'RowTimes' vector exactly as stored, a datetime or duration
    ## column with one element per row.
    function out = getRowLabels (this)
      out = this.RowTimes;
    endfunction

    ## The name of the row dimension, which is what the row times are known
    ## by.  Unlike a table, whose labels answer to the fixed 'RowNames', a
    ## timetable's answer to whatever 'DimensionNames{1}' says, and that is
    ## taken from the name of the variable they were built from.
    function out = rowLabelName (this)
      out = this.DimensionNames{1};
    endfunction

    ## The row times rendered for display, as a column cellstr.  Row times
    ## are not text, so unlike a table this hook has real work to do, and it
    ## renders them in whatever format they carry.
    function out = rowLabelStrings (this)
      if (isempty (this.RowTimes))
        out = {};
      else
        out = cellstr (this.RowTimes);
        out = out(:);
      endif
    endfunction

    ## The row dimension name, which heads the column of row times as a
    ## variable's name heads its own.  Unlike a table, whose row names are
    ## printed bare, a timetable's row times are a named dimension and are
    ## shown as one.
    function out = rowLabelHeader (this)
      out = this.DimensionNames{1};
    endfunction

    ## A timetable orders by its row times, which are named by the row
    ## dimension and by nothing else.
    function out = rowLabelKeyNames (this)
      out = this.DimensionNames(1);
    endfunction

    ## Row times given outright, the step read off them afresh.
    function this = setRowLabels (this, labels)
      this = applyRowTimes (this, labels, true);
    endfunction

    ## The variables alone, as a table: the row times label rows and a table
    ## has no rows to label.
    function out = plainTable (this)
      vals = this.VariableValues;
      if (isempty (vals))
        out = table.empty (height (this), 0);
      else
        out = table (vals{:}, 'VariableNames', this.VariableNames);
        out.Properties.VariableDescriptions = this.VariableDescriptions;
        out.Properties.VariableUnits = this.VariableUnits;
      endif
    endfunction

    ## The row times are an ordinary grouping key, named by the row
    ## dimension.
    function tf = groupsByLabels (this)
      tf = true;
    endfunction

    ## A bare 'sortrows (tt)' orders by the row times.
    function tf = sortsByLabelsByDefault (this)
      tf = true;
    endfunction

    ## Row times are part of what makes a row distinct.
    function tf = uniqueIncludesLabels (this)
      tf = true;
    endfunction

    ## A missing row time disqualifies its row: there is no placing such a
    ## row in time, whatever its variables hold.
    function tf = usableRowLabels (this)
      tf = ! ismissing (this.RowTimes);
      tf = tf(:);
    endfunction

    ## The row times are summarised beside the variables, under the row
    ## dimension's name.  They carry no description, units or continuity, and
    ## report instead where they start, how fast they run and how far apart
    ## they step.
    function [name, entry] = summaryLabelEntry (this)
      name = this.DimensionNames{1};
      rt = this.RowTimes;
      e = struct ();
      e.Size = size (rt);
      e.Type = class (rt);
      if (isdatetime (rt))
        e.TimeZone = rt.TimeZone;
      endif
      e.SampleRate = this.SampleRate;
      e.StartTime = this.StartTime;
      entry = tabular.summaryStats (e, rt);
      entry.TimeStep = this.TimeStep;
    endfunction

    ## A timetable interpolates against its row times, measured in seconds
    ## from the first of them.  A row time that is missing places nothing, so
    ## the whole object is refused rather than filled around the gap.
    function [x, ownPoints, errmsg] = fillSamplePoints (this)
      x = [];
      ownPoints = true;
      errmsg = '';
      rt = this.RowTimes;
      if (any (ismissing (rt)))
        errmsg = "row times must not be missing.";
        return
      endif
      if (isempty (rt))
        x = zeros (0, 1);
      elseif (isdatetime (rt))
        x = seconds (rt - rt(1));
      else
        x = seconds (rt);
      endif
      x = x(:);
    endfunction

    ## The four properties a timetable publishes about its row times, keyed
    ## by the names they are published under.  'RowTimes' is the stored
    ## truth; the other three describe it and are maintained with it.
    function out = rowLabelProperties (this)
      out = struct ();
      out.RowTimes = this.RowTimes;
      out.StartTime = this.StartTime;
      out.SampleRate = this.SampleRate;
      out.TimeStep = this.TimeStep;
      out.Events = eventsOf (this);
    endfunction

    ## The attached event table, read through an accessor rather than off the
    ## property.  An 'eventtable' inherits the property but must never hold
    ## anything in it, so nothing inherited from here names it directly.
    function out = eventsOf (this)
      out = this.Events;
    endfunction

    function this = detachEvents (this)
      this.Events = [];
    endfunction

    ## The attached event table assigned, through the same seam.  VAL is
    ## whatever the user gave and is validated here.
    function this = setEventsOf (this, val)
      this.Events = checkEvents (this, val);
    endfunction

    ## A variable named by one of the three '...Variable' options of
    ## 'extractevents': its name, its values at the extracted rows, and its
    ## index, which is what the second output loses.
    function [name, col, ix] = takenVariable (this, ref, ixRows, opt)
      ix = resolveVarRef (this, ref);
      if (numel (ix) != 1)
        error (strcat ("timetable.extractevents: '%s' must name exactly", ...
                       " one variable; %d were named."), opt, numel (ix));
      endif
      name = this.VariableNames{ix};
      col = getvar (this, ix);
      col = col(ixRows,:);
    endfunction

    ## The event tables of OPS carried onto TBL, which is the result of a
    ## binary operation over them.  One operand carrying events hands them
    ## over unchanged; two or more are merged; none leaves the result with
    ## none.  Returns an errmsg body for the caller to raise under its own
    ## name.
    function [tbl, errmsg] = carryEvents (tbl, ops)
      errmsg = '';
      ev = [];
      for i = 1:numel (ops)
        if (! isa (ops{i}, 'tabular'))
          continue;
        endif
        evi = eventsOf (ops{i});
        ## An attached event table with no events is still attached, so the
        ## test is on the class and not on emptiness.
        if (! isa (evi, 'eventtable'))
          continue;
        endif
        if (! isa (ev, 'eventtable'))
          ev = evi;
        else
          [ev, errmsg] = mergeEventTables (ev, evi);
          if (! isempty (errmsg))
            return;
          endif
        endif
      endfor
      tbl = setEventsOf (tbl, ev);
    endfunction

    ## Two event tables merged, which is an outer join keyed on the row times
    ## together with every variable the two share.  A key found on both sides
    ## yields one row, a key found on one yields a row whose variables from
    ## the other side are missing, and the result is ordered by those same
    ## keys, so operand order does not reach the answer.  Variables the two
    ## do not share are no obstacle; the three event properties are, and must
    ## agree.
    function [ev, errmsg] = mergeEventTables (evA, evB)
      ev = [];
      ## 'Properties' is synthesised by 'subsref' and a method's dot access
      ## does not go through it, so the metadata is read as a struct here.
      PA = getProperties (evA);
      PB = getProperties (evB);
      errmsg = mergeableEvents (PA, PB);
      if (! isempty (errmsg))
        return;
      endif

      namesA = PA.VariableNames;
      namesB = PB.VariableNames;
      common = namesA(ismember (namesA, namesB));

      ## The key columns of each side, the row times leading.
      lCols = {getRowLabels(evA)};
      rCols = {getRowLabels(evB)};
      for k = 1:numel (common)
        lCols{end+1} = getvar (evA, common{k});
        rCols{end+1} = getvar (evB, common{k});
      endfor
      [pL, pR, errmsg] = tabular.joinProxies (lCols, rCols);
      if (! isempty (errmsg))
        return;
      endif

      ## One output row per distinct key, taking the left row where there is
      ## one.  A key repeated within an operand contributes once: an event
      ## table holding a row twice describes one event twice.
      nA = height (evA);
      [~, ~, ic] = unique ([pL; pR], 'rows');
      icL = ic(1:nA);
      icR = ic(nA+1:end);
      ng = max (ic);
      ixA = zeros (ng, 1);
      ixB = zeros (ng, 1);
      for g = 1:ng
        a = find (icL == g, 1);
        b = find (icR == g, 1);
        if (! isempty (a))
          ixA(g) = a;
        endif
        if (! isempty (b))
          ixB(g) = b;
        endif
      endfor

      [ev, errmsg] = joinBuildSide (evA, ixA);
      if (! isempty (errmsg))
        return;
      endif

      ## A row that came from the right alone has no row time and no key
      ## values from the left, and both are known: they are what matched
      ## nothing, so the right side carries them.
      rtA = getRowLabels (evA);
      rtB = getRowLabels (evB);
      rt = rtA(max (ixA, 1));
      fromB = (ixA == 0);
      if (any (fromB))
        rt(fromB) = rtB(ixB(fromB));
        for k = 1:numel (common)
          col = getvar (ev, common{k});
          src = getvar (evB, common{k});
          col(fromB,:) = src(ixB(fromB),:);
          ev = setvar (ev, common{k}, col);
        endfor
      endif
      ev = setRowLabels (ev, rt);

      ## The variables only the right side has, filled where the left had no
      ## row of its own.
      bOnly = namesB(! ismember (namesB, namesA));
      if (! isempty (bOnly))
        ixOnly = resolveVarRef (evB, bOnly);
        [Bout, errmsg] = joinBuildSide (subsetvars (evB, ixOnly), ixB);
        if (! isempty (errmsg))
          return;
        endif
        for k = 1:numel (bOnly)
          ev = setvar (ev, bOnly{k}, getvar (Bout, k));
        endfor
      endif

      ev = sortrows (ev, [{PA.DimensionNames{1}}, common]);
    endfunction

    ## One of those four assigned.  Each of them writes through to the
    ## others, since all four describe the same vector: new row times imply
    ## a new step, and a new step, rate or start regenerates the row times.
    function [this, handled] = setRowLabelProperty (this, name, val, chain_s)
      handled = true;
      switch (name)
        case 'RowTimes'
          val = checkRowTimes (val, height (this));
          this.StepDeclared = false;
          this = applyRowTimes (this, val, true);

        case 'StartTime'
          val = checkStartTime (val);
          this = applyRowTimes (this, reanchored (this, val), false);

        case 'TimeStep'
          val = checkTimeStep (val, this.StartTime);
          rt = steppedTimes (this.StartTime, val, height (this));
          this.StepDeclared = true;
          this = applyRowTimes (this, rt, true, val);

        case 'SampleRate'
          val = seconds (1 / checkSampleRate (val));
          rt = steppedTimes (this.StartTime, val, height (this));
          this.StepDeclared = true;
          this = applyRowTimes (this, rt, true, val);

        case 'Events'
          this = setEventsOf (this, val);

        otherwise
          handled = false;
      endswitch
    endfunction

    ## Keeps the row times picked out by IXROWS, in the order given, and
    ## brings the step back into agreement with them.  A result of two rows
    ## or more implies a step of its own, so it is read off afresh: a
    ## reversed subset of an hourly timetable steps by minus one hour and a
    ## subset with a gap in it steps by nothing.  A shorter result implies
    ## nothing, and there the step is kept only if it was declared: a single
    ## row taken out of a timetable built with 'TimeStep' stays hourly, one
    ## taken out of a timetable built from its row times does not.
    function this = subsetRowLabels (this, ixRows)
      rt = this.RowTimes(ixRows);
      this = applyRowTimes (this, rt, numel (rt) > 1);
    endfunction

    ## Drops the row times, leaving an empty vector of the type they had and
    ## no step.  A timetable cannot really be without them, so this is only
    ## reached where a result carries no rows to label.
    function this = clearRowLabels (this)
      this.RowTimes = this.RowTimes([]);
      this.TimeStep = seconds (NaN);
      this.SampleRate = NaN;
    endfunction

    ## Matches ROWREF against the row times and returns the rows it picks
    ## out.  A reference may be a range of times or a tolerant match, each of
    ## which knows how to select from a vector of times; or a datetime or
    ## duration vector, or text that converts to one, which matches exactly.
    ## Row times need not be unique, so one reference may pick out several
    ## rows, and they come back in reference order.  Raises naming every
    ## reference that matches none.
    function [ixRows, newLabels] = resolveRowRef (this, rowRef)
      newLabels = rowRef([]);
      ## A range whose bounds are event filters reads them against this
      ## timetable, which is what carries the events they name.
      if (isa (rowRef, 'timerange') && hasEventBounds (rowRef))
        rowRef = resolveEventBounds (rowRef, this);
      endif
      if (isa (rowRef, 'timerange') || isa (rowRef, 'withtol'))
        ixRows = rowIndices (rowRef, this.RowTimes);
        return
      endif
      ## A row time is matched against the times there are, not read as a
      ## position, so a time the timetable does not carry simply matches
      ## nothing.  Reading it gives no rows; assigning to it asks for the
      ## row, and the caller takes the second output to add it.  A NaN
      ## marks where an unmatched time stood, so the caller can put the row
      ## it adds in the place the reference named.
      ref = rowRefTimes (rowRef, this.RowTimes);
      ixRows = zeros (0, 1);
      keep = true (numel (ref), 1);
      for i = 1:numel (ref)
        hit = find (this.RowTimes == ref(i));
        if (isempty (hit))
          keep(i) = false;
          ixRows = [ixRows; NaN];
        else
          ixRows = [ixRows; hit(:)];
        endif
      endfor
      if (nargout > 1)
        newLabels = ref(! keep);
      else
        ixRows = ixRows(! isnan (ixRows));
      endif
    endfunction

    ## Row times need not be unique, so a repeated row simply repeats its
    ## time; the step is recomputed from the result, which a repetition
    ## generally makes irregular.
    function this = growRowLabels (this, n)
      rt = this.RowTimes;
      nrow = numel (rt);
      if (n <= nrow)
        return;
      endif
      step = this.TimeStep;
      if (nrow > 0 && this.StepDeclared && ! any (ismissing (step)))
        ## A declared step says what the row after the last one is, so the
        ## grid goes on rather than breaking.  A step only read off the rows
        ## says nothing about a row that was never there.
        add = repmat (rt(nrow), [n - nrow, 1]);
        t = rt(nrow);
        for k = 1:(n - nrow)
          t = t + step;
          add(k) = t;
        endfor
        this = applyRowTimes (this, [rt(:); add(:)], true, step);
      else
        add = missingTimes (rt, n - nrow);
        this = applyRowTimes (this, [rt(:); add(:)], true);
      endif
    endfunction

    function this = repeatRowLabels (this, n, elementwise)
      nrow = numel (this.RowTimes);
      if (elementwise)
        ix = repelem ((1:nrow)', n, 1);
      else
        ix = repmat ((1:nrow)', n, 1);
      endif
      this = applyRowTimes (this, this.RowTimes(ix), true);
    endfunction

    ## A timetable built from an apply method's output.  Each output row takes
    ## the row time of the input row ROWIX names it came from; with no index
    ## to go on the rows take the row times from the top of the input.
    ## ROWLABELS means nothing here, the row times following the index.
    function out = assembleApply (this, vars, names, rowLabels, rowIx, ...
                                  caller)
      if (isempty (vars))
        nrows = 0;
      else
        nrows = size (vars{1}, 1);
      endif
      ## Every row of a timetable is labelled by a row time, and there are
      ## only as many of those as the timetable has rows.  A result longer
      ## than that, or one carrying rows a group had nothing to match, is
      ## refused rather than answered with a time repeated to fill the gap.
      if (nrows > height (this) || any (isnan (rowIx(:))))
        error (strcat ("%s: the result has rows the timetable has no row", ...
                       " time for; ask for it as a table with", ...
                       " 'OutputFormat', 'table'."), caller);
      endif
      if (isempty (rowIx))
        ## With no index to go on the result takes the first row times, one
        ## per row it has: a reduction to a single row takes the first, and a
        ## function returning several takes as many from the top.
        n = min (nrows, height (this));
        rowIx = (1:n)';
        if (n < nrows && n > 0)
          rowIx = [rowIx; repmat(n, nrows - n, 1)];
        endif
      endif
      rt = this.RowTimes(rowIx(:));
      out = timetable (vars{:}, 'RowTimes', rt, 'VariableNames', names);
      if (this.StepDeclared && numel (rt) < 2)
        ## Too few rows to imply a spacing of their own, and the object this
        ## was built from had been told one: it keeps that step, exactly as a
        ## subset too short to imply one does.  With two rows or more the
        ## result's own times say what the step is, so a grouped apply reports
        ## the spacing of the groups rather than the one it started from.
        out.StepDeclared = true;
        out.TimeStep = this.TimeStep;
        out.SampleRate = this.SampleRate;
      endif
    endfunction

    ## Wraps the metadata struct that 'getProperties' assembles in a
    ## 'datatypes.tabular.TimetableProperties', the class that adds the four
    ## row time properties to the shared ones and fixes the order the whole
    ## set displays in.
    function out = makeProperties (this)
      out = datatypes.tabular.TimetableProperties (getProperties (this), ...
                                                   this.CustomPropTypes);
    endfunction

  endmethods

################################################################################
##                       **    The row time engine    **                      ##
################################################################################
##                                                                            ##
## 'RowTimes' is the stored truth and 'StartTime', 'SampleRate' and           ##
## 'TimeStep' describe it.  'applyRowTimes' is the only writer of all four,   ##
## so the four cannot drift apart, and every method that touches a row goes   ##
## through it.                                                                ##
##                                                                            ##
################################################################################

  methods (Access = protected)

    ## The row time state set in one operation: RT becomes the row times and
    ## the other three properties are brought into agreement with it.
    ## INFERSTEP asks for the step to be read off RT; when it is false the
    ## stored step is kept, which is what carries a step through a subset
    ## too short to imply one and through a shift of the start time.
    ## 'StartTime' follows the first row and, when there is no first row,
    ## stays as it was.
    ##
    ## GIVENSTEP is the step the caller generated RT from, when there was
    ## one.  The step is still read off RT, because a calendar step need not
    ## reproduce the times it generated and an unreproducible one leaves the
    ## timetable irregular.  But where RT implies any step at all, the
    ## caller's own object is the one kept: a step given as 'hours (1)' goes
    ## on reading as one hour rather than as the 01:00:00 a difference of
    ## datetimes comes out as, and one given as 'hours (24)' stays a
    ## duration rather than becoming the calendar day it also describes.
    function this = applyRowTimes (this, rt, inferStep, givenStep)
      oldStep = this.TimeStep;
      this.RowTimes = rt(:);
      if (inferStep)
        [this.TimeStep, this.SampleRate] = stepOf (this.RowTimes);
        if (nargin > 3 && (numel (this.RowTimes) < 2
                           || ! any (ismissing (this.TimeStep))))
          this.TimeStep = givenStep;
          this.SampleRate = stepRate (givenStep);
        elseif (this.StepDeclared && ! any (ismissing (this.TimeStep)))
          ## A declared step also names the unit the class goes on reporting
          ## in, so a step read off a subset reads in that unit too: an
          ## hourly timetable subset to every other row reports '2 hr', not
          ## the '02:00:00' a difference of datetimes comes out as.
          this.TimeStep = carryStepFormat (oldStep, this.TimeStep);
        endif
      elseif (numel (this.RowTimes) < 2 && ! this.StepDeclared)
        ## Fewer than two rows imply no spacing of their own, and an object
        ## that was never told one has nothing to keep.  The class resets
        ## with the value, so an inferred calendar step becomes a duration.
        this.TimeStep = seconds (NaN);
        this.SampleRate = NaN;
      endif
      if (! isempty (this.RowTimes))
        this.StartTime = this.RowTimes(1);
      elseif (! this.StepDeclared)
        ## The start was only ever the first row time and there is none
        ## left, so it goes missing rather than empty.
        this.StartTime = missingTimes (this.RowTimes, 1);
      endif
    endfunction

    ## The metadata a stacked operand contributes: whatever the result does
    ## not carry already, the first input to have set a thing keeping it.
    function tbl = adoptMetadata (tbl, in)
      props = getProperties (in);
      fields = {'VariableDescriptions', 'VariableUnits', ...
                'VariableContinuity', 'Description', 'UserData'};
      for i = 1:numel (fields)
        if (isempty (tbl.(fields{i})))
          tbl.(fields{i}) = props.(fields{i});
        endif
      endfor
      if (isempty (tbl.CustomProperties)
          && ! isempty (props.CustomProperties))
        tbl.CustomProperties = props.CustomProperties;
        tbl.CustomPropTypes = customPropTypes (in);
      endif
    endfunction

    ## The row times re-anchored so that the first of them is ST, which is
    ## what assigning 'StartTime' does.  Every row keeps its offset from the
    ## first, so an irregular timetable stays exactly as irregular as it was,
    ## and a calendar-stepped one keeps its calendar offsets: moving a
    ## monthly timetable to the 15th of a month gives the 15th of every
    ## following month, where shifting by a fixed number of days would not.
    ##
    ## ST need not be of the type the row times already have.  Giving a
    ## datetime to a timetable keyed by elapsed time is how the recording is
    ## said to have begun on a date, and giving a duration to a dated one
    ## reduces it back to elapsed time.
    function rt = reanchored (this, st)
      rt = this.RowTimes;
      if (isempty (rt))
        rt = st([]);
      elseif (iscalendarduration (this.TimeStep))
        rt = steppedTimes (st, this.TimeStep, numel (rt));
      else
        rt = st + (rt - rt(1));
      endif
    endfunction


    ## The body behind 'lag'.  N is the shift as the caller gave it, which
    ## may be a count of rows, a duration or a calendarDuration.  Returns an
    ## errmsg body for the caller to raise under its own name.
    function [tt, errmsg] = lagResult (this, n)

      tt = this;
      [k, errmsg] = lagCount (this, n);
      if (! isempty (errmsg))
        return
      endif

      ## Where each row takes its value from, 0 for a row that has nothing
      ## to take.
      nr = height (this);
      si = (1:nr)' - k;
      si(si < 1 | si > nr) = 0;

      ttVals = tt.VariableValues;
      for j = 1:width (this)
        src = this.VariableValues{j};
        if (ischar (src))
          ## A character matrix has no missing value, and MATLAB blanks the
          ## row rather than refusing the variable.
          col = src(max (si, 1), :);
          col(si == 0, :) = " ";
        else
          [B, errmsg] = joinBuildSide (subsetvars (this, j), si);
          if (! isempty (errmsg))
            return
          endif
          col = B.VariableValues{1};
        endif
        ttVals{j} = col;
      endfor
      tt.VariableValues = ttVals;

    endfunction

    ## How many rows a lag moves the data by.  A count says so directly; a
    ## duration says it in time, which the step turns into rows; and a
    ## calendarDuration says it in a calendar unit, which only a timetable
    ## regular in that unit can answer at all.
    function [k, errmsg] = lagCount (this, n)

      k = 0;
      errmsg = '';
      if (isa (n, 'calendarDuration'))
        if (! isscalar (n))
          errmsg = "the lag must be a scalar.";
          return
        endif
        [unit, per, errmsg] = lagCalendarUnit (n);
        if (! isempty (errmsg))
          return
        endif
        if (! isregular (this, unit))
          errmsg = sprintf (strcat ("the timetable must be regular with", ...
                            " respect to %s."), unit);
          return
        endif
        step = calendarStepOf (this.RowTimes);
        [~, sper, errmsg] = lagCalendarUnit (step);
        if (! isempty (errmsg))
          return
        endif
        if (sper == 0 || mod (per, sper) != 0)
          errmsg = strcat ("the lag must be a multiple of the time step", ...
                           " of the timetable.");
          return
        endif
        k = per / sper;
        return
      endif

      if (isduration (n))
        if (! (isscalar (n) && ! ismissing (n)))
          errmsg = "the lag must be a scalar.";
          return
        endif
        if (! isregular (this))
          errmsg = strcat ("the timetable must be regular with respect", ...
                           " to time.");
          return
        endif
        step = this.TimeStep;
        if (iscalendarduration (step))
          ## A calendar step has no fixed length, so a lag given as a
          ## duration can only be counted where the step is a whole number
          ## of days and the lag is too.
          [unit, sper, errmsg] = lagCalendarUnit (step);
          if (! isempty (errmsg))
            return
          endif
          if (! strcmp (unit, 'days'))
            errmsg = strcat ("a lag given as a duration cannot be", ...
                             " counted against a step in months.");
            return
          endif
          r = days (n) / sper;
        else
          r = seconds (n) / seconds (step);
        endif
        if (abs (r - round (r)) > 4 * eps (abs (r) + 1))
          errmsg = strcat ("the lag must be a multiple of the time step", ...
                           " of the timetable.");
          return
        endif
        k = round (r);
        return
      endif

      if (! (isnumeric (n) && isscalar (n) && isreal (n) && isfinite (n)
             && n == fix (n)))
        errmsg = strcat ("the lag must be a whole number of rows, a", ...
                         " duration, or a calendarDuration.");
        return
      endif
      if (! isregular (this))
        ## A row count moves the data by rows whatever the step measures, so
        ## a timetable regular in a calendar unit answers here although it is
        ## not regular with respect to absolute time: a month is a step even
        ## where no two of them are the same length.
        cstep = calendarStepOf (this.RowTimes);
        cunit = '';
        if (! isempty (cstep))
          cunit = lagCalendarUnit (cstep);
        endif
        if (isempty (cunit) || ! isregular (this, cunit))
          errmsg = strcat ("the timetable must be regular with respect to", ...
                           " time.");
          return
        endif
      endif
      k = double (n);
      ## A lag is measured in time and not in row position, so where the row
      ## times descend a step later in time is a row earlier in the table and
      ## the count moves the other way.  A lag given as a duration or a
      ## calendarDuration is already signed, being divided by the step.
      if (lagDescending (this))
        k = -k;
      endif

    endfunction

    ## Whether the row times run backwards, which the step says where it has
    ## a sign to give and the ends say otherwise.
    function tf = lagDescending (this)
      tf = false;
      ts = this.TimeStep;
      if (isduration (ts) && ! any (ismissing (ts)))
        tf = seconds (ts) < 0;
        return
      endif
      rt = this.RowTimes;
      if (numel (rt) > 1)
        tf = rt(end) < rt(1);
      endif
    endfunction

    ## The body behind 'synchronize'.  ARGS is the whole argument list and
    ## NAMES the caller's names for them, which are what a clash between two
    ## variables of the same name is settled by.  Returns an errmsg body and
    ## any warnings for the caller to emit under its own name.
    function [tt, errmsg, warns] = synchronizeResult (this, args, names)

      tt = this;
      errmsg = '';
      warns = {};

      ## The operands are the timetables the call opens with; everything
      ## after the first argument that is not one describes what to do.
      nOp = 0;
      while (nOp < numel (args) && isa (args{nOp+1}, 'timetable'))
        nOp += 1;
      endwhile
      ops = args(1:nOp);
      rest = args(nOp+1:end);
      names = names(1:nOp);

      o = ops{1};
      rt1 = o.RowTimes;
      for k = 2:nOp
        o = ops{k};
        if (isdatetime (o.RowTimes) != isdatetime (rt1))
          errmsg = strcat ("every timetable must have row times of the", ...
                           " same type.");
          return
        endif
      endfor

      ## The time base, the method and the options, in that order and each
      ## of them optional.
      optNames = {'TimeStep', 'SampleRate', 'EndValues', 'IncludedEdge', ...
                  'Constant'};
      spec = 'union';
      if (! isempty (rest))
        first = rest{1};
        if (isa (first, 'string') && isscalar (first))
          first = char (first);
        endif
        if (isdatetime (first) || isduration (first)
            || (ischar (first) && isrow (first)
                && ! any (strcmpi (first, optNames))))
          spec = first;
          rest = rest(2:end);
        endif
      endif
      errmsg = timeBaseError (spec, true);
      if (! isempty (errmsg))
        return
      endif

      method = 'default';
      if (retimeIsMethod (rest))
        method = rest{1};
        if (! is_function_handle (method))
          method = lower (char (method));
        endif
        rest = rest(2:end);
      elseif (isempty (rest) && iscell (spec))
        errmsg = strcat ("the method must be one name or one function", ...
                         " handle for every timetable.");
        return
      endif
      if (! isempty (rest) && iscell (rest{1}))
        errmsg = strcat ("the method must be one name or one function", ...
                         " handle for every timetable.");
        return
      endif

      errmsg = retimeOptions (rest, optNames);
      if (! isempty (errmsg))
        return
      endif
      dfValues = {missing, missing, 'extrap', missing, missing};
      [tstep, srate, endVals, incEdge, konst] = ...
                    parsePairedArguments (optNames, dfValues, rest(:));
      [endVals, incEdge, edgeGiven, errmsg] = retimeCheckOptions (endVals, ...
                                                                 incEdge);
      if (! isempty (errmsg))
        return
      endif
      [errmsg, warns] = retimeOptionUse (method, ...
                          namedOption (rest, 'Constant'), endVals, edgeGiven);
      if (! isempty (errmsg))
        return
      endif

      ## Where the rows of the answer sit.
      [nt, errmsg] = synchronizeBase (ops, spec, tstep, srate, ...
                                      retimeIsAggregation (method), incEdge);
      if (! isempty (errmsg))
        return
      endif

      ## Every operand put on that base, then set side by side.  Two
      ## variables of the same name are told apart by the names the caller
      ## gave the timetables they came from.
      out = {};
      for k = 1:nOp
        [o, errmsg] = retimeOnto (ops{k}, nt, method, endVals, incEdge, ...
                                  konst);
        if (! isempty (errmsg))
          return
        endif
        out{k} = o;
      endfor
      out = synchronizeRename (out, names);
      ## The pieces are combined with 'horzcat', which would merge their
      ## event tables and raise under its own name for a call the user made
      ## to 'synchronize'.  The public method carries the events from the
      ## operands themselves, so the pieces go in carrying none.
      for k = 1:nOp
        out{k} = detachEvents (out{k});
      endfor
      tt = out{1};
      for k = 2:nOp
        tt = horzcat (tt, out{k});
      endfor
      given = retimeGivenStep (tstep, srate);
      if (! isempty (given))
        tt = applyRowTimes (tt, nt, true, given);
      endif

    endfunction

    ## The argument surface of 'retime': the target the caller named, the
    ## method if one was given, and the options.  The method is positional
    ## and optional at once, so a name in its place is read as the method
    ## only when it names one or nothing follows it, as in MATLAB, which is
    ## how a call can leave the method out entirely.
    ## Returns an errmsg body for the caller to raise under its own name.
    function [tt, errmsg, warns] = retimeResult (this, args)

      tt = this;
      errmsg = '';
      warns = {};
      if (isempty (args))
        errmsg = "too few input arguments.";
        return
      endif
      spec = args{1};
      rest = args(2:end);
      errmsg = timeBaseError (spec, false);
      if (! isempty (errmsg))
        return
      endif

      optNames = {'TimeStep', 'SampleRate', 'EndValues', 'IncludedEdge', ...
                  'Constant'};
      method = 'default';
      if (retimeIsMethod (rest))
        method = rest{1};
        if (! is_function_handle (method))
          method = lower (char (method));
        endif
        rest = rest(2:end);
      endif

      errmsg = retimeOptions (rest, optNames);
      if (! isempty (errmsg))
        return
      endif
      dfValues = {missing, missing, 'extrap', missing, missing};
      [tstep, srate, endVals, incEdge, konst] = ...
                    parsePairedArguments (optNames, dfValues, rest(:));

      [endVals, incEdge, edgeGiven, errmsg] = retimeCheckOptions (endVals, ...
                                                                 incEdge);
      if (! isempty (errmsg))
        return
      endif
      [errmsg, warns] = retimeOptionUse (method, ...
                          namedOption (rest, 'Constant'), endVals, edgeGiven);
      if (! isempty (errmsg))
        return
      endif

      [nt, errmsg] = retimeTimes (this.RowTimes, spec, tstep, srate, ...
                                  retimeIsAggregation (method), incEdge);
      if (! isempty (errmsg))
        return
      endif
      [tt, errmsg] = retimeOnto (this, nt, method, endVals, incEdge, konst);
      if (isempty (errmsg))
        ## A step the caller named is the unit the result reports in, so an
        ## hourly grid asked for as 'TimeStep' reads '1 hr' and not
        ## '01:00:00', and a rate of 2 Hz reads '0.5 sec'.
        given = retimeGivenStep (tstep, srate);
        if (! isempty (given))
          tt = applyRowTimes (tt, nt, true, given);
        endif
      endif

    endfunction
    ## The body behind 'retime', and the per-operand half of 'synchronize'.
    ## NT is the target row times already resolved, METHOD a fill or an
    ## interpolation method, and ENDVALS the 'EndValues' option.  Returns an
    ## errmsg body for the caller to raise under its own name.
    ##
    ## Each family of methods reaches its values a different way, which is
    ## why the variables are rebuilt one at a time rather than the whole
    ## object filled at once.  A neighbouring value is found by looking the
    ## target time up among the row times, and needs no missing value on the
    ## way, so it serves a cell or a char variable that has none.
    ## Interpolation goes through the fill engine, which does need one.
    function [tt, errmsg] = retimeOnto (this, nt, method, endVals, ...
                                        incEdge, konst)

      tt = this;
      errmsg = '';
      rt = this.RowTimes;
      nt = nt(:);
      nOld = numel (rt);
      nNew = numel (nt);

      [mv, errmsg] = retimeMethods (this, method);
      if (! isempty (errmsg))
        return
      endif

      interps = {'linear', 'spline', 'pchip', 'makima'};
      neighbours = {'previous', 'next', 'nearest'};
      ## Two of the aggregations name a row by where it comes rather than by
      ## what it holds, so they need the row times ordered as the filling
      ## methods do, although they gather rather than fill.
      ordered = {'firstvalue', 'lastvalue'};
      aggs = timetable.retimeAggregations ();
      nv = width (this);
      isInterp = false (1, nv);
      isAgg = false (1, nv);
      isNeigh = false (1, nv);
      isOrder = false (1, nv);
      isFilled = false (1, nv);
      for j = 1:nv
        if (is_function_handle (mv{j}))
          isAgg(j) = true;
        else
          isInterp(j) = any (strcmp (mv{j}, interps));
          isNeigh(j) = any (strcmp (mv{j}, neighbours));
          isAgg(j) = any (strcmp (mv{j}, aggs));
          isOrder(j) = any (strcmp (mv{j}, ordered));
        endif
        ## A value that was missing before the call is a gap like any other
        ## and is filled with them, so a method that fills goes through the
        ## fill engine, which knows how to skip one.  A type with no missing
        ## value can have no such gap and takes the shorter route, which is
        ## also the only one open to it.
        isFilled(j) = (isInterp(j) || isNeigh(j)) ...
                      && retimeHasMissing (this.VariableValues{j});
      endfor

      ## What the row times must say depends on what is asked of them.
      ## Interpolation reads them as sample points and needs each row placed
      ## once; a neighbouring value needs only an order to look along; and an
      ## aggregation puts rows into bins, which repeats and disorder do not
      ## disturb.
      if (nOld > 1)
        if (any (isInterp) && numel (unique (rt)) != nOld)
          errmsg = sprintf (strcat ("the row times must be unique when", ...
                                    " retiming with '%s'."), ...
                            retimeMethodName (method));
          return
        endif
        if ((any (isInterp) || any (isNeigh) || any (isOrder))
            && ! (issorted (rt) || issorted (flipud (rt))))
          errmsg = sprintf (strcat ("the row times must be sorted when", ...
                                    " retiming with '%s'."), ...
                            retimeMethodName (method));
          return
        endif
      endif

      ## A variable an interpolating method cannot take is refused here
      ## rather than by the fill engine, so that the complaint names the
      ## method the caller asked for and the variable that does not suit it.
      for j = find (isInterp)
        v = this.VariableValues{j};
        if (! (isnumeric (v) || isdatetime (v) || isduration (v)))
          errmsg = sprintf (strcat ("the '%s' method takes numeric,", ...
                            " datetime and duration variables only, and", ...
                            " '%s' is of class '%s'."), mv{j}, ...
                            this.VariableNames{j}, class (v));
          return
        endif
      endfor

      F = [];
      if (any (isFilled) && nOld > 0 && nNew > 0)
        [F, errmsg] = retimeFilled (this, find (isFilled), mv, nt, endVals);
        if (! isempty (errmsg))
          return
        endif
      endif

      ## The result is shaped from a row of the source and then overwritten
      ## variable by variable, no row of it being a row of the source.
      if (nOld == 0)
        tt = subsetrows (this, zeros (0, 1));
      else
        tt = subsetrows (this, ones (nNew, 1));
      endif
      ## Which target bin each row falls into, worked out once for every
      ## aggregating variable since they all share the grid.
      bins = [];
      if (any (isAgg) && nOld > 0 && nNew > 0)
        [bins, errmsg] = retimeBins (rt, nt, incEdge);
        if (! isempty (errmsg))
          return
        endif
      endif

      ivars = find (isFilled);
      ttVals = tt.VariableValues;
      for j = 1:width (this)
        src = this.VariableValues{j};
        if (isFilled(j) && nOld > 0 && nNew > 0)
          ttVals{j} = F.VariableValues{find (ivars == j)};
          continue
        endif
        if (isAgg(j) && nOld > 0 && nNew > 0)
          [col, errmsg] = retimeAggregated (src, bins, nNew, mv{j}, ...
                                            this.VariableNames{j});
          if (! isempty (errmsg))
            return
          endif
          ttVals{j} = col;
          continue
        endif

        ## A row the target keeps takes the value it had; a row the target
        ## adds takes the constant, which needs no missing value of its own
        ## and so serves a variable that has none.
        if (strcmp (mv{j}, 'fillwithconstant') && nOld > 0 && nNew > 0)
          errmsg = retimeConstantFits (konst, src, this.VariableNames{j});
          if (! isempty (errmsg))
            return
          endif
          si = retimeNeighbor (rt, nt, 'exact');
          col = src(max (si, 1), :);
          fill = konst;
          if (isa (konst, 'missing'))
            ## The missing value itself has to be turned into the variable's
            ## own before it can be put in one.
            [fill, errmsg] = retimeMissingRow (src, 1);
            if (! isempty (errmsg))
              return
            endif
          endif
          ## A value that was already missing is a gap like any other and
          ## takes the constant with the rows the target adds.
          gap = si == 0;
          if (retimeHasMissing (src))
            gap = gap | any (__varmissing__ (col), 2);
          endif
          col(gap, :) = fill;
          ttVals{j} = col;
          continue
        endif

        ## Rows taken from the source where there is one and built missing
        ## where there is not, which is the same question an outer join asks
        ## of its unmatched rows and is answered in the same place.
        if (nOld == 0 || nNew == 0
            || any (strcmp (mv{j}, {'fillwithmissing', 'fillwithconstant'})))
          if (nOld > 0 && nNew > 0
              && (islogical (src) || (iscell (src) && ! iscellstr (src))))
            errmsg = sprintf (strcat ("the 'fillwithmissing' method needs", ...
                              " a variable with a missing value, and", ...
                              " '%s' is of class '%s'."), ...
                              this.VariableNames{j}, class (src));
            return
          endif
          si = zeros (nNew, 1);
          if (nOld > 0 && nNew > 0)
            si = retimeNeighbor (rt, nt, 'exact');
          endif
        else
          si = retimeNeighbor (rt, nt, mv{j});
        endif
        [B, errmsg] = joinBuildSide (subsetvars (this, j), si);
        if (! isempty (errmsg))
          return
        endif
        col = B.VariableValues{1};

        ## A constant 'EndValues' answers for every target outside the span
        ## of the row times, whether or not the method found it a value
        ## there; only 'extrap' leaves the method's own answer standing.
        if (nOld > 0 && nNew > 0 && ! (ischar (endVals)
                                       && strcmp (endVals, 'extrap')))
          out = nt < min (rt) | nt > max (rt);
          if (any (out))
            try
              col(out,:) = endVals;
            catch
              errmsg = sprintf (strcat ("the 'EndValues' constant cannot", ...
                                " be assigned to variable '%s' of class", ...
                                " '%s'."), this.VariableNames{j}, ...
                                class (col));
              return
            end_try_catch
          endif
        endif
        ttVals{j} = col;
      endfor
      tt.VariableValues = ttVals;
      tt = applyRowTimes (tt, nt, true);

    endfunction

    ## The variables of THIS that a fill method serves, filled onto the target
    ## times.  The added rows are placed among the existing ones and left
    ## missing, so that a row the target adds and a value that was missing
    ## before the call are the same kind of gap and are filled alike.
    function [F, errmsg] = retimeFilled (this, ivars, mv, nt, endVals)

      F = [];
      errmsg = '';
      rt = this.RowTimes;
      nOld = numel (rt);
      sub = subsetvars (this, ivars);
      [ut, ~, back] = unique ([rt(:); nt(:)]);
      idx = zeros (numel (ut), 1);
      idx(back(1:nOld)) = (1:nOld)';
      [U, errmsg] = joinBuildSide (sub, idx);
      if (! isempty (errmsg))
        return
      endif
      U = applyRowTimes (U, ut, true);

      ## One pass per distinct method, the variables of each named together.
      done = false (1, numel (ivars));
      for k = 1:numel (ivars)
        if (done(k))
          continue
        endif
        m = mv{ivars(k)};
        same = find (strcmp (mv(ivars), m));
        done(same) = true;
        [U, TF, errmsg] = fillmissingResult (U, m, 'DataVariables', same, ...
                                             'EndValues', endVals);
        if (! isempty (errmsg))
          return
        endif
      endfor

      F = subsetrows (U, back(nOld+1:end));

    endfunction

    ## The method each variable takes.  Every method but 'default' applies to
    ## all of them; 'default' reads 'VariableContinuity', where 'continuous'
    ## interpolates, 'step' holds the previous value, and 'unset' and 'event'
    ## are left missing, which is what an unset property leaves every one.
    function [mv, errmsg] = retimeMethods (this, method)

      mv = {};
      errmsg = '';
      if (is_function_handle (method))
        mv = repmat ({method}, 1, width (this));
        return
      endif
      if (any (strcmp (method, retimeKnownMethods ())))
        mv = repmat ({method}, 1, width (this));
        return
      endif
      if (! strcmp (method, 'default'))
        errmsg = sprintf ("unknown method '%s'.", method);
        return
      endif
      mv = repmat ({'fillwithmissing'}, 1, width (this));
      cont = this.VariableContinuity;
      if (isempty (cont))
        return
      endif
      mv(strcmp (cont, 'continuous')) = {'linear'};
      mv(strcmp (cont, 'step')) = {'previous'};

    endfunction

  endmethods

  methods (Static, Access = protected)

    ## The variable names of every operand of a concatenation, and the row
    ## dimension name the result takes.  Also the place both concatenations
    ## refuse an input that is not tabular at all.  A table put before the
    ## timetable needs no check here: concatenation dispatches on the first
    ## operand, so such a call reaches 'table' and is refused there.
    ##
    ## Metadata is read through 'getProperties' rather than from the
    ## properties themselves, because a public property read from outside
    ## its own class goes through 'subsref' and is taken for a variable
    ## name; a concatenation that mixes the two classes reads a table's.
    function [names, dimName] = catOperands (args, caller)
      if (! all (cellfun (@istabular, args)))
        error (strcat ("timetable.%s: all inputs must be tables or", ...
                       " timetables."), caller);
      endif
      names = cell (1, numel (args));
      dimName = 'Time';
      seen = false;
      for i = 1:numel (args)
        props = getProperties (args{i});
        names{i} = props.VariableNames;
        if (! seen && istimetable (args{i})
            && ! strcmp (props.DimensionNames{1}, 'Time'))
          ## An explicit name outranks the default whichever side it is on,
          ## and the first explicit one wins.
          dimName = props.DimensionNames{1};
          seen = true;
        endif
      endfor
    endfunction

  endmethods

################################################################################
##                     **    Create timetable    **                           ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'timetable'                                                                ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tt} =} timetable (@var{rowTimes}, @var{var1}, @dots{}, @var{varN})
    ## @deftypefnx {timetable} {@var{tt} =} timetable (@var{var1}, @dots{}, @var{varN}, @qcode{'RowTimes'}, @var{rowTimes})
    ## @deftypefnx {timetable} {@var{tt} =} timetable (@var{var1}, @dots{}, @var{varN}, @qcode{'TimeStep'}, @var{dt})
    ## @deftypefnx {timetable} {@var{tt} =} timetable (@var{var1}, @dots{}, @var{varN}, @qcode{'SampleRate'}, @var{fs})
    ## @deftypefnx {timetable} {@var{tt} =} timetable (@dots{}, @qcode{'StartTime'}, @var{t0})
    ## @deftypefnx {timetable} {@var{tt} =} timetable (@qcode{'Size'}, @var{sz}, @qcode{'VariableTypes'}, @var{varTypes}, @dots{})
    ## @deftypefnx {timetable} {@var{tt} =} timetable (@dots{}, @qcode{'VariableNames'}, @var{varNames})
    ## @deftypefnx {timetable} {@var{tt} =} timetable (@dots{}, @qcode{'DimensionNames'}, @var{dimNames})
    ##
    ## Create a new timetable.
    ##
    ## @code{@var{tt} = timetable (@var{rowTimes}, @var{var1}, @dots{},
    ## @var{varN})} creates a timetable whose rows are labelled by
    ## @var{rowTimes}, a @code{datetime} or @code{duration} vector with one
    ## element for each row, and whose variables are the remaining input
    ## arguments.  Variable names are taken from the names of the input
    ## variables, and the row dimension is named after @var{rowTimes} itself.
    ##
    ## @code{@var{tt} = timetable (@var{var1}, @dots{}, @var{varN},
    ## @qcode{'RowTimes'}, @var{rowTimes})} does the same with the row times
    ## given as a Name-Value pair, in which case the row dimension is named
    ## @qcode{'Time'}.
    ##
    ## @code{@var{tt} = timetable (@var{var1}, @dots{}, @var{varN},
    ## @qcode{'TimeStep'}, @var{dt})} generates the row times instead of
    ## taking them, starting at @var{t0} and stepping by @var{dt}, a
    ## @code{duration} or @code{calendarDuration} scalar.  A calendar step
    ## requires a @code{datetime} start time.
    ##
    ## @code{@var{tt} = timetable (@var{var1}, @dots{}, @var{varN},
    ## @qcode{'SampleRate'}, @var{fs})} generates them at @var{fs} rows per
    ## second, which is the same as a @qcode{TimeStep} of
    ## @code{seconds (1 / @var{fs})}.
    ##
    ## @code{@var{tt} = timetable (@dots{}, @qcode{'StartTime'}, @var{t0})}
    ## sets the time of the first row for either of the two generating
    ## forms.  It defaults to a zero @code{duration} in the units of the
    ## step, so that a timetable generated without one is keyed by elapsed
    ## time rather than by date.
    ##
    ## @code{@var{tt} = timetable (@qcode{'Size'}, @var{sz},
    ## @qcode{'VariableTypes'}, @var{varTypes}, @dots{})} creates a
    ## preallocated timetable of the given size, filled with the default
    ## value of each type.  @var{sz} must be a two-element numeric array
    ## giving the number of rows and of variables.  The row times must still
    ## be supplied, by any one of @qcode{'RowTimes'}, @qcode{'TimeStep'} or
    ## @qcode{'SampleRate'}.
    ##
    ## @code{@var{tt} = timetable (@dots{}, @qcode{'VariableNames'},
    ## @var{varNames})} specifies the variable names to use, as a cell array
    ## of character vectors or a string array with one nonempty and unique
    ## element per variable.
    ##
    ## @code{@var{tt} = timetable (@dots{}, @qcode{'DimensionNames'},
    ## @var{dimNames})} specifies the two dimension names to use, naming the
    ## rows and the variables.
    ##
    ## @code{@var{tt} = timetable ()} returns an empty timetable with 0 rows
    ## and 0 variables.
    ##
    ## @seealso{table.table2timetable, array2timetable, timetable.isregular}
    ## @end deftypefn
    function this = timetable (varargin)

      ## Return an empty timetable object
      if (nargin == 0)
        this.DimensionNames = {'Time', 'Variables'};
        this.RowTimes = NaT (0, 1);
        this.StartTime = NaT;
        this.TimeStep = seconds (NaN);
        this.SampleRate = NaN;
        return
      endif

      ## Parse optional Name-Value paired arguments
      optNames = {'VariableNames', 'DimensionNames', 'RowTimes', ...
                  'TimeStep', 'SampleRate', 'StartTime'};
      dfValues = {{}, {}, missing, missing, missing, missing};
      [VariableNames, DimensionNames, RowTimes, TimeStep, SampleRate, ...
       StartTime, args] = parsePairedArguments (optNames, dfValues, ...
                                                varargin(:));

      ## The row times are said exactly once, either as the leading
      ## argument or by one of the three Name-Value pairs.
      given = [wasGiven(RowTimes), wasGiven(TimeStep), wasGiven(SampleRate)];
      leading = ! isempty (args) && ...
                (isdatetime (args{1}) || isduration (args{1}));
      if (leading && any (given))
        error (strcat ("timetable: row times were given both as the first", ...
                       " argument and as a Name-Value pair."));
      endif
      if (sum (given) > 1)
        error (strcat ("timetable: only one of 'RowTimes', 'TimeStep' and", ...
                       " 'SampleRate' may be given."));
      endif
      if (! leading && ! any (given))
        error (strcat ("timetable: row times are required; give them as", ...
                       " the first argument or with 'RowTimes',", ...
                       " 'TimeStep' or 'SampleRate'."));
      endif

      ## The row dimension is named after the vector the row times came from,
      ## which only the leading form has a name for; the other forms leave it
      ## at the default.  The name is read before ARGS is shortened.
      rowDimName = 'Time';
      if (leading)
        inName = inputname (1);
        if (! isempty (inName))
          rowDimName = inName;
        endif
        RowTimes = args{1};
        args(1) = [];
      endif

      ## Check optional Name-Value paired arguments
      if (! isempty (VariableNames))
        if (! (iscellstr (VariableNames) || isa (VariableNames, 'string')))
          error (strcat ("timetable: 'VariableNames' must be either a", ...
                         " cell array of character vectors or a string", ...
                         " array."));
        endif
        VariableNames = cellstr (VariableNames);
        if (any (cellfun (@isempty, VariableNames)))
          error ("timetable: 'VariableNames' must contain nonempty names.");
        endif
      endif
      if (isempty (DimensionNames))
        DimensionNames = {rowDimName, 'Variables'};
      endif
      if (! (iscellstr (DimensionNames) || isa (DimensionNames, 'string'))
          || numel (DimensionNames) != 2)
        error (strcat ("timetable: 'DimensionNames' must be either a", ...
                       " two-element cell array of character vectors or", ...
                       " a two-element string array."));
      endif
      this.DimensionNames = cellstr (DimensionNames);
      ## Dimension names cannot match reserved timetable identifiers
      reserved = {'Properties', 'RowTimes', 'VariableNames', ':'};
      idr = ismember (this.DimensionNames, reserved);
      if (any (idr))
        error (strcat ("timetable: 'DimensionNames' cannot include the", ...
                       " reserved name: '%s'"), this.DimensionNames{idr});
      endif
      ## Check for conflict between VariableNames and DimensionNames
      idx = ismember (this.DimensionNames, VariableNames);
      if (any (idx))
        error ("timetable: duplicate dimension and variable name: '%s'", ...
               this.DimensionNames{idx});
      endif

      ## Construct a preallocated timetable with default values
      preallocated = (numel (args) == 4 && strcmpi (args{1}, 'Size') &&
                                           strcmpi (args{3}, 'VariableTypes'));
      if (preallocated)
        ## Validate the size specifier
        if (! isnumeric (args{2}) || numel (args{2}) != 2)
          error ("timetable: 'Size' must be a two-element numeric vector.");
        endif
        ## Get number of rows and variables
        nr = args{2}(1);
        nv = args{2}(2);
        ## Get variable types
        varTypes = args{4};
        if (! iscellstr (varTypes) || numel (varTypes) != nv)
          error (strcat ("timetable: 'VariableTypes' must be a", ...
                         " cellstring array of the same number of", ...
                         " elements as defined in SZ(2)."));
        endif

        ## Check optional arguments
        if (! isempty (VariableNames) && numel (VariableNames) != nv)
          error (strcat ("timetable: inconsistent number of", ...
                         " 'VariableNames' and 'VariableTypes'."));
        elseif (isempty (VariableNames))
          VariableNames = cell (1, nv);
          for i = 1:nv
            VariableNames{i} = sprintf ("Var%d", i);
          endfor
        endif

        ## Populate variables with defaults
        VariableValues = cell (1, nv);
        for i = 1:nv
          VariableValues{i} = defaultColumn (varTypes{i}, nr);
        endfor
        nrows = nr;

      ## Construct a timetable with data from input arguments
      else
        ## Get variable names from input arguments
        if (isempty (VariableNames))
          VariableNames = cell (size (args));
          for i = 1:numel (args)
            VariableNames{i} = inputname (i + leading);
            if (isempty (VariableNames{i}))
              VariableNames{i} = sprintf ("Var%d", i);
            endif
          endfor
        endif
        ## Check for unique names in input arguments
        [uqNames, ix] = __unique__ (VariableNames);
        if (numel (uqNames) < numel (VariableNames))
          ixBad = 1:numel (VariableNames);
          ixBad(ix) = [];
          error ("timetable: duplicate variable names: %s", ...
                 strjoin (VariableNames(ixBad), ", "));
        endif
        ## Check number of variable names and input arguments
        if (numel (VariableNames) != numel (args))
          error (strcat ("timetable: inconsistent number of variable", ...
                         " names (%d) and variable values (%d)."), ...
                 numel (VariableNames), numel (args));
        endif
        ## Only a cell variable can hold a function handle, a dictionary or
        ## a time series
        for i = 1:numel (args)
          errmsg = variableRefusal (this, args{i});
          if (! isempty (errmsg))
            error ("timetable: %s", errmsg);
          endif
        endfor
        ## Check size of input variables
        nrows = [];
        if (! isempty (args))
          nrows = size (args{1}, 1);
          if (ndims (args{1}) > 2)
            error (strcat ("timetable: variable values must not have more", ...
                           " than 2 dimensions: input 1 '%s' has %d."), ...
                   VariableNames{1}, ndims (args{1}));
          endif
          for i = 2:numel (args)
            if (ndims (args{i}) > 2)
              error (strcat ("timetable: variable values must not have", ...
                             " more than 2 dimensions: input %d '%s'", ...
                             " has %d."), ...
                     i, VariableNames{i}, ndims (args{i}));
            endif
            nrows2 = size (args{i}, 1);
            if (nrows != nrows2)
              error (strcat ("timetable: inconsistent sizes between", ...
                             " variables: var '%s' has %d rows; var '%s'", ...
                             " has %d rows."), ...
                     VariableNames{1}, nrows, VariableNames{i}, nrows2);
            endif
          endfor
        endif
        VariableValues = args(:)';
      endif

      ## Resolve the row times, which either were given or are generated from
      ## a step.  A generated vector needs a row count, and with no variables
      ## to count there is none, so it comes out empty.
      if (leading || given(1))
        RowTimes = checkRowTimes (RowTimes, nrows);
        StartTime = startOf (RowTimes);
      else
        if (given(3))
          TimeStep = seconds (1 / checkSampleRate (SampleRate));
        endif
        if (! wasGiven (StartTime))
          StartTime = defaultStart (TimeStep);
        else
          StartTime = checkStartTime (StartTime);
        endif
        TimeStep = checkTimeStep (TimeStep, StartTime);
        if (isempty (nrows))
          nrows = 0;
        endif
        RowTimes = steppedTimes (StartTime, TimeStep, nrows);
      endif

      ## Construction
      ## Descriptions and units stay unset until they are given: an empty
      ## property says 'none', which is not the same as one blank per
      ## variable and is what an empty assignment returns them to.
      this.VariableDescriptions = {};
      this.VariableUnits = {};
      this.VariableNames = VariableNames(:)';
      this.VariableValues = VariableValues;
      this.VariableTypes = cellfun ('class', VariableValues, ...
                                    'UniformOutput', false);
      this.StartTime = StartTime;
      this.StepDeclared = ! (leading || given(1));
      if (leading || given(1))
        this = applyRowTimes (this, RowTimes, true);
      else
        this = applyRowTimes (this, RowTimes, true, TimeStep);
      endif
    endfunction

  endmethods

################################################################################
##                    **    Concatenation Operations    **                    ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'vertcat'          'horzcat'          'cat'                                ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{tt} =} vertcat (@var{tt1}, @var{tt2}, @dots{})
    ##
    ## Concatenate timetables vertically.
    ##
    ## @code{@var{tt} = vertcat (@var{tt1}, @var{tt2}, @dots{})} stacks the
    ## rows of its inputs, which must all have the same variable names.  It
    ## is the operation @code{[@var{tt1}; @var{tt2}]} performs.
    ##
    ## The row times are stacked in the order the inputs are given and are
    ## never sorted, so a later block that starts before an earlier one ends
    ## simply makes the result irregular, as duplicate times do.  The time
    ## step is read afresh from the stacked times, so two blocks that meet
    ## exactly keep the step they share and any other pair loses it.
    ##
    ## A @code{table} may be stacked onto a timetable, but only after it:
    ## its rows carry no times and are labelled with missing ones.  The row
    ## dimension is named after the first input that does not use the
    ## default name.
    ##
    ## Where an operand is an @code{eventtable}, or carries one on its
    ## @qcode{Events} property, the result is an event table too and the
    ## operands' event tables are merged: an outer join keyed on the event
    ## times and every variable the two share, ordered by those keys.  The
    ## three properties saying which variables describe the events must
    ## agree, and the operation is refused where they do not.
    ##
    ## @seealso{horzcat, cat}
    ## @end deftypefn
    function tbl = vertcat (varargin)
      varargin = tabular.drop_null_operands (varargin);
      if (isempty (varargin))
        tbl = timetable ();
        return;
      elseif (numel (varargin) == 1 && istimetable (varargin{1}))
        tbl = varargin{1};
        return;
      endif
      [names, dimName] = timetable.catOperands (varargin, 'vertcat');

      ## Every input names the same variables, in whatever order.
      sorted = cellfun (@sort, names, 'UniformOutput', false);
      if (numel (sorted) > 1 && ! isequal (sorted{:}))
        error (strcat ("timetable.vertcat: all inputs must have identical", ...
                       " variable names."));
      endif
      numCols = numel (names{1});

      tbl = varargin{1};
      tbl.DimensionNames{1} = dimName;
      rt = tbl.RowTimes;
      for i = 2:numel (varargin)
        in = varargin{i};
        ixVars = cellfun (@(x) find (ismember (names{1}, x)), names{i});
        in = subsetvars (in, ixVars);
        inVals = varValues (in);
        vals = tbl.VariableValues;
        for v = 1:numCols
          vals{v} = [vals{v}; inVals{v}];
        endfor
        tbl.VariableValues = vals;
        ## A table brings rows but no times, and they are labelled missing.
        if (istimetable (in))
          rt = [rt; getRowLabels(in)];
        else
          rt = [rt; missingTimes(rt, height (in))];
        endif
        tbl = adoptMetadata (tbl, in);
      endfor
      tbl.VariableTypes = cellfun ('class', tbl.VariableValues, ...
                                   'UniformOutput', false);
      ## Concatenation reads its step off the times it ends up with.
      tbl.StepDeclared = false;
      tbl = applyRowTimes (tbl, rt, true);
      for i = 1:numel (varargin)
        if (isa (varargin{i}, 'tabular'))
          tbl = promoteResult (varargin{i}, tbl);
        endif
      endfor
      [tbl, errmsg] = carryEvents (tbl, varargin);
      if (! isempty (errmsg))
        error ("timetable.vertcat: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{tt} =} horzcat (@var{tt1}, @var{tt2}, @dots{})
    ##
    ## Concatenate timetables horizontally.
    ##
    ## @code{@var{tt} = horzcat (@var{tt1}, @var{tt2}, @dots{})} appends the
    ## variables of its inputs, which must all have distinct variable names
    ## and, where they are timetables, identical row times.  It is the
    ## operation @code{[@var{tt1}, @var{tt2}]} performs.
    ##
    ## A @code{table} may be appended to a timetable, but only after it, and
    ## it must have as many rows as the timetable has.  The row times and the
    ## time step are those of the timetable, and the row dimension is named
    ## after the first input that does not use the default name.
    ##
    ## Where an operand is an @code{eventtable}, or carries one on its
    ## @qcode{Events} property, the result is an event table too and the
    ## operands' event tables are merged: an outer join keyed on the event
    ## times and every variable the two share, ordered by those keys.  The
    ## three properties saying which variables describe the events must
    ## agree, and the operation is refused where they do not.
    ##
    ## @seealso{vertcat, cat}
    ## @end deftypefn
    function tbl = horzcat (varargin)
      varargin = tabular.drop_null_operands (varargin);
      if (isempty (varargin))
        tbl = timetable ();
        return;
      elseif (numel (varargin) == 1 && istimetable (varargin{1}))
        tbl = varargin{1};
        return;
      endif
      [names, dimName] = timetable.catOperands (varargin, 'horzcat');

      ## Variable names are distinct across the whole result.  This is
      ## checked before the row times, as in MATLAB, so two blocks that
      ## share a name are refused for the name whatever their times.
      allNames = [names{:}];
      if (numel (allNames) != numel (__unique__ (allNames)))
        error (strcat ("timetable.horzcat: all inputs must have unique", ...
                       " variable names."));
      endif
      if (numel (__unique__ (cellfun (@height, varargin))) != 1)
        error (strcat ("timetable.horzcat: all inputs must have the same", ...
                       " number of rows."));
      endif
      for i = 2:numel (varargin)
        if (istimetable (varargin{i})
            && ! isequal (getRowLabels (varargin{i}),
                          getRowLabels (varargin{1})))
          error (strcat ("timetable.horzcat: all timetables being", ...
                         " concatenated must have the same row times."));
        endif
      endfor

      tbl = varargin{1};
      tbl.DimensionNames{1} = dimName;
      tbl.VariableNames = allNames;
      for i = 2:numel (varargin)
        in = varargin{i};
        props = getProperties (in);
        inVals = varValues (in);
        nA = numel (tbl.VariableValues);
        nB = numel (inVals);
        tbl.VariableContinuity = tabular.merge_continuity ( ...
                     tbl.VariableContinuity, nA, ...
                     props.VariableContinuity, nB);
        tbl.VariableDescriptions = tabular.merge_meta ( ...
                     tbl.VariableDescriptions, nA, ...
                     props.VariableDescriptions, nB);
        tbl.VariableUnits = tabular.merge_meta (tbl.VariableUnits, nA, ...
                                                props.VariableUnits, nB);
        tbl.VariableValues = [tbl.VariableValues, inVals];
        if (isempty (tbl.Description))
          tbl.Description = props.Description;
        endif
        if (isempty (tbl.UserData))
          tbl.UserData = props.UserData;
        endif
      endfor
      tbl.VariableTypes = cellfun ('class', tbl.VariableValues, ...
                                   'UniformOutput', false);
      [cp, cpTypes] = merge_hcat_props (tbl, varargin);
      tbl.CustomProperties = cp;
      tbl.CustomPropTypes = cpTypes;
      for i = 1:numel (varargin)
        if (isa (varargin{i}, 'tabular'))
          tbl = promoteResult (varargin{i}, tbl);
        endif
      endfor
      [tbl, errmsg] = carryEvents (tbl, varargin);
      if (! isempty (errmsg))
        error ("timetable.horzcat: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{tt} =} cat (@var{dim}, @var{tt1}, @var{tt2}, @dots{})
    ##
    ## Concatenate timetables along a dimension.
    ##
    ## @code{@var{tt} = cat (@var{dim}, @var{tt1}, @var{tt2}, @dots{})}
    ## concatenates along @var{dim}, which must be 1 or 2: a timetable has
    ## two dimensions and there is nothing to stack along a third.
    ## @code{cat (1, @dots{})} is @code{vertcat} and @code{cat (2, @dots{})}
    ## is @code{horzcat}.
    ##
    ## @seealso{vertcat, horzcat}
    ## @end deftypefn
    function tbl = cat (dim, varargin)
      if (nargin < 1)
        error ("timetable.cat: too few input arguments.");
      endif
      if (! (isnumeric (dim) && isscalar (dim) && any (dim == [1, 2])))
        error ("timetable.cat: DIM must be 1 or 2 for a 2-D timetable.");
      endif
      if (dim == 1)
        tbl = vertcat (varargin{:});
      else
        tbl = horzcat (varargin{:});
      endif
    endfunction

  endmethods

################################################################################
##                    **    Size and Shape Operations    **                   ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'height'           'width'            'size'             'numel'           ##
## 'ndims'            'isempty'          'repelem'          'repmat'          ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{H} =} height (@var{tt})
    ##
    ## Number of rows in timetable.
    ##
    ## @code{@var{H} = height (@var{tt})} returns the number of rows in the
    ## timetable @var{tt} as a scalar.  It is the equivalent of
    ## @qcode{size (@var{tt}, 1)}.
    ##
    ## The count comes from the row times rather than from the variables, so
    ## a timetable whose variables have all been removed still reports the
    ## rows it labels.
    ##
    ## @seealso{width, size}
    ## @end deftypefn
    function out = height (this)
      out = numel (this.RowTimes);
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{W} =} width (@var{tt})
    ##
    ## Number of variables in timetable.
    ##
    ## @code{@var{W} = width (@var{tt})} returns the number of variables in
    ## the timetable @var{tt} as a scalar.  It is the equivalent of
    ## @qcode{size (@var{tt}, 2)}.  The row times are not a variable and are
    ## not counted.
    ##
    ## @seealso{height, size}
    ## @end deftypefn
    function out = width (this)
      out = numel (this.VariableNames);
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{sz} =} size (@var{tt})
    ## @deftypefnx {timetable} {@var{dim_sz} =} size (@var{tt}, @var{dim})
    ## @deftypefnx {timetable} {[@var{rows}, @var{columns}] =} size (@var{tt})
    ##
    ## Size of a timetable.
    ##
    ## @code{@var{sz} = size (@var{tt})} returns a two-element row vector
    ## with the number of rows and the number of variables in @var{tt}.
    ##
    ## @code{@var{dim_sz} = size (@var{tt}, @var{dim})} returns the size
    ## along the dimension @var{dim}.  A timetable has two dimensions, so any
    ## dimension above the second has size 1.
    ##
    ## @seealso{height, width, ndims, numel}
    ## @end deftypefn
    function varargout = size (this, dim)
      sz = [height(this), width(this)];
      if (nargin == 2)
        ## Sizes along the requested dimension(s); dimensions above 2 are 1.
        dim_sz = ones (1, numel (dim));
        valid = dim <= 2;
        dim_sz(valid) = sz(dim(valid));
        if (nargout > 1)
          varargout = num2cell (dim_sz);
        else
          varargout{1} = dim_sz;
        endif
      elseif (nargout <= 1)
        varargout{1} = sz;
      else
        varargout{1} = sz(1);
        varargout{2} = sz(2);
        [varargout{3:nargout}] = deal (1);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{N} =} numel (@var{tt})
    ##
    ## Number of elements in timetable.
    ##
    ## @code{@var{N} = numel (@var{tt})} returns the number of rows times the
    ## number of variables in @var{tt}.
    ##
    ## @seealso{size, height, width}
    ## @end deftypefn
    function out = numel (this, varargin)
      if (nargin < 2)
        out = prod (size (this));
      else
        ## Given subscripts, report how many elements a reference with them
        ## would produce, which is what the classdef machinery asks in order
        ## to size a chained reference.  A '()' reference into a timetable
        ## yields one timetable whatever the subscripts select, an empty one
        ## included, so the answer is always one.
        out = 1;
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{N} =} ndims (@var{tt})
    ##
    ## Number of dimensions in timetable.
    ##
    ## @code{@var{N} = ndims (@var{tt})} always returns 2.  A timetable is
    ## always a two-dimensional container of rows and variables, whatever the
    ## shape of the values held in those variables.
    ##
    ## @seealso{size}
    ## @end deftypefn
    function out = ndims (this)
      out = 2;
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{TF} =} isempty (@var{tt})
    ##
    ## True for an empty timetable.
    ##
    ## @code{@var{TF} = isempty (@var{tt})} returns true when @var{tt} has no
    ## rows or no variables, and false otherwise.
    ##
    ## @seealso{size, height, width}
    ## @end deftypefn
    function TF = isempty (this)
      TF = prod (size (this)) == 0;
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{tt2} =} repelem (@var{tt}, @var{rows}, @var{cols})
    ##
    ## Repeat each row and variable of a timetable in place.
    ##
    ## @code{@var{tt2} = repelem (@var{tt}, @var{rows}, @var{cols})} repeats
    ## each row of @var{tt} @var{rows} times and each variable @var{cols}
    ## times, keeping the repeats of a row together.  Either count may be a
    ## vector with one count per row, or per variable, and a count of zero
    ## drops that row or variable.  Both counts must be given, a timetable
    ## having exactly two dimensions.  Each repeated row
    ## carries the row time of the row it came from, so the result has
    ## repeated row times and is generally irregular; each repeated variable
    ## takes a numbered name, @qcode{A} becoming @qcode{A}, @qcode{A_1}.
    ##
    ## @seealso{repmat, timetable}
    ## @end deftypefn
    function tt2 = repelem (this, varargin)
      [tt2, errmsg] = repeatResult (this, varargin, true);
      if (! isempty (errmsg))
        error ("timetable.repelem: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tt2} =} repmat (@var{tt}, @var{sz})
    ## @deftypefnx {timetable} {@var{tt2} =} repmat (@var{tt}, @var{rows}, @var{cols})
    ##
    ## Repeat a timetable as a block.
    ##
    ## @code{@var{tt2} = repmat (@var{tt}, @var{rows}, @var{cols})} repeats
    ## the whole timetable @var{rows} times downwards and @var{cols} times
    ## across.  Given a single argument both counts take it.  Each copy carries
    ## the row times it came from, so the result has repeated row times and is
    ## generally irregular; each repeated variable takes a numbered name,
    ## @qcode{A} becoming @qcode{A}, @qcode{A_1}.
    ##
    ## @seealso{repelem, timetable}
    ## @end deftypefn
    function tt2 = repmat (this, varargin)
      [tt2, errmsg] = repeatResult (this, varargin, false);
      if (! isempty (errmsg))
        error ("timetable.repmat: %s", errmsg);
      endif
    endfunction

  endmethods

################################################################################
##                       **    Regularity and Type    **                      ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'isregular'        'istimetable'                                          ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{TF} =} isregular (@var{tt})
    ## @deftypefnx {timetable} {@var{TF} =} isregular (@var{tt}, @var{unit})
    ##
    ## True when the row times of a timetable are evenly spaced.
    ##
    ## @code{@var{TF} = isregular (@var{tt})} returns true when @var{tt} is
    ## regular with respect to absolute time, that is when consecutive row
    ## times are separated by the same fixed length of time.  A calendar
    ## month has no fixed length, so a monthly timetable answers false here
    ## and true for @qcode{'months'} below.
    ##
    ## @code{@var{TF} = isregular (@var{tt}, @var{unit})} returns true when
    ## the row times are evenly spaced by a whole number of @var{unit}, one
    ## of @qcode{'time'}, @qcode{'days'}, @qcode{'weeks'},
    ## @qcode{'months'}, @qcode{'quarters'} or @qcode{'years'}.
    ## @qcode{'time'} means absolute time and is what the one-argument form
    ## asks.  There is no unit smaller than a day: an hourly timetable is
    ## regular in time and in nothing else.
    ##
    ## The calendar units are measured on the calendar rather than in
    ## elapsed time, which is what separates them.  Across a daylight saving
    ## change a run of calendar days is regular in @qcode{'days'} and regular
    ## in nothing else, one of those days being an hour shorter than the
    ## rest, and such a timetable reports no time step at all while still
    ## answering true here.
    ##
    ## A timetable with fewer than two rows has no spacing to measure and
    ## answers from the time step it remembers, so a single row taken out of
    ## a timetable told it was hourly is still regular in time, while one
    ## taken out of a timetable that read its step off its row times is
    ## not.
    ##
    ## @strong{The answer is always computed from the row times and
    ## @var{unit} is always checked}, which MATLAB does neither of when the
    ## step was declared with @qcode{'TimeStep'} or @qcode{'SampleRate'} and
    ## is a @code{duration}: there it answers from the stored step alone.  Two
    ## consequences follow there and not here.  A misspelt unit, and the
    ## non-units @qcode{'seconds'}, @qcode{'minutes'} and @qcode{'hours'},
    ## come back @code{false} rather than raising.  And two timetables with
    ## @strong{identical row times} disagree: times built as
    ## @code{d0 + hours (0:24:96)} answer true for @qcode{'days'} while the
    ## same times declared as @qcode{'TimeStep'}, @code{hours (24)} answer
    ## false.  Both answer true here.
    ##
    ## @seealso{timetable}
    ## @end deftypefn
    function TF = isregular (this, unit)
      if (nargin < 2)
        unit = 'time';
      endif
      if (isstring (unit) && isscalar (unit))
        unit = char (unit);
      endif
      units = {'time', 'days', 'weeks', 'months', 'quarters', 'years'};
      if (! (ischar (unit) && isrow (unit)) || ! any (strcmp (unit, units)))
        error (strcat ("timetable.isregular: UNIT must be one of 'time',", ...
                       " 'days', 'weeks', 'months', 'quarters' or", ...
                       " 'years'."));
      endif
      rt = this.RowTimes;
      if (strcmp (unit, 'time'))
        if (numel (rt) > 1)
          ds = seconds (diff (rt));
          TF = ! any (ismissing (rt)) && ds(1) != 0 && all (ds == ds(1));
        else
          TF = isduration (this.TimeStep) && ! any (ismissing (this.TimeStep));
        endif
        return
      endif
      ## Every other unit is measured on the row times rather than on the
      ## stored step, so that a run of calendar days survives a daylight
      ## saving change even though its step does not.
      if (numel (rt) > 1)
        cd = calendarStepOf (rt);
      elseif (iscalendarduration (this.TimeStep))
        cd = this.TimeStep;
      else
        cd = [];
      endif
      TF = unitDivides (unit, cd);
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{TF} =} istimetable (@var{tt})
    ##
    ## True if input is a @code{timetable}, false otherwise.
    ##
    ## @code{@var{TF} = istimetable (@var{tt})} always returns true for a
    ## timetable, irrespective of its size.
    ##
    ## @seealso{istable, istabular}
    ## @end deftypefn
    function TF = istimetable (this)
      TF = true;
    endfunction

  endmethods

################################################################################
##                          **    Comparison    **                            ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'isequal'          'isequaln'                                              ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{TF} =} isequal (@var{A}, @var{B})
    ## @deftypefnx {timetable} {@var{TF} =} isequal (@var{A}, @var{B}, @dots{})
    ##
    ## Test timetables for equality.
    ##
    ## @code{@var{TF} = isequal (@var{A}, @var{B})} returns a logical scalar
    ## @var{TF}, which is @qcode{true} when the timetables @var{A} and @var{B}
    ## are the same size, carry the same row times, variable names and
    ## metadata, and each pair of corresponding variables holds equal values,
    ## and @qcode{false} otherwise.
    ##
    ## The row times take part in the comparison and the properties that
    ## merely describe them do not, so @qcode{TimeStep}, @qcode{SampleRate}
    ## and @qcode{StartTime} are excluded.  A timetable told its time step at
    ## construction therefore equals one that read the same step off the row
    ## times it was given, although the two report a different
    ## @qcode{TimeStep} once subset to a single row.
    ##
    ## Variables are compared by value and not by class, exactly as
    ## @code{isequal} compares arrays elsewhere, so a timetable holding
    ## @code{int8 ([1; 2])} equals one holding @code{[1; 2]}.  The
    ## @qcode{VariableTypes} property, which only restates those classes,
    ## takes no part in the comparison.  Every other property does: two
    ## timetables differing only in @qcode{Description}, @qcode{UserData},
    ## @qcode{VariableUnits}, @qcode{VariableDescriptions},
    ## @qcode{VariableContinuity} or a custom property are not equal.
    ##
    ## As with @qcode{NaN}, missing values are never equal, so a missing row
    ## time or element anywhere in either timetable makes the result
    ## @qcode{false}; use @code{isequaln} to treat missing values as equal.
    ##
    ## Further timetables may be supplied, as in @code{isequal (@var{A},
    ## @var{B}, @var{C}, @dots{})}, in which case @var{TF} is @qcode{true}
    ## only when all of them are equal to one another.  Any argument that is
    ## not a timetable, a table included, makes the result @qcode{false}
    ## rather than raising an error.
    ##
    ## @end deftypefn
    function TF = isequal (varargin)
      if (nargin < 2)
        error ("timetable.isequal: too few input arguments.");
      endif
      TF = false;
      if (all (cellfun (@(x) isa (x, 'timetable'), varargin)))
        TF = isequalResult (varargin{1}, varargin(2:end), false);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{TF} =} isequaln (@var{A}, @var{B})
    ## @deftypefnx {timetable} {@var{TF} =} isequaln (@var{A}, @var{B}, @dots{})
    ##
    ## Test timetables for equality, treating missing values as equal.
    ##
    ## @code{@var{TF} = isequaln (@var{A}, @var{B})} is identical to
    ## @code{isequal (@var{A}, @var{B})} except that missing values are
    ## treated as equal to one another, in the same way that @code{isequaln}
    ## treats @qcode{NaN}.  Two timetables whose row times are @qcode{NaT} in
    ## the same places are therefore equal, where @code{isequal} calls them
    ## unequal.
    ##
    ## Further timetables may be supplied, as in @code{isequaln (@var{A},
    ## @var{B}, @var{C}, @dots{})}, in which case @var{TF} is @qcode{true}
    ## only when all of them are equal to one another.  Any argument that is
    ## not a timetable, a table included, makes the result @qcode{false}
    ## rather than raising an error.
    ##
    ## @end deftypefn
    function TF = isequaln (varargin)
      if (nargin < 2)
        error ("timetable.isequaln: too few input arguments.");
      endif
      TF = false;
      if (all (cellfun (@(x) isa (x, 'timetable'), varargin)))
        TF = isequalResult (varargin{1}, varargin(2:end), true);
      endif
    endfunction

  endmethods

################################################################################
##                        **    Missing Data    **                            ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'ismissing'        'anymissing'       'rmmissing'                          ##
## 'standardizeMissing'                                                       ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{TF} =} ismissing (@var{tt})
    ## @deftypefnx {timetable} {@var{TF} =} ismissing (@var{tt}, @var{indicator})
    ##
    ## Find missing values in the variables of a timetable.
    ##
    ## @code{@var{TF} = ismissing (@var{tt})} returns a logical array with one
    ## row per row of @var{tt} and one column per variable, true where the
    ## variable is missing there.  What counts as missing depends on the type:
    ## @qcode{NaN} for numeric data, @qcode{NaT} for @code{datetime},
    ## @qcode{<undefined>} for @code{categorical}, and an empty character
    ## vector or string.
    ##
    ## The row times are not read.  They label the rows rather than being one
    ## of them, so a missing row time is not reported here and does not make
    ## @code{anymissing} true.  @code{rmmissing} does drop such a row, being
    ## about what can be kept rather than about what is missing.
    ##
    ## @code{@var{TF} = ismissing (@var{tt}, @var{indicator})} treats the
    ## values in @var{indicator} as missing instead.  When specifying an
    ## @var{indicator}, all default missing values are ignored.  If you want to
    ## keep them, you need to define them in @var{indicator}, which
    ## @code{missing} does for every variable.  @var{indicator} follows the
    ## rules of @code{table.ismissing}.
    ##
    ## @seealso{timetable.anymissing, timetable.rmmissing,
    ## timetable.standardizeMissing, timetable}
    ## @end deftypefn
    function TF = ismissing (this, varargin)
      [TF, errmsg] = ismissingResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.ismissing: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{TF} =} anymissing (@var{tt})
    ##
    ## True when any variable of a timetable has a missing value.
    ##
    ## @code{@var{TF} = anymissing (@var{tt})} is @code{any (ismissing
    ## (@var{tt})(:))} and reads the same thing: the variables, and not the
    ## row times.  A timetable whose only missing value is a row time
    ## answers false here and still loses that row to @code{rmmissing}.
    ##
    ## @seealso{timetable.ismissing, timetable.rmmissing, timetable}
    ## @end deftypefn
    function TF = anymissing (this)
      TF = any (any (ismissing (this)));
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} rmmissing (@var{ttA})
    ## @deftypefnx {timetable} {@var{ttB} =} rmmissing (@var{ttA}, @var{dim})
    ## @deftypefnx {timetable} {@var{ttB} =} rmmissing (@dots{}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{ttB}, @var{TF}] =} rmmissing (@dots{})
    ##
    ## Remove the incomplete rows or variables of a timetable.
    ##
    ## @code{@var{ttB} = rmmissing (@var{ttA})} removes every row holding a
    ## missing value.  @code{rmmissing (@var{ttA}, 2)} removes every variable
    ## holding one instead, and keeps every row and its row time.
    ##
    ## @strong{A row whose row time is missing is removed whatever its
    ## variables hold}, and whatever @qcode{'DataVariables'} or
    ## @qcode{'MinNumMissing'} say: a row that cannot be placed in time is
    ## not a row a timetable can keep.  That is a precondition rather than a
    ## report of missingness, which is why @code{ismissing} does not mark
    ## such a row and @code{anymissing} does not count it.
    ##
    ## @qcode{'DataVariables'} names the variables to judge a row by, and
    ## @qcode{'MinNumMissing'} how many missing values a row must hold before
    ## it goes, or with @var{dim} equal to 2 how many a variable must.
    ## @qcode{'MissingLocations'} marks the missing values in place of
    ## @code{ismissing}, as a logical matrix or a table, exactly as for
    ## @code{table.rmmissing}.  None of them reaches the row times.
    ##
    ## @code{[@var{ttB}, @var{TF}] = rmmissing (@dots{})} also returns a
    ## logical column marking the rows that were removed, the ones dropped
    ## for their row times included, or with @var{dim} equal to 2 a logical
    ## row marking the removed variables.
    ##
    ## The time step is read afresh from the rows that survive.
    ##
    ## @seealso{timetable.ismissing, timetable.standardizeMissing, timetable}
    ## @end deftypefn
    function [tbl, TF] = rmmissing (this, varargin)
      [tbl, TF, errmsg] = rmmissingResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.rmmissing: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} standardizeMissing (@var{ttA}, @var{indicator})
    ## @deftypefnx {timetable} {@var{ttB} =} standardizeMissing (@dots{}, @qcode{'DataVariables'}, @var{vars})
    ##
    ## Make given values missing in a timetable.
    ##
    ## @code{@var{ttB} = standardizeMissing (@var{ttA}, @var{indicator})}
    ## replaces every value matching @var{indicator} with the missing value
    ## of its own type, so that @code{ismissing} and @code{rmmissing} will
    ## afterwards treat it as missing.  Each indicator applies only to the
    ## variables of its own kind, as @code{table.standardizeMissing}
    ## describes: numbers to floating point variables, text to text and
    ## @code{categorical} variables, and @code{duration} and @code{datetime}
    ## indicators to variables of their own type.
    ##
    ## @qcode{'DataVariables'} restricts it to the variables named.  The row
    ## times are not a data variable and are never rewritten, so the time
    ## step is unchanged.
    ##
    ## @seealso{timetable.ismissing, timetable.rmmissing, timetable}
    ## @end deftypefn
    function tbl = standardizeMissing (this, varargin)
      [tbl, errmsg] = standardizeMissingResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.standardizeMissing: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} fillmissing (@var{ttA}, @var{method})
    ## @deftypefnx {timetable} {@var{ttB} =} fillmissing (@var{ttA}, @qcode{'constant'}, @var{v})
    ## @deftypefnx {timetable} {@var{ttB} =} fillmissing (@dots{}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{ttB}, @var{TF}] =} fillmissing (@dots{})
    ##
    ## Fill the missing values of a timetable.
    ##
    ## @code{@var{ttB} = fillmissing (@var{ttA}, @var{method})} replaces each
    ## missing value by one worked out from the values around it.
    ## @qcode{'previous'}, @qcode{'next'} and @qcode{'nearest'} copy a
    ## neighbouring value; @qcode{'linear'}, @qcode{'spline'},
    ## @qcode{'pchip'} and @qcode{'makima'} interpolate; and
    ## @qcode{'constant'} takes the value given after it.
    ##
    ## @strong{The row times are what the filling runs against}, not the
    ## order of the rows.  A gap an hour after its left neighbour and two
    ## hours before its right one is filled a third of the way between them
    ## by @qcode{'linear'}, and takes the left value under
    ## @qcode{'nearest'}, where counting rows would put it midway and call
    ## the two neighbours equally close.  The row times are already the
    ## sample points, so @qcode{'SamplePoints'} is not accepted; a timetable
    ## whose row times are not all known is refused outright rather than
    ## filled around the gap.
    ##
    ## @qcode{'DataVariables'} names the variables to fill and
    ## @qcode{'EndValues'} says what to do with a gap that has no neighbour
    ## on one side, taking @qcode{'extrap'}, another method name, or a
    ## constant.
    ##
    ## A variable with nothing @code{ismissing} counts as missing, such as a
    ## cell array that is not a cell array of character vectors, a structure
    ## or a nested table, is left as it is.  MATLAB refuses the whole call
    ## when such a variable is among the data variables.
    ##
    ## @code{[@var{ttB}, @var{TF}] = fillmissing (@dots{})} also returns a
    ## logical array marking what was filled.  The row times themselves are
    ## never filled and the time step is unchanged.
    ##
    ## @seealso{timetable.ismissing, timetable.rmmissing,
    ## timetable.standardizeMissing, timetable}
    ## @end deftypefn
    function [tbl, TF] = fillmissing (this, varargin)
      [tbl, TF, errmsg] = fillmissingResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.fillmissing: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {} summary (@var{tt})
    ## @deftypefnx {timetable} {@var{s} =} summary (@var{tt})
    ##
    ## Summarise a timetable.
    ##
    ## @code{summary (@var{tt})} prints what the timetable holds: its size,
    ## its description where it has one, the row times, the variables with
    ## their types and any units and descriptions, and a table of statistics
    ## for everything that has any.
    ##
    ## @code{@var{s} = summary (@var{tt})} returns that as a structure
    ## instead, one field per variable and one for the row times, filed under
    ## the row dimension's name and coming first.
    ##
    ## The row times report where they start, how fast they run and how far
    ## apart they step, in @qcode{StartTime}, @qcode{SampleRate} and
    ## @qcode{TimeStep}, alongside the statistics a @code{datetime} or
    ## @code{duration} variable would report.  They carry no description,
    ## units or continuity, having none.
    ##
    ## Which statistics a variable reports follows its type.  Numeric,
    ## @code{datetime} and @code{duration} variables report the count of
    ## missing values, the smallest, the median, the largest, the mean and
    ## the standard deviation; an integer reports no deviation and its median
    ## rounds to its own type; an ordinal @code{categorical} is ordered but
    ## has no mean; a plain one reports its categories and their counts; a
    ## @code{logical} reports how many are true and false and appears in no
    ## statistics; and everything else reports the count of missing values
    ## alone.  A variable of several columns reports one row per column.
    ##
    ## @seealso{timetable.ismissing, timetable}
    ## @end deftypefn
    function [varargout] = summary (this, varargin)
      if (! isempty (varargin))
        error ("timetable.summary: too many input arguments.");
      endif
      s = summaryOf (this);
      if (nargout == 0)
        summaryPrint (this, s, inputname (1));
      elseif (nargout == 1)
        varargout{1} = s;
      else
        error ("timetable.summary: invalid number of output arguments.");
      endif
    endfunction

  endmethods

################################################################################
##                     **    Variable Management    **                        ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'addvars'          'removevars'       'movevars'         'renamevars'      ##
## 'convertvars'      'mergevars'        'splitvars'                          ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} addvars (@var{ttA}, @var{var1}, @dots{}, @var{varN})
    ## @deftypefnx {timetable} {@var{ttB} =} addvars (@dots{}, @qcode{'Before'}, @var{location})
    ## @deftypefnx {timetable} {@var{ttB} =} addvars (@dots{}, @qcode{'After'}, @var{location})
    ## @deftypefnx {timetable} {@var{ttB} =} addvars (@dots{}, @qcode{'NewVariableNames'}, @var{newNames})
    ##
    ## Add variables to a timetable.
    ##
    ## @code{@var{ttB} = addvars (@var{ttA}, @var{var1}, @dots{})} appends
    ## each array as a new variable at the right-hand end.  Every one must
    ## have as many rows as the timetable has.
    ##
    ## Unnamed variables take the name of the workspace variable they came
    ## from, or @qcode{Var@var{N}} where there is none.  A name that would
    ## collide with the row dimension is not allowed and one that arrives by
    ## the workspace route is given a suffix instead.
    ##
    ## @qcode{'Before'} and @qcode{'After'} place the new variables beside an
    ## existing one, named or numbered.  The row times are not a variable and
    ## cannot be used as the location, nor can position zero.
    ##
    ## The row times are untouched, so the time step is unchanged.
    ##
    ## @seealso{timetable.removevars, timetable.movevars, timetable}
    ## @end deftypefn
    function tbl = addvars (this, varargin)
      ## Only the public method can read the caller's names.
      argNames = cell (1, numel (varargin));
      for i = 1:numel (varargin)
        argNames{i} = inputname (i + 1);
      endfor
      [tbl, errmsg] = addvarsResult (this, argNames, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.addvars: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{ttB} =} removevars (@var{ttA}, @var{vars})
    ##
    ## Remove variables from a timetable.
    ##
    ## @code{@var{ttB} = removevars (@var{ttA}, @var{vars})} deletes the
    ## variables named, numbered, selected by a logical vector or picked out
    ## by a @code{vartype}.
    ##
    ## The row times are not a variable and cannot be removed: a timetable
    ## keeps them whatever else goes.  Removing every variable leaves a
    ## timetable with none, still carrying its row times and its time step,
    ## rather than an empty one.
    ##
    ## Removing a variable of an @code{eventtable} that one of its three
    ## event properties names clears that designation, the name having
    ## nothing left to resolve to.  Deleting the variable by assigning an
    ## empty matrix does the same.
    ##
    ## @seealso{timetable.addvars, timetable.movevars, timetable}
    ## @end deftypefn
    function tbl = removevars (this, varargin)
      [tbl, errmsg] = removevarsResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.removevars: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} movevars (@var{ttA}, @var{vars}, @qcode{'Before'}, @var{location})
    ## @deftypefnx {timetable} {@var{ttB} =} movevars (@var{ttA}, @var{vars}, @qcode{'After'}, @var{location})
    ##
    ## Move variables within a timetable.
    ##
    ## @code{@var{ttB} = movevars (@var{ttA}, @var{vars}, @dots{})} puts the
    ## variables named in @var{vars} before or after @var{location}, which
    ## names or numbers another variable.  Each variable takes its units,
    ## description and continuity with it.
    ##
    ## The row times are not a variable: they can be neither moved nor used
    ## as the location, and they stay where they are whatever else is
    ## reordered.
    ##
    ## @seealso{timetable.addvars, timetable.removevars, timetable}
    ## @end deftypefn
    function tbl = movevars (this, varargin)
      [tbl, errmsg] = movevarsResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.movevars: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{ttB} =} renamevars (@var{ttA}, @var{vars}, @var{newNames})
    ##
    ## Rename variables in a timetable.
    ##
    ## @code{@var{ttB} = renamevars (@var{ttA}, @var{vars}, @var{newNames})}
    ## gives each variable in @var{vars} the matching name in
    ## @var{newNames}.  Everything else about the variable is kept, its units
    ## and its description included.
    ##
    ## Dimension names are not renamed here: assign to
    ## @qcode{@var{tt}.Properties.DimensionNames} for that.  A variable
    ## cannot be given the row dimension's name either, the two sharing one
    ## namespace.
    ##
    ## Renaming a variable of an @code{eventtable} that one of its three
    ## event properties names carries that designation to the new name.
    ## MATLAB clears it instead and does not restore it when the variable is
    ## renamed back; see deviation D6.
    ##
    ## @seealso{timetable.movevars, timetable}
    ## @end deftypefn
    function tbl = renamevars (this, varargin)
      [tbl, errmsg] = renamevarsResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.renamevars: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{ttB} =} convertvars (@var{ttA}, @var{vars}, @var{dataType})
    ##
    ## Convert variables of a timetable to a given type.
    ##
    ## @code{@var{ttB} = convertvars (@var{ttA}, @var{vars}, @var{dataType})}
    ## converts each variable in @var{vars}, which may be named, numbered,
    ## selected by a logical vector or picked out by a @code{vartype}.
    ## @var{dataType} is a type name or a function handle that performs the
    ## conversion.
    ##
    ## The row times are not a data variable and cannot be converted; assign
    ## to @qcode{@var{tt}.Properties.RowTimes} to change them.
    ##
    ## @seealso{timetable.renamevars, timetable}
    ## @end deftypefn
    function tbl = convertvars (this, varargin)
      [tbl, errmsg] = convertvarsResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.convertvars: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} mergevars (@var{ttA}, @var{vars})
    ## @deftypefnx {timetable} {@var{ttB} =} mergevars (@dots{}, @qcode{'NewVariableName'}, @var{name})
    ## @deftypefnx {timetable} {@var{ttB} =} mergevars (@dots{}, @qcode{'MergeAsTable'}, @var{tf})
    ##
    ## Combine several variables of a timetable into one.
    ##
    ## @code{@var{ttB} = mergevars (@var{ttA}, @var{vars})} replaces the
    ## variables in @var{vars} with a single multi-column one, put where the
    ## first of them was.  It is named @qcode{Var@var{N}} unless
    ## @qcode{'NewVariableName'} says otherwise, and the merged variables are
    ## no longer reachable by their old names.
    ##
    ## Nothing the merged variables carried about themselves survives: one
    ## variable carries one unit, one description, one continuity and one
    ## entry of a custom property describing the variables, and there is no
    ## saying which of them the merged variable should take, so it takes
    ## none: where the continuity is set at all, the merged variable's
    ## reads @qcode{'unset'}, and a property that was never set stays
    ## unset.  The remaining variables keep theirs.
    ##
    ## The row times are not a variable and cannot be merged.
    ##
    ## Merging a variable of an @code{eventtable} that one of its three event
    ## properties names clears that designation, the merged variable being a
    ## different variable under a different name.  MATLAB refuses the call
    ## instead, on the ground that the merged variable is no longer a column.
    ##
    ## @seealso{timetable.splitvars, timetable}
    ## @end deftypefn
    function tbl = mergevars (this, varargin)
      [tbl, errmsg] = mergevarsResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.mergevars: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} splitvars (@var{ttA})
    ## @deftypefnx {timetable} {@var{ttB} =} splitvars (@var{ttA}, @var{vars})
    ## @deftypefnx {timetable} {@var{ttB} =} splitvars (@dots{}, @qcode{'NewVariableNames'}, @var{newNames})
    ##
    ## Split multi-column variables of a timetable into one each.
    ##
    ## @code{@var{ttB} = splitvars (@var{ttA})} splits every multi-column
    ## variable, and every nested table, into one variable per column.
    ## @code{@var{ttB} = splitvars (@var{ttA}, @var{vars})} splits only those
    ## named.
    ##
    ## The new variables are named after the one they came from with a column
    ## number appended, unless @qcode{'NewVariableNames'} gives them names.
    ## Splitting a variable that was merged does not bring back the units the
    ## merge discarded.
    ##
    ## The row times are not a variable and cannot be split.
    ##
    ## @seealso{timetable.mergevars, timetable}
    ## @end deftypefn
    function tbl = splitvars (this, varargin)
      [tbl, errmsg] = splitvarsResult (this, varargin{:});
      if (! isempty (errmsg))
        error ("timetable.splitvars: %s", errmsg);
      endif
    endfunction

  endmethods

################################################################################
##                       **    First and Last Rows    **                      ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'head'             'tail'                                                  ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {} head (@var{tt})
    ## @deftypefnx {timetable} {} head (@var{tt}, @var{k})
    ## @deftypefnx {timetable} {@var{out} =} head (@var{tt}, @var{k})
    ##
    ## Display or return the first @var{k} rows of a timetable.
    ##
    ## @code{head (@var{tt})} displays the first eight rows of @var{tt}, or
    ## all of them if it has fewer.  @code{head (@var{tt}, @var{k})} displays
    ## the first @var{k} instead.  @var{k} must be a real, nonnegative,
    ## integer scalar value; a @var{k} of zero displays no rows at all rather
    ## than raising.
    ##
    ## @code{@var{out} = head (@var{tt}, @var{k})} returns those rows in a
    ## new timetable instead of displaying them.  If @var{k} is omitted or
    ## empty it defaults to eight.
    ##
    ## The rows come back in the order the timetable holds them.  @code{head}
    ## takes the first rows and not the earliest ones, so on a timetable
    ## whose times are out of order it returns whatever happens to be stored
    ## first.  Sort it beforehand to ask the other question.
    ##
    ## The time step is read afresh from the row times that are kept, so the
    ## head of an hourly timetable is hourly and the head of a timetable
    ## whose spacing changes partway may not be.
    ##
    ## @seealso{timetable.tail, sortrows, timetable}
    ## @end deftypefn
    function [varargout] = head (this, k)
      if (nargin < 2)
        k = [];
      endif
      [ixRows, errmsg] = headTailRows (this, k, false);
      if (! isempty (errmsg))
        error ("timetable.head: %s", errmsg);
      endif
      out = subsetrows (this, ixRows);
      if (nargout == 0)
        print_table (out);
      elseif (nargout == 1)
        varargout{1} = out;
      else
        error ("timetable.head: invalid number of output arguments.");
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {} tail (@var{tt})
    ## @deftypefnx {timetable} {} tail (@var{tt}, @var{k})
    ## @deftypefnx {timetable} {@var{out} =} tail (@var{tt}, @var{k})
    ##
    ## Display or return the last @var{k} rows of a timetable.
    ##
    ## @code{tail (@var{tt})} displays the last eight rows of @var{tt}, or
    ## all of them if it has fewer.  @code{tail (@var{tt}, @var{k})} displays
    ## the last @var{k} instead.  @var{k} must be a real, nonnegative,
    ## integer scalar value; a @var{k} of zero displays no rows at all rather
    ## than raising.
    ##
    ## @code{@var{out} = tail (@var{tt}, @var{k})} returns those rows in a
    ## new timetable instead of displaying them.  If @var{k} is omitted or
    ## empty it defaults to eight.
    ##
    ## The rows come back in the order the timetable holds them, and they are
    ## the last rows rather than the latest ones.  The time step is read
    ## afresh from the row times that are kept.
    ##
    ## @seealso{timetable.head, sortrows, timetable}
    ## @end deftypefn
    function [varargout] = tail (this, k)
      if (nargin < 2)
        k = [];
      endif
      [ixRows, errmsg] = headTailRows (this, k, true);
      if (! isempty (errmsg))
        error ("timetable.tail: %s", errmsg);
      endif
      out = subsetrows (this, ixRows);
      if (nargout == 0)
        print_table (out);
      elseif (nargout == 1)
        varargout{1} = out;
      else
        error ("timetable.tail: invalid number of output arguments.");
      endif
    endfunction

  endmethods

################################################################################
##                     **    Row Ordering and Sets    **                      ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'sortrows'         'unique'           'topkrows'                           ##
## 'issorted'         'issortedrows'                                          ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} sortrows (@var{ttA})
    ## @deftypefnx {timetable} {@var{ttB} =} sortrows (@var{ttA}, @var{rowDimName})
    ## @deftypefnx {timetable} {@var{ttB} =} sortrows (@var{ttA}, @var{vars})
    ## @deftypefnx {timetable} {@var{ttB} =} sortrows (@var{ttA}, @dots{}, @var{direction})
    ## @deftypefnx {timetable} {@var{ttB} =} sortrows (@dots{}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{ttB}, @var{index}] =} sortrows (@dots{})
    ##
    ## Sort the rows of a timetable.
    ##
    ## @code{@var{ttB} = sortrows (@var{ttA})} orders the rows by their row
    ## times, earliest first.  Rows sharing a time keep the order they were
    ## in: the row times alone decide, and the variables are never consulted
    ## to break a tie.
    ##
    ## @code{@var{ttB} = sortrows (@var{ttA}, @var{rowDimName})} does the
    ## same, naming the row times through the first of
    ## @code{@var{ttA}.Properties.DimensionNames}.  That name is the only way
    ## to reach them: a numeric index counts the variables, so
    ## @code{sortrows (@var{ttA}, 1)} orders by the first variable and not by
    ## the times, and there is no index that means the row times.  Renaming
    ## the row dimension renames the key with it.
    ##
    ## @code{@var{ttB} = sortrows (@var{ttA}, @var{vars})} orders by one or
    ## more variables, named, indexed by number, selected by a logical vector
    ## or picked out by a @code{vartype}.  A negative index sorts that
    ## variable in descending order.  The row dimension name may appear among
    ## @var{vars}, in which case the row times take their turn as a key like
    ## any other.
    ##
    ## @code{@var{ttB} = sortrows (@dots{}, @var{direction})} sorts as
    ## @qcode{'ascend'} or @qcode{'descend'}, either one direction for every
    ## key or one per key.  A direction must follow the keys it applies to,
    ## so @code{sortrows (@var{ttA}, 'descend')} is an error rather than a
    ## reversed sort: with nothing else given, the first argument is read as
    ## the variables to sort by.
    ##
    ## The name-value pair @qcode{'MissingPlacement'} takes
    ## @qcode{'auto'} (the default), @qcode{'first'} or @qcode{'last'} and
    ## says where missing keys go.  @qcode{'auto'} puts them last when
    ## sorting up and first when sorting down.  @qcode{'ComparisonMethod'}
    ## takes @qcode{'auto'}, @qcode{'real'} or @qcode{'abs'} and applies to
    ## numeric variables.  Both must follow the keys as well.
    ##
    ## @code{[@var{ttB}, @var{index}] = sortrows (@dots{})} also returns the
    ## permutation, so that @code{@var{ttA}(@var{index},:)} is @var{ttB}.
    ##
    ## The time step is read afresh from the sorted row times rather than
    ## carried over, so sorting an out-of-order hourly timetable makes it
    ## regular again, and sorting one that ran backwards turns its step from
    ## minus one hour to plus one.
    ##
    ## @seealso{timetable.issortedrows, timetable}
    ## @end deftypefn
    function [tbl, index] = sortrows (this, varargin)
      [index, errmsg] = sortrowsIndex (this, varargin);
      if (! isempty (errmsg))
        error ("timetable.sortrows: %s", errmsg);
      endif
      tbl = subsetrows (this, index);
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} unique (@var{ttA})
    ## @deftypefnx {timetable} {@var{ttB} =} unique (@var{ttA}, @var{setOrder})
    ## @deftypefnx {timetable} {[@var{ttB}, @var{ia}, @var{ic}] =} unique (@dots{})
    ##
    ## Unique rows of a timetable.
    ##
    ## @code{@var{ttB} = unique (@var{ttA})} returns the distinct rows of
    ## @var{ttA}, ordered by row time.  A row is its time together with its
    ## values, so two rows count as one only when they agree on both.  Rows
    ## sharing a time but differing in a variable are all kept, as are rows
    ## sharing their values at different times; the row times are a column of
    ## the comparison and not a key that overrides it.
    ##
    ## @code{@var{ttB} = unique (@var{ttA}, @var{setOrder})} chooses the
    ## order of the result.  @qcode{'sorted'} is the default and
    ## @qcode{'stable'} keeps the rows in the order they were met.
    ## @qcode{'first'} and @qcode{'last'} say which of a set of equal rows is
    ## the one reported in @var{ia}.  @qcode{'rows'} is accepted and changes
    ## nothing, rows being the only thing a timetable compares.
    ##
    ## @code{[@var{ttB}, @var{ia}, @var{ic}] = unique (@dots{})} also returns
    ## index vectors, such that @var{ttB} is @code{@var{ttA}(@var{ia},:)} and
    ## @var{ttA} is @code{@var{ttB}(@var{ic},:)}.
    ##
    ## A timetable with no variables is compared on its row times alone, so
    ## repeated times reduce to one.  The time step is read afresh from the
    ## row times that survive.
    ##
    ## Variables of @code{cell}, other than a cell array of character
    ## vectors, and of @code{struct} have no order to compare and are
    ## refused.
    ##
    ## @seealso{sortrows, timetable}
    ## @end deftypefn
    function [tbl, ia, ic] = unique (this, varargin)
      [ia, ic, errmsg] = uniqueIndex (this, varargin);
      if (! isempty (errmsg))
        error ("timetable.unique: %s", errmsg);
      endif
      tbl = subsetrows (this, ia);
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} topkrows (@var{ttA}, @var{k})
    ## @deftypefnx {timetable} {@var{ttB} =} topkrows (@var{ttA}, @var{k}, @var{vars})
    ## @deftypefnx {timetable} {@var{ttB} =} topkrows (@var{ttA}, @var{k}, @var{vars}, @var{direction})
    ## @deftypefnx {timetable} {@var{ttB} =} topkrows (@dots{}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{ttB}, @var{index}] =} topkrows (@dots{})
    ##
    ## The top @var{k} rows of a timetable, in sorted order.
    ##
    ## @code{@var{ttB} = topkrows (@var{ttA}, @var{k})} returns the @var{k}
    ## rows with the latest row times, latest first.  This is where it parts
    ## company with @code{head}, which takes the first rows as they are
    ## stored: @code{topkrows} ranks them.
    ##
    ## @code{@var{ttB} = topkrows (@var{ttA}, @var{k}, @var{vars})} ranks by
    ## one or more variables instead, named, indexed by number, selected by a
    ## logical vector or picked out by a @code{vartype}.  The row dimension
    ## name may be used to rank by the row times explicitly.  A numeric index
    ## counts the variables, and its sign is read the other way round from
    ## @code{sortrows}: a positive index ranks downwards.
    ##
    ## @code{@var{ttB} = topkrows (@dots{}, @var{direction})} sorts as
    ## @qcode{'ascend'} or @qcode{'descend'}, the latter being the default
    ## and what makes these the top rows rather than the bottom ones.
    ##
    ## Missing keys rank last however the sort runs, which is the one place
    ## @code{topkrows} differs from @code{sortrows} beyond its direction.
    ## @qcode{'MissingPlacement'} overrides that, and
    ## @qcode{'ComparisonMethod'} applies to numeric variables as usual.
    ##
    ## Asking for more rows than there are returns all of them, still
    ## ranked, and a @var{k} of zero returns none.
    ##
    ## @code{[@var{ttB}, @var{index}] = topkrows (@dots{})} also returns the
    ## rows chosen, so that @code{@var{ttA}(@var{index},:)} is @var{ttB}.
    ##
    ## The time step is read afresh from the row times that are kept, so the
    ## default ranking of a regular timetable steps backwards.
    ##
    ## @seealso{timetable.head, sortrows, timetable}
    ## @end deftypefn
    function [tbl, ix] = topkrows (this, k, varargin)
      [ix, errmsg] = topkrowsIndex (this, k, varargin);
      if (! isempty (errmsg))
        error ("timetable.topkrows: %s", errmsg);
      endif
      tbl = subsetrows (this, ix);
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{TF} =} issorted (@var{tt})
    ##
    ## True when the row times of a timetable are in ascending order.
    ##
    ## @code{@var{TF} = issorted (@var{tt})} returns true when each row time
    ## is at or after the one before it.  The ordering is not strict, so
    ## repeated times are sorted; a timetable with any missing row time is
    ## not, and one with fewer than two rows has nothing out of order and so
    ## is.  Only the row times are read: the variables take no part.
    ##
    ## This is the whole of the question @code{issorted} answers here.  It
    ## takes no dimension, no direction and no options; use
    ## @code{issortedrows} to ask about a direction, about a variable, or
    ## about where missing values should fall.
    ##
    ## A @code{table} has no @code{issorted}, its row names being labels
    ## rather than an ordering.
    ##
    ## @seealso{timetable.issortedrows, sortrows, timetable}
    ## @end deftypefn
    function TF = issorted (this, varargin)
      if (nargin > 1)
        error (strcat ("timetable.issorted: no options are accepted;", ...
                       " use 'issortedrows' instead."));
      endif
      TF = issorted (this.RowTimes);
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{TF} =} issortedrows (@var{tt})
    ## @deftypefnx {timetable} {@var{TF} =} issortedrows (@var{tt}, @var{rowDimName})
    ## @deftypefnx {timetable} {@var{TF} =} issortedrows (@var{tt}, @var{vars})
    ## @deftypefnx {timetable} {@var{TF} =} issortedrows (@var{tt}, @dots{}, @var{direction})
    ## @deftypefnx {timetable} {@var{TF} =} issortedrows (@dots{}, @var{Name}, @var{Value})
    ##
    ## True when the rows of a timetable are already in a given order.
    ##
    ## @code{@var{TF} = issortedrows (@var{tt})} returns true when the rows
    ## are in ascending order of their row times, which is the order
    ## @code{sortrows} would put them in with nothing else asked.
    ##
    ## Every form @code{sortrows} accepts is accepted here and asks the same
    ## question of it: the row dimension name, one or more variables named,
    ## indexed or selected, a direction, and the @qcode{'MissingPlacement'}
    ## and @qcode{'ComparisonMethod'} pairs.  A direction must follow the
    ## keys it applies to, as it must there.
    ##
    ## The sort is stable, so the answer is exactly whether sorting would
    ## leave every row where it already is.
    ##
    ## @seealso{issorted, sortrows, timetable}
    ## @end deftypefn
    function TF = issortedrows (this, varargin)
      [TF, errmsg] = issortedrowsCheck (this, varargin);
      if (! isempty (errmsg))
        error ("timetable.issortedrows: %s", errmsg);
      endif
    endfunction

  endmethods

################################################################################
##                        **    Range Predicates    **                        ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'containsrange'    'overlapsrange'    'withinrange'                        ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{TF} =} containsrange (@var{tt}, @var{ref})
    ## @deftypefnx {timetable} {[@var{TF}, @var{whichRows}] =} containsrange (@var{tt}, @var{ref})
    ##
    ## True when a timetable spans the whole of a range of times.
    ##
    ## @code{@var{TF} = containsrange (@var{tt}, @var{ref})} returns true when
    ## every instant of @var{ref} lies inside the range of @var{tt}, that is
    ## between its earliest and its latest row time, both included.  The row
    ## times need be neither sorted nor unique, since only the two ends of the
    ## range are read, and missing row times take no part in it.
    ##
    ## @var{ref} says what range is meant, in one of three ways.  A
    ## @code{timerange} gives its own bounds, and says at each end whether the
    ## bound itself belongs to the range.  A @code{timetable} gives the range
    ## between its earliest and its latest row time, both ends included.  A
    ## @code{datetime} or @code{duration} scalar gives a single instant.  A
    ## reference whose times are of the other kind is refused: elapsed time
    ## and a calendar cannot be compared.
    ##
    ## @code{[@var{TF}, @var{whichRows}] = containsrange (@dots{})} also
    ## returns a column of logicals, one per row of @var{tt}, saying which of
    ## its rows fall in @var{ref}.  That answer is the same for all three
    ## range predicates and is independent of @var{TF}: rows may fall in a
    ## range the timetable does not contain.
    ##
    ## A timetable whose row times are all missing has no range and answers
    ## false, and so does a reference naming no instant, such as a @code{NaT}.
    ##
    ## @seealso{timetable.overlapsrange, timetable.withinrange, timerange,
    ## timetable}
    ## @end deftypefn
    function [TF, whichRows] = containsrange (this, ref)

      if (nargin < 2)
        error ("timetable.containsrange: not enough input arguments.");
      endif
      [R, errmsg] = rangeRef (ref, this.RowTimes);
      if (! isempty (errmsg))
        error ("timetable.containsrange: %s", errmsg);
      endif
      whichRows = R.whichRows;
      [tlo, thi, spanOk] = timeSpan (this.RowTimes);
      TF = spanOk && R.valid && R.hasLo && R.hasHi ...
           && R.lo >= tlo && R.hi <= thi;

    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{TF} =} overlapsrange (@var{tt}, @var{ref})
    ## @deftypefnx {timetable} {[@var{TF}, @var{whichRows}] =} overlapsrange (@var{tt}, @var{ref})
    ##
    ## True when a timetable and a range of times have any instant in common.
    ##
    ## @code{@var{TF} = overlapsrange (@var{tt}, @var{ref})} returns true when
    ## the range of @var{tt}, from its earliest to its latest row time, shares
    ## at least one instant with @var{ref}.  Meeting at a single instant is
    ## enough: a range that starts exactly at the last row time overlaps.
    ##
    ## Whether the ends themselves count is @var{ref}'s to say.  A
    ## @code{timerange} that excludes its lower bound does not overlap a
    ## timetable that reaches only as far as that bound.
    ##
    ## @var{ref} takes the same three forms as in @code{containsrange}: a
    ## @code{timerange}, a @code{timetable} whose earliest and latest row
    ## times give the range, or a @code{datetime} or @code{duration} scalar
    ## naming one instant.
    ##
    ## @code{[@var{TF}, @var{whichRows}] = overlapsrange (@dots{})} also
    ## returns a column of logicals saying which rows of @var{tt} fall in
    ## @var{ref}.  A timetable can overlap a range without any of its rows
    ## falling in it, the overlap being of the ranges and not of the rows.
    ##
    ## @seealso{timetable.containsrange, timetable.withinrange, timerange,
    ## timetable}
    ## @end deftypefn
    function [TF, whichRows] = overlapsrange (this, ref)

      if (nargin < 2)
        error ("timetable.overlapsrange: not enough input arguments.");
      endif
      [R, errmsg] = rangeRef (ref, this.RowTimes);
      if (! isempty (errmsg))
        error ("timetable.overlapsrange: %s", errmsg);
      endif
      whichRows = R.whichRows;
      [tlo, thi, spanOk] = timeSpan (this.RowTimes);
      if (! (spanOk && R.valid))
        TF = false;
        return
      endif
      above = ! R.hasLo || boundMet (thi, R.lo, R.closedLeft, 'above');
      below = ! R.hasHi || boundMet (tlo, R.hi, R.closedRight, 'below');
      TF = above && below;

    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{TF} =} withinrange (@var{tt}, @var{ref})
    ## @deftypefnx {timetable} {[@var{TF}, @var{whichRows}] =} withinrange (@var{tt}, @var{ref})
    ##
    ## True when the whole range of a timetable lies inside a range of times.
    ##
    ## @code{@var{TF} = withinrange (@var{tt}, @var{ref})} returns true when
    ## every row time of @var{tt} lies inside @var{ref}, which is to say that
    ## its earliest and its latest row time both do.
    ##
    ## Whether the ends themselves count is @var{ref}'s to say, and this is
    ## where it tells.  A @code{timerange} is half open by default, excluding
    ## the time it ends at, so a timetable whose last row falls exactly on
    ## that time is @emph{not} within it; the same range built closed
    ## contains that instant, and the answer turns true.
    ##
    ## @var{ref} takes the same three forms as in @code{containsrange}: a
    ## @code{timerange}, a @code{timetable} whose earliest and latest row
    ## times give the range, or a @code{datetime} or @code{duration} scalar
    ## naming one instant.  A timetable is within a single instant only when
    ## every row time it has is that instant.
    ##
    ## @code{[@var{TF}, @var{whichRows}] = withinrange (@dots{})} also returns
    ## a column of logicals saying which rows of @var{tt} fall in @var{ref}.
    ## When @var{TF} is true they are all true, this being the one predicate
    ## for which the two answers agree.
    ##
    ## @seealso{timetable.containsrange, timetable.overlapsrange, timerange,
    ## timetable}
    ## @end deftypefn
    function [TF, whichRows] = withinrange (this, ref)

      if (nargin < 2)
        error ("timetable.withinrange: not enough input arguments.");
      endif
      [R, errmsg] = rangeRef (ref, this.RowTimes);
      if (! isempty (errmsg))
        error ("timetable.withinrange: %s", errmsg);
      endif
      whichRows = R.whichRows;
      [tlo, thi, spanOk] = timeSpan (this.RowTimes);
      if (! (spanOk && R.valid))
        TF = false;
        return
      endif
      above = ! R.hasLo || boundMet (tlo, R.lo, R.closedLeft, 'above');
      below = ! R.hasHi || boundMet (thi, R.hi, R.closedRight, 'below');
      TF = above && below;

    endfunction

  endmethods

################################################################################
##             **    Apply Functions to Timetable Contents    **              ##
################################################################################
##                             Available Methods                              ##
##                                                                            ##
## 'varfun'           'rowfun'           'grouptransform'   'groupcounts'     ##
## 'groupsummary'     'groupfilter'      'stack'            'rows2vars'       ##
## 'join'             'innerjoin'        'outerjoin'        'inner2outer'     ##
## 'findgroups'       'splitapply'       'unstack'          'pivot'           ##
##                                                                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{B} =} varfun (@var{func}, @var{A})
    ## @deftypefnx {timetable} {@var{B} =} varfun (@var{func}, @var{A}, @var{Name}, @var{Value}, @dots{})
    ##
    ## Apply a function to each variable of a timetable.
    ##
    ## @code{@var{B} = varfun (@var{func}, @var{A})} applies the function
    ## handle @var{func} separately to each variable of the timetable @var{A}
    ## and returns the results in the timetable @var{B}.  Each variable is
    ## passed whole, so a function that reduces a column to a scalar gives a
    ## one-row result.  The output variables are named for the function and
    ## the variable they came from, as in @qcode{mean_Speed}, and every row of
    ## the result carries the row time of the first row it was computed from.
    ##
    ## @code{@var{B} = varfun (@var{func}, @var{A}, @var{Name}, @var{Value},
    ## @dots{})} modifies the operation through the following
    ## @var{Name}/@var{Value} pairs:
    ##
    ## @table @asis
    ## @item @qcode{'InputVariables'}
    ## The variables of @var{A} that @var{func} is applied to, given as
    ## variable names, indices, a logical vector, or a function handle.  By
    ## default every variable of @var{A} that is not a grouping variable is
    ## used.
    ##
    ## @item @qcode{'GroupingVariables'}
    ## One or more variables of @var{A} that define groups of rows, or the row
    ## dimension name, which groups by the row times themselves.  @var{func}
    ## is then applied once to each group and @var{B} has one row per group,
    ## carrying the row time of the first row of the group.  Grouping
    ## variables appear in @var{B} alongside a @qcode{GroupCount} variable;
    ## the row times do not, being the row times of the result.  Rows with a
    ## missing value in any grouping variable are omitted.
    ##
    ## @item @qcode{'OutputFormat'}
    ## One of @qcode{'table'} (the default, and also selected by
    ## @qcode{'auto'}), which returns the results in a timetable;
    ## @qcode{'uniform'}, which requires @var{func} to return a scalar and
    ## returns them in an array; or @qcode{'cell'}, which returns them in a
    ## cell array.
    ##
    ## @item @qcode{'ErrorHandler'}
    ## A function handle called whenever @var{func} raises an error, receiving
    ## a structure with fields @qcode{identifier}, @qcode{message} and
    ## @qcode{index}, followed by the arguments @var{func} was called with.
    ## Its outputs are used in place of the ones @var{func} did not return.
    ## @end table
    ##
    ## @end deftypefn
    function B = varfun (func, A, varargin)
      if (nargin < 2)
        error ("timetable.varfun: too few input arguments.");
      endif
      [B, errmsg] = varfunResult (A, func, varargin);
      if (! isempty (errmsg))
        error ("timetable.varfun: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{B} =} rowfun (@var{func}, @var{A})
    ## @deftypefnx {timetable} {@var{B} =} rowfun (@var{func}, @var{A}, @var{Name}, @var{Value}, @dots{})
    ##
    ## Apply a function to each row of a timetable.
    ##
    ## @code{@var{B} = rowfun (@var{func}, @var{A})} applies the function
    ## handle @var{func} to each row of the timetable @var{A} and returns the
    ## results in the timetable @var{B}, which has one row for each row of
    ## @var{A} and carries its row times.  By default the value of each
    ## variable in the row is passed to @var{func} as a separate input
    ## argument, and the output variables of @var{B} are named @qcode{Var1},
    ## @qcode{Var2}, and so on.
    ##
    ## @code{@var{B} = rowfun (@var{func}, @var{A}, @var{Name}, @var{Value},
    ## @dots{})} modifies the operation through the following
    ## @var{Name}/@var{Value} pairs:
    ##
    ## @table @asis
    ## @item @qcode{'InputVariables'}
    ## The variables of @var{A} that are passed to @var{func}, given as
    ## variable names, indices, a logical vector, or a function handle.  By
    ## default every variable of @var{A} that is not a grouping variable is
    ## used.
    ##
    ## @item @qcode{'GroupingVariables'}
    ## One or more variables of @var{A} that define groups of rows, or the row
    ## dimension name, which groups by the row times themselves.  @var{func}
    ## is then applied once to each group, receiving the values of each input
    ## variable across the rows of the group, and @var{B} has one row per
    ## group, carrying the row time of the first row of the group.  Grouping
    ## variables appear in @var{B} alongside a @qcode{GroupCount} variable;
    ## the row times do not, being the row times of the result.  Rows with a
    ## missing value in any grouping variable are omitted.
    ##
    ## @item @qcode{'OutputVariableNames'}
    ## The names of the output variables of @var{B}, one per output of
    ## @var{func}.
    ##
    ## @item @qcode{'NumOutputs'}
    ## The number of output arguments to request from @var{func}.  It defaults
    ## to the number of @qcode{'OutputVariableNames'} if those are given,
    ## otherwise to @code{1}.
    ##
    ## @item @qcode{'SeparateInputs'}
    ## A logical scalar.  When @code{true} (the default), the value of each
    ## input variable is passed to @var{func} as a separate argument.  When
    ## @code{false}, the values of the row are joined into one array, as
    ## @code{table2array} joins the variables, and passed as a single
    ## argument.  Variables that cannot form one array are refused.
    ##
    ## @item @qcode{'ExtractCellContents'}
    ## A logical scalar.  When @code{true}, the contents of cell-valued
    ## variables are extracted before being passed to @var{func}.  It defaults
    ## to @code{false}.
    ##
    ## @item @qcode{'OutputFormat'}
    ## One of @qcode{'table'} (the default, and also selected by
    ## @qcode{'auto'}), which returns the results in a timetable;
    ## @qcode{'uniform'}, which requires @var{func} to return a scalar and
    ## returns them in an array; or @qcode{'cell'}, which returns them in a
    ## cell array.
    ##
    ## @item @qcode{'ErrorHandler'}
    ## A function handle called whenever @var{func} raises an error, receiving
    ## a structure with fields @qcode{identifier}, @qcode{message} and
    ## @qcode{index}, followed by the arguments @var{func} was called with.
    ## Its outputs are used in place of the ones @var{func} did not return.
    ## @end table
    ##
    ## @end deftypefn
    function B = rowfun (func, A, varargin)
      if (nargin < 2)
        error ("timetable.rowfun: too few input arguments.");
      endif
      [B, errmsg] = rowfunResult (A, func, varargin);
      if (! isempty (errmsg))
        error ("timetable.rowfun: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{G} =} grouptransform (@var{tt}, @var{groupvars}, @var{method})
    ## @deftypefnx {timetable} {@var{G} =} grouptransform (@var{tt}, @var{groupvars}, @var{method}, @var{datavars})
    ## @deftypefnx {timetable} {@var{G} =} grouptransform (@var{tt}, @var{groupvars}, @var{groupbins}, @var{method}, @dots{})
    ## @deftypefnx {timetable} {@var{G} =} grouptransform (@dots{}, @var{Name}, @var{Value})
    ##
    ## Transform the variables of a timetable group by group.
    ##
    ## @code{@var{G} = grouptransform (@var{tt}, @var{groupvars},
    ## @var{method})} groups the rows of @var{tt} by the variables named in
    ## @var{groupvars} and applies @var{method} to each data variable within
    ## each group.  The result has the same rows as @var{tt}, in the same
    ## order and carrying the same row times, so a transform never moves a row
    ## in time.
    ##
    ## @var{groupvars} names one or more variables, or the row dimension name,
    ## which groups by the row times themselves.  @var{method} is one of
    ## @qcode{'zscore'}, @qcode{'norm'}, @qcode{'meancenter'},
    ## @qcode{'rescale'}, @qcode{'meanfill'} and @qcode{'linearfill'}, or a
    ## function handle applied to each group.
    ##
    ## @code{@var{G} = grouptransform (@var{tt}, @var{groupvars},
    ## @var{method}, @var{datavars})} transforms only the variables named in
    ## @var{datavars}.  By default every variable that is not a grouping
    ## variable is transformed.
    ##
    ## @code{@var{G} = grouptransform (@var{tt}, @var{groupvars},
    ## @var{groupbins}, @var{method}, @dots{})} bins the grouping variables
    ## before grouping, @var{groupbins} being a bin count, a vector of edges,
    ## or a time unit for a datetime or duration variable.
    ##
    ## A duration is binned by the units that have a fixed length of their
    ## own, @qcode{'second'}, @qcode{'minute'}, @qcode{'hour'},
    ## @qcode{'day'} and @qcode{'year'}; a week, a month and a quarter have
    ## none and are refused.  A narrow bin over a wide span asks for more
    ## bins than a @code{categorical} can name, and the call is refused
    ## rather than answered; MATLAB stops at 65536 bins there and returns a
    ## grid that does not reach the end of the span.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'ReplaceValues'}
    ## A logical scalar.  When @code{true} (the default) each transformed
    ## variable replaces the one it came from; when @code{false} the results
    ## are appended as new variables named for the method and the variable
    ## they came from, as in @qcode{zscore_Speed}.
    ##
    ## @item @qcode{'IncludedEdge'}
    ## Which edge of a bin is included, @qcode{'left'} (the default) or
    ## @qcode{'right'}.  It applies only where @var{groupbins} was given.
    ## @end table
    ##
    ## @end deftypefn
    function G = grouptransform (tt, groupvars, varargin)
      if (nargin < 3)
        error ("timetable.grouptransform: too few input arguments.");
      endif
      [G, errmsg] = grouptransformResult (tt, groupvars, varargin);
      if (! isempty (errmsg))
        error ("timetable.grouptransform: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{G} =} groupcounts (@var{tt}, @var{groupvars})
    ## @deftypefnx {timetable} {@var{G} =} groupcounts (@var{tt}, @var{groupvars}, @var{groupbins})
    ## @deftypefnx {timetable} {@var{G} =} groupcounts (@dots{}, @var{Name}, @var{Value})
    ##
    ## Count the rows of a timetable in each group.
    ##
    ## @code{@var{G} = groupcounts (@var{tt}, @var{groupvars})} groups the
    ## rows of @var{tt} by the variables named in @var{groupvars} and returns
    ## a @code{table} with one row per group, carrying the grouping variables,
    ## a @qcode{GroupCount} variable and a @qcode{Percent} variable.  The
    ## result is a table and not a timetable: its rows describe groups rather
    ## than instants, so there is nothing left for row times to label.
    ##
    ## @var{groupvars} names one or more variables, or the row dimension name,
    ## which groups by the row times themselves.
    ##
    ## @code{@var{G} = groupcounts (@var{tt}, @var{groupvars},
    ## @var{groupbins})} bins the grouping variables before grouping,
    ## @var{groupbins} being a bin count, a vector of edges, or a time unit
    ## for a datetime or duration variable.
    ##
    ## A duration is binned by the units that have a fixed length of their
    ## own, @qcode{'second'}, @qcode{'minute'}, @qcode{'hour'},
    ## @qcode{'day'} and @qcode{'year'}; a week, a month and a quarter have
    ## none and are refused.  A narrow bin over a wide span asks for more
    ## bins than a @code{categorical} can name, and the call is refused
    ## rather than answered; MATLAB stops at 65536 bins there and returns a
    ## grid that does not reach the end of the span.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'IncludeMissingGroups'}
    ## A logical scalar.  When @code{true} (the default) rows whose grouping
    ## value is missing form a group of their own, sorted last.
    ##
    ## @item @qcode{'IncludeEmptyGroups'}
    ## A logical scalar.  When @code{true} the unused categories of a
    ## categorical or binned grouping variable are reported as groups with a
    ## count of zero.  It defaults to @code{false}.
    ##
    ## @item @qcode{'IncludedEdge'}
    ## Which edge of a bin is included, @qcode{'left'} (the default) or
    ## @qcode{'right'}.  It applies only where @var{groupbins} was given.
    ## @end table
    ##
    ## @end deftypefn
    function G = groupcounts (tt, groupvars, varargin)
      if (nargin < 2)
        error ("timetable.groupcounts: too few input arguments.");
      endif
      [G, errmsg] = groupcountsResult (tt, groupvars, varargin);
      if (! isempty (errmsg))
        error ("timetable.groupcounts: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{G} =} groupsummary (@var{tt}, @var{groupvars})
    ## @deftypefnx {timetable} {@var{G} =} groupsummary (@var{tt}, @var{groupvars}, @var{method})
    ## @deftypefnx {timetable} {@var{G} =} groupsummary (@var{tt}, @var{groupvars}, @var{method}, @var{datavars})
    ## @deftypefnx {timetable} {@var{G} =} groupsummary (@var{tt}, @var{groupvars}, @var{groupbins}, @dots{})
    ## @deftypefnx {timetable} {@var{G} =} groupsummary (@dots{}, @var{Name}, @var{Value})
    ##
    ## Summarise the variables of a timetable group by group.
    ##
    ## @code{@var{G} = groupsummary (@var{tt}, @var{groupvars})} groups the
    ## rows of @var{tt} by the variables named in @var{groupvars} and returns
    ## a @code{table} with one row per group, carrying the grouping variables
    ## and a @qcode{GroupCount} variable.  The result is a table and not a
    ## timetable: its rows describe groups rather than instants, so there is
    ## nothing left for row times to label.
    ##
    ## @var{groupvars} names one or more variables, or the row dimension name,
    ## which groups by the row times themselves.
    ##
    ## @code{@var{G} = groupsummary (@var{tt}, @var{groupvars}, @var{method})}
    ## also applies @var{method} to each data variable of each group, adding
    ## one variable per method and data variable named for both, as in
    ## @qcode{mean_Speed}.  @var{method} is one of @qcode{'mean'},
    ## @qcode{'sum'}, @qcode{'min'}, @qcode{'max'}, @qcode{'range'},
    ## @qcode{'median'}, @qcode{'mode'}, @qcode{'var'}, @qcode{'std'},
    ## @qcode{'nummissing'}, @qcode{'nnz'} and @qcode{'numunique'}, or
    ## @qcode{'all'} for every one of them in that order, or a function handle,
    ## or a cell array of any of these.  A name may be abbreviated to any
    ## unambiguous prefix.  @qcode{'std'} and @qcode{'var'} are not defined on
    ## an integer variable and refuse one.
    ##
    ## @code{@var{G} = groupsummary (@var{tt}, @var{groupvars}, @var{method},
    ## @var{datavars})} summarises only the variables named in @var{datavars}.
    ## By default every variable that is not a grouping variable is used.
    ##
    ## @code{@var{G} = groupsummary (@var{tt}, @var{groupvars},
    ## @var{groupbins}, @dots{})} bins the grouping variables before grouping,
    ## @var{groupbins} being a bin count, a vector of edges, or a time unit for
    ## a datetime or duration variable.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'IncludeMissingGroups'}
    ## A logical scalar.  When @code{true} (the default) rows whose grouping
    ## value is missing form a group of their own, sorted last.
    ##
    ## @item @qcode{'IncludeEmptyGroups'}
    ## A logical scalar.  When @code{true} the unused categories of a
    ## categorical or binned grouping variable are reported as groups with a
    ## count of zero.  It defaults to @code{false}.
    ##
    ## @item @qcode{'IncludedEdge'}
    ## Which edge of a bin is included, @qcode{'left'} (the default) or
    ## @qcode{'right'}.  It applies only where @var{groupbins} was given.
    ## @end table
    ##
    ## @end deftypefn
    function G = groupsummary (tt, groupvars, varargin)
      if (nargin < 2)
        error ("timetable.groupsummary: too few input arguments.");
      endif
      [G, errmsg] = groupsummaryResult (tt, groupvars, varargin);
      if (! isempty (errmsg))
        error ("timetable.groupsummary: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{G} =} groupfilter (@var{tt}, @var{groupvars}, @var{method})
    ## @deftypefnx {timetable} {@var{G} =} groupfilter (@var{tt}, @var{groupvars}, @var{method}, @var{datavars})
    ## @deftypefnx {timetable} {@var{G} =} groupfilter (@var{tt}, @var{groupvars}, @var{groupbins}, @var{method}, @dots{})
    ## @deftypefnx {timetable} {@var{G} =} groupfilter (@dots{}, @qcode{'IncludedEdge'}, @var{edge})
    ##
    ## Keep the rows of a timetable whose group passes a test.
    ##
    ## @code{@var{G} = groupfilter (@var{tt}, @var{groupvars}, @var{method})}
    ## groups the rows of @var{tt} by the variables named in @var{groupvars},
    ## applies the function handle @var{method} to each data variable of each
    ## group, and returns the rows of the groups it accepted.  @var{method}
    ## receives the values of one variable across the rows of one group and
    ## answers with a logical scalar, keeping or dropping the whole group, or
    ## with one logical per row of the group, keeping those rows.  The rows
    ## that survive keep their order and their row times.
    ##
    ## @var{groupvars} names one or more variables, or the row dimension name,
    ## which groups by the row times themselves.
    ##
    ## @code{@var{G} = groupfilter (@var{tt}, @var{groupvars}, @var{method},
    ## @var{datavars})} applies @var{method} only to the variables named in
    ## @var{datavars}.  By default every variable that is not a grouping
    ## variable is used, and a row is kept only where every one of them
    ## accepts it.
    ##
    ## @code{@var{G} = groupfilter (@var{tt}, @var{groupvars},
    ## @var{groupbins}, @var{method}, @dots{})} bins the grouping variables
    ## before grouping, @var{groupbins} being a bin count, a vector of edges,
    ## or a time unit for a datetime or duration variable.  The
    ## @qcode{'IncludedEdge'} option then says which edge of a bin is
    ## included, @qcode{'left'} (the default) or @qcode{'right'}.
    ##
    ## A duration is binned by the units that have a fixed length of their
    ## own, @qcode{'second'}, @qcode{'minute'}, @qcode{'hour'},
    ## @qcode{'day'} and @qcode{'year'}; a week, a month and a quarter have
    ## none and are refused.  A narrow bin over a wide span asks for more
    ## bins than a @code{categorical} can name, and the call is refused
    ## rather than answered; MATLAB stops at 65536 bins there and returns a
    ## grid that does not reach the end of the span.
    ##
    ## @end deftypefn
    function G = groupfilter (tt, groupvars, varargin)
      if (nargin < 3)
        error ("timetable.groupfilter: too few input arguments.");
      endif
      [G, errmsg] = groupfilterResult (tt, groupvars, varargin);
      if (! isempty (errmsg))
        error ("timetable.groupfilter: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tt2} =} stack (@var{tt}, @var{vars})
    ## @deftypefnx {timetable} {@var{tt2} =} stack (@var{tt}, @var{vars}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{tt2}, @var{index}] =} stack (@dots{})
    ##
    ## Stack several variables of a timetable into one.
    ##
    ## @code{@var{tt2} = stack (@var{tt}, @var{vars})} replaces the variables
    ## named in @var{vars} with a single variable holding their values one
    ## under the other, and an indicator variable naming which of them each
    ## value came from.  Every other variable is carried along, repeated once
    ## per stacked variable, and so is the row time of the row it came from:
    ## a timetable of two rows stacking two variables has four rows and two
    ## pairs of equal row times, which generally makes it irregular.
    ##
    ## @var{vars} names the variables to stack.  A cell array of variable
    ## references stacks several groups at once, one new variable per group,
    ## each group holding the same number of variables.  The stacked variables
    ## are joined as @code{table2array} joins them, and must each have one
    ## column; variables that cannot join are refused.
    ##
    ## @code{[@var{tt2}, @var{index}] = stack (@dots{})} also returns
    ## @var{index}, naming the row of @var{tt} each row of @var{tt2} came
    ## from.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'ConstantVariables'}
    ## The variables carried along unstacked.  By default every variable that
    ## is not being stacked is carried.
    ##
    ## @item @qcode{'NewDataVariableName'}
    ## The name of the stacked variable, one per group.  By default the names
    ## of the stacked variables are joined with underscores.
    ##
    ## @item @qcode{'IndexVariableName'}
    ## The name of the indicator variable.  By default it is the name of the
    ## stacked variable followed by @qcode{_Indicator}.
    ## @end table
    ##
    ## @seealso{timetable}
    ## @end deftypefn
    function [tt2, index] = stack (tt, vars, varargin)
      if (nargin < 2)
        vars = [];
      endif
      [tt2, index, errmsg] = stackResult (tt, vars, varargin);
      if (! isempty (errmsg))
        error ("timetable.stack: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tbl} =} rows2vars (@var{tt})
    ## @deftypefnx {timetable} {@var{tbl} =} rows2vars (@var{tt}, @var{Name}, @var{Value})
    ##
    ## Turn the rows of a timetable into variables.
    ##
    ## @code{@var{tbl} = rows2vars (@var{tt})} returns a @code{table} whose
    ## rows are the variables of @var{tt} and whose variables are its rows.
    ## The first variable, @qcode{OriginalVariableNames}, names the variables
    ## of @var{tt}; the rest are named for the row times they came from,
    ## rendered as the timetable displays them and made into valid names, and
    ## the second dimension of the result takes the name of the row dimension.
    ##
    ## The result is a table and not a timetable: its rows are variables and
    ## there is no longer a time to label them by.
    ##
    ## Where the variables are not all of one type the result holds cell
    ## arrays, every value being wrapped so that one variable can carry them
    ## all.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'DataVariables'}
    ## The variables of @var{tt} that become rows.  By default all of them do.
    ##
    ## @item @qcode{'VariableNamesSource'}
    ## A variable of @var{tt} whose values name the new variables instead of
    ## the row times.  A repeated name is numbered rather than refused, and
    ## the second dimension of the result takes the name of that variable.
    ##
    ## @item @qcode{'VariableNamingRule'}
    ## @qcode{'modify'} (the default) makes each new name a valid identifier;
    ## @qcode{'preserve'} keeps it as it is.
    ## @end table
    ##
    ## @end deftypefn
    function tbl = rows2vars (tt, varargin)
      [tbl, errmsg] = rows2varsResult (tt, varargin);
      if (! isempty (errmsg))
        error ("timetable.rows2vars: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttC} =} join (@var{ttL}, @var{tblR})
    ## @deftypefnx {timetable} {@var{ttC} =} join (@var{ttL}, @var{tblR}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{ttC}, @var{index}] =} join (@dots{})
    ##
    ## Join a timetable with another tabular object.
    ##
    ## @code{@var{ttC} = join (@var{ttL}, @var{tblR})} returns a timetable
    ## with every row of @var{ttL}, its row times kept, and beside it the row
    ## of @var{tblR} whose key matches.  The right operand contributes
    ## variables only, so the result is a timetable exactly as long as
    ## @var{ttL}.
    ##
    ## The key must name a row of @var{tblR} for every row of @var{ttL}, and
    ## the keys of @var{tblR} must be unique.  With no key named, two
    ## timetables join on their row times; a timetable and a table have no
    ## key in common unless one is named, since the row times are not a
    ## variable.
    ##
    ## @code{[@var{ttC}, @var{index}] = join (@dots{})} also returns
    ## @var{index}, naming the row of @var{tblR} each row took.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'Keys'}
    ## The variables to match on, named on both sides.  The row dimension name
    ## names the row times.
    ##
    ## @item @qcode{'LeftKeys'}, @qcode{'RightKeys'}
    ## The variables to match on, named separately for each side and given
    ## together.  They must name the same number of keys.
    ##
    ## @item @qcode{'LeftVariables'}, @qcode{'RightVariables'}
    ## The variables each side contributes.  By default the left contributes
    ## all of its own and the right all but its keys.
    ##
    ## @item @qcode{'KeepOneCopy'}
    ## Variables that both sides carry and only the left contributes.
    ## @end table
    ##
    ## A variable name carried by both sides and contributed by both is
    ## suffixed with the caller's own name for each operand, falling back to
    ## @qcode{_left} and @qcode{_right}.
    ##
    ## Where an operand is an @code{eventtable}, or carries one on its
    ## @qcode{Events} property, the result is an event table too and the
    ## operands' event tables are merged: an outer join keyed on the event
    ## times and every variable the two share, ordered by those keys.  The
    ## three properties saying which variables describe the events must
    ## agree, and the operation is refused where they do not.
    ##
    ## @end deftypefn
    function [ttC, index] = join (ttL, tblR, varargin)
      if (nargin < 2)
        error ("timetable.join: too few input arguments.");
      endif
      ## The caller's own names for the operands are read here, before the
      ## shared body, which cannot see them.
      [ttC, index, errmsg] = joinResult (ttL, tblR, varargin, ...
                                         inputname (1), inputname (2));
      if (! isempty (errmsg))
        error ("timetable.join: %s", errmsg);
      endif
      [ttC, errmsg] = carryEvents (ttC, {ttL, tblR});
      if (! isempty (errmsg))
        error ("timetable.join: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttC} =} innerjoin (@var{ttL}, @var{tblR})
    ## @deftypefnx {timetable} {@var{ttC} =} innerjoin (@var{ttL}, @var{tblR}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{ttC}, @var{iL}, @var{iR}] =} innerjoin (@dots{})
    ##
    ## Join a timetable with another tabular object, keeping matched rows.
    ##
    ## @code{@var{ttC} = innerjoin (@var{ttL}, @var{tblR})} returns a
    ## timetable holding one row for every pair of rows of @var{ttL} and
    ## @var{tblR} whose keys match, in key order.  Each row carries the row
    ## time of the row of @var{ttL} it came from, so a key matched more than
    ## once repeats its row time and the result is generally irregular.
    ##
    ## With no key named, two timetables join on their row times; a timetable
    ## and a table have no key in common unless one is named, since the row
    ## times are not a variable.
    ##
    ## @code{[@var{ttC}, @var{iL}, @var{iR}] = innerjoin (@dots{})} also
    ## returns the rows of @var{ttL} and of @var{tblR} each row came from.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'Keys'}
    ## The variables to match on, named on both sides.  The row dimension name
    ## names the row times.
    ##
    ## @item @qcode{'LeftKeys'}, @qcode{'RightKeys'}
    ## The variables to match on, named separately for each side and given
    ## together.
    ##
    ## @item @qcode{'LeftVariables'}, @qcode{'RightVariables'}
    ## The variables each side contributes.  By default the left contributes
    ## all of its own and the right all but its keys.
    ## @end table
    ##
    ## Where an operand is an @code{eventtable}, or carries one on its
    ## @qcode{Events} property, the result is an event table too and the
    ## operands' event tables are merged: an outer join keyed on the event
    ## times and every variable the two share, ordered by those keys.  The
    ## three properties saying which variables describe the events must
    ## agree, and the operation is refused where they do not.
    ##
    ## @end deftypefn
    function [ttC, iL, iR] = innerjoin (ttL, tblR, varargin)
      if (nargin < 2)
        error ("timetable.innerjoin: too few input arguments.");
      endif
      [ttC, iL, iR, errmsg] = innerjoinResult (ttL, tblR, varargin, ...
                                               inputname (1), inputname (2));
      if (! isempty (errmsg))
        error ("timetable.innerjoin: %s", errmsg);
      endif
      [ttC, errmsg] = carryEvents (ttC, {ttL, tblR});
      if (! isempty (errmsg))
        error ("timetable.innerjoin: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttC} =} outerjoin (@var{ttL}, @var{tblR})
    ## @deftypefnx {timetable} {@var{ttC} =} outerjoin (@var{ttL}, @var{tblR}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{ttC}, @var{iL}, @var{iR}] =} outerjoin (@dots{})
    ##
    ## Join a timetable with another tabular object, keeping unmatched rows.
    ##
    ## @code{@var{ttC} = outerjoin (@var{ttL}, @var{tblR})} returns a
    ## timetable holding one row for every pair of rows of @var{ttL} and
    ## @var{tblR} whose keys match, and one for every row of either that
    ## matched nothing, its variables from the other side filled with missing
    ## values.  A row that came from a row of @var{ttL} carries its row time;
    ## a row that matched nothing on the left has none of its own.
    ##
    ## With no key named, two timetables join on their row times; a timetable
    ## and a table have no key in common unless one is named.
    ##
    ## @code{[@var{ttC}, @var{iL}, @var{iR}] = outerjoin (@dots{})} also
    ## returns the rows of @var{ttL} and of @var{tblR} each row came from,
    ## @code{0} where it came from neither.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'Keys'}, @qcode{'LeftKeys'}, @qcode{'RightKeys'}
    ## The variables to match on.  The row dimension name names the row times.
    ##
    ## @item @qcode{'LeftVariables'}, @qcode{'RightVariables'}
    ## The variables each side contributes.  By default each contributes all
    ## of its own, keys included.
    ##
    ## @item @qcode{'Type'}
    ## @qcode{'full'} (the default) keeps the unmatched rows of both sides,
    ## @qcode{'left'} and @qcode{'right'} only those of the side named.
    ##
    ## @item @qcode{'MergeKeys'}
    ## A logical scalar.  When @code{true} each pair of keys becomes a single
    ## variable in the left one's position, taking its value from whichever
    ## side had a row.
    ## @end table
    ##
    ## Where an operand is an @code{eventtable}, or carries one on its
    ## @qcode{Events} property, the result is an event table too and the
    ## operands' event tables are merged: an outer join keyed on the event
    ## times and every variable the two share, ordered by those keys.  The
    ## three properties saying which variables describe the events must
    ## agree, and the operation is refused where they do not.
    ##
    ## @end deftypefn
    function [ttC, iL, iR] = outerjoin (ttL, tblR, varargin)
      if (nargin < 2)
        error ("timetable.outerjoin: too few input arguments.");
      endif
      [ttC, iL, iR, errmsg] = outerjoinResult (ttL, tblR, varargin, ...
                                               inputname (1), inputname (2));
      if (! isempty (errmsg))
        error ("timetable.outerjoin: %s", errmsg);
      endif
      [ttC, errmsg] = carryEvents (ttC, {ttL, tblR});
      if (! isempty (errmsg))
        error ("timetable.outerjoin: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{tt2} =} inner2outer (@var{tt})
    ##
    ## Turn the nesting of a timetable inside out.
    ##
    ## @code{@var{tt2} = inner2outer (@var{tt})} returns a timetable whose
    ## variables are named for the variables of the tables nested inside
    ## @var{tt}, each holding a nested table named for the variables of
    ## @var{tt} that held them.  The rows and their row times are untouched:
    ## only the nesting is turned inside out.
    ##
    ## An inner variable name held by one nested table alone becomes a plain
    ## variable rather than a nested one.  A timetable holding nothing nested
    ## is returned as it is.
    ##
    ## @seealso{timetable}
    ## @end deftypefn
    function tt2 = inner2outer (tt)
      [tt2, errmsg] = inner2outerResult (tt);
      if (! isempty (errmsg))
        error ("timetable.inner2outer: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{G} =} findgroups (@var{tt})
    ## @deftypefnx {timetable} {[@var{G}, @var{TID}] =} findgroups (@var{tt})
    ##
    ## Number the groups the rows of a timetable fall into.
    ##
    ## @code{@var{G} = findgroups (@var{tt})} returns a column of group
    ## numbers, one per row of @var{tt}, numbering the distinct combinations
    ## of its variables in sorted order.  A row holding a missing value in any
    ## variable belongs to no group and is numbered @code{NaN}.
    ##
    ## The row times take no part: a timetable groups by its variables, as a
    ## table does.
    ##
    ## @code{[@var{G}, @var{TID}] = findgroups (@var{tt})} also returns a
    ## @code{table} with one row per group, holding the combination of values
    ## that defines it.  It is a table and not a timetable, its rows being
    ## groups rather than instants.
    ##
    ## @seealso{splitapply, timetable}
    ## @end deftypefn
    function [G, TID] = findgroups (tt)
      if (nargin != 1)
        error ("timetable.findgroups: too few input arguments.");
      endif
      [G, TID, errmsg] = findgroupsResult (tt);
      if (! isempty (errmsg))
        error ("timetable.findgroups: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{Y} =} splitapply (@var{func}, @var{tt}, @var{G})
    ## @deftypefnx {timetable} {[@var{Y1}, @dots{}] =} splitapply (@var{func}, @var{tt}, @var{G})
    ##
    ## Apply a function to each group of rows of a timetable.
    ##
    ## @code{@var{Y} = splitapply (@var{func}, @var{tt}, @var{G})} splits the
    ## rows of @var{tt} into the groups the numbers in @var{G} name, calls
    ## @var{func} once per group with one argument per variable holding that
    ## group's rows, and stacks the results.  @var{G} holds one number per row
    ## of @var{tt}, as @code{findgroups} returns; a row numbered @code{NaN}
    ## belongs to no group and is left out.
    ##
    ## The row times take no part: @var{func} receives the variables alone.
    ##
    ## @code{[@var{Y1}, @dots{}] = splitapply (@dots{})} asks @var{func} for as
    ## many outputs as are requested and stacks each of them.
    ##
    ## @seealso{findgroups, timetable}
    ## @end deftypefn
    function varargout = splitapply (func, tt, G)
      if (nargin != 3)
        error ("timetable.splitapply: too few input arguments.");
      endif
      nout = max (nargout, 1);
      [results, N, errmsg] = splitapplyResult (tt, func, G, nout);
      if (! isempty (errmsg))
        error ("timetable.splitapply: %s", errmsg);
      endif
      varargout = cell (1, nout);
      for k = 1:nout
        varargout{k} = vertcat (results{:,k});
      endfor
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tt2} =} unstack (@var{tt}, @var{vars}, @var{ivar})
    ## @deftypefnx {timetable} {@var{tt2} =} unstack (@var{tt}, @var{vars}, @var{ivar}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{tt2}, @var{index}] =} unstack (@dots{})
    ##
    ## Spread one variable of a timetable across several.
    ##
    ## @code{@var{tt2} = unstack (@var{tt}, @var{vars}, @var{ivar})} replaces
    ## the variable named in @var{vars} with one variable per distinct value
    ## of the indicator variable @var{ivar}, each holding the values that
    ## carried that indicator.  Rows sharing a group become one row.
    ##
    ## The row times group: with no @qcode{'GroupingVariables'} given, one row
    ## comes back per distinct row time, so @var{tt2} is a timetable carrying
    ## those times.  A group that has no value for an indicator is filled with
    ## a missing value.
    ##
    ## @code{[@var{tt2}, @var{index}] = unstack (@dots{})} also returns
    ## @var{index}, naming a row of @var{tt} in each group.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'GroupingVariables'}
    ## The variables whose combinations define the rows of the result,
    ## alongside the row times.
    ##
    ## @item @qcode{'ConstantVariables'}
    ## The variables carried along unchanged, taken from one row of each group.
    ##
    ## @item @qcode{'NewDataVariableNames'}
    ## The names of the new variables, one per distinct indicator value.
    ##
    ## @item @qcode{'AggregationFunction'}
    ## The function applied where a group holds several values for one
    ## indicator.  By default numeric data are summed and everything else must
    ## be unique within its group.
    ##
    ## @item @qcode{'VariableNamingRule'}
    ## @qcode{'modify'} (the default) makes each new name a valid identifier;
    ## @qcode{'preserve'} keeps it as it is.
    ## @end table
    ##
    ## @seealso{timetable.stack, timetable}
    ## @end deftypefn
    function [tt2, index] = unstack (tt, vars, ivar, varargin)
      if (nargin < 3)
        vars = [];
        ivar = [];
      endif
      [tt2, index, errmsg] = unstackResult (tt, vars, ivar, varargin);
      if (! isempty (errmsg))
        error ("timetable.unstack: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{P} =} pivot (@var{tt}, @var{Name}, @var{Value}, @dots{})
    ##
    ## Summarise a timetable across two grouping dimensions.
    ##
    ## @code{@var{P} = pivot (@var{tt}, @qcode{'Rows'}, @var{rowvars},
    ## @qcode{'Columns'}, @var{colvars})} groups the rows of @var{tt} by
    ## @var{rowvars} down the page and by @var{colvars} across it, and returns
    ## a @code{table} holding one row per row group and one variable per
    ## column group.  At least one of the two must be given.
    ##
    ## Either may name the row dimension, which groups by the row times: as
    ## @qcode{'Rows'} they become a variable of the result, and as
    ## @qcode{'Columns'} they name its variables.  The result is a table and
    ## not a timetable, its rows and columns being groups rather than
    ## instants.
    ##
    ## With no @qcode{'DataVariable'} the cells count the rows of each group;
    ## with one they summarise its values, by @qcode{'Method'}, which defaults
    ## to summing them.
    ##
    ## The following @var{Name}/@var{Value} pairs are accepted:
    ##
    ## @table @asis
    ## @item @qcode{'Rows'}, @qcode{'Columns'}
    ## The variables grouping down the page and across it, or the row
    ## dimension name.
    ##
    ## @item @qcode{'DataVariable'}
    ## The variable summarised in each cell.
    ##
    ## @item @qcode{'Method'}
    ## The summary applied to each cell, a method name or a function handle.
    ##
    ## @item @qcode{'RowsBinMethod'}, @qcode{'ColumnsBinMethod'}
    ## Binning applied to the grouping variables before grouping, with
    ## @qcode{'IncludedEdge'} saying which edge of a bin is included.
    ##
    ## @item @qcode{'IncludeMissingGroups'}, @qcode{'IncludeEmptyGroups'}
    ## Whether a group of missing values, and whether an unused category, are
    ## reported.
    ##
    ## @item @qcode{'IncludeTotals'}
    ## Whether a marginal row and column are added, labelled
    ## @qcode{Overall_<method>}.
    ##
    ## @item @qcode{'RowLabelPlacement'}
    ## Whether the row groups become a variable of the result or its row
    ## names.
    ##
    ## @item @qcode{'OutputFormat'}
    ## @qcode{'flat'} (the default) or @qcode{'nested'}, which groups the data
    ## variables into nested tables by the column hierarchy.
    ## @end table
    ##
    ## @seealso{groupsummary, timetable}
    ## @end deftypefn
    function P = pivot (tt, varargin)
      [P, errmsg] = pivotResult (tt, varargin);
      if (! isempty (errmsg))
        error ("timetable.pivot: %s", errmsg);
      endif
    endfunction

  endmethods

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} retime (@var{ttA}, @var{newTimes})
    ## @deftypefnx {timetable} {@var{ttB} =} retime (@var{ttA}, @var{newTimeStep})
    ## @deftypefnx {timetable} {@var{ttB} =} retime (@dots{}, @var{method})
    ## @deftypefnx {timetable} {@var{ttB} =} retime (@dots{}, @var{Name}, @var{Value})
    ##
    ## Resample a timetable onto new row times.
    ##
    ## @code{@var{ttB} = retime (@var{ttA}, @var{newTimes})} returns a
    ## timetable whose rows sit at @var{newTimes}, a @code{datetime} or
    ## @code{duration} vector of the same kind as the row times of
    ## @var{ttA}, sorted and without repeats.
    ##
    ## @code{@var{ttB} = retime (@var{ttA}, @var{newTimeStep})} builds those
    ## times instead from a time unit, one of @qcode{'secondly'},
    ## @qcode{'minutely'}, @qcode{'hourly'}, @qcode{'daily'},
    ## @qcode{'weekly'}, @qcode{'monthly'}, @qcode{'quarterly'} and
    ## @qcode{'yearly'}.  The grid starts at the unit's own boundary at or
    ## before the first row time.  A filling method reads the times as sample
    ## points and runs the grid to the first boundary at or after the last row
    ## time, so three hours of data retimed @qcode{'daily'} spans two days; an
    ## aggregating method reads them as bins and stops at the bin holding the
    ## last row time, so the same three hours give one day.  Weeks begin on
    ## Sunday.  A @code{duration} row time carries no calendar, so a unit
    ## measures it only where a @code{duration} counts in that unit:
    ## @qcode{'secondly'}, @qcode{'minutely'}, @qcode{'hourly'},
    ## @qcode{'daily'} and @qcode{'yearly'} are taken and @qcode{'weekly'},
    ## @qcode{'monthly'} and @qcode{'quarterly'} are refused.
    ##
    ## @code{@var{ttB} = retime (@var{ttA}, @qcode{'regular'}, @dots{})}
    ## builds a grid from the first row time in steps of the
    ## @qcode{'TimeStep'} or @qcode{'SampleRate'} given after it, exactly one
    ## of which is required.  @qcode{'SampleRate'} is in hertz.  It is bounded
    ## by the same rule.
    ##
    ## @var{method} says how a row that the old times do not carry takes its
    ## value.  @qcode{'fillwithmissing'} leaves it missing, a character
    ## variable blank, where MATLAB puts @code{char (0)}, and a logical or
    ## cell variable, which has no missing value, is refused;
    ## @qcode{'previous'}, @qcode{'next'} and @qcode{'nearest'} copy a
    ## neighbouring value; and @qcode{'linear'}, @qcode{'spline'},
    ## @qcode{'pchip'} and @qcode{'makima'} interpolate, which restricts the
    ## timetable to numeric, @code{datetime} and @code{duration} variables.
    ## @qcode{'default'}, which is also what no method at all means, reads
    ## @qcode{VariableContinuity} and treats a @qcode{'continuous'} variable
    ## as @qcode{'linear'}, a @qcode{'step'} one as @qcode{'previous'}, and
    ## an @qcode{'unset'} or @qcode{'event'} one as
    ## @qcode{'fillwithmissing'}.
    ##
    ## @var{method} may instead aggregate the rows the target times gather
    ## into each bin, as @qcode{'sum'}, @qcode{'prod'}, @qcode{'mean'},
    ## @qcode{'median'}, @qcode{'mode'}, @qcode{'min'}, @qcode{'max'},
    ## @qcode{'count'}, @qcode{'firstvalue'} or @qcode{'lastvalue'}, or as a
    ## function handle taking the rows of one bin and returning a single row.
    ## A bin holding no row answers 0 for @qcode{'sum'}, 1 for
    ## @qcode{'prod'}, 0 for @qcode{'count'} and missing for the rest, and a
    ## function handle is called on it too, with an empty slice of the
    ## variable's own type.  Every method but @qcode{'count'},
    ## @qcode{'firstvalue'} and @qcode{'lastvalue'} needs a numeric,
    ## @code{logical}, @code{datetime} or @code{duration} variable.
    ##
    ## @qcode{'IncludedEdge'} says which edge of a bin belongs to it,
    ## @qcode{'left'} by default, under which the last bin runs on past the
    ## last target time; @qcode{'right'} instead lets the first bin run back
    ## before the first.  A grid built from a unit or a step moves with it:
    ## closed on the right it starts at the first bin that can hold a row and
    ## ends one unit past the last row time.  It is read only by an
    ## aggregating method.
    ##
    ## An option the chosen method cannot use is @strong{warned about and
    ## ignored} rather than dropped in silence, once per call.  MATLAB says
    ## nothing in that case.
    ##
    ## An aggregation reads the row times as bins rather than as sample
    ## points, so it accepts row times that repeat and row times out of
    ## order, both of which the other methods refuse.
    ##
    ## @qcode{'fillwithconstant'} gives every added row the value of
    ## @qcode{'Constant'}, which is required with it and must be a value of
    ## the variable's own kind: a number for a numeric or @code{logical}
    ## variable, a @code{duration} for a @code{duration} one, and text for a
    ## @code{string} or a @code{categorical} one, where a name the variable
    ## does not yet carry is added to its categories.  A number standing for
    ## a @code{duration} or for text is refused rather than read as days or
    ## as digits.  Needing no missing value of its own, it serves a variable
    ## that has none.
    ##
    ## @qcode{'EndValues'} says what a target time outside the span of the
    ## old ones takes, either @qcode{'extrap'} or a constant.  It is
    ## @qcode{'extrap'} by default, under which @qcode{'linear'} and the
    ## interpolating methods extrapolate and the neighbouring methods carry
    ## the nearest known value outward.
    ##
    ## @strong{A value that was missing before the call is a gap like any
    ## other} and is filled with them: a row the new times keep is resampled
    ## along with the rest, so @qcode{'previous'} gives it the last value
    ## that was not missing rather than the missing value it held.  Only
    ## @qcode{'fillwithmissing'} leaves such a value alone.
    ##
    ## Every property of the timetable survives, @qcode{VariableUnits},
    ## @qcode{VariableDescriptions} and @qcode{VariableContinuity} included,
    ## and the result carries the time step its new row times imply.
    ##
    ## @seealso{timetable, timetable.isregular, timetable.fillmissing,
    ## timetable.synchronize}
    ## @end deftypefn
    function tt = retime (this, varargin)
      [tt, errmsg, warns] = retimeResult (this, varargin);
      for k = 1:numel (warns)
        warning ("timetable.retime: %s", warns{k});
      endfor
      if (! isempty (errmsg))
        error ("timetable.retime: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{ttB} =} lag (@var{ttA})
    ## @deftypefnx {timetable} {@var{ttB} =} lag (@var{ttA}, @var{n})
    ##
    ## Shift the data of a timetable along its own row times.
    ##
    ## @code{@var{ttB} = lag (@var{ttA})} moves every value one row later,
    ## leaving the first row missing and dropping what fell off the end.
    ## The row times themselves do not move, so the values arrive against
    ## later times than the ones they were recorded at.
    ##
    ## @var{n} says how far, as a whole number of rows, as a
    ## @code{duration} that must be a multiple of the time step, or as a
    ## @code{calendarDuration} whose unit the timetable must be regular in.
    ## A negative @var{n} moves the values earlier instead, and a lag past
    ## the height of the timetable leaves every row missing.
    ##
    ## The timetable must be @strong{regular}: a shift by rows only means
    ## anything when the rows are evenly spaced, and a timetable of one row
    ## or of none is not regular.
    ##
    ## A row left with no value takes the missing value of its variable's
    ## own type, which for a @code{logical} variable is @code{false} and for
    ## a character one a space, neither type having a missing value of its
    ## own.  Every property of the timetable survives.
    ##
    ## @seealso{timetable.retime, timetable.synchronize, timetable.isregular,
    ## timetable}
    ## @end deftypefn
    function tt = lag (this, n)
      if (nargin < 2)
        n = 1;
      endif
      [tt, errmsg] = lagResult (this, n);
      if (! isempty (errmsg))
        error ("timetable.lag: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tt} =} synchronize (@var{tt1}, @var{tt2})
    ## @deftypefnx {timetable} {@var{tt} =} synchronize (@var{tt1}, @dots{}, @var{ttN})
    ## @deftypefnx {timetable} {@var{tt} =} synchronize (@dots{}, @var{newTimes})
    ## @deftypefnx {timetable} {@var{tt} =} synchronize (@dots{}, @var{method})
    ## @deftypefnx {timetable} {@var{tt} =} synchronize (@dots{}, @var{Name}, @var{Value})
    ##
    ## Put several timetables on one set of row times and set them side by
    ## side.
    ##
    ## @code{@var{tt} = synchronize (@var{tt1}, @var{tt2})} returns a
    ## timetable holding the variables of both, at every row time either of
    ## them carries.  Any number of timetables may be given, and they must
    ## all have row times of the same type.
    ##
    ## @var{newTimes} says where the rows of the answer sit.  It is a
    ## @code{datetime} or @code{duration} vector, one of the time units
    ## @code{retime} takes, @qcode{'regular'} with a @qcode{'TimeStep'} or a
    ## @qcode{'SampleRate'}, or one of:
    ##
    ## @table @asis
    ## @item @qcode{'union'}
    ## Every time any of them carries.  This is the default.
    ##
    ## @item @qcode{'intersection'}
    ## Only the times every one of them carries.
    ##
    ## @item @qcode{'commonrange'}
    ## Every time any of them carries that lies within the span they all
    ## cover.
    ##
    ## @item @qcode{'first'}, @qcode{'last'}
    ## The row times of the first or of the last timetable given.
    ## @end table
    ##
    ## A timetable with no rows says nothing about where the answer should
    ## sit and takes no part in choosing.
    ##
    ## @var{method} and the options are @code{retime}'s, and one method
    ## serves every timetable: a method for each is not accepted.
    ##
    ## Two timetables carrying a variable of the same name have both of them
    ## renamed for the timetable they came from, so @var{a} from @var{tt1}
    ## and @var{tt2} become @code{a_tt1} and @code{a_tt2}.  An operand that
    ## is an expression rather than a variable is known by its place in the
    ## call.  Operands with the same name, as a timetable synchronized with
    ## itself, number the later names (@code{a_tt}, @code{a_tt_1}), as in
    ## MATLAB.
    ##
    ## Where an operand is an @code{eventtable}, or carries one on its
    ## @qcode{Events} property, the result is an event table too and the
    ## operands' event tables are merged: an outer join keyed on the event
    ## times and every variable the two share, ordered by those keys.  The
    ## three properties saying which variables describe the events must
    ## agree, and the operation is refused where they do not.
    ##
    ## @seealso{timetable.retime, timetable, horzcat, timetable.isregular}
    ## @end deftypefn
    function tt = synchronize (varargin)
      names = cell (1, numel (varargin));
      for k = 1:numel (varargin)
        names{k} = inputname (k);
      endfor
      [tt, errmsg, warns] = synchronizeResult (varargin{1}, varargin, names);
      for k = 1:numel (warns)
        warning ("timetable.synchronize: %s", warns{k});
      endfor
      if (! isempty (errmsg))
        error ("timetable.synchronize: %s", errmsg);
      endif
      [tt, errmsg] = carryEvents (tt, varargin);
      if (! isempty (errmsg))
        error ("timetable.synchronize: %s", errmsg);
      endif
    endfunction

  endmethods
  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{et} =} extractevents (@var{tt}, @var{rows})
    ## @deftypefnx {timetable} {@var{et} =} extractevents (@var{tt}, @var{labels})
    ## @deftypefnx {timetable} {@var{et} =} extractevents (@dots{}, @var{Name}, @var{Value})
    ## @deftypefnx {timetable} {[@var{et}, @var{tt2}] =} extractevents (@dots{})
    ##
    ## Build an event table out of the rows of a timetable.
    ##
    ## @code{@var{et} = extractevents (@var{tt}, @var{rows})} returns an
    ## @code{eventtable} whose events happen at the times of the rows
    ## @var{rows} picks out.  @var{rows} is any row subscript a timetable
    ## accepts: row numbers, a logical vector, row times, a @code{timerange},
    ## a @code{withtol} or a colon.  The events come out in the order the
    ## subscript names them and a row named twice gives two events; with no
    ## option saying otherwise the event table carries no variables at all
    ## and designates nothing.
    ##
    ## @code{@var{et} = extractevents (@var{tt}, @var{labels})} takes a
    ## @code{categorical} vector with one element per row of @var{tt} and
    ## makes an event of every row whose label is not missing, labelled by
    ## it.  Consecutive rows sharing a label are @emph{not} gathered into one
    ## interval: each row is its own instantaneous event.
    ##
    ## @code{[@var{et}, @var{tt2}] = extractevents (@dots{})} also returns
    ## @var{tt2}, a copy of @var{tt} without the variables the event table
    ## took from it.  Only variables named by @qcode{'EventDataVariables'} or
    ## by one of the three @qcode{'@dots{}Variable'} options are taken, so a
    ## call that names none leaves @var{tt2} exactly as @var{tt} was.
    ##
    ## The following @var{Name}-@var{Value} options are supported:
    ##
    ## @multitable @columnfractions 0.30 0.70
    ## @headitem @var{Name} @tab @var{Value}
    ##
    ## @item @qcode{'EventLabels'} @tab A scalar, labelling every event
    ## alike, or one value per event.  Added as a variable named
    ## @qcode{EventLabels}.
    ##
    ## @item @qcode{'EventLabelsVariable'} @tab The name of a variable of
    ## @var{tt} holding the labels.  It keeps its own name in the event
    ## table and leaves @var{tt2}.
    ##
    ## @item @qcode{'EventLengths'} @tab A @code{duration} or
    ## @code{calendarDuration}, scalar or one per event, added as a variable
    ## named @qcode{EventLengths}.
    ##
    ## @item @qcode{'EventLengthsVariable'} @tab The name of a variable of
    ## @var{tt} holding the lengths, which must be a @code{duration} or
    ## @code{calendarDuration} column.
    ##
    ## @item @qcode{'EventEnds'} @tab Scalar or one per event, of the same
    ## type as the row times, added as a variable named @qcode{EventEnds}.
    ##
    ## @item @qcode{'EventEndsVariable'} @tab The name of a variable of
    ## @var{tt} holding the end times, which must be a @code{datetime} or
    ## @code{duration} column.
    ##
    ## @item @qcode{'EventDataVariables'} @tab Variables of @var{tt} to carry
    ## into the event table as event data.  Each keeps its own name.
    ##
    ## @item @qcode{'PreserveEventVariables'} @tab A logical scalar.  When
    ## @qcode{true} the variables the event table took stay in @var{tt2} as
    ## well.  It says what to do with variables that were named, so it
    ## requires at least one option that names some.
    ##
    ## @end multitable
    ##
    ## Lengths and ends are mutually exclusive, however they are given, and
    ## so are labels given as values and labels named as a variable.  Neither
    ## labels option may be combined with the @var{labels} form, which
    ## carries its own.
    ##
    ## @seealso{eventtable, timetable.syncevents, timetable}
    ## @end deftypefn
    function [ET, TT2] = extractevents (this, arg, varargin)

      if (nargin < 2)
        error ("timetable.extractevents: too few input arguments.");
      endif

      if (mod (numel (varargin), 2) != 0)
        error (strcat ("timetable.extractevents: name-value arguments", ...
                       " must be in pairs."));
      endif

      ## Parse optional paired arguments
      optNames = {'EventLabels', 'EventLabelsVariable', 'EventLengths', ...
                  'EventLengthsVariable', 'EventEnds', 'EventEndsVariable', ...
                  'EventDataVariables', 'PreserveEventVariables'};
      dfValues = repmat ({missing}, 1, numel (optNames));
      [Labels, LabelsVar, Lengths, LengthsVar, Ends, EndsVar, DataVars, ...
       Preserve, args] = parsePairedArguments (optNames, dfValues, varargin(:));
      if (! isempty (args))
        error (strcat ("timetable.extractevents: invalid optional paired", ...
                       " argument."));
      endif

      ## A length and an end say the same thing two ways, and so do labels
      ## given as values and labels named as a variable.
      if ((wasGiven (Lengths) || wasGiven (LengthsVar))
          && (wasGiven (Ends) || wasGiven (EndsVar)))
        error (strcat ("timetable.extractevents: specify either the event", ...
                       " lengths or the event ends, but not both."));
      endif
      if (wasGiven (Labels) && wasGiven (LabelsVar))
        error (strcat ("timetable.extractevents: specify either the event", ...
                       " labels or an event labels variable, but not both."));
      endif

      ## The two forms of the second argument.  A categorical says which
      ## rows are events and what each is called at once, so it settles the
      ## labels and nothing else may.
      byLabels = iscategorical (arg);
      if (byLabels)
        if (wasGiven (Labels) || wasGiven (LabelsVar))
          error (strcat ("timetable.extractevents: event labels cannot be", ...
                         " given as well when the second input is a", ...
                         " categorical, which carries its own."));
        endif
        if (numel (arg) != height (this))
          error (strcat ("timetable.extractevents: the labels must have", ...
                         " one element per row of the timetable; got %d", ...
                         " for %d rows."), numel (arg), height (this));
        endif
        keep = ! ismissing (arg(:));
        ixRows = find (keep);
      else
        ixRows = resolveRowVarRefs (this, arg, ':');
        ixRows = validateRowIndex (this, ixRows);
        ixRows = ixRows(:);
      endif
      nev = numel (ixRows);

      ## The event table's variables, and which of the timetable's went into
      ## them.  Order follows the kinds: what the events are called, how far
      ## they run, then whatever data rides along.
      varNames = {};
      varValues = {};
      taken = [];
      lblVar = [];
      lenVar = [];
      endVar = [];

      if (byLabels)
        lab = arg(:);
        varNames{end+1} = 'EventLabels';
        varValues{end+1} = lab(ixRows);
        lblVar = 'EventLabels';
      elseif (wasGiven (Labels))
        varNames{end+1} = 'EventLabels';
        varValues{end+1} = eventOptionValue (Labels, nev, 'EventLabels');
        lblVar = 'EventLabels';
      elseif (wasGiven (LabelsVar))
        [lblVar, col, ix] = takenVariable (this, LabelsVar, ixRows, ...
                                           'EventLabelsVariable');
        varNames{end+1} = lblVar;
        varValues{end+1} = col;
        taken = [taken, ix];
      endif

      if (wasGiven (Lengths))
        varNames{end+1} = 'EventLengths';
        varValues{end+1} = eventOptionValue (Lengths, nev, 'EventLengths');
        lenVar = 'EventLengths';
      elseif (wasGiven (LengthsVar))
        [lenVar, col, ix] = takenVariable (this, LengthsVar, ixRows, ...
                                           'EventLengthsVariable');
        if (! (isduration (col) || iscalendarduration (col)))
          error (strcat ("timetable.extractevents: the variable named by", ...
                         " 'EventLengthsVariable' must be a duration or a", ...
                         " calendarDuration; '%s' is a %s."), lenVar, ...
                 class (col));
        endif
        varNames{end+1} = lenVar;
        varValues{end+1} = col;
        taken = [taken, ix];
      endif

      if (wasGiven (Ends))
        varNames{end+1} = 'EventEnds';
        varValues{end+1} = eventOptionValue (Ends, nev, 'EventEnds');
        endVar = 'EventEnds';
      elseif (wasGiven (EndsVar))
        [endVar, col, ix] = takenVariable (this, EndsVar, ixRows, ...
                                           'EventEndsVariable');
        if (! (isdatetime (col) || isduration (col)))
          error (strcat ("timetable.extractevents: the variable named by", ...
                         " 'EventEndsVariable' must be a datetime or a", ...
                         " duration; '%s' is a %s."), endVar, class (col));
        endif
        varNames{end+1} = endVar;
        varValues{end+1} = col;
        taken = [taken, ix];
      endif

      if (wasGiven (DataVars))
        ixData = resolveVarRef (this, DataVars);
        for k = 1:numel (ixData)
          col = getvar (this, ixData(k));
          varNames{end+1} = this.VariableNames{ixData(k)};
          varValues{end+1} = col(ixRows,:);
        endfor
        taken = [taken, ixData(:)'];
      endif

      ## 'PreserveEventVariables' says what becomes of the variables the
      ## event table took, so it needs a call that takes some.
      if (wasGiven (Preserve))
        if (! (islogical (Preserve) && isscalar (Preserve)))
          error (strcat ("timetable.extractevents:", ...
                         " 'PreserveEventVariables' must be a logical", ...
                         " scalar."));
        endif
        if (isempty (taken))
          error (strcat ("timetable.extractevents:", ...
                         " 'PreserveEventVariables' says what becomes of", ...
                         " the variables taken from the timetable, so at", ...
                         " least one of 'EventDataVariables',", ...
                         " 'EventLabelsVariable', 'EventLengthsVariable'", ...
                         " and 'EventEndsVariable' must be given."));
        endif
      else
        Preserve = false;
      endif

      rt = getRowLabels (this);
      ET = eventtable (timetable (rt(ixRows), varValues{:}, ...
                                  'VariableNames', varNames));
      ET.EventLabelsVariable = lblVar;
      ET.EventLengthsVariable = lenVar;
      ET.EventEndsVariable = endVar;

      if (nargout > 1)
        TT2 = this;
        if (! Preserve && ! isempty (taken))
          TT2 = subsetvars (this, setdiff (1:width (this), unique (taken)));
        endif
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tt2} =} syncevents (@var{tt})
    ## @deftypefnx {timetable} {@var{tt2} =} syncevents (@var{tt}, @var{defaultLabel})
    ## @deftypefnx {timetable} {@var{tt2} =} syncevents (@dots{}, @qcode{'EventDataVariables'}, @var{vars})
    ##
    ## Copy the attached event table's data onto the rows it covers.
    ##
    ## @code{@var{tt2} = syncevents (@var{tt})} adds the variables of the
    ## event table attached to @var{tt} as variables of @var{tt}, each row
    ## taking the values of the event covering its time.  A row no event
    ## covers takes missing values.  @var{tt} must have an event table
    ## attached.
    ##
    ## An event covers the times from its own onwards and stops short of its
    ## end, so an event beginning at 02:00 and lasting two hours covers 02:00
    ## and 03:00 but not 04:00, and an event of zero length covers nothing.
    ## An event with neither a length nor an end is an instant and covers
    ## only a row at exactly its own time.
    ##
    ## A row covered by more than one event is @emph{repeated}, once per
    ## event, which generally makes the result irregular.
    ##
    ## By default every variable of the event table is copied except the one
    ## holding the event lengths or ends, which describes the events rather
    ## than what happened.  @qcode{'EventDataVariables'} names the variables
    ## to copy instead, and replaces that default rather than adding to it,
    ## so it can ask for the lengths and can leave the labels out.
    ##
    ## @code{@var{tt2} = syncevents (@var{tt}, @var{defaultLabel})} gives
    ## @var{defaultLabel} to the rows no event covers, in place of a missing
    ## label.  It reaches the labels variable alone; every other copied
    ## variable stays missing there.
    ##
    ## A copied variable whose name @var{tt} already uses has both of them
    ## renamed, the timetable's with a @qcode{_tt} suffix and the event
    ## table's with @qcode{_et}, so neither is lost to the other.
    ##
    ## The result keeps the event table it was synchronised from.
    ##
    ## @seealso{timetable.extractevents, eventtable, timetable}
    ## @end deftypefn
    function TT2 = syncevents (this, varargin)

      [DataVars, args] = parsePairedArguments ({'EventDataVariables'}, ...
                                               {missing}, varargin(:));
      if (numel (args) > 1)
        error (strcat ("timetable.syncevents: too many input arguments;", ...
                       " only a default label may be given positionally."));
      endif
      hasDefault = (numel (args) == 1);

      ev = eventsOf (this);
      ## An attached event table with no events is still attached; it covers
      ## no row, so every row is answered as one no event reached.
      if (! isa (ev, 'eventtable'))
        error (strcat ("timetable.syncevents: the timetable has no event", ...
                       " table attached; assign one to", ...
                       " 'Properties.Events' first."));
      endif
      Pev = getProperties (ev);

      ## Which of the event table's variables are copied.  The default is
      ## everything that says what happened, which is everything but the
      ## variable saying how far the event ran.
      if (wasGiven (DataVars))
        ixCopy = resolveVarRef (ev, DataVars);
        ixCopy = ixCopy(:)';
      else
        ## At most one of the two is set, an event stating its extent once,
        ## so the name is taken from whichever it is rather than by joining
        ## a name to an empty matrix.
        extent = Pev.EventLengthsVariable;
        if (isempty (extent))
          extent = Pev.EventEndsVariable;
        endif
        ixCopy = 1:width (ev);
        if (! isempty (extent))
          ixCopy = ixCopy(! strcmp (Pev.VariableNames, extent));
        endif
      endif

      ## The span of each event.  A length or an end makes it an interval,
      ## closed on the left and open on the right; with neither it is an
      ## instant.
      evTimes = getRowLabels (ev);
      if (! isempty (Pev.EventLengthsVariable))
        evEnds = evTimes + getvar (ev, Pev.EventLengthsVariable);
      elseif (! isempty (Pev.EventEndsVariable))
        evEnds = getvar (ev, Pev.EventEndsVariable);
      else
        evEnds = [];
      endif

      ## Every row paired with each event covering it, and once with no
      ## event where none does.  The pairs are built row by row so that the
      ## result is in row order, and within a row in event order.
      rt = getRowLabels (this);
      ixRows = [];
      ixEv = [];
      for r = 1:numel (rt)
        if (isempty (evEnds))
          hit = find (evTimes == rt(r));
        else
          hit = find (evTimes <= rt(r) & rt(r) < evEnds);
        endif
        if (isempty (hit))
          ixRows = [ixRows; r];
          ixEv = [ixEv; 0];
        else
          ixRows = [ixRows; repmat(r, numel (hit), 1)];
          ixEv = [ixEv; hit(:)];
        endif
      endfor

      TT2 = subsetrows (this, ixRows);

      ## The copied columns, missing wherever the row met no event.
      [evOut, errmsg] = joinBuildSide (subsetvars (ev, ixCopy), ixEv);
      if (! isempty (errmsg))
        error ("timetable.syncevents: %s", errmsg);
      endif
      copyNames = Pev.VariableNames(ixCopy);

      ## A default label answers for the rows no event covered, and reaches
      ## the labels variable alone.
      if (hasDefault)
        lblVar = Pev.EventLabelsVariable;
        if (isempty (lblVar))
          error (strcat ("timetable.syncevents: a default label needs the", ...
                         " event table to say which of its variables holds", ...
                         " the labels; 'EventLabelsVariable' is unset."));
        endif
        k = find (strcmp (copyNames, lblVar), 1);
        if (! isempty (k))
          col = evOut.VariableValues{k};
          val = args{1};
          ## A label of another type is brought to the labels variable's own
          ## rather than assigned across it, which would leave the conversion
          ## to the core and warn about it on the way.
          if (isa (col, 'string') && ! isa (col, class (val)))
            val = string (val);
          elseif (iscell (col) && ! iscell (val))
            if (! ischar (val))
              val = char (string (val));
            endif
            val = {val};
          endif
          col(ixEv == 0,:) = val;
          evOut.VariableValues{k} = col;
        endif
      endif

      ## A name used on both sides names neither cleanly, so both move.
      clash = ismember (copyNames, TT2.VariableNames);
      if (any (clash))
        newSelf = TT2.VariableNames;
        for k = find (clash)
          j = find (strcmp (newSelf, copyNames{k}), 1);
          newSelf{j} = [newSelf{j}, '_tt'];
          copyNames{k} = [copyNames{k}, '_et'];
        endfor
        TT2.VariableNames = newSelf;
      endif

      for k = 1:numel (copyNames)
        TT2 = setvar (TT2, copyNames{k}, evOut.VariableValues{k});
      endfor
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tt} =} addprop (@var{tt}, @var{propertyNames}, @var{propertyTypes})
    ##
    ## Add custom properties to a timetable.
    ##
    ## @code{@var{tt} = addprop (@var{tt}, @var{propertyNames},
    ## @var{propertyTypes})} adds properties that carry custom metadata to the
    ## timetable @var{tt}.  @var{propertyNames} names them, as a character
    ## vector, a cell array of character vectors, or a string array, and
    ## @var{propertyTypes} says what each one describes, one per name:
    ## @qcode{'table'} for a property describing the timetable as a whole and
    ## @qcode{'variable'} for one carrying an entry per variable, which is
    ## kept in step as variables are added, removed, moved and renamed.
    ##
    ## A property is added empty; assign it through
    ## @qcode{@var{tt}.Properties.CustomProperties.@var{PropertyName}}.  The
    ## row times are not a variable and carry no entry of their own.
    ##
    ## @seealso{timetable.rmprop, timetable}
    ## @end deftypefn
    function tt = addprop (this, Names, Types)
      if (nargin < 3)
        error ("timetable.addprop: too few input arguments.");
      endif
      [tt, errmsg] = addpropResult (this, Names, Types);
      if (! isempty (errmsg))
        error ("timetable.addprop: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tt} =} rmprop (@var{tt}, @var{propertyNames})
    ##
    ## Remove custom properties from a timetable.
    ##
    ## @code{@var{tt} = rmprop (@var{tt}, @var{propertyNames})} removes the
    ## named properties carrying custom metadata from the timetable
    ## @var{tt}.  @var{propertyNames} is a character vector, a cell array of
    ## character vectors, or a string array.  A name matching no custom
    ## property is ignored rather than refused.
    ##
    ## @seealso{timetable.addprop, timetable}
    ## @end deftypefn
    function tt = rmprop (this, Names)
      if (nargin < 2)
        error ("timetable.rmprop: too few input arguments.");
      endif
      [tt, errmsg] = rmpropResult (this, Names);
      if (! isempty (errmsg))
        error ("timetable.rmprop: %s", errmsg);
      endif
    endfunction

  endmethods

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{A} =} table2array (@var{tt})
    ##
    ## Converts a timetable to an array.
    ##
    ## @code{@var{A} = table2array (@var{tt})} places the variables of
    ## @var{tt} side by side and joins them into one array @var{A}, as
    ## @code{table.table2array} joins the variables of a table.  The row
    ## times and every other property of @var{tt} are left out.
    ## @code{@var{tt}@{:,:@}} and @code{@var{tt}.Variables} return the same
    ## array.
    ##
    ## @seealso{timetable.table2cell, timetable.table2struct,
    ## timetable.timetable2table, table.table2array}
    ## @end deftypefn
    function A = table2array (this)
      A = varsAsArray (this, 'table2array');
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn {timetable} {@var{C} =} table2cell (@var{tt})
    ##
    ## Converts a timetable to a cell array.
    ##
    ## @code{@var{C} = table2cell (@var{tt})} returns a cell array @var{C} of
    ## the same size as @var{tt}, in which each cell holds one row of one
    ## variable, in the variable's own type, as @code{table.table2cell} does
    ## for a table.  The row times and every other property of @var{tt} are
    ## left out.
    ##
    ## @seealso{timetable.table2array, timetable.table2struct,
    ## timetable.timetable2table, table.table2cell}
    ## @end deftypefn
    function C = table2cell (this)
      C = varsAsCell (this, 'table2cell');
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{S} =} table2struct (@var{tt})
    ## @deftypefnx {timetable} {@var{S} =} table2struct (@var{tt}, @qcode{'ToScalar'}, @qcode{true})
    ##
    ## Converts a timetable to a scalar structure or structure array.
    ##
    ## @code{@var{S} = table2struct (@var{tt})} returns a structure array with
    ## the same fields as the variables in @var{tt}.  The length of @var{S} is
    ## the same as the height of @var{tt}.
    ##
    ## @code{@var{S} = table2struct (@var{tt}, @qcode{'ToScalar'},
    ## @qcode{true})} returns a scalar structure with the same fields as the
    ## variables in @var{tt}.  Each field has the same rows as @var{tt}.
    ##
    ## The row times and every other property of @var{tt} are left out.
    ##
    ## @seealso{timetable.table2array, timetable.table2cell,
    ## timetable.timetable2table, table.table2struct}
    ## @end deftypefn
    function S = table2struct (this, varargin)
      [S, errmsg] = table2structResult (this, varargin);
      if (! isempty (errmsg))
        error ("timetable.table2struct: %s", errmsg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tbl} =} timetable2table (@var{tt})
    ## @deftypefnx {timetable} {@var{tbl} =} timetable2table (@var{tt}, @qcode{'ConvertRowTimes'}, @var{tf})
    ##
    ## Convert a timetable to a table.
    ##
    ## @code{@var{tbl} = timetable2table (@var{tt})} converts the timetable
    ## @var{tt} to a table whose @strong{first} variable is the row times,
    ## named after the row dimension they came from.  The dimension names of
    ## the result are the defaults, @qcode{'Row'} and @qcode{'Variables'}, a
    ## table labelling its rows by name rather than by time.
    ##
    ## @code{@var{tbl} = timetable2table (@var{tt}, @qcode{'ConvertRowTimes'},
    ## @var{tf})} keeps the row times as that first variable when @var{tf} is
    ## true, which is the default, and @strong{discards them} when it is false:
    ## the result has only the variables, and the times are gone rather than
    ## kept elsewhere.
    ##
    ## An event table attached to @var{tt} is not carried across, a table having
    ## nowhere to keep one, and converting the result back with
    ## @code{table2timetable} does not bring it back.  An @code{eventtable}
    ## given here becomes a plain table like any other timetable.
    ##
    ## @seealso{table.table2timetable, array2timetable, timetable, table,
    ## eventtable}
    ## @end deftypefn
    function tbl = timetable2table (this, varargin)

      if (mod (numel (varargin), 2) != 0)
        error (strcat ("timetable.timetable2table: name-value arguments", ...
                       " must be in pairs."));
      endif

      ## Parse optional paired arguments
      [ConvertRowTimes, args] = parsePairedArguments ({'ConvertRowTimes'}, ...
                                                      {true}, varargin(:));
      if (! isempty (args))
        error ("timetable.timetable2table: invalid optional paired argument.");
      endif
      if (! (isscalar (ConvertRowTimes) && (islogical (ConvertRowTimes)
                                            || isnumeric (ConvertRowTimes))))
        error (strcat ("timetable.timetable2table: 'ConvertRowTimes' must", ...
                       " be a logical scalar."));
      endif

      ## 'Properties' is synthesised by 'subsref' and a method's dot access to
      ## its own class does not go through it, so the metadata is read off the
      ## properties themselves and the values through 'getvar'.
      varNames = this.VariableNames;
      vals = cell (1, numel (varNames));
      for i = 1:numel (varNames)
        vals{i} = getvar (this, varNames{i});
      endfor

      if (ConvertRowTimes)
        vals = [{getRowLabels(this)}, vals];
        varNames = [{this.DimensionNames{1}}, varNames];
      endif

      tbl = table (vals{:}, 'VariableNames', varNames);
      ## The rows stop being labelled by time and are labelled by nothing, so
      ## the first dimension takes a table's own default name; the second
      ## goes on naming what it named, being a name for the variables and not
      ## for the rows.
      tbl.Properties.DimensionNames = {'Row', this.DimensionNames{2}};
      if (! isempty (this.VariableDescriptions))
        tbl.Properties.VariableDescriptions = shiftMeta ( ...
                         this.VariableDescriptions, ConvertRowTimes, '');
      endif
      if (! isempty (this.VariableUnits))
        tbl.Properties.VariableUnits = shiftMeta (this.VariableUnits, ...
                                                  ConvertRowTimes, '');
      endif
      if (! isempty (this.VariableContinuity))
        tbl.Properties.VariableContinuity = shiftMeta ( ...
                         this.VariableContinuity, ConvertRowTimes, 'unset');
      endif
      if (! isempty (this.Description))
        tbl.Properties.Description = this.Description;
      endif
      if (! isempty (this.UserData))
        tbl.Properties.UserData = this.UserData;
      endif
      ## The row times become the first variable when they are converted, and a
      ## custom property describing the variables has no entry for them.
      ixVars = 1:numel (varNames);
      if (ConvertRowTimes)
        ixVars = [0, 1:(numel (varNames) - 1)];
      endif
      tbl = tabular.carryCustomProps (tbl, this, ixVars);

    endfunction

  endmethods

################################################################################
##                            **    File I/O    **                            ##
################################################################################

  methods (Access = public)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {} timetable2csv (@var{tt}, @var{file})
    ## @deftypefnx {timetable} {} timetable2csv (@var{tt}, @var{file}, @var{Name}, @var{Value})
    ##
    ## Write a timetable to a comma-separated-value (CSV) file.
    ##
    ## @code{timetable2csv (@var{tt}, @var{file})} writes the timetable
    ## @var{tt} to @var{file}, which may be a character vector, a cellstr, or a
    ## string scalar.  The resulting file can be read back with
    ## @code{csv2timetable}.
    ##
    ## The file begins with a comment line reporting how many consecutive rows
    ## hold the variable types, names, descriptions, and units, in that order.
    ## Those header rows are followed by one row of data per timetable row.
    ## The variables are serialized exactly as @code{table2csv} serializes
    ## them.
    ##
    ## The row times lead the file as a column of their own, written in ISO
    ## 8601 form so that they are exact whatever their display format.  The
    ## column is tagged @qcode{RowTimes} in the variable-type row, followed by
    ## the row times' own type, their @code{TimeZone} where they have one, and
    ## their @code{Format}; the row dimension name travels in the
    ## variable-name row beside it.  A zone-aware @code{datetime} and a
    ## @code{duration} of any resolution therefore both come back exactly as
    ## they went out, which @code{writetimetable} does not manage for either.
    ##
    ## The row times are not optional: a timetable without them is not one, so
    ## there is no switch to leave them out.
    ##
    ## The following @var{Name}-@var{Value} options are supported:
    ##
    ## @multitable @columnfractions 0.30 0.70
    ## @headitem @var{Name} @tab @var{Value}
    ## @item @qcode{'WriteVariableNames'} @tab A logical scalar specifying
    ## whether the variable names are written (default @qcode{true}).  When
    ## @qcode{false} the file carries none, so @code{csv2timetable} numbers the
    ## variables on read and can no longer group the columns: a multicolumn
    ## variable comes back as separate variables and a nested table as flat
    ## columns.  The row dimension name is a name too and goes with them, so
    ## the row times come back under the default @qcode{Time}.
    ## @end multitable
    ##
    ## A CSV file holds one table and has nowhere to put a second, so an
    ## attached event table is @strong{not} written and nothing warns.  Write
    ## the timetable to an OpenDocument spreadsheet with @code{timetable2ods}
    ## to keep its events.  @code{TimeStep}, @code{SampleRate} and
    ## @code{VariableContinuity} are not written either; the first two are
    ## worked out again from the row times on read.
    ##
    ## Note the following round-trip limitation when reading the file back
    ## with @code{csv2timetable}: @code{calendarDuration} and
    ## @code{categorical} variables are returned as cell arrays of character
    ## vectors and their values are not reconstructed.
    ##
    ## @seealso{csv2timetable, timetable.timetable2ods,
    ## timetable.writetimetable, table.table2csv}
    ## @end deftypefn
    function timetable2csv (this, file, varargin)
      if (nargin < 2)
        error ("timetable.timetable2csv: too few input arguments.");
      endif
      if (! ((ischar (file) && isvector (file)) || iscellstr (file) ...
             || isa (file, 'string')))
        error (strcat ("timetable.timetable2csv: FILE must be a character", ...
                       " vector, cellstr, or string."));
      endif
      file = char (cellstr (file));
      if (mod (numel (varargin), 2) != 0)
        error (strcat ("timetable.timetable2csv: name-value arguments must", ...
                       " be in pairs."));
      endif

      ## Parse optional paired arguments
      optNames = {'WriteVariableNames'};
      dfValues = {true};
      [writeVarNames, args] = ...
              parsePairedArguments (optNames, dfValues, varargin(:));
      if (! isempty (args))
        error ("timetable.timetable2csv: invalid optional paired argument.");
      endif
      if (! (islogical (writeVarNames) && isscalar (writeVarNames)))
        error (strcat ("timetable.timetable2csv: 'WriteVariableNames' must", ...
                       " be a logical scalar."));
      endif
      [csv, errmsg] = __csv_parts__ (this, writeVarNames, true);
      if (! isempty (errmsg))
        error ("timetable.timetable2csv: %s", errmsg);
      endif
      msg = __table2csv__ (file, csv);
      if (msg)
        error ("timetable.timetable2csv: %s", msg);
      endif
    endfunction


    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {} timetable2ods (@var{tt}, @var{file})
    ## @deftypefnx {timetable} {} timetable2ods (@var{tt}, @var{file}, @var{Name}, @var{Value})
    ##
    ## Write a timetable to an OpenDocument spreadsheet file.
    ##
    ## @code{timetable2ods (@var{tt}, @var{file})} writes the timetable
    ## @var{tt} to @var{file}, which may be a character vector, a cellstr, or a
    ## string scalar.  When @var{file} ends in @qcode{.ods} a compressed
    ## (ZIP-packaged) OpenDocument spreadsheet is written; when it ends in
    ## @qcode{.fods} a flat (single-XML) one is written instead.  The resulting
    ## file can be read back with @code{ods2timetable}.
    ##
    ## The data sheet is headed by the row dimension name and the variable
    ## names and then carries one natively typed cell per value, and a hidden
    ## @qcode{__datatypes_meta__} sheet carries the variable types,
    ## descriptions and units, exactly as @code{table2ods} writes them.
    ##
    ## The row times lead the sheet as a column of their own, written as
    ## native @code{date} or @code{time} cells as a @code{datetime} or
    ## @code{duration} variable is, so a spreadsheet application shows them as
    ## times rather than as text.  The column is tagged @qcode{RowTimes} in the
    ## hidden sheet, followed by the row times' own type, their
    ## @code{TimeZone} where they have one, and their @code{Format}, so that
    ## all three come back exactly.
    ##
    ## The row times are not optional: a timetable without them is not one, so
    ## there is no switch to leave them out.
    ##
    ## The following @var{Name}-@var{Value} options are supported:
    ##
    ## @multitable @columnfractions 0.30 0.70
    ## @headitem @var{Name} @tab @var{Value}
    ## @item @qcode{'Sheet'} @tab The name of the sheet to write (default
    ## @qcode{'Sheet1'}).  When @var{file} already exists the named sheet is
    ## added or replaced while every other sheet is preserved, so a workbook
    ## can be built up one object at a time.
    ## @item @qcode{'WriteVariableNames'} @tab A logical scalar specifying
    ## whether the variable names are written (default @qcode{true}).  When
    ## @qcode{false} the file carries none at all, the hidden metadata sheet
    ## included, so @code{ods2timetable} numbers the variables on read and can
    ## no longer group the columns.  The row dimension name is a name too and
    ## goes with them.
    ## @item @qcode{'WriteMode'} @tab @qcode{'overwritesheet'} or
    ## @qcode{'inplace'} replace the sheet (the default when the sheet
    ## exists), @qcode{'append'} appends the timetable's rows to it, and
    ## @qcode{'replacefile'} discards any existing file.
    ## @end multitable
    ##
    ## An attached event table is written too, on a sheet of its own named
    ## @qcode{<sheet>_Events}, with a @qcode{## Events crossref:} line in the
    ## hidden metadata sheet tying the two together and carrying the event
    ## table's three variable designations.  @code{ods2timetable} reads that
    ## sheet back and attaches it, and skips it when choosing which sheet to
    ## read.  This is the only file format of the package that carries events:
    ## @code{timetable2csv} and @code{writetimetable} drop them.
    ##
    ## Note the following round-trip limitation when reading the file back
    ## with @code{ods2timetable}: @code{calendarDuration} and
    ## @code{categorical} variables are returned as cell arrays of character
    ## vectors and their values are not reconstructed.
    ##
    ## @seealso{ods2timetable, timetable.timetable2csv, struct2ods,
    ## table.table2ods}
    ## @end deftypefn
    function timetable2ods (this, file, varargin)
      if (nargin < 2)
        error ("timetable.timetable2ods: too few input arguments.");
      endif
      if (! ((ischar (file) && isvector (file)) || iscellstr (file) ...
             || isa (file, 'string')))
        error (strcat ("timetable.timetable2ods: FILE must be a character", ...
                       " vector, cellstr, or string."));
      endif
      file = char (cellstr (file));
      ## A '.fods' file is written as flat XML, a '.ods' file as a ZIP package.
      [~, ~, ext] = fileparts (file);
      if (strcmpi (ext, '.fods'))
        is_flat = true;
      elseif (strcmpi (ext, '.ods'))
        is_flat = false;
      else
        error (strcat ("timetable.timetable2ods: FILE must have a '.ods'", ...
                       " or '.fods' extension."));
      endif

      if (mod (numel (varargin), 2) != 0)
        error (strcat ("timetable.timetable2ods: name-value arguments must", ...
                       " be in pairs."));
      endif

      ## Parse optional paired arguments
      optNames = {'Sheet', 'WriteMode', 'WriteVariableNames'};
      dfValues = {'Sheet1', '', true};
      [sheet, writeMode, writeVarNames, args] = ...
              parsePairedArguments (optNames, dfValues, varargin(:));
      if (! isempty (args))
        error ("timetable.timetable2ods: invalid optional paired argument.");
      endif
      if (! (islogical (writeVarNames) && isscalar (writeVarNames)))
        error (strcat ("timetable.timetable2ods: 'WriteVariableNames' must", ...
                       " be a logical scalar."));
      endif
      if (isa (sheet, 'string'))
        sheet = char (sheet);
      endif
      if (! (ischar (sheet) && isrow (sheet)))
        error ("timetable.timetable2ods: 'Sheet' must be a sheet name.");
      endif
      writeMode = lower (char (writeMode));
      switch (writeMode)
        case {'', 'replacefile', 'overwritesheet', 'inplace', 'append'}
          ## supported write modes
        otherwise
          error ("timetable.timetable2ods: 'WriteMode' '%s' is not valid.", ...
                 writeMode);
      endswitch

      ## Merge into an existing workbook (preserving other sheets) by reading
      ## it back, modifying the struct of objects, and rewriting the file.
      if (exist (file, 'file') && ! strcmp (writeMode, 'replacefile'))
        s = ods2struct (file);
        s = __mergesheet__ (s, this, sheet, writeMode);
        struct2ods (file, s);
        return;
      endif

      ## An attached event table needs a sheet of its own and a line tying
      ## the two together, which is the workbook writer's work, so the file
      ## is written as a workbook of one timetable rather than as one sheet.
      if (isa (eventsOf (this), 'eventtable'))
        struct2ods (file, __mergesheet__ (struct (), this, sheet, ''));
        return;
      endif

      ## Fresh single-sheet write.
      [V, vtype, meta, hdr] = __ods_parts__ (this, ...
                                             'timetable.timetable2ods', ...
                                             writeVarNames, true);
      msg = __table2ods__ (file, V, vtype, meta, is_flat, ...
                           struct ('sheetname', sheet, 'header', {hdr}));
      if (! isequal (msg, 0))
        error ("timetable.timetable2ods: %s", msg);
      endif
    endfunction

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {} writetimetable (@var{tt}, @var{filename})
    ## @deftypefnx {timetable} {} writetimetable (@var{tt}, @var{filename}, @var{Name}, @var{Value})
    ##
    ## Write a timetable to a file in the MATLAB-compatible form.
    ##
    ## @code{writetimetable (@var{tt}, @var{filename})} writes the timetable
    ## @var{tt} to @var{filename} with no hidden metadata of any kind: one
    ## header row of names and then one row per row of the timetable, which is
    ## what @code{readtimetable} and MATLAB both expect.  The file type follows
    ## the extension, @qcode{.txt}, @qcode{.csv} and @qcode{.dat} being text
    ## and @qcode{.ods}, @qcode{.fods}, @qcode{.xlsx} and @qcode{.xlsm}
    ## spreadsheets, and @qcode{'FileType'} overrides it.
    ##
    ## The row times lead the file under the row dimension name, as MATLAB
    ## writes them.  They are not optional: a timetable without them is not
    ## one, so there is no switch to leave them out, and @qcode{'WriteRowNames'}
    ## is refused because a timetable has no row names.
    ##
    ## @qcode{.ods} is the OpenDocument spreadsheet format, an open standard
    ## that LibreOffice and other applications read and write on every
    ## platform.  @strong{MATLAB is the exception and cannot be given one.}
    ## Its @code{writetimetable} refuses the extension, and its readers open an
    ## OpenDocument file only by handing it to Excel, so a MATLAB user without
    ## Excel cannot read one at all.  A file written for a MATLAB user should
    ## therefore be @qcode{.csv} or @qcode{.xlsx}.  Everywhere else the format
    ## is a good choice, and @code{timetable2ods} writes it losslessly and is
    ## the only format of the package that carries an event table.
    ##
    ## @strong{A zone-aware @code{datetime} is written in the RFC 9557 form},
    ## @qcode{2024-03-09T22:00:00-05:00[America/New_York]}, rather than as the
    ## display string MATLAB writes.  This is deviation @strong{D7}; see the
    ## note below for why it is better.  An unzoned @code{datetime} and a
    ## @code{duration} are written as MATLAB writes them, both of those
    ## round-tripping through MATLAB exactly.
    ##
    ## The following @var{Name}-@var{Value} options are supported:
    ##
    ## @multitable @columnfractions 0.30 0.70
    ## @headitem @var{Name} @tab @var{Value}
    ## @item @qcode{'FileType'} @tab @qcode{'text'} or @qcode{'spreadsheet'},
    ## overriding what the extension says.
    ## @item @qcode{'WriteVariableNames'} @tab A logical scalar specifying
    ## whether the header row of names is written (default @qcode{true}).
    ## @item @qcode{'Delimiter'} @tab The field delimiter of a text file, named
    ## (@qcode{'comma'}, @qcode{'space'}, @qcode{'tab'}, @qcode{'semi'},
    ## @qcode{'bar'}) or given as the character itself (default @qcode{','}).
    ## @item @qcode{'QuoteStrings'} @tab @qcode{'minimal'}, @qcode{'all'} or
    ## @qcode{'none'}, saying which text fields are quoted (default
    ## @qcode{'minimal'}).
    ## @item @qcode{'Sheet'} @tab The sheet of a spreadsheet to write.
    ## @item @qcode{'Range'} @tab The top-left cell a fresh spreadsheet write
    ## is anchored at, in A1 notation.
    ## @item @qcode{'WriteMode'} @tab @qcode{'overwrite'} or @qcode{'append'}
    ## for a text file; @qcode{'overwritesheet'}, @qcode{'inplace'},
    ## @qcode{'append'} or @qcode{'replacefile'} for a spreadsheet.
    ## @end multitable
    ##
    ## An attached event table is @strong{not} written and nothing warns, as
    ## nothing warns in MATLAB.  Use @code{timetable2ods}, the only format of
    ## the package that carries events.
    ##
    ## @strong{Deviation D7, and why the RFC 9557 form is the better answer.}
    ## MATLAB writes a zoned @code{datetime} as its display string, so the zone
    ## is written only when the @qcode{Format} happens to ask for it, and
    ## @code{readtimetable} then reads the file back unzoned and at the wrong
    ## instant without complaining.  Measured against R2026a, @strong{no text
    ## form of a zoned row time survives MATLAB's own reader}: given a format
    ## carrying the offset, MATLAB writes
    ## @qcode{2024-03-09T22:00:00-05:00} itself and then fails to read that
    ## very file, so there is no encoding that keeps MATLAB working.  The
    ## choice is between a loud failure there and a silent one, and this
    ## package takes the loud one.  RFC 9557 is a published standard, not an
    ## invention of ours, and it carries both the offset and the zone name: the
    ## offset alone cannot name a zone, and the name alone cannot say which
    ## side of a repeated hour an instant falls on, so a timestamp inside a
    ## daylight-saving fold round-trips here and would not otherwise.
    ##
    ## @seealso{readtimetable, timetable.timetable2ods,
    ## timetable.timetable2csv, table.writetable}
    ## @end deftypefn
    function writetimetable (this, filename, varargin)
      if (nargin < 2)
        error ("timetable.writetimetable: too few input arguments.");
      endif
      if (! ((ischar (filename) && isvector (filename)) ...
             || (isa (filename, 'string') && isscalar (filename))))
        error (strcat ("timetable.writetimetable: FILENAME must be a", ...
                       " character vector or string scalar."));
      endif
      file = char (filename);

      if (mod (numel (varargin), 2) != 0)
        error (strcat ("timetable.writetimetable: name-value arguments", ...
                       " must be in pairs."));
      endif
      if (any (strcmpi (varargin(1:2:end), 'WriteRowNames')))
        error (strcat ("timetable.writetimetable: 'WriteRowNames' is not", ...
                       " supported; a timetable labels its rows by time.", ...
                       "  Write a table with row names using 'writetable'."));
      endif

      ## Parse optional paired arguments
      optNames = {'FileType', 'WriteVariableNames', 'Delimiter', ...
                  'QuoteStrings', 'Sheet', 'Range', 'WriteMode'};
      dfValues = {'', true, ',', 'minimal', '', '', ''};
      [fileType, writeVarNames, delim, quoteStrings, sheet, range, ...
       writeMode, args] = ...
              parsePairedArguments (optNames, dfValues, varargin(:));
      if (! isempty (args))
        error (strcat ("timetable.writetimetable: invalid optional paired", ...
                       " argument."));
      endif
      if (! (islogical (writeVarNames) && isscalar (writeVarNames)))
        error (strcat ("timetable.writetimetable: 'WriteVariableNames'", ...
                       " must be a logical scalar."));
      endif
      if (isa (sheet, 'string'))
        sheet = char (sheet);
      endif
      if (isa (range, 'string'))
        range = char (range);
      endif
      writeMode = lower (char (writeMode));

      [~, ~, ext] = fileparts (file);
      if (isempty (fileType))
        switch (lower (ext))
          case {'.txt', '.csv', '.dat'}
            fileType = 'text';
          case {'.ods', '.fods', '.xlsx', '.xlsm'}
            fileType = 'spreadsheet';
          case {'.xls', '.xlsb'}
            error (strcat ("timetable.writetimetable: '%s' Excel files are", ...
                           " not supported; use '.xlsx', '.ods', or a text", ...
                           " format."), ext);
          otherwise
            error (strcat ("timetable.writetimetable: cannot infer the", ...
                           " file type from '%s'; specify 'FileType'."), ext);
        endswitch
      endif
      switch (lower (fileType))
        case 'text'
          fmt = 'display';
        case 'spreadsheet'
          fmt = 'iso';
        otherwise
          error (strcat ("timetable.writetimetable: 'FileType' must be", ...
                         " 'text' or 'spreadsheet'."));
      endswitch
      isXlsx = any (strcmpi (ext, {'.xlsx', '.xlsm'}));

      appendMode = false;
      if (strcmp (fmt, 'display'))
        if (! isempty (sheet) || ! isempty (range))
          error (strcat ("timetable.writetimetable: 'Sheet' and 'Range'", ...
                         " are not supported for text files."));
        endif
        switch (writeMode)
          case {'', 'overwrite'}
            appendMode = false;
          case 'append'
            appendMode = true;
          otherwise
            error (strcat ("timetable.writetimetable: 'WriteMode' '%s' is", ...
                           " not valid for text files; use 'overwrite' or", ...
                           " 'append'."), writeMode);
        endswitch
      else
        if (! isempty (sheet) && ! (ischar (sheet) && isrow (sheet)))
          error ("timetable.writetimetable: 'Sheet' must be a sheet name.");
        endif
        switch (writeMode)
          case {'', 'replacefile', 'overwritesheet', 'inplace', 'append'}
            ## supported spreadsheet write modes
          otherwise
            error (strcat ("timetable.writetimetable: 'WriteMode' '%s' is", ...
                           " not valid for spreadsheet files."), writeMode);
        endswitch
        if (! isempty (range))
          if (strcmp (writeMode, 'append'))
            error (strcat ("timetable.writetimetable: 'Range' is not", ...
                           " supported with 'WriteMode' 'append'."));
          endif
          if (exist (file, 'file') && ! strcmp (writeMode, 'replacefile'))
            error (strcat ("timetable.writetimetable: 'Range' is not", ...
                           " supported when writing into an existing file."));
          endif
        endif
      endif

      __interop_write__ (this, 'timetable.writetimetable', file, ...
                         struct ('ext', ext, 'isXlsx', isXlsx, 'fmt', fmt, ...
                                 'appendMode', appendMode, ...
                                 'writeVarNames', writeVarNames, ...
                                 'writeRowLabels', true, ...
                                 'rowLabelHeader', rowLabelName (this), ...
                                 'delim', delim, ...
                                 'quoteStrings', quoteStrings, ...
                                 'sheet', sheet, 'range', range, ...
                                 'writeMode', writeMode, ...
                                 'fname', 'writetimetable'));
    endfunction

  endmethods

  methods (Static, Hidden)

    ## The named methods that aggregate the rows falling in one target bin.
    ## Kept in one place because both the method resolver and the family
    ## test read it.
    function out = retimeAggregations ()
      out = {'sum', 'prod', 'mean', 'median', 'mode', 'min', 'max', ...
             'count', 'firstvalue', 'lastvalue'};
    endfunction

  endmethods

  methods (Static)

    ## -*- texinfo -*-
    ## @deftypefn  {timetable} {@var{tt} =} timetable.empty ()
    ## @deftypefnx {timetable} {@var{tt} =} timetable.empty (@var{n})
    ## @deftypefnx {timetable} {@var{tt} =} timetable.empty (@var{r}, @var{v})
    ## @deftypefnx {timetable} {@var{tt} =} timetable.empty (@var{sz})
    ##
    ## Create an empty timetable.
    ##
    ## @code{@var{tt} = timetable.empty ()} returns a 0-by-0 timetable.
    ##
    ## @code{@var{tt} = timetable.empty (@var{r}, @var{v})} returns a
    ## timetable with @var{r} rows and @var{v} variables, at least one of
    ## which must be zero.  The row times are @qcode{NaT}, one per row, since
    ## a row of a timetable is labelled whether or not it holds anything.  A
    ## timetable with variables but no rows names them @qcode{Var1} to
    ## @qcode{VarN} and gives each of them a @qcode{double} value.
    ##
    ## @code{@var{tt} = timetable.empty (@var{sz})} takes the two dimensions
    ## from the two-element vector @var{sz}, and
    ## @code{timetable.empty (@var{n})} is the same as
    ## @code{timetable.empty (@var{n}, @var{n})}.
    ##
    ## @seealso{timetable, table, isempty, height, width}
    ## @end deftypefn
    function tt = empty (varargin)
      [sz, errmsg] = tabular.emptySize ('timetable', varargin);
      if (! isempty (errmsg))
        error ('timetable.empty: %s', errmsg);
      endif
      tt = timetable ('Size', sz, 'VariableTypes', ...
                      repmat ({'double'}, 1, sz(2)), ...
                      'RowTimes', NaT (sz(1), 1));
    endfunction

  endmethods

endclassdef

## Whether an optional argument was given at all.  The parser reports an
## absent one as its default, and for the row times an empty value is a
## legitimate thing to give, a timetable with no rows being built from an
## empty vector.  A 'missing' is the sentinel because none of the arguments
## it stands in for can ever be one.
## Resolve the second argument of a range predicate into the interval it
## describes, and into the rows of the timetable that fall in it.  All three
## predicates need the same values and differ only in how they compare that
## interval with the span of the row times, so the reading is done once here.
## 'valid' is false where the reference names no instant at all, which makes
## every predicate false rather than vacuously true.
function [R, errmsg] = rangeRef (ref, rowTimes)

  R = struct ('valid', false, 'lo', [], 'hi', [], 'hasLo', false, ...
              'hasHi', false, 'closedLeft', true, 'closedRight', true, ...
              'whichRows', false (numel (rowTimes), 1));
  errmsg = '';

  ## A range knows its own bounds and its own closure, and it is the range
  ## that refuses a bound of the wrong kind, exactly as it does when it is
  ## used as a subscript.
  if (isa (ref, 'timerange'))
    [lo, hi, cl, cr] = interval (ref, rowTimes);
    R.valid = true;
    R.lo = lo;
    R.hi = hi;
    R.hasLo = ! isnumeric (lo);
    R.hasHi = ! isnumeric (hi);
    R.closedLeft = cl;
    R.closedRight = cr;
    R.whichRows(rowIndices (ref, rowTimes)) = true;
    return
  endif

  if (isa (ref, 'timetable'))
    other = ref.Properties.RowTimes;
    if (! strcmp (class (other), class (rowTimes)))
      errmsg = sprintf (strcat ("a timetable with %s row times cannot be", ...
                                " compared against one with %s row times."), ...
                        class (rowTimes), class (other));
      return
    endif
    [lo, hi, ok] = timeSpan (other);
    if (! ok)
      return
    endif
  elseif ((isdatetime (ref) || isduration (ref)) && isscalar (ref))
    if (! strcmp (class (ref), class (rowTimes)))
      errmsg = sprintf (strcat ("a timetable with %s row times cannot be", ...
                                " compared against a %s."), ...
                        class (rowTimes), class (ref));
      return
    endif
    if (ismissing (ref))
      return
    endif
    lo = ref;
    hi = ref;
  else
    errmsg = strcat ("REF must be a timetable, a timerange, or a datetime", ...
                     " or duration scalar.");
    return
  endif

  ## Both remaining forms name a closed interval, so the defaults stand.
  R.valid = true;
  R.lo = lo;
  R.hi = hi;
  R.hasLo = true;
  R.hasHi = true;
  R.whichRows = rowTimes >= lo & rowTimes <= hi;

endfunction

## The closed interval the row times themselves span.  Missing times are not
## part of it, and a timetable left with none has no span to compare.
function [lo, hi, ok] = timeSpan (rowTimes)

  lo = [];
  hi = [];
  keep = ! ismissing (rowTimes);
  ok = any (keep);
  if (! ok)
    return
  endif
  rt = rowTimes(keep);
  lo = min (rt);
  hi = max (rt);

endfunction

## Compare one end of a span against one bound, letting the bound say whether
## standing on it counts.  'above' asks whether T reaches the lower bound B,
## 'below' whether it stays under the upper one.
function tf = boundMet (t, b, closed, side)

  if (strcmp (side, 'above'))
    if (closed)
      tf = t >= b;
    else
      tf = t > b;
    endif
  else
    if (closed)
      tf = t <= b;
    else
      tf = t < b;
    endif
  endif

endfunction

## The value assigned to 'Events', validated and, where it is a plain
## timetable, converted.  An empty matrix detaches whatever was there.  The
## event times must be of the same type as the row times they annotate,
## since an event that cannot be placed against a row says nothing about it.
function val = checkEvents (this, val)
  clstype = class (this);
  if (isnumeric (val) && isempty (val))
    val = [];
    return
  endif
  if (! isa (val, 'timetable'))
    error (strcat ("%s.subsasgn: 'Events' must be an eventtable, a", ...
                   " timetable to convert into one, or [] to detach the", ...
                   " one attached."), clstype);
  endif
  if (! isa (val, 'eventtable'))
    val = eventtable (val);
  endif
  evClass = class (val.Properties.RowTimes);
  ttClass = class (this.Properties.RowTimes);
  if (! strcmp (evClass, ttClass))
    error (strcat ("%s.subsasgn: the attached event table's row times must", ...
                   " be of the same type as this %s's row times: got %s", ...
                   " against %s."), clstype, clstype, evClass, ttClass);
  endif
endfunction

## One value given as an option to 'extractevents', sized to the events: one
## value stands for every event alike, otherwise there is one apiece.
function val = eventOptionValue (val, nev, opt)
  ## Text becomes a cellstr, as it does in the 'eventtable' constructor: a
  ## character matrix is one value per row, and a character row vector is a
  ## single value.
  if (ischar (val))
    val = cellstr (val);
  endif
  if (isscalar (val))
    val = repmat (val(:), nev, 1);
  elseif (numel (val) == nev)
    val = val(:);
  else
    error (strcat ("timetable.extractevents: '%s' must be a scalar or", ...
                   " have one element per event; got %d for %d events."), ...
           opt, numel (val), nev);
  endif
endfunction

## Whether two event tables may be merged at all.  Their variables need not
## agree, an outer join filling what one side lacks, but the three properties
## saying which variables describe the events must: a merge that had to choose
## between two answers to that would be inventing one.  The message names both
## values, since the usual way into a mismatch is renaming a variable in one
## of the two and it has to point back there.
function errmsg = mergeableEvents (PA, PB)
  errmsg = '';
  props = {'EventLabelsVariable', 'EventLengthsVariable', ...
           'EventEndsVariable'};
  for k = 1:numel (props)
    a = PA.(props{k});
    b = PB.(props{k});
    if (! isequal (a, b))
      errmsg = sprintf (strcat ("the event tables attached to the inputs", ...
                                " cannot be merged: their '%s' differ", ...
                                " (%s and %s)."), ...
                        props{k}, nameOrUnset (a), nameOrUnset (b));
      return;
    endif
  endfor
endfunction

## One event property's value, rendered for a message.
function txt = nameOrUnset (val)
  if (isempty (val))
    txt = 'unset';
  else
    txt = sprintf ("'%s'", val);
  endif
endfunction

function tf = wasGiven (x)
  tf = ! isa (x, 'missing');
endfunction

## The default value of a column of NR rows of the named type, used by the
## preallocating constructor form.  Kept beside the constructor rather than
## shared with 'table', whose own list differs: a timetable cannot hold a
## timetable variable and says so with its own scope.
function col = defaultColumn (vartype, nr)
  switch (vartype)
    case {'double', 'single', 'int8', 'uint8', 'int16', 'uint16', ...
          'int32', 'uint32', 'int64', 'uint64'}
      col = zeros (nr, 1, vartype);
    case {'doublenan', 'doubleNaN'}
      col = NaN (nr, 1, 'double');
    case {'singlenan', 'singleNaN'}
      col = NaN (nr, 1, 'single');
    case 'logical'
      col = logical (zeros (nr, 1));
    case 'categorical'
      col = categorical (NaN (nr, 1));
    case 'datetime'
      col = NaT (nr, 1);
    case 'duration'
      col = seconds (zeros (nr, 1));
    case 'calendarDuration'
      col = calendarDuration (zeros (nr, 3));
    case 'string'
      col = string (NaN (nr, 1));
    case {'cellstr', 'char'}
      col = repmat (cellstr (""), nr, 1);
    case 'cell'
      col = cell (nr, 1);
    case 'struct'
      col = repmat (struct, nr, 1);
    case 'table'
      col = table ([]);
    case 'timetable'
      error ("timetable: 'timetable' variable type not supported yet.");
    otherwise
      error ("timetable: unsupported variable type: '%s'", vartype);
  endswitch
endfunction

## Validate a row time vector of N rows and return it as a column.  N may be
## empty, which asks only that the vector be of a usable type.
function rt = checkRowTimes (rt, n)
  if (! (isdatetime (rt) || isduration (rt)))
    error (strcat ("timetable: 'RowTimes' must be a datetime or a", ...
                   " duration vector."));
  endif
  if (! isvector (rt) && ! isempty (rt))
    error ("timetable: 'RowTimes' must be a vector.");
  endif
  if (! isempty (n) && numel (rt) != n)
    error (strcat ("timetable: the number of 'RowTimes' (%d) must equal", ...
                   " the number of rows (%d)."), numel (rt), n);
  endif
  rt = rt(:);
endfunction

## Validate a start time, a datetime or duration scalar.  It need not match
## the type the row times already have: assigning one of the other kind
## re-types them, which is how an elapsed-time timetable is given a date to
## have begun on.
function st = checkStartTime (st)
  if (! (isdatetime (st) || isduration (st)))
    error (strcat ("timetable: 'StartTime' must be a datetime or a", ...
                   " duration scalar."));
  endif
  if (! isscalar (st))
    error ("timetable: 'StartTime' must be a scalar.");
  endif
endfunction

## Validate a time step against the start time it will be counted from.  A
## calendar step has no fixed length, so it can only be counted on a
## calendar and needs a datetime to count from.
function ts = checkTimeStep (ts, st)
  if (! (isduration (ts) || iscalendarduration (ts)))
    error (strcat ("timetable: 'TimeStep' must be a duration or a", ...
                   " calendarDuration scalar."));
  endif
  if (! isscalar (ts))
    error ("timetable: 'TimeStep' must be a scalar.");
  endif
  if (iscalendarduration (ts) && ! isdatetime (st))
    error (strcat ("timetable: 'StartTime' must be a datetime when", ...
                   " 'TimeStep' is a calendarDuration."));
  endif
  if (iscalendarduration (ts))
    dv = datevec (ts);
    if (any (dv(4:6)) || ((dv(1) != 0 || dv(2) != 0) && dv(3) != 0))
      error (strcat ("timetable: a calendarDuration 'TimeStep' must name", ...
                     " a single calendar unit; use 'caldays', 'calweeks',", ...
                     " 'calmonths', 'calquarters' or 'calyears'."));
    endif
  endif
endfunction

## Validate a sample rate, a real numeric scalar in hertz.  Neither the sign
## nor the magnitude is constrained: a negative rate steps backwards, which
## is as regular as stepping forwards, and the degenerate rates simply carry
## their arithmetic into the row times, a rate of zero giving an infinite
## step and an infinite rate giving no step at all.
function fs = checkSampleRate (fs)
  if (! (isnumeric (fs) && isscalar (fs) && isreal (fs)))
    error ("timetable: 'SampleRate' must be a numeric scalar.");
  endif
endfunction

## The start time a generated timetable takes when none was given: a zero of
## the step's own kind, so that the row times read as elapsed time in the
## units the step was written in.  A calendar step has no such zero and is
## refused before this is reached.
function st = defaultStart (ts)
  st = seconds (0);
  if (isduration (ts))
    ## A zero of the step's own units, taken by copying its format rather
    ## than by subtracting it from itself, which would be NaN for a step
    ## that is not finite.
    st.Format = ts.Format;
  endif
endfunction

## N row times counted from ST in steps of TS.
function rt = steppedTimes (st, ts, n)
  if (n == 0)
    rt = st([]);
  else
    rt = st + ts * (0:n-1)';
    ## The first row time is the start time itself.  Reaching it as
    ## 'start + step * 0' costs nothing until the step is not finite, where
    ## 'Inf * 0' is NaN and would poison a row that has no step in it.
    rt(1) = st;
  endif
endfunction

## N missing row times of the same type as RT, which is what the rows of a
## plain table are labelled with when one is stacked onto a timetable.
function m = missingTimes (rt, n)
  m = repmat (startOf (rt([])), [n, 1]);
endfunction

## The first of a vector of row times, or a missing one of the same type
## when the vector has none to take.
function st = startOf (rt)
  if (isempty (rt))
    if (isdatetime (rt))
      st = NaT;
      st.TimeZone = rt.TimeZone;
    else
      st = seconds (NaN);
    endif
  else
    st = rt(1);
  endif
endfunction

## The time step implied by a vector of row times, and the sample rate that
## goes with it.  Fewer than two rows imply nothing, and neither does a
## vector carrying a missing time, a repeated time or an uneven gap: all of
## them give a NaN duration, which is what marks a timetable as irregular.
##
## A calendar step is preferred wherever there is one, and the two halves of
## the calendar are inferred on different terms.  Months, quarters and years
## have no fixed length in seconds, so an even calendar spacing is all they
## can be asked for.  Days and weeks are meant to be absolute, so they must
## be even in absolute time as well: a run of calendar days interrupted by a
## clock change contains a day of 23 hours and is not regular at all.
##
## Failing that, a vector evenly spaced in absolute time gives a duration
## step, keeping the format the difference came out in.
function [ts, fs] = stepOf (rt)
  ts = seconds (NaN);
  if (numel (rt) >= 2 && ! any (ismissing (rt)))
    d = diff (rt);
    ds = seconds (d);
    absReg = (ds(1) != 0 && all (ds == ds(1)));
    cd = calendarStepOf (rt);
    if (! isempty (cd) && (calendarMonths (cd) != 0 || absReg))
      ts = stepUnit (cd);
    elseif (absReg)
      ts = d(1);
    endif
  endif
  fs = stepRate (ts);
endfunction

## The constant calendar difference of a vector of row times, or empty when
## it has none.  Duration row times carry no calendar and never have one.
##
## A calendar step names one calendar unit and no time of day.  An hourly
## run, a run of days-plus-two-hours and a run of months-plus-a-day are each
## evenly spaced on the calendar in a sense, and none of them is a calendar
## step; the last is refused for an explicit 'TimeStep' too.
function cd = calendarStepOf (rt)
  cd = [];
  if (! isdatetime (rt) || numel (rt) < 2 || any (ismissing (rt)))
    return
  endif
  c = caldiff (rt);
  dv = datevec (c);
  if (all (all (dv == dv(1,:))) && any (dv(1,1:3)) && ! any (dv(1,4:6))
      && ! ((dv(1,1) != 0 || dv(1,2) != 0) && dv(1,3) != 0))
    cd = c(1);
  endif
endfunction

## A calendar step written in the coarsest whole unit it fills.  'caldiff'
## reports in years, months and days, so a weekly run comes back as '7d' and
## a quarterly one as '3mo'; a step names its own unit instead.  The value is
## the same either way and only the unit it is written in changes.
function cd = stepUnit (cd)
  dv = datevec (cd);
  months = dv(1) * 12 + dv(2);
  if (months == 0 && dv(3) != 0 && mod (dv(3), 7) == 0)
    cd = calweeks (dv(3) / 7);
  elseif (dv(3) == 0 && months != 0 && mod (months, 3) == 0
          && mod (months, 12) != 0)
    cd = calquarters (months / 3);
  endif
endfunction

## A calendar step counted in whole months, years and quarters included.
function m = calendarMonths (cd)
  dv = datevec (cd);
  m = dv(1) * 12 + dv(2);
endfunction

## The sample rate of a time step: rows per second, and NaN for a calendar
## step, which has no fixed length in seconds to take a reciprocal of.  A
## NaN step gives a NaN rate by the same arithmetic.
## The format of a declared step carried onto a step recomputed from the row
## times.  Only a duration has one to carry, and a calendar step that gave way
## to a duration, or the reverse, keeps whatever the new value came with.
function step = carryStepFormat (oldStep, step)
  if (isa (oldStep, 'duration') && isa (step, 'duration'))
    step.Format = oldStep.Format;
  endif
endfunction

function fs = stepRate (ts)
  if (iscalendarduration (ts))
    fs = NaN;
  else
    fs = 1 / seconds (ts);
  endif
endfunction

## Whether a calendar step is a whole, nonzero number of UNIT.  The two
## families do not mix: a step in days is a whole number of days and of
## weeks but of no months, and a step in months is a whole number of months,
## quarters or years but of no days.
function tf = unitDivides (unit, cd)
  tf = false;
  if (isempty (cd))
    return
  endif
  dv = datevec (cd);
  months = dv(1) * 12 + dv(2);
  days = dv(3);
  switch (unit)
    case 'days'
      tf = months == 0 && days != 0;
    case 'weeks'
      tf = months == 0 && days != 0 && mod (days, 7) == 0;
    case 'months'
      tf = days == 0 && months != 0;
    case 'quarters'
      tf = days == 0 && months != 0 && mod (months, 3) == 0;
    case 'years'
      tf = days == 0 && months != 0 && mod (months, 12) == 0;
  endswitch
endfunction

## A row time reference converted to the type of the row times it will be
## matched against, so that a date may be given as text.
function ref = rowRefTimes (rowRef, rt)
  if (isdatetime (rowRef) || isduration (rowRef))
    ref = rowRef(:);
    if (! strcmp (class (ref), class (rt)))
      error (strcat ("timetable: a row time subscript must be a %s, to", ...
                     " match the row times."), class (rt));
    endif
    return
  endif
  txt = cellstr (rowRef);
  try
    if (isdatetime (rt))
      try
        ref = datetime (txt);
        ref.TimeZone = rt.TimeZone;
      catch
        ## Text carrying an offset names an instant, which can only be read
        ## into the zone of the row times.
        ref = datetime (txt, 'TimeZone', rt.TimeZone);
      end_try_catch
    else
      ref = duration (txt);
    endif
  catch
    error (strcat ("timetable: a row subscript could not be read as a", ...
                   " %s: '%s'"), class (rt), strjoin (txt, ", "));
  end_try_catch
  ref = ref(:);
endfunction

## The target row times a 'retime' call asks for.  SPEC is a time vector, one
## of the eight time units, or 'regular'; TSTEP and SRATE carry the
## 'TimeStep' and 'SampleRate' options, of which 'regular' takes exactly one.
## Returns an errmsg body for the caller to raise.

function [nt, errmsg] = retimeTimes (rt, spec, tstep, srate, isAgg, incEdge)

  nt = [];
  errmsg = '';
  if (nargin < 5)
    isAgg = false;
  endif
  if (nargin < 6)
    incEdge = 'left';
  endif
  ## A bin closed on the right is labelled by its upper bound, so the grid
  ## runs from the boundary at or after the first row time to the one at or
  ## after the last, where a bin closed on the left runs from the boundary at
  ## or before the first to the one at or before the last.  The edge says
  ## nothing about a grid of points to compute a value for.
  binRight = isAgg && strcmpi (incEdge, 'right');
  binLeft = isAgg && ! binRight;

  ## A time vector is taken as it is, once it agrees with the row times about
  ## what kind of time they are.
  if (isdatetime (spec) || isduration (spec))
    if (isdatetime (rt) != isdatetime (spec))
      errmsg = strcat ("the target times must be of the same type as", ...
                       " the row times.");
      return
    endif
    nt = spec(:);
    if (any (ismissing (nt)))
      errmsg = "the target times must not be missing.";
      return
    endif
    if (numel (nt) > 1 && ! (issorted (nt) || issorted (flipud (nt))))
      errmsg = "the target times must be sorted.";
      return
    endif
    if (numel (unique (nt)) != numel (nt))
      errmsg = "the target times must be unique.";
      return
    endif
    return
  endif

  if (isa (spec, 'string') && isscalar (spec))
    spec = char (spec);
  endif
  if (! (ischar (spec) && isrow (spec)))
    errmsg = strcat ("the target times must be a time vector, a time", ...
                     " unit, or 'regular'.");
    return
  endif
  spec = lower (spec);

  ## Nothing to place a grid against, and nowhere for it to start.
  if (isempty (rt))
    nt = rt;
    return
  endif
  ## A missing row time places no row, but it does not stop the others being
  ## placed: the grid is built from the times that name an instant and the
  ## row falls in no bin.  Only a timetable with nothing but missing times
  ## leaves the grid nothing to span.
  if (all (ismissing (rt)))
    errmsg = "the row times must not all be missing.";
    return
  endif

  if (strcmp (spec, 'regular'))
    if (wasGiven (tstep) && wasGiven (srate))
      errmsg = strcat ("'regular' takes a 'TimeStep' or a", ...
                       " 'SampleRate', not both.");
      return
    elseif (wasGiven (tstep) && iscalendarduration (tstep))
      ## A calendar step follows the wall clock, so the grid is stepped one
      ## unit at a time from a boundary of that unit rather than computed
      ## from a fixed length.  Row times that carry no calendar have no such
      ## boundary to start from.
      if (! isdatetime (rt))
        errmsg = strcat ("a 'TimeStep' given as a calendarDuration needs", ...
                         " datetime row times, which carry the calendar it", ...
                         " counts in.");
        return
      endif
      [cunit, cper, errmsg] = retimeCalendarStep (tstep);
      if (! isempty (errmsg))
        return
      endif
      [lo, hi] = gridSpan (rt);
      clo = floorToCalendar (lo, cunit);
      if (binRight && clo < lo)
        clo = advanceCalendar (clo, cunit, cper);
      endif
      nt = calendarGrid (clo, hi, cunit, cper, binLeft);
      return
    elseif (wasGiven (tstep))
      if (! (isduration (tstep) && isscalar (tstep)
             && ! ismissing (tstep) && seconds (tstep) > 0))
        errmsg = strcat ("'TimeStep' must be a positive duration or", ...
                         " calendarDuration scalar.");
        return
      endif
      step = tstep;
    elseif (wasGiven (srate))
      if (! (isnumeric (srate) && isscalar (srate) && isreal (srate)
             && isfinite (srate) && srate > 0))
        errmsg = "'SampleRate' must be a positive real scalar.";
        return
      endif
      step = seconds (1 / srate);
    else
      errmsg = strcat ("'regular' requires a 'TimeStep' or a", ...
                       " 'SampleRate'.");
      return
    endif
    [lo, hi] = gridSpan (rt);
    lo = floorToStep (lo, step);
    if (binRight && lo < min (rt))
      lo = lo + step;
    endif
    nt = unitSteps (lo, hi, step, binLeft);
    return
  endif

  errmsg = timeBaseError (spec, false);
  if (! isempty (errmsg))
    return
  endif
  [nt, errmsg] = unitGrid (rt, spec, binLeft, binRight);

endfunction

## The span a target grid must cover.  A descending timetable is taken by its
## ends rather than by its order, the grid itself always running forward.

function [lo, hi] = gridSpan (rt)
  lo = min (rt);
  hi = max (rt);
endfunction

## A grid from LO in steps of STEP whose last point lands at or past HI.  The
## count is worked out rather than stepped towards, a duration dividing a
## span exactly.

function nt = steppedGrid (lo, hi, step)
  n = 0;
  if (hi > lo)
    n = ceil (seconds (hi - lo) / seconds (step));
  endif
  nt = lo + step * (0:n)';
endfunction

## The grid a time unit asks for, which ends at a different place depending
## on what is done with it: an aggregation gathers the rows falling in each
## bin, so a bin past the last row time would come back empty and the grid
## stops at the step at or before it; a fill computes a value for every
## target time whether a row reaches it or not, so its grid runs on to the
## step at or after, as 'regular' does.  The count is checked against HI
## rather than trusted from the division, so a last row time landing exactly
## on a step is never lost to a rounding error in it.

function nt = unitSteps (lo, hi, step, binLeft)
  if (! binLeft)
    nt = steppedGrid (lo, hi, step);
    return
  endif
  n = 0;
  if (hi > lo)
    n = floor (seconds (hi - lo) / seconds (step));
    if (lo + step * (n + 1) <= hi)
      n += 1;
    endif
  endif
  nt = lo + step * (0:n)';
endfunction

## The same for a calendar step, which has no fixed length to divide a span
## by and so is stepped one unit at a time.

function nt = calendarGrid (lo, hi, unit, per, binLeft)
  if (nargin < 4)
    per = 1;
  endif
  if (nargin < 5)
    binLeft = false;
  endif
  nt = lo;
  k = 0;
  t = lo;
  while (t < hi)
    k += 1;
    switch (unit)
      case {'day', 'days'}
        t = lo + caldays (per * k);
      case 'week'
        t = lo + calweeks (k);
      case {'month', 'months'}
        t = lo + calmonths (per * k);
      case 'quarter'
        t = lo + calquarters (k);
      case 'year'
        t = lo + calyears (k);
    endswitch
    if (binLeft && t > hi)
      break
    endif
    nt(k+1,1) = t;
  endwhile
endfunction

## One unit on from a boundary, which is where a grid of bins closed on the
## right starts when the first row time is not on a boundary itself.

function t = advanceUnit (t, unit)
  switch (unit)
    case 'second'
      t = t + seconds (1);
    case 'minute'
      t = t + minutes (1);
    case 'hour'
      t = t + hours (1);
    case 'day'
      t = t + caldays (1);
    case 'week'
      t = t + calweeks (1);
    case 'month'
      t = t + calmonths (1);
    case 'quarter'
      t = t + calquarters (1);
    case 'year'
      t = t + calyears (1);
  endswitch
endfunction

function t = advanceCalendar (t, unit, per)
  if (strcmp (unit, 'months'))
    t = t + calmonths (per);
  else
    t = t + caldays (per);
  endif
endfunction

## The boundary a calendar grid starts from: the start of the month where the
## step counts months, and the start of the day where it counts days.  A step
## in quarters or years counts months and a step in weeks counts days, so
## neither starts on a boundary of its own name -- a weekly grid begins on the
## day of the first row time, not on the Sunday before it.

function lo = floorToCalendar (lo, unit)
  if (strcmp (unit, 'months'))
    lo = dateshift (lo, 'start', 'month');
  else
    lo = dateshift (lo, 'start', 'day');
  endif
endfunction

## The single calendar unit a 'TimeStep' names, and how many of it.  Quarters
## and years are counted in months and weeks in days, which is how a
## calendarDuration stores them; a step mixing the two, or carrying a time of
## day, names no one unit and is refused, as it is in MATLAB.

function [unit, per, errmsg] = retimeCalendarStep (ts)
  unit = '';
  per = 0;
  errmsg = '';
  if (! (isscalar (ts) && ! ismissing (ts)))
    errmsg = "'TimeStep' must be a positive calendarDuration scalar.";
    return
  endif
  dv = datevec (ts);
  months = dv(1) * 12 + dv(2);
  dys = dv(3);
  if (any (dv(4:6)) || (months != 0 && dys != 0))
    errmsg = strcat ("a 'TimeStep' given as a calendarDuration must name", ...
                     " one calendar unit; use 'caldays', 'calweeks',", ...
                     " 'calmonths', 'calquarters' or 'calyears'.");
    return
  endif
  if (months > 0)
    unit = 'months';
    per = months;
  elseif (dys > 0)
    unit = 'days';
    per = dys;
  else
    errmsg = "'TimeStep' must be a positive calendarDuration scalar.";
  endif
endfunction

## The grid a time unit asks for: from the unit's own boundary at or before
## the first row time, to the last boundary the method has any use for.

function [nt, errmsg] = unitGrid (rt, spec, binLeft, binRight)

  nt = [];
  errmsg = '';
  if (nargin < 3)
    binLeft = false;
  endif
  if (nargin < 4)
    binRight = false;
  endif
  switch (spec)
    case 'secondly'
      unit = 'second';
    case 'minutely'
      unit = 'minute';
    case 'hourly'
      unit = 'hour';
    case 'daily'
      unit = 'day';
    case 'weekly'
      unit = 'week';
    case 'monthly'
      unit = 'month';
    case 'quarterly'
      unit = 'quarter';
    case 'yearly'
      unit = 'year';
  endswitch
  [lo, hi] = gridSpan (rt);
  lo0 = lo;

  if (isdatetime (rt))
    lo = dateshift (lo, 'start', unit);
    if (binRight && lo < lo0)
      lo = advanceUnit (lo, unit);
    endif
    switch (unit)
      case 'second'
        nt = unitSteps (lo, hi, seconds (1), binLeft);
      case 'minute'
        nt = unitSteps (lo, hi, minutes (1), binLeft);
      case 'hour'
        nt = unitSteps (lo, hi, hours (1), binLeft);
      otherwise
        ## A calendar step follows the wall clock, so a day across a clock
        ## change is still one day and a month is still one month.
        nt = calendarGrid (lo, hi, unit, 1, binLeft);
    endswitch
    return
  endif

  ## A duration carries no calendar, so a unit measures it only where the
  ## unit is one a duration counts in -- which is to say where there is a
  ## duration constructor for it.  A week, a month and a quarter have none;
  ## a year is the fixed 365.2425 days that 'years' builds.  The same rule
  ## decides which units bin a duration grouping variable.
  switch (unit)
    case 'second'
      step = seconds (1);
    case 'minute'
      step = minutes (1);
    case 'hour'
      step = hours (1);
    case 'day'
      step = days (1);
    case 'year'
      step = years (1);
    otherwise
      errmsg = sprintf (strcat ("'%s' is not a unit a duration counts in;", ...
                                " use 'secondly', 'minutely', 'hourly',", ...
                                " 'daily' or 'yearly'."), spec);
      return
  endswitch
  lo = step * floor (seconds (lo) / seconds (step));
  if (binRight && lo < lo0)
    lo = lo + step;
  endif
  nt = unitSteps (lo, hi, step, binLeft);
  ## The grid is generated from the unit's own duration and so comes out in
  ## the unit's display format.  The row times keep theirs: asking for the
  ## rows by the minute says how to gather them, not how to print them.
  nt.Format = rt.Format;

endfunction

## Where each target time takes a neighbouring value from: the index of the
## row of RT that METHOD picks for it, or 0 where there is none on that side.
## The times are compared as seconds from the first row time, which is what
## makes an irregular timetable pick by distance rather than by row count.  A
## target falling exactly on a row time takes that row under every method,
## and a tie between two neighbours goes to the later, as it does in
## 'fillmissing'.

function si = retimeNeighbor (rt, nt, method)

  ## A missing row time names no instant, so it is no neighbour of any
  ## target and takes no part in the search.  It is dropped before the sort
  ## rather than left to sort last, where it would sit at the end of the
  ## table 'lookup' reads and answer for the target beyond the last real
  ## row.
  keep = find (! ismissing (rt(:)));
  [rs, o] = sort (rt(keep));
  ord = keep(o);
  if (isdatetime (rs))
    x = seconds (rs - rs(1));
    q = seconds (nt(:) - rs(1));
  else
    x = seconds (rs);
    q = seconds (nt(:));
  endif

  ip = lookup (x, q);                 # last x at or before q, 0 when none
  hit = false (size (q));
  nz = ip > 0;
  hit(nz) = x(ip(nz)) == q(nz);
  in = ip + 1;
  in(hit) = ip(hit);
  in(in > numel (x)) = 0;

  switch (method)
    case 'exact'
      ## Only a target that lands on a row time takes anything at all, which
      ## is what keeps a row the target keeps and leaves the rest missing.
      j = zeros (size (q));
      j(hit) = ip(hit);
    case 'previous'
      j = ip;
    case 'next'
      j = in;
    case 'nearest'
      j = ip;
      j(ip == 0) = in(ip == 0);
      both = find (ip > 0 & in > 0);
      later = (x(in(both)) - q(both)) <= (q(both) - x(ip(both)));
      j(both(later)) = in(both(later));
  endswitch

  si = zeros (size (j));
  ok = j > 0;
  si(ok) = ord(j(ok));

endfunction

## The name a complaint about the row times should use, a function handle
## having none of its own.

## Whether the method the caller named gathers the rows falling in each
## target bin, which is what decides where the grid of a time unit ends.  A
## function handle aggregates; naming no method at all fills.

## The complaint about a time base given as text that names none, or empty
## where it does.  'synchronize' has time bases of its own besides the time
## units and 'regular' that 'retime' knows, and says so when it complains.
function errmsg = timeBaseError (spec, forSync)
  errmsg = '';
  if (isa (spec, 'string') && isscalar (spec))
    spec = char (spec);
  endif
  if (! (ischar (spec) && isrow (spec)))
    return
  endif
  units = {'secondly', 'minutely', 'hourly', 'daily', 'weekly', ...
           'monthly', 'quarterly', 'yearly', 'regular'};
  bases = {'union', 'intersection', 'commonrange', 'first', 'last'};
  if (forSync && ! any (strcmpi (spec, [units, bases])))
    errmsg = sprintf (strcat ("'%s' is not a time base; use", ...
                              " 'union', 'intersection', 'commonrange',", ...
                              " 'first', 'last', 'regular', a time unit,", ...
                              " or a time vector."), spec);
  elseif (! forSync && ! any (strcmpi (spec, units)))
    errmsg = sprintf (strcat ("'%s' is not a time unit; use one of", ...
                              " 'secondly', 'minutely', 'hourly',", ...
                              " 'daily', 'weekly', 'monthly',", ...
                              " 'quarterly' and 'yearly', a time vector,", ...
                              " or 'regular'."), spec);
  endif
endfunction

## The complaint about the Name-Value arguments of 'retime' and
## 'synchronize', or empty where there is none.
function errmsg = retimeOptions (rest, optNames)
  errmsg = '';
  if (mod (numel (rest), 2) != 0)
    errmsg = "name-value arguments must be in pairs.";
    return
  endif
  for k = 1:2:numel (rest)
    name = rest{k};
    if (isa (name, 'string') && isscalar (name))
      name = char (name);
    endif
    if (! (ischar (name) && isrow (name) && any (strcmpi (name, optNames))))
      errmsg = "invalid optional paired argument.";
      return
    endif
  endfor
endfunction

## Whether the argument after the time base is the method.  A name is read
## as the method when it names one or when nothing follows it, as in MATLAB;
## anywhere else it starts the Name-Value arguments.
function out = retimeIsMethod (rest)
  out = false;
  if (isempty (rest))
    return
  endif
  first = rest{1};
  if (is_function_handle (first))
    out = true;
    return
  endif
  if (isa (first, 'string') && isscalar (first))
    first = char (first);
  endif
  if (ischar (first) && isrow (first))
    out = any (strcmpi (first, [{'default'}, retimeKnownMethods()])) ...
          || numel (rest) == 1;
  endif
endfunction

## The methods 'retime' and 'synchronize' know by name, 'default' aside.
function out = retimeKnownMethods ()
  out = [{'fillwithmissing', 'fillwithconstant', 'previous', 'next', ...
          'nearest', 'linear', 'spline', 'pchip', 'makima'}, ...
         timetable.retimeAggregations()];
endfunction

function out = retimeIsAggregation (method)
  out = is_function_handle (method) ...
        || (ischar (method) && isrow (method)
            && any (strcmp (method, timetable.retimeAggregations ())));
endfunction

function out = retimeMethodName (method)
  if (is_function_handle (method))
    out = func2str (method);
  else
    out = method;
  endif
endfunction

## Which target bin each row time falls into, or NaN for a row in none.  The
## bins are the intervals the target times cut the line into: closed on the
## left by default, so the last one runs on to the end of time, and closed on
## the right instead when asked, so the first one runs back from the start.

function [bins, errmsg] = retimeBins (rt, nt, incEdge)

  bins = [];
  errmsg = '';
  ns = sort (nt);
  if (isdatetime (rt))
    x = seconds (rt(:) - ns(1));
    e = seconds (ns(:)' - ns(1));
  else
    x = seconds (rt(:));
    e = seconds (ns(:)');
  endif
  if (strcmp (incEdge, 'left'))
    bins = __binassign__ (x, [e, Inf], true);
  else
    bins = __binassign__ (x, [-Inf, e], false);
  endif

  ## The bins are numbered along the sorted target times; a caller that asked
  ## for them in the other order is answered in the order it asked.
  if (numel (nt) > 1 && ! issorted (nt))
    [~, back] = ismember (nt(:), ns(:));
    remap = zeros (numel (ns), 1);
    remap(back) = (1:numel (nt))';
    ok = ! isnan (bins);
    bins(ok) = remap(bins(ok));
  endif

endfunction

## One variable aggregated onto NNEW target bins.  BINS says which bin each
## row belongs to.  Returns an errmsg body for the caller to raise.

function [col, errmsg] = retimeAggregated (src, bins, nNew, m, vname)

  col = [];
  errmsg = '';
  counting = {'count', 'firstvalue', 'lastvalue'};

  ## The computing methods work on a number, so a variable that is not one
  ## and cannot be read as one is refused; picking a row out or counting the
  ## rows asks nothing of the type at all.
  if (! (is_function_handle (m) || any (strcmp (m, counting))))
    if (! (isnumeric (src) || islogical (src) || isdatetime (src)
           || isduration (src)))
      errmsg = sprintf (strcat ("the '%s' method takes numeric, logical,", ...
                        " datetime and duration variables only, and '%s'", ...
                        " is of class '%s'."), m, vname, class (src));
      return
    endif
    if (isdatetime (src) && any (strcmp (m, {'sum', 'prod'})))
      errmsg = sprintf (strcat ("the '%s' method has no meaning for the", ...
                        " datetime variable '%s'."), m, vname);
      return
    endif
    if (isduration (src) && strcmp (m, 'prod'))
      errmsg = sprintf (strcat ("the 'prod' method has no meaning for the", ...
                        " duration variable '%s'."), vname);
      return
    endif
  endif

  for j = 1:nNew
    rows = find (bins == j);
    [v, errmsg] = retimeApply (m, src(rows,:), src);
    if (! isempty (errmsg))
      if (is_function_handle (m))
        errmsg = sprintf (strcat ("the function handle method %s returned", ...
                          " a value that is not a single row for variable", ...
                          " '%s'."), func2str (m), vname);
      endif
      return
    endif
    if (j == 1)
      col = repmat (v, nNew, 1);
    else
      col(j,:) = v;
    endif
  endfor

endfunction

## One method applied to the rows of one bin, returning a single row.  PROTO
## is the whole variable, which carries the type an empty bin still has to
## answer in.

function [v, errmsg] = retimeApply (m, x, proto)

  v = [];
  errmsg = '';
  if (is_function_handle (m))
    v = m (x);
    if (size (v, 1) != 1)
      errmsg = "not a single row.";
    endif
    return
  endif

  nc = max (size (proto, 2), 1);
  if (strcmp (m, 'count'))
    v = repmat (size (x, 1), 1, nc);
    return
  endif
  if (any (strcmp (m, {'firstvalue', 'lastvalue'})))
    if (isempty (x))
      [v, errmsg] = retimeMissingRow (proto, nc);
    elseif (strcmp (m, 'firstvalue'))
      v = x(1,:);
    else
      v = x(end,:);
    endif
    return
  endif

  ## An empty bin takes the method's own empty value, which is 0 for a sum
  ## and 1 for a product because that is what each of them makes of nothing,
  ## and missing for every method that has to look at a value to answer.
  if (isempty (x))
    if (strcmp (m, 'sum'))
      v = retimeZeroRow (proto, nc, 0);
    elseif (strcmp (m, 'prod'))
      v = retimeZeroRow (proto, nc, 1);
    elseif (islogical (proto) || isinteger (proto))
      ## These methods answer in double for such a variable, so an empty bin
      ## answers with the missing value of a double and not of the variable.
      v = NaN (1, nc);
    else
      [v, errmsg] = retimeMissingRow (proto, nc);
    endif
    return
  endif

  ## A datetime is measured from its own first entry and a duration in
  ## seconds, so that each comes back as what it was.
  if (isdatetime (x))
    origin = x(1);
    y = seconds (x - origin);
  elseif (isduration (x))
    y = seconds (x);
  else
    y = double (x);
  endif
  nan = isnan (y);
  cnt = sum (! nan, 1);
  z = y;
  z(nan) = 0;
  switch (m)
    case 'sum'
      w = sum (z, 1);
    case 'prod'
      z(nan) = 1;
      w = prod (z, 1);
    case 'mean'
      w = sum (z, 1) ./ cnt;
    case 'min'
      w = min (y, [], 1);
    case 'max'
      w = max (y, [], 1);
    case {'median', 'mode'}
      w = NaN (1, columns (y));
      for c = 1:columns (y)
        col = y(! nan(:,c), c);
        if (! isempty (col))
          w(c) = feval (m, col);
        endif
      endfor
  endswitch

  if (isdatetime (x))
    v = origin + seconds (w);
  elseif (isduration (x))
    v = seconds (w);
  elseif (islogical (x))
    v = w;
  else
    v = cast (w, class (x));
  endif

endfunction

## One row of missing values matching the type of PROTO, and one row of a
## constant matching it, for the bins that hold nothing.

function [v, errmsg] = retimeMissingRow (proto, nc)
  v = [];
  errmsg = '';
  if (isdatetime (proto))
    v = repmat (NaT, 1, nc);
  elseif (isduration (proto))
    v = seconds (NaN (1, nc));
  elseif (isa (proto, 'categorical'))
    v = repmat (categorical (missing), 1, nc);
  elseif (isa (proto, 'string'))
    v = repmat (string (missing), 1, nc);
  elseif (iscellstr (proto))
    v = repmat ({''}, 1, nc);
  elseif (islogical (proto))
    ## Neither a logical nor a character has a missing value, and an empty
    ## bin still has to answer in the variable's own type.
    v = false (1, nc);
  elseif (ischar (proto))
    v = repmat (" ", 1, nc);
  elseif (iscell (proto))
    v = repmat ({''}, 1, nc);
  elseif (isinteger (proto))
    v = NaN (1, nc);
  elseif (isnumeric (proto))
    v = NaN (1, nc, class (proto));
  else
    errmsg = sprintf (strcat ("a bin holding no row has no value for a", ...
                              " variable of class '%s'."), class (proto));
  endif
endfunction

function v = retimeZeroRow (proto, nc, k)
  if (isduration (proto))
    v = seconds (k * ones (1, nc));
  elseif (islogical (proto))
    v = k * ones (1, nc);
  else
    v = cast (k * ones (1, nc), class (proto));
  endif
endfunction

## Whether a 'Constant' can stand in for a value of variable SRC, and the
## complaint when it cannot.  The constant's type must belong to the
## variable's own family: that MATLAB can coerce one into the other is not
## enough, a bare number meaning nine days in a duration variable and the
## text "7" in a string one.  Numbers and logicals are one family, as they
## are everywhere else, and text names a category.

function errmsg = retimeConstantFits (konst, src, vname)

  errmsg = '';
  ## The missing value itself stands for a value of any type that has one.
  if (isa (konst, 'missing') && isscalar (konst))
    if (! retimeHasMissing (src))
      errmsg = sprintf (strcat ("variable '%s' of class '%s' has no", ...
                        " missing value to fill with."), vname, ...
                        class (src));
    endif
    return
  endif

  txt = ischar (konst) || isa (konst, 'string') || iscellstr (konst);

  ## One value, and for a variable that holds text one word of it: a category
  ## name is a word rather than a letter, so a character vector counts as a
  ## single value there and nowhere else.
  txtVar = isa (src, 'categorical') || isa (src, 'string') ...
           || iscellstr (src);
  if (! (isscalar (konst) || (txtVar && ischar (konst) && isrow (konst))))
    errmsg = "'Constant' must be a scalar.";
    return
  endif
  if (isnumeric (src) || islogical (src))
    ok = isnumeric (konst) || islogical (konst);
  elseif (isdatetime (src))
    ok = isdatetime (konst);
  elseif (isduration (src))
    ok = isduration (konst);
  elseif (isa (src, 'calendarDuration'))
    ok = isa (konst, 'calendarDuration');
  elseif (isa (src, 'categorical'))
    ok = isa (konst, 'categorical') || txt;
  elseif (isa (src, 'string'))
    ok = isa (konst, 'string') || ischar (konst);
  elseif (iscellstr (src))
    ok = txt;
  elseif (iscell (src))
    ok = iscell (konst);
  else
    ok = strcmp (class (konst), class (src));
  endif

  if (! ok)
    errmsg = sprintf (strcat ("the 'Constant' is of class '%s', which is", ...
                      " not a value of variable '%s' of class '%s'."), ...
                      class (konst), vname, class (src));
  endif

endfunction

## The two options both 'retime' and 'synchronize' read the same way.
## 'EndValues' is narrower here than in 'fillmissing': a target time outside
## the old span either extrapolates or takes a constant, the method names
## 'fillmissing' also accepts having no meaning for a grid that reaches past
## the data.

function [endVals, incEdge, edgeGiven, errmsg] = ...
                                     retimeCheckOptions (endVals, incEdge)

  errmsg = '';
  edgeGiven = wasGiven (incEdge);
  if (! edgeGiven)
    incEdge = 'left';
  endif
  if (isa (endVals, 'string') && isscalar (endVals))
    endVals = char (endVals);
  endif
  if (ischar (endVals))
    if (! strcmpi (endVals, 'extrap'))
      errmsg = strcat ("'EndValues' must be 'extrap' or a constant", ...
                       " scalar.");
      return
    endif
    endVals = 'extrap';
  elseif (! isscalar (endVals))
    errmsg = "'EndValues' constant must be a scalar.";
    return
  endif

  if (isa (incEdge, 'string') && isscalar (incEdge))
    incEdge = char (incEdge);
  endif
  if (! (ischar (incEdge) && isrow (incEdge)
         && any (strcmpi (incEdge, {'left', 'right'}))))
    errmsg = "'IncludedEdge' must be 'left' or 'right'.";
    return
  endif
  incEdge = lower (incEdge);

endfunction

## Whether each option the caller gave is one the chosen method can use.
## 'Constant' is what 'fillwithconstant' fills with and there is no sensible
## value to invent for it, so it is required rather than defaulted; the
## others are warned about and ignored, once per call.

function [errmsg, warns] = retimeOptionUse (method, kGiven, endVals, ...
                                            edgeGiven)

  errmsg = '';
  warns = {};
  aggs = timetable.retimeAggregations ();
  isAggCall = is_function_handle (method) || any (strcmp (method, aggs));

  if (strcmp (method, 'fillwithconstant') && ! kGiven)
    errmsg = strcat ("the 'fillwithconstant' method requires a", ...
                     " 'Constant'.");
    return
  endif
  if (kGiven && ! strcmp (method, 'fillwithconstant'))
    warns{end+1} = sprintf (strcat ("'Constant' has no effect with the", ...
                            " '%s' method."), retimeMethodName (method));
  endif
  if (! any (strcmp (endVals, 'extrap')) && isAggCall)
    warns{end+1} = sprintf (strcat ("'EndValues' has no effect with the", ...
                            " '%s' method."), retimeMethodName (method));
  endif
  if (edgeGiven && ! isAggCall)
    warns{end+1} = sprintf (strcat ("'IncludedEdge' has no effect with", ...
                            " the '%s' method."), ...
                            retimeMethodName (method));
  endif

endfunction

## The row times every operand of a 'synchronize' is put onto.  A timetable
## with no rows says nothing about where the answer should sit, so it takes
## no part in choosing; without that an empty operand would empty an
## intersection.

function [nt, errmsg] = synchronizeBase (ops, spec, tstep, srate, isAgg, ...
                                        incEdge)

  nt = [];
  errmsg = '';
  if (nargin < 5)
    isAgg = false;
  endif
  if (nargin < 6)
    incEdge = 'left';
  endif
  have = {};
  for k = 1:numel (ops)
    o = ops{k};
    rt = o.Properties.RowTimes;
    if (! isempty (rt))
      have{end+1} = rt(:);
    endif
  endfor
  if (isempty (have))
    o = ops{1};
    nt = o.Properties.RowTimes;
    return
  endif

  if (isdatetime (spec) || isduration (spec))
    [nt, errmsg] = retimeTimes (have{1}, spec, tstep, srate, isAgg, ...
                                incEdge);
    return
  endif
  if (isa (spec, 'string') && isscalar (spec))
    spec = char (spec);
  endif
  if (! (ischar (spec) && isrow (spec)))
    errmsg = strcat ("the time base must be a time vector, a time unit,", ...
                     " 'union', 'intersection', 'commonrange', 'first',", ...
                     " 'last', or 'regular'.");
    return
  endif

  all = have{1};
  for k = 2:numel (have)
    all = [all; have{k}];
  endfor
  all = unique (all);

  switch (lower (spec))
    case 'union'
      nt = all;
    case 'intersection'
      nt = have{1};
      for k = 2:numel (have)
        nt = intersect (nt, have{k});
      endfor
      nt = nt(:);
    case 'commonrange'
      lo = min (have{1});
      hi = max (have{1});
      for k = 2:numel (have)
        lo = max (lo, min (have{k}));
        hi = min (hi, max (have{k}));
      endfor
      nt = all(all >= lo & all <= hi);
    case 'first'
      o = ops{1};
      nt = o.Properties.RowTimes(:);
    case 'last'
      o = ops{end};
      nt = o.Properties.RowTimes(:);
    otherwise
      ## Anything left is a time unit or 'regular', and a complaint about it
      ## has to offer the time bases as well, which 'retime' knows nothing
      ## about.
      errmsg = timeBaseError (spec, true);
      if (isempty (errmsg))
        [nt, errmsg] = retimeTimes (all, spec, tstep, srate, isAgg, ...
                                    incEdge);
      endif
  endswitch

endfunction

## Two operands carrying a variable of the same name have both of them
## renamed for the timetable they came from, which is what the caller called
## it.  An operand the caller did not name, an expression rather than a
## variable, is known by its place in the call.

function ops = synchronizeRename (ops, names)

  all = {};
  for k = 1:numel (ops)
    o = ops{k};
    all = [all, o.Properties.VariableNames];
  endfor
  [~, first] = unique (all, 'first');
  dup = all;
  dup(first) = [];
  if (isempty (dup))
    return
  endif

  for k = 1:numel (ops)
    o = ops{k};
    vn = o.Properties.VariableNames;
    tag = names{k};
    if (isempty (tag))
      tag = sprintf ("%d", k);
    endif
    for j = 1:numel (vn)
      if (any (strcmp (vn{j}, dup)))
        vn{j} = sprintf ("%s_%s", vn{j}, tag);
      endif
    endfor
    o.Properties.VariableNames = vn;
    ops{k} = o;
  endfor

  ## Operands under one name still clash; the later ones are numbered, as in
  ## MATLAB.
  final = cellfun (@(o) o.Properties.VariableNames, ops, ...
                   "UniformOutput", false);
  taken = [final{:}];
  seen = {};
  for k = 1:numel (ops)
    vn = final{k};
    for j = 1:numel (vn)
      if (any (strcmp (vn{j}, seen)))
        m = 1;
        while (any (strcmp (sprintf ("%s_%d", vn{j}, m), [taken, seen])))
          m++;
        endwhile
        vn{j} = sprintf ("%s_%d", vn{j}, m);
      endif
      seen{end+1} = vn{j};
    endfor
    if (! isequal (vn, final{k}))
      o = ops{k};
      o.Properties.VariableNames = vn;
      ops{k} = o;
    endif
  endfor

endfunction

## The calendar unit a calendarDuration lag is counted in, and how many of
## that unit it holds.  A step mixing months with days names no single unit
## and so cannot count a lag at all.

function [unit, per, errmsg] = lagCalendarUnit (cd)

  unit = '';
  per = 0;
  errmsg = '';
  if (isempty (cd))
    errmsg = "the timetable has no calendar time step.";
    return
  endif
  dv = datevec (cd);
  months = dv(1) * 12 + dv(2);
  dys = dv(3);
  if (any (dv(4:6)))
    errmsg = strcat ("a lag in calendar units cannot carry a time of", ...
                     " day.");
    return
  endif
  if (months != 0 && dys != 0)
    errmsg = strcat ("a lag in calendar units cannot mix months with", ...
                     " days.");
    return
  endif
  if (months != 0)
    unit = 'months';
    per = months;
  elseif (dys != 0)
    unit = 'days';
    per = dys;
  else
    errmsg = "the lag must not be zero calendar units.";
  endif

endfunction

## The time step the caller named, if it named one at all.  A sample rate
## names it just as a time step does, in seconds.

function step = retimeGivenStep (tstep, srate)
  step = [];
  if (wasGiven (tstep))
    step = tstep;
  elseif (wasGiven (srate))
    step = seconds (1 / srate);
  endif
endfunction

## Whether a variable can hold a missing value at all.  A logical, a
## character matrix and a cell of anything but text have none, so they can
## carry no gap and nothing can fill one for them.

function tf = retimeHasMissing (v)
  tf = ! (islogical (v) || ischar (v) || (iscell (v) && ! iscellstr (v)));
endfunction

## The step boundary at or before T.  A grid asked for as a step starts on
## one of those, as a grid asked for as a time unit starts on the unit's own
## boundary; for a datetime the boundaries are counted from midnight of its
## own day, there being no other origin to count them from.

function t = floorToStep (t, step)
  s = seconds (step);
  if (isdatetime (t))
    origin = dateshift (t, 'start', 'day');
    t = origin + step * floor (seconds (t - origin) / s);
  else
    t = step * floor (seconds (t) / s);
  endif
endfunction

## Whether the caller named an option, read off the argument list rather than
## off the value it parsed to.  The value cannot answer it: the sentinel that
## marks an option as absent is 'missing', which is also a value a caller may
## legitimately ask for.

function tf = namedOption (args, name)
  tf = false;
  for k = 1:2:numel (args)
    v = args{k};
    if (isa (v, 'string') && isscalar (v))
      v = char (v);
    endif
    if (ischar (v) && isrow (v) && strcmpi (v, name))
      tf = true;
      return
    endif
  endfor
endfunction

## Per-variable metadata with an entry prepended for the row times when they
## have become a variable of their own, since they carried none as times.
function meta = shiftMeta (meta, prepend, blank)
  if (prepend)
    meta = [{blank}, meta];
  endif
endfunction

## 'pkg test' reads the BISTs from the file it is testing, so a class
## whose suite lives in inst/tests/ reads as carrying none.  This block
## answers for it and checks nothing itself.
%!test
%! ## The suite for this class is inst/tests/timetable.m-tst.
