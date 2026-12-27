program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
	TT = 512 * 1024;
var
	notc, tci, n, q, i, j, x, l, r, m: int32;
	tp: int8;
	a: array [1 .. NN] of int32;
	st, qt: array [1 .. TT] of record
		mn, mx: int32;
	end;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

procedure build(v, l, r: int32);
var
	m: int32;
begin
	if l < r then begin
		m := (l+r) div 2;
		build(2*v, l, m);
		build(2*v+1, m+1, r);
		st[v].mn := min(st[2*v].mn, st[2*v+1].mn);
		st[v].mx := max(st[2*v].mx, st[2*v+1].mx);
	end else begin
		st[v].mn := a[l];
		st[v].mx := a[l];
	end;
end;

procedure update(v, vl, vr, i, x: int32);
var
	m: int32;
begin
	if (i < vl) or (vr < i) then
	else if (i <= vl) and (vr <= i) then begin
		st[v].mn := x;
		st[v].mx := x;
	end else {if vl < vr then} begin
		m := (vl+vr) div 2;
		update(2*v, vl, m, i, x);
		update(2*v+1, m+1, vr, i, x);
		st[v].mn := min(st[2*v].mn, st[2*v+1].mn);
		st[v].mx := max(st[2*v].mx, st[2*v+1].mx);
	end;
end;

procedure query(v, vl, vr, l, r: int32);
var
	m: int32;
begin
	if (r < vl) or (vr < l) then begin
		qt[v].mn := high(int32);
		qt[v].mx := low(int32);
	end else if (l <= vl) and (vr <= r) then begin
		qt[v] := st[v];
	end else {if vl < vr then} begin
		m := (vl+vr) div 2;
		query(2*v, vl, m, l, r);
		query(2*v+1, m+1, vr, l, r);
		qt[v].mn := min(qt[2*v].mn, qt[2*v+1].mn);
		qt[v].mx := max(qt[2*v].mx, qt[2*v+1].mx);
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, q);

		for i := 1 to n do read(a[i]);
		readln;
		build(1, 1, n);

		for j := 1 to q do begin
			read(tp);
			case tp of

				1: begin
					readln(i, x);
					update(1, 1, n, i, x);
				end;

				2: begin
					readln(x);

					query(1, 1, n, 1, n);
					if (x < qt[1].mn) or (x > qt[1].mx) then
						l := -1
					else begin
						l := 1;
						r := n;
						while r-l > 1 do begin
							m := (r+l) div 2;
							query(1, 1, n, l, m);
							if (x < qt[1].mn) or (x > qt[1].mx) then
								l := m
							else
								r := m;
						end;
					end;

					writeln(l);
				end;

			end;
		end;

	end;
end.
