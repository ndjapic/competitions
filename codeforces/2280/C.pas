program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 300 * 1000;
	TT = 1024 * 1024;
var
	notc, tci, n, i, l, r, mx, ans: int32;
	a: array [1 .. NN] of int32;
	st: array [1 .. TT] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

procedure combine(v: int32);
begin
	st[v] := max(st[2*v], st[2*v+1]);
end;

procedure build(v, l, r: int32);
var
	m: int32;
begin
	if r-l > 1 then begin
		m := (l+r) div 2;
		build(2*v, l, m);
		build(2*v+1, m, r);
		combine(v);
	end else
		st[v] := abs(a[l] - a[r]);
end;

function query(v, vl, vr, l, r: int32): int32;
var
	m: int32;
begin
	if (r <= vl) or (vr <= l) then
		query := low(int32)
	else if (l <= vl) and (vr <= r) then
		query := st[v]
	else {if vl < vr then} begin
		m := (vl+vr) div 2;
		query := max(
			query(2*v, vl, m, l, r),
			query(2*v+1, m, vr, l, r)
		);
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		for i := 1 to n do read(a[i]);
		readln;
		build(1, 1, n);

		ans := query(1, 1, n, 1, n);
		for r := 2 to n do begin
			for l := 1 to r-1 do begin
				mx := query(1, 1, n, l, r) * 2;

				if l > 1 then begin
					mx := max(mx, query(1, 1, n, 1, l-1));
					mx := max(mx, abs(a[l-1] - 2 * a[r]));
				end;

				if r < n then begin
					mx := max(mx, query(1, 1, n, r+1, n));
					mx := max(mx, abs(a[r+1] - 2 * a[l]));
				end;

				ans := min(ans, mx);
			end;
		end;

		writeln(ans);

	end;
end.
