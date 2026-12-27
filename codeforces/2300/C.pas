program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
	TT = 512 * 1024;
var
	notc, tci, n, q, i, j, x, v, l, r, m: int32;
	tp: int8;
	a: array [1 .. NN] of int32;
	st: array [1 .. TT] of record
		mn, mx: int32;
	end;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

procedure update(v, l, r, i: int32);
var
	m: int32;
begin
	if (i < l) or (r < i) then
	else if r-l > 1 then begin
		m := (l+r) div 2;
		update(2*v, l, m, i);
		update(2*v+1, m, r, i);
		st[v].mn := min(st[2*v].mn, st[2*v+1].mn);
		st[v].mx := max(st[2*v].mx, st[2*v+1].mx);
	end else begin
		st[v].mn := min(a[l], a[r]);
		st[v].mx := max(a[l], a[r]);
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

		for i := 1 to n do update(1, 1, n, i);

		for j := 1 to q do begin
			read(tp);
			case tp of

				1: begin
					readln(i, x);
					a[i] := x;
					update(1, 1, n, i);
				end;

				2: begin
					readln(x);

					v := 1;
					if (x < st[v].mn) or (x > st[v].mx) then
						l := -1
					else begin
						l := 1;
						r := n;
						while r-l > 1 do begin
							m := (r+l) div 2;
							inc(v, v);
							if (x < st[v].mn) or (x > st[v].mx) then begin
								inc(v);
								l := m;
							end else
								r := m;
						end;
					end;

					writeln(l);
				end;

			end;
		end;

	end;
end.
