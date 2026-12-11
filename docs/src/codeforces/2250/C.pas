program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	math;
const
	NN = 5000;
var
	notc, tci, n, i, j, mx, ans: int32;
	l, r, u, v, lr, rr: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		for i := 1 to n do begin
			readln(l[i], r[i], u[i], v[i]);

			mx := 0;
			for j := 1 to i-1 do
				if not ((l[i] <= lr[j] + 1) and (lr[j] + 1 <= r[i]))
				then mx := max(mx, lr[j]);

			if mx > 0 then
				lr[i] := mx + 1
			else if 1 < l[i] then
				lr[i] := 1
			else
				lr[i] := 0;
		end;

		ans := 0;
		for i := n downto 1 do begin
			mx := 0;
			for j := i+1 to n do
				if not ((u[i] <= rr[j] + 1) and (rr[j] + 1 <= v[i]))
				then mx := max(mx, rr[j]);

			if mx > 0 then
				rr[i] := mx + 1
			else if 1 < u[i] then
				rr[i] := 1
			else
				rr[i] := 0;

			if (lr[i] > 0) or (rr[i] > 0) then
				ans := max(ans, lr[i] + rr[i] - 1);
		end;

		writeln(ans);

	end;
end.
