program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
	AA = 30 * 1000;
var
	notc, tci, n, i, x: int32;
	ans: int64;
	a, love: array [1 .. NN] of int32;
	c: array [-AA .. AA] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		for i := 1 to n do read(a[i]);
		readln;

		for x := -AA to AA do c[x] := 0;

		ans := 0;
		for i := 1 to n-4 do begin
			x := a[i] + a[i+2] - a[i+4];
			love[i] := x;
			inc(c[x]);

			inc(ans, c[x] - 1);
			if (i-2 > 0) and (love[i-2] = x) then dec(ans);
			if (i-4 > 0) and (love[i-4] = x) then dec(ans);
		end;

		writeln(ans);

	end;
end.
