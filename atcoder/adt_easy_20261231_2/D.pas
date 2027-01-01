program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	StrUtils;
var
	i, j, k: int8;
	ans: int32;
	a: array [1 .. 3, 1 .. 6] of int8;
	c: array [1 .. 6] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	for i := 1 to 3 do begin
		for j := 1 to 6 do read(a[i, j]);
		readln;
	end;

	ans := 0;
	for i := 1 to 6 do
		for j := 1 to 6 do
			for k := 1 to 6 do begin
				c[4] := 0;
				c[5] := 0;
				c[6] := 0;
				inc(c[a[1, i]]);
				inc(c[a[2, j]]);
				inc(c[a[3, k]]);
				if (c[4] = 1) and (c[5] = 1) and (c[6] = 1) then inc(ans);
			end;

	writeln(ans/216:0:6);
end.
