program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	i, x: int8;
	c1: array [1 .. 13] of int8;
	c2: array [0 .. 4] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	for x := 1 to 13 do c1[x] := 0;

	for i := 1 to 4 do begin
		read(x);
		inc(c1[x]);
	end;
	readln;

	for x := 0 to 4 do c2[x] := 0;

	for x := 1 to 13 do inc(c2[c1[x]]);

	if (c2[2] = 2) or (c2[1] = 1) and (c2[3] = 1) then
		writeln('Yes')
	else
		writeln('No');
end.
