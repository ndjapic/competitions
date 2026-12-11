program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, i, a: int32;
	c: array [0 .. 1] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		c[0] := 0;
		c[1] := 0;

		for i := 1 to n do begin
			read(a);
			inc(c[a mod 2]);
		end;
		readln;

		if n = 1 then
			writeln('Moggity')
		else if not odd(c[1]) then
			writeln('Moggity')
		else if c[0] > 1 then
			writeln('Moggity')
		else if (c[0] = 1) and (c[1] = 1) then
			writeln('Larpity')
		else if (c[0] = 0) and (c[1] = 3) then
			writeln('Larpity')
		else
			writeln('Moggity');

	end;
end.
