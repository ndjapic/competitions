program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	notc, tci, n, i, a, ans: int32;
	c: array [0 .. 3] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		c[0] := 0;
		c[1] := 0;
		c[2] := 0;
		c[3] := 0;

		for i := 1 to n do begin
			read(a);
			inc(c[a mod 4]);
		end;
		readln;

		ans := max(c[0], c[2]);
		ans := max(ans, c[1] + c[3]);

		writeln(ans);

	end;
end.
