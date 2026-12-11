program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	n, i, a, mx: int32;
	s: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	mx := 1;
	s := 0;

	for i := 1 to n do begin
		read(a);
		mx := max(mx, a);
		inc(s, a);
	end;

	writeln(int64(n) * mx - s);
end.
