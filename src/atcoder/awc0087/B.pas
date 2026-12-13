program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	n, i, t, r, mx: int32;
	s: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	mx := 0;
	s := 0;
	for i := 1 to n do begin
		readln(t, r);
		inc(s, t+r);
		mx := max(mx, r);
	end;

	writeln(s - mx);
end.
