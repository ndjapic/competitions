program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	n, i, p1, p, mx: int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	read(p1);

	mx := 0;
	for i := 2 to n do begin
		read(p);
		mx := max(mx, p);
	end;
	readln;

	writeln(max(0, mx + 1 - p1));
end.
