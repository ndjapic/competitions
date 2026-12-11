program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	n, i, a, b: int32;
	sa, sb: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	sa := 0;
	sb := 0;
	for i := 1 to n do begin
		readln(a, b);
		inc(sa, a);
		inc(sb, b);
	end;

	writeln(min(sa, sb));
end.
