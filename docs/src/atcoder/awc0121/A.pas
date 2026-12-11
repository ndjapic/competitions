program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math, strutils, sysutils;
var
	n, m, i, j, d, mx, h, ans: int32;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	mx := 0;
	for i := 1 to n do begin
		read(d);
		mx := max(mx, d);
	end;
	readln;

	ans := 0;
	for j := 1 to m do begin
		readln(s);
		h := strtoint(rightstr(s, length(s) - pos(' ', s)));
		if h > mx then inc(ans);
	end;

	writeln(ans);
end.
