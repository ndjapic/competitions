program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	INF = 1000 * 1000 * 1000 + 1;
var
	m, i: int8;
	n, t, x: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	x := 0;
	t := 1;
	for i := 0 to m do begin
		x := min(x+t, INF);
		t := min(t*n, INF);
	end;

	if x = INF then
		writeln('inf')
	else
		writeln(x);
end.
