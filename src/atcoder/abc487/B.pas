program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	a, b: int32;
	p2: int64;
	e: int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(a, b);

	if 2 * a <= b then
		writeln(-1)
	else begin

		p2 := 1;
		e := 1;

		while (2*p2-1) * a < p2 * b do begin
			p2 := 2 * p2;
			inc(e);
		end;

		writeln(e);

	end;
end.
