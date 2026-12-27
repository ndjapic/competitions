program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	q, i: int8;
	n, d: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function isqrt(a: int64): int64;
var
	x: int64;
begin
	x := min(a, high(int32));
	while x * x > a do
		x := (x + a div x) div 2;
	isqrt := x;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(q);

	for i := 1 to q do begin
		readln(n);

		d := isqrt(n);
		while n mod d > 0 do dec(d);

		writeln(min(d, n div d));
	end;
end.
