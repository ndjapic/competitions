program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	notc, tci: int32;
	a, b, c, ans1, ans2: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(a, b, c);

		ans1 := abs(a - b);
		ans2 := abs(a+c - b);

		writeln(max(ans1, ans2));

	end;
end.
