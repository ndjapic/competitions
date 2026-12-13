program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	notc, tci, n, i, a, mn: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		mn := n;
		for i := 1 to 3 do begin
			read(a);
			mn := min(mn, a);
		end;
		readln;

		writeln(n - mn);

	end;
end.
