program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	notc, tci, x, y, z, i: int32;
	ch: char;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(x, y, z);

		if x >= max(y, z) then
			ch := 'P'
		else if y >= max(z, x) then
			ch := 'R'
		else
			ch := 'S';

		for i := 1 to x+y+z do write(ch);
		writeln;

	end;
end.
