program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	x, y, z: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(x, y, z);

	// x + t = z * (y + t)
	// x - yz = (z-1) t

	dec(x, y*z);
	dec(z);

	if (x >= 0) and (x mod z = 0) then
		writeln('Yes')
	else
		writeln('No');
end.
