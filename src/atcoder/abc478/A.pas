program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, m, di, mo: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	di := m div n;
	mo := m mod n;

	for i := 1 to mo do writeln(di + 1);
	for i := mo + 1 to n do writeln(di);
end.
