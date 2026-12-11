program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, e: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		if n = 1 then
			writeln('42')
		else if n = 2 then
			writeln('-1')
		else begin
			write('1 2');
			for e := 0 to n-3 do write(' ', int64(3) shl e);
			writeln;
		end;

	end;
end.
