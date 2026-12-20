program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, k, e: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, k);

		if k > n+1 then
			writeln('NO')
		else begin

			writeln('YES');
			writeln(n+1);
			write(1);
			for e := 0 to n-1 do write(' ', int64(3) shl e);
			writeln;

		end;

	end;
end.
