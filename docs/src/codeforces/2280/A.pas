program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, i, k, x, c: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, k);
		c := 0;

		for i := 1 to n do begin
			read(x);
			inc(c, (x+k) mod 2);
		end;
		readln;

		for i := 1 to n do begin
			read(x);
			dec(c, (x+k) mod 2);
		end;
		readln;

		if c >= 0 then
			writeln('YES')
		else
			writeln('NO');

	end;
end.
