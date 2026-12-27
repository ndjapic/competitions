program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, c: int32;
	ans: boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function ask(i: int32): int32;
begin
	writeln('? 1 ', i);
	flush(output);
	readln(result);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		c := ask(n);
		ans := (c > 0) and (c < n) and (ask(c) < c);

		if ans then
			writeln('! YES')
		else
			writeln('! NO');
		flush(output);

	end;
end.
