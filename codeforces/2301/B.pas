program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, m, x, y: int32;
	alice: boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, m);
		readln(x, y);

		if x = 1 then
			alice := true
		else if y = 1 then
			alice := true
		else if x = n then
			alice := true
		else if y = m then
			alice := true
		else if odd(int64(n)*m-5) then
			alice := true
		else
			alice := false;

		if alice then
			writeln('Alice')
		else
			writeln('Bob');

	end;
end.
