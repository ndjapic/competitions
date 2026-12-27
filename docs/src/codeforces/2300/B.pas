program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci: int32;
	n, m, l1, r1, l2, r2: int64;
	ans: boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, m, l1, r1, l2, r2);

		if n < l1+1 then
			ans := false
		else if m+l1 < l2+1 then
			ans := true
		else if l1 < l2 then
			ans := true
		else if l2 < l1 then
			ans := false
		else if n-l1 > m then
			ans := true
		else
			ans := false;

		if ans then
			writeln('Fish')
		else
			writeln('Cat');

	end;
end.
