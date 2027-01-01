program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i: int8;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(s);
	n := length(s);

	if (n <> 8) or (s[2] = '0') then
		writeln('No')
	else if (ord(s[1]) < ord('A')) or (ord(s[1]) > ord('Z')) then
		writeln('No')
	else if (ord(s[n]) < ord('A')) or (ord(s[n]) > ord('Z')) then
		writeln('No')
	else begin

		i := 2;
		while (i <= 7) and (ord(s[i]) >= ord('0')) and (ord(s[i]) <= ord('9')) do
			inc(i);

		if i > 7 then
			writeln('Yes')
		else
			writeln('No');

	end;
end.
