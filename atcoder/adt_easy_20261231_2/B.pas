program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	i: int8;
	s: array [1 .. 8] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	for i := 1 to 8 do read(s[i]);
	readln;

	i := 2;
	while (i <= 8) and (s[i-1] <= s[i]) do inc(i);
	if i <= 8 then
		writeln('No')
	else begin

		if (s[1] < 100) or (s[8] > 675) then
			writeln('No')
		else begin

			i := 1;
			while (i <= 8) and (s[i] mod 25 = 0) do inc(i);
			if i <= 8 then
				writeln('No')
			else
				writeln('Yes');

		end;

	end;
end.
