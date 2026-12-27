program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	i, j, a, d: int8;
	ch: char;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	for i := 1 to 2 do begin
		for j := (i-1)*2+1 to (i-1)*2+2 do begin
			read(ch);
			if ch = 'A' then
				a := j
			else if ch = 'D' then
				d := j;
		end;
		readln;
	end;

	if a+d <> 5 then
		writeln('Yes')
	else
		writeln('No');
end.
