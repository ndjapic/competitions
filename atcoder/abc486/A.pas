program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i: int8;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);

	for i := 1 to n do begin
		if i > 1 then write(' ');

		case s[i] of
			'A': write('Alpha');
			'B': write('Bravo');
			'C': write('Charlie');
		end;
	end;
end.
