program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	ch: char;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(ch);

	case ch of
		'B': writeln('Y');
		'Y': writeln('R');
		'R': writeln('B');
	end;
end.
