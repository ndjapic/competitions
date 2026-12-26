program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	d: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(d);

	case d[1] of
		'N': write('S');
		'E': write('W');
		'W': write('E');
		'S': write('N');
	end;

	if length(d) = 2 then
		case d[2] of
			'E': write('W');
			'W': write('E');
		end;

	writeln;
end.
